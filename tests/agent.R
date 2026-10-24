library(geoverbal)

test_envir <- new.env(parent = emptyenv())
test_root <- tempfile("geo-catalog-")
dir.create(test_root)
test_envir$r <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 2,
                            ymin = 0, ymax = 2, crs = "EPSG:3857")
terra::values(test_envir$r) <- 1:4
left <- sf::st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 2),
                                  c(0, 2), c(0, 0))))
right <- sf::st_polygon(list(rbind(c(1, 0), c(2, 0), c(2, 2),
                                   c(1, 2), c(1, 0))))
test_envir$p <- sf::st_sf(id = c("left", "right"),
                          geometry = sf::st_sfc(left, right, crs = 3857))

catalog <- geo_catalog(root = test_root, envir = test_envir)
stopifnot(all(c("obj:r", "obj:p") %in% catalog$entries$id))

mock_planner <- function(request) {
  if (grepl("USER REQUEST:\nThis is ambiguous", request, fixed = TRUE)) {
    return(jsonlite::toJSON(list(
      status = "needs_input",
      question = "Which polygon layer should I use?",
      options = c("obj:p")
    ), auto_unbox = TRUE))
  }
  jsonlite::toJSON(list(
    status = "ready",
    source_ids = c("obj:r", "obj:p"),
    summary = "Mean raster value in each polygon",
    assumptions = c("Use exact cell fractions"),
    code = paste(
      "result <- terra::extract(geo_data[['obj:r']],",
      "terra::vect(geo_data[['obj:p']]), fun = mean,",
      "na.rm = TRUE, exact = TRUE)"
    )
  ), auto_unbox = TRUE)
}
agent <- new_geo_agent(mock_planner, root = test_root, envir = test_envir)
plan <- ask_geo("Find the mean value in each polygon", agent = agent)
stopifnot(inherits(plan, "geo_plan"), identical(plan$status, "ready"),
          setequal(plan$source_ids, c("obj:r", "obj:p")))

unapproved <- try(run_geo(plan), silent = TRUE)
stopifnot(inherits(unapproved, "try-error"))

run <- run_geo(plan, approved = TRUE, retries = 0L,
               output_dir = tempfile("geo-run-"))
if (!identical(run$status, "complete")) stop(run$error)
stopifnot(inherits(run, "geo_run"), identical(run$status, "complete"),
          isTRUE(all.equal(run$result[[2L]], c(2, 3))),
          file.exists(file.path(run$output_dir, "manifest.json")))

unclear <- ask_geo("This is ambiguous", agent = agent)
stopifnot(identical(unclear$status, "needs_input"),
          identical(unclear$options, "obj:p"))

crowded_root <- tempfile("geo-crowded-")
dir.create(crowded_root)
utils::write.csv(data.frame(rainfall = 1),
                 file.path(crowded_root, "rainfall_a.csv"), row.names = FALSE)
utils::write.csv(data.frame(rainfall = 2),
                 file.path(crowded_root, "rainfall_b.csv"), row.names = FALSE)
crowded_agent <- new_geo_agent(function(request) jsonlite::toJSON(list(
  status = "ready", source_ids = "file:rainfall_a.csv",
  summary = "Summarize rainfall", assumptions = character(),
  code = "result <- summary(geo_data[['file:rainfall_a.csv']])"
), auto_unbox = TRUE), root = crowded_root,
envir = new.env(parent = emptyenv()))
crowded <- ask_geo("Summarize rainfall", agent = crowded_agent)
stopifnot(identical(crowded$status, "needs_input"),
          setequal(crowded$options,
                   c("file:rainfall_a.csv", "file:rainfall_b.csv")))
chosen <- ask_geo("Summarize rainfall", agent = crowded_agent,
                  sources = "file:rainfall_a.csv")
stopifnot(identical(chosen$status, "ready"),
          identical(chosen$source_ids, "file:rainfall_a.csv"))

# A model may omit the folder from a catalog ID. Resolve only unique names,
# and update literal geo_data references in the displayed code as well.
roads_root <- tempfile("geo-roads-")
dir.create(file.path(roads_root, "sample_data"), recursive = TRUE)
roads <- sf::st_sf(name = "main", geometry = sf::st_sfc(
  sf::st_linestring(rbind(c(0, 0), c(1, 1))), crs = 4326))
sf::st_write(roads, file.path(roads_root, "sample_data", "roads.shp"),
             quiet = TRUE)
roads_agent <- new_geo_agent(function(request) jsonlite::toJSON(list(
  status = "ready", source_ids = "file:roads.shp",
  summary = "Describe the roads file", assumptions = character(),
  code = "result <- data.frame(features = nrow(geo_data[['roads.shp']]))"
), auto_unbox = TRUE), root = roads_root,
envir = new.env(parent = emptyenv()))
roads_plan <- ask_geo("Tell me about the roads file", agent = roads_agent)
stopifnot(identical(roads_plan$status, "ready"),
          identical(roads_plan$source_ids, "file:sample_data/roads.shp"),
          grepl("file:sample_data/roads.shp", roads_plan$code, fixed = TRUE))
roads_run <- run_geo(roads_plan, approved = TRUE,
                     output_dir = tempfile("geo-roads-run-"))
stopifnot(identical(roads_run$status, "complete"),
          identical(roads_run$result$features[[1L]], 1L))

missing_agent <- new_geo_agent(function(request) jsonlite::toJSON(list(
  status = "ready", source_ids = "file:missing.shp",
  summary = "Describe a file", assumptions = character(),
  code = "result <- 1"
), auto_unbox = TRUE), root = roads_root,
envir = new.env(parent = emptyenv()))
missing_plan <- ask_geo("Tell me about the roads file", agent = missing_agent)
stopifnot(identical(missing_plan$status, "needs_input"),
          "file:sample_data/roads.shp" %in% missing_plan$options)

mixed_envir <- new.env(parent = emptyenv())
mixed_envir$roads <- data.frame(name = "a road")
mixed_agent <- new_geo_agent(function(request) jsonlite::toJSON(list(
  status = "ready", source_ids = "roads", summary = "Describe roads",
  assumptions = character(), code = "result <- geo_data[['roads']]"
), auto_unbox = TRUE), root = roads_root, envir = mixed_envir)
mixed_plan <- ask_geo("Tell me about roads", agent = mixed_agent)
stopifnot(identical(mixed_plan$status, "needs_input"),
          setequal(mixed_plan$options,
                   c("obj:roads", "file:sample_data/roads.shp")))

dir.create(file.path(roads_root, "other_data"))
sf::st_write(roads, file.path(roads_root, "other_data", "roads.shp"),
             quiet = TRUE)
ambiguous_roads <- ask_geo("Tell me about the roads file", agent = roads_agent)
stopifnot(identical(ambiguous_roads$status, "needs_input"),
          setequal(ambiguous_roads$options,
                   c("file:sample_data/roads.shp", "file:other_data/roads.shp")))

diagnostic_agent <- new_geo_agent(function(request) {
  stopifnot(grepl("PRIOR RUN DIAGNOSTICS", request, fixed = TRUE),
            grepl("previous code failed", request, fixed = TRUE))
  jsonlite::toJSON(list(
    status = "ready", source_ids = "file:rainfall_a.csv",
    summary = "Corrected rainfall analysis", assumptions = character(),
    code = "result <- nrow(geo_data[['file:rainfall_a.csv']])"
  ), auto_unbox = TRUE)
}, root = crowded_root, envir = new.env(parent = emptyenv()))
diagnostic_plan <- ask_geo("Count rainfall rows", agent = diagnostic_agent,
                           sources = "file:rainfall_a.csv",
                           context = "previous code failed")
stopifnot(identical(diagnostic_plan$prompt, "Count rainfall rows"),
          identical(diagnostic_plan$source_ids, "file:rainfall_a.csv"))

# Text answers, conversation history, read-only inspection, and malformed
# replies. Every planner here is a mock; no model connection is used.
answer_root <- tempfile("geo-answer-")
dir.create(answer_root)
utils::write.csv(data.frame(value = c(1, 2, 3), group = c("a", "b", "a")),
                 file.path(answer_root, "measurements.csv"), row.names = FALSE)
answer_envir <- new.env(parent = emptyenv())
answer_envir$counts <- c(4, 5, 6)

object_catalog <- geo_catalog(root = answer_root, envir = answer_envir)
stopifnot("obj:counts" %in% object_catalog$entries$id,
          identical(object_catalog$entries$kind[
            object_catalog$entries$id == "obj:counts"], "object"))

answer_agent <- new_geo_agent(function(request) jsonlite::toJSON(list(
  status = "answer",
  answer = "A CRS defines how coordinates map to the earth."
), auto_unbox = TRUE), root = answer_root, envir = answer_envir)
explained <- ask_geo("What is a CRS?", agent = answer_agent)
stopifnot(identical(explained$status, "answer"),
          grepl("CRS", explained$answer, fixed = TRUE),
          is.null(explained$code), length(explained$source_ids) == 0L)
# offer_code defaults to FALSE and is read when the model sets it.
stopifnot(identical(explained$offer_code, FALSE))
howto_agent <- new_geo_agent(function(request) jsonlite::toJSON(list(
  status = "answer", answer = "Use terra::hist(x).", offer_code = TRUE
), auto_unbox = TRUE), root = answer_root, envir = answer_envir)
howto <- ask_geo("How do I plot a histogram?", agent = howto_agent)
stopifnot(identical(howto$offer_code, TRUE))
printed <- utils::capture.output(print(explained))
stopifnot(any(grepl("CRS defines", printed, fixed = TRUE)))

refused <- try(ask_geo("What is a CRS?", agent = answer_agent,
                       require_code = TRUE), silent = TRUE)
stopifnot(inherits(refused, "try-error"))

seen_request <- NULL
history_agent <- new_geo_agent(function(request) {
  seen_request <<- request
  jsonlite::toJSON(list(status = "answer", answer = "ok"), auto_unbox = TRUE)
}, root = answer_root, envir = answer_envir)
ask_geo("Explain that code", agent = history_agent,
        history = "User: earlier question")
stopifnot(grepl("CONVERSATION SO FAR", seen_request, fixed = TRUE),
          grepl("earlier question", seen_request, fixed = TRUE))

retry_calls <- 0L
retry_agent <- new_geo_agent(function(request) {
  retry_calls <<- retry_calls + 1L
  if (retry_calls == 1L) return("Sure! Here is my answer.")
  stopifnot(grepl("previous reply was rejected", request, fixed = TRUE))
  jsonlite::toJSON(list(status = "answer", answer = "recovered"),
                   auto_unbox = TRUE)
}, root = answer_root, envir = answer_envir)
recovered <- ask_geo("Explain recursion", agent = retry_agent)
stopifnot(identical(retry_calls, 2L), identical(recovered$answer, "recovered"))

wrapped_agent <- new_geo_agent(function(request) paste0(
  "Here you go:\n",
  jsonlite::toJSON(list(status = "answer", answer = "wrapped ok"),
                   auto_unbox = TRUE),
  "\nHope that helps."), root = answer_root, envir = answer_envir)
wrapped <- ask_geo("Explain recursion", agent = wrapped_agent)
stopifnot(identical(wrapped$answer, "wrapped ok"))

inspect_reply <- jsonlite::toJSON(list(
  status = "inspect", inspect = "file:measurements.csv"), auto_unbox = TRUE)
inspect_calls <- 0L
inspect_agent <- new_geo_agent(function(request) {
  inspect_calls <<- inspect_calls + 1L
  if (inspect_calls == 1L) return(inspect_reply)
  stopifnot(grepl("INSPECTION RESULTS", request, fixed = TRUE),
            grepl("3 rows x 2 columns", request, fixed = TRUE))
  jsonlite::toJSON(list(status = "answer", answer = "Three rows."),
                   auto_unbox = TRUE)
}, root = answer_root, envir = answer_envir, inspect = TRUE)
inspected_plan <- ask_geo("How many rows does measurements have?",
                          agent = inspect_agent)
stopifnot(identical(inspected_plan$answer, "Three rows."),
          identical(inspected_plan$inspected, "file:measurements.csv"),
          identical(inspect_calls, 2L))

# Inspection is off unless enabled, so the same reply is rejected.
blocked_agent <- new_geo_agent(function(request) inspect_reply,
                               root = answer_root, envir = answer_envir)
blocked <- try(ask_geo("How many rows?", agent = blocked_agent), silent = TRUE)
stopifnot(inherits(blocked, "try-error"))

# Equal scores of zero are not a real competing match.
tie_root <- tempfile("geo-tie-")
dir.create(tie_root)
utils::write.csv(data.frame(a = 1), file.path(tie_root, "alpha.csv"),
                 row.names = FALSE)
utils::write.csv(data.frame(b = 2), file.path(tie_root, "beta.csv"),
                 row.names = FALSE)
tie_agent <- new_geo_agent(function(request) jsonlite::toJSON(list(
  status = "ready", source_ids = "file:alpha.csv", summary = "Count rows",
  assumptions = character(),
  code = "result <- nrow(geo_data[['file:alpha.csv']])"
), auto_unbox = TRUE), root = tie_root, envir = new.env(parent = emptyenv()))
tie_plan <- ask_geo("Count the rows", agent = tie_agent)
stopifnot(identical(tie_plan$status, "ready"))
