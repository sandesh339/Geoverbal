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
# Two files match the request equally well. The model saw both and chose one,
# so its choice stands. It is only second-guessed when another source matches
# the request better (see the "stronger match" test below).
crowded <- ask_geo("Summarize rainfall", agent = crowded_agent)
stopifnot(identical(crowded$status, "ready"),
          identical(crowded$source_ids, "file:rainfall_a.csv"))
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
answer_envir$counts <- seq_len(20)
answer_envir$flag <- TRUE
answer_envir$label <- "a setting, not data"

object_catalog <- geo_catalog(root = answer_root, envir = answer_envir)
# Single values and short vectors are settings, so they are not cataloged.
stopifnot(!any(c("obj:flag", "obj:label") %in% object_catalog$entries$id))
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

# A source that matches the request better than the model's pick prompts a
# question instead of a silent guess.
strong_root <- tempfile("geo-strong-")
dir.create(strong_root)
utils::write.csv(data.frame(rainfall = 1), file.path(strong_root, "rainfall.csv"),
                 row.names = FALSE)
utils::write.csv(data.frame(other = 2), file.path(strong_root, "misc.csv"),
                 row.names = FALSE)
strong_agent <- new_geo_agent(function(request) jsonlite::toJSON(list(
  status = "ready", source_ids = "file:misc.csv", summary = "Summarize",
  assumptions = character(), code = "result <- geo_data[['file:misc.csv']]"
), auto_unbox = TRUE), root = strong_root, envir = new.env(parent = emptyenv()))
strong <- ask_geo("Summarize rainfall", agent = strong_agent)
stopifnot(identical(strong$status, "needs_input"),
          "file:rainfall.csv" %in% strong$options)

# Vector files list their real attribute fields, not just the layer name.
field_root <- tempfile("geo-fields-")
dir.create(field_root)
sf::st_write(sf::st_sf(landuse = c("forest", "urban"), area_ha = c(10, 20),
                       geometry = sf::st_sfc(sf::st_point(c(0, 0)),
                                             sf::st_point(c(1, 1)), crs = 4326)),
             file.path(field_root, "parcels.gpkg"), quiet = TRUE)
field_catalog <- geo_catalog(root = field_root, envir = new.env(parent = emptyenv()))
field_row <- field_catalog$entries[field_catalog$entries$id == "file:parcels.gpkg", ]
stopifnot(nrow(field_row) == 1L,
          grepl("landuse", field_row$columns, fixed = TRUE),
          grepl("area_ha", field_row$columns, fixed = TRUE),
          grepl("2 features", field_row$details, fixed = TRUE))

# ---- Execution on the background worker -----------------------------------
run_root <- tempfile("geo-exec-")
dir.create(run_root)
utils::write.csv(data.frame(x = 1:3), file.path(run_root, "numbers.csv"),
                 row.names = FALSE)
run_envir <- new.env(parent = emptyenv())
scripted <- NULL
run_agent <- new_geo_agent(function(request) scripted, root = run_root,
                           envir = run_envir)
script_plan <- function(code, ids = character()) {
  scripted <<- jsonlite::toJSON(list(
    status = "ready", source_ids = I(ids), summary = "scripted",
    assumptions = I(character()), code = code), auto_unbox = TRUE)
  ask_geo("scripted run", agent = run_agent,
          sources = if (length(ids)) ids else NULL)
}

# Warnings and messages reach the caller. Nothing was drawn, so no plot file.
noisy <- run_geo(script_plan(
  "warning('check the CRS')\nmessage('reading done')\nprint('hello')\nresult <- 42"),
  approved = TRUE)
stopifnot(identical(noisy$status, "complete"), identical(noisy$result, 42),
          any(grepl("check the CRS", noisy$warnings, fixed = TRUE)),
          any(grepl("reading done", noisy$messages, fixed = TRUE)),
          any(grepl("hello", noisy$console, fixed = TRUE)),
          length(noisy$plots) == 0L, is.null(noisy$plot_path))

# Every plot is kept, in order.
two <- run_geo(script_plan("plot(1:3)\nplot(3:1)\nresult <- 'drawn'"),
               approved = TRUE)
stopifnot(identical(two$status, "complete"), length(two$plots) == 2L,
          all(file.exists(two$plots)), identical(two$plot_path, two$plots[[1L]]))

# A matrix keeps its labels in the preview text.
mat <- run_geo(script_plan(
  "result <- matrix(1:4, 2, dimnames = list(c('r1', 'r2'), c('c1', 'c2')))"),
  approved = TRUE)
stopifnot(any(grepl("c1", mat$text, fixed = TRUE)),
          any(grepl("r2", mat$text, fixed = TRUE)))

# A table result carries a preview and its true size.
tab <- run_geo(script_plan("result <- data.frame(id = 1:50, v = (1:50) / 2)"),
               approved = TRUE)
stopifnot(is.data.frame(tab$result), nrow(tab$result) == 50L,
          identical(tab$table$nrow, 50L), nrow(tab$table$head) == 12L)

# A list that holds a raster survives saving and loading, and can be drawn
# in the pane without an invalid-pointer error.
raster_envir <- new.env(parent = emptyenv())
raster_envir$r <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 2,
                              ymin = 0, ymax = 2, crs = "EPSG:3857")
terra::values(raster_envir$r) <- 1:4
raster_agent <- new_geo_agent(function(request) jsonlite::toJSON(list(
  status = "ready", source_ids = "obj:r", summary = "list with a raster",
  assumptions = character(),
  code = "result <- list(raster = geo_data[['obj:r']], cells = 4)"
), auto_unbox = TRUE), root = run_root, envir = raster_envir)
packed <- run_geo(ask_geo("list raster", agent = raster_agent, sources = "obj:r"),
                  approved = TRUE)
stopifnot(identical(packed$status, "complete"),
          inherits(packed$result$raster, "SpatRaster"),
          isTRUE(all.equal(as.numeric(terra::values(packed$result$raster)), 1:4)))
# The pane draws from a plain-data view of the run, which holds no pointers.
packed_view <- geoverbal:::geo_run_view(packed)
stopifnot(identical(packed_view$status, "complete"),
          any(grepl("SpatRaster", packed_view$text, fixed = TRUE)),
          !any(vapply(packed_view, function(part) isS4(part), logical(1L))))

# A spatial result with no plot call is drawn automatically.
auto <- run_geo(ask_geo("show raster", agent = new_geo_agent(
  function(request) jsonlite::toJSON(list(
    status = "ready", source_ids = "obj:r", summary = "show",
    assumptions = character(), code = "result <- geo_data[['obj:r']]"
  ), auto_unbox = TRUE), root = run_root, envir = raster_envir),
  sources = "obj:r"), approved = TRUE)
stopifnot(inherits(auto$result, "SpatRaster"), length(auto$plots) == 1L)

# The previous result is offered to the next request as result:last.
seen_previous <- NULL
follow_agent <- new_geo_agent(function(request) {
  seen_previous <<- request
  jsonlite::toJSON(list(
    status = "ready", source_ids = "result:last", summary = "reuse",
    assumptions = character(),
    code = "result <- nrow(geo_data[['result:last']])"), auto_unbox = TRUE)
}, root = run_root, envir = run_envir)
follow_plan <- ask_geo("count the rows of that result", agent = follow_agent,
                       previous = tab)
stopifnot(grepl("result:last", seen_previous, fixed = TRUE),
          identical(follow_plan$status, "ready"),
          identical(follow_plan$source_ids, "result:last"))
follow <- run_geo(follow_plan, approved = TRUE)
stopifnot(identical(follow$status, "complete"), identical(follow$result, 50L))

# The worker starts clean each time: nothing leaks from the previous run.
leak <- run_geo(script_plan("assign('leaked', 1, envir = globalenv())\nlibrary(stats4)\nresult <- 1"),
                approved = TRUE)
clean <- run_geo(script_plan(
  "result <- c(exists('leaked'), 'package:stats4' %in% search())"),
  approved = TRUE)
stopifnot(identical(leak$status, "complete"), identical(clean$result, c(FALSE, FALSE)))

# Code that runs too long is stopped with a plain message, and the worker
# is usable afterwards.
slow <- run_geo(script_plan("Sys.sleep(30)\nresult <- 1"), approved = TRUE,
                timeout = 2)
stopifnot(identical(slow$status, "error"), isTRUE(slow$stopped),
          grepl("did not finish within 2 seconds", slow$error, fixed = TRUE),
          !grepl("\033", slow$error, fixed = TRUE))
after <- run_geo(script_plan("result <- 'still working'"), approved = TRUE)
stopifnot(identical(after$result, "still working"))

# A fresh process gives the same answer as the warm worker.
fresh <- run_geo(script_plan("result <- sum(geo_data[['file:numbers.csv']]$x)",
                             "file:numbers.csv"),
                 approved = TRUE, worker = "fresh")
stopifnot(identical(fresh$status, "complete"), identical(fresh$result, 6L))

# Old run folders are pruned by count.
old_runs <- file.path(run_root, ".geoverbal-runs")
fake <- file.path(old_runs, sprintf("20200101-0000%02d-000001", 1:5))
for (d in fake) dir.create(d, recursive = TRUE)
removed <- geo_clean_runs(run_root, keep = 3, max_mb = Inf)
stopifnot(length(removed) >= 5L, !any(dir.exists(fake)))

# ---- Model calls in the background ----------------------------------------
# A planner that can run on the model worker is polled, not waited on.
bg_agent <- new_geo_agent(
  function(request) stop("the direct planner must not be used here"),
  root = run_root, envir = run_envir,
  background = list(fun = function(request, reply) { Sys.sleep(0.5); reply },
                    args = list(reply = as.character(jsonlite::toJSON(list(
                      status = "answer", answer = "from the worker"),
                      auto_unbox = TRUE)))))
bg_job <- geoverbal:::geo_ask_start("Explain something", agent = bg_agent,
                                    background = TRUE)
polls <- 0L
repeat {
  bg_out <- geoverbal:::geo_ask_poll(bg_job)
  if (!is.null(bg_out)) break
  polls <- polls + 1L
  Sys.sleep(0.1)
  if (polls > 900L) stop("The background model call did not finish.")
}
stopifnot(inherits(bg_out, "geo_plan"), identical(bg_out$answer, "from the worker"),
          polls >= 1L)

# Provider errors become readable text with no terminal colour codes.
key_text <- geoverbal:::geo_error_text(simpleError(
  "\033[38;5;232mHTTP 401 Unauthorized.\n\033[36mi\033[38;5;232m Your API key has expired.\033[39m"))
stopifnot(grepl("rejected the API key", key_text, fixed = TRUE),
          !grepl("\033", key_text, fixed = TRUE))

# Model answers are Markdown; raw HTML in them is neutralized.
md <- geoverbal:::geo_markdown(
  "Use **bold** and `a <- 1`.\n\n<script>alert(1)</script> <img src=x onerror=y>")
stopifnot(grepl("<strong>bold</strong>", md, fixed = TRUE),
          grepl("<code>a &lt;- 1</code>", md, fixed = TRUE),
          !grepl("<script", md, fixed = TRUE), !grepl("<img", md, fixed = TRUE))

# The key helper writes a placeholder once and never changes an existing file.
saved_keys <- Sys.getenv(geoverbal:::geo_secret_names, unset = NA)
Sys.unsetenv(geoverbal:::geo_secret_names)
key_dir <- tempfile("geo-key-")
dir.create(key_dir)
key_path <- suppressMessages(geo_setup_key(root = key_dir, open = FALSE))
stopifnot(file.exists(key_path), basename(key_path) == ".Renviron",
          "OPENAI_API_KEY=" %in% readLines(key_path))
writeLines("OPENAI_API_KEY=abc", key_path)
suppressMessages(geo_setup_key(root = key_dir, open = FALSE))
stopifnot(identical(readLines(key_path), "OPENAI_API_KEY=abc"))
Sys.setenv(OPENAI_API_KEY = "abc")
other_dir <- tempfile("geo-key-")
dir.create(other_dir)
stopifnot(is.null(suppressMessages(geo_setup_key(root = other_dir, open = FALSE))),
          !file.exists(file.path(other_dir, ".Renviron")))
Sys.unsetenv("OPENAI_API_KEY")
saved_keys <- saved_keys[!is.na(saved_keys)]
if (length(saved_keys)) do.call(Sys.setenv, as.list(saved_keys))

geo_stop_workers()
