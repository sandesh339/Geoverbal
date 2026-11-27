# Preview a failed analysis and its reviewable revision without an API key.
library(geoverbal)

repair_agent <- new_geo_agent(function(request) {
  code <- if (grepl("PRIOR RUN DIAGNOSTICS", request, fixed = TRUE)) {
    "result <- geo_data[['file:sample_data/lc1m_broad.tif']]"
  } else {
    "result <- is.finite(data.frame(value = 1))"
  }
  jsonlite::toJSON(list(
    status = "ready", source_ids = "file:sample_data/lc1m_broad.tif",
    summary = "Display the land cover raster",
    assumptions = character(), code = code
  ), auto_unbox = TRUE)
}, root = getwd(), envir = new.env(parent = emptyenv()))

shiny::runApp(
  shiny::shinyApp(geoverbal:::geo_chat_ui(),
                  geoverbal:::geo_chat_server(repair_agent)),
  host = "127.0.0.1", port = 8765, launch.browser = interactive()
)
