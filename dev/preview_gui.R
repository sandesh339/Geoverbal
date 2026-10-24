# Preview the graphical interface without an API key.
# Run from the package root after installing geoverbal and shiny.
library(geoverbal)

preview_root <- tempfile("geoverbal-preview-")
dir.create(preview_root)
utils::write.csv(data.frame(region = c("North", "South"),
                            rainfall = c(14, 21)),
                 file.path(preview_root, "rainfall.csv"), row.names = FALSE)

preview_agent <- new_geo_agent(
  function(request) jsonlite::toJSON(list(
    status = "ready", source_ids = "file:rainfall.csv",
    summary = paste(
      "Summarize rainfall by region using the sample table.",
      "The analysis reads the rainfall values for North and South,",
      "keeps the region names beside their measurements, and returns",
      "a small result that can be checked in the RStudio Viewer pane."
    ),
    assumptions = "Use the supplied rainfall values",
    code = "result <- geo_data[['file:rainfall.csv']]"
  ), auto_unbox = TRUE),
  root = preview_root, envir = new.env(parent = emptyenv())
)

shiny::runApp(
  shiny::shinyApp(geoverbal:::geo_chat_ui(),
                  geoverbal:::geo_chat_server(preview_agent)),
  host = "127.0.0.1", port = 8765, launch.browser = interactive()
)
