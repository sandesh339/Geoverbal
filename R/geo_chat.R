#' Open a geospatial chat in the RStudio console
#'
#' This text interface can also be launched from RStudio's Addins menu.
#' It prints the selected data and generated code before requesting approval.
#'
#' @param agent A `geo_agent`. Defaults to an OpenAI agent.
#' @return Invisibly returns the last plan or run.
#' @export
geo_chat <- function(agent = NULL) {
  if (!interactive()) stop("`geo_chat()` requires an interactive R session.",
                           call. = FALSE)
  if (is.null(agent)) agent <- geo_agent_openai()
  cat("Geoverbal chat. Type 'exit' to leave.\n")
  last <- NULL
  turns <- character()
  history <- function() paste(utils::tail(turns, 8L), collapse = "\n")
  repeat {
    request <- trimws(readline("Geo> "))
    if (tolower(request) %in% c("exit", "quit")) break
    if (!nzchar(request)) next
    plan <- tryCatch(ask_geo(request, agent = agent, history = history()),
                     error = function(e) {
      message(conditionMessage(e)); NULL
    })
    if (is.null(plan)) next
    print(plan)
    turns <- c(turns, paste("User:", request))
    if (identical(plan$status, "answer")) {
      turns <- c(turns, paste("Assistant:", plan$answer))
      last <- plan
      next
    }
    if (identical(plan$status, "ready")) {
      turns <- c(turns, paste("Assistant: proposed code:\n", plan$code))
    }
    if (identical(plan$status, "needs_input") && length(plan$options)) {
      choice <- trimws(readline("Enter the source ID(s), separated by commas (or Enter to skip): "))
      if (nzchar(choice)) {
        ids <- trimws(strsplit(choice, ",", fixed = TRUE)[[1L]])
        plan <- tryCatch(ask_geo(request, agent = agent, sources = ids,
                                 history = history()),
                         error = function(e) {
                           message(conditionMessage(e)); NULL
                         })
        if (is.null(plan)) next
        print(plan)
      }
    }
    last <- plan
    if (!identical(plan$status, "ready")) next
    approval <- tolower(trimws(readline("Run this R code? [y/N]: ")))
    if (approval %in% c("y", "yes")) {
      last <- run_geo(plan, approved = TRUE)
      print(last)
    }
  }
  invisible(last)
}
