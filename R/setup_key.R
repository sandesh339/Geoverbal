# The placeholder written by geo_setup_key(). The same text is in the
# repository as `.Renviron.example`.
geo_key_template <- c(
  "# API key for geoverbal.",
  "# Paste your key after the = sign, save this file, and restart R.",
  "# Keep this file private: never commit or share it.",
  "OPENAI_API_KEY=",
  "",
  "# Using another provider? Remove the # from its line and fill it in.",
  "# ANTHROPIC_API_KEY=",
  "# GOOGLE_API_KEY="
)

#' Create the file that holds your API key
#'
#' Writes a `.Renviron` file with an empty `OPENAI_API_KEY=` line into the
#' project folder and opens it, so the only step left is to paste your key
#' after the `=` sign, save, and restart R. An existing `.Renviron` is never
#' changed; it is only opened. If a key is already set in the R session, no
#' file is created.
#'
#' The file stays on your computer. Never commit or share it.
#'
#' @param root Folder for the file. Defaults to the active RStudio project,
#'   or the working directory.
#' @param open If `TRUE`, open the file for editing. Defaults to `TRUE` in an
#'   interactive session.
#' @return Invisibly, the path to the file, or `NULL` when no file is needed.
#' @export
geo_setup_key <- function(root = NULL, open = interactive()) {
  if (is.null(root)) root <- geo_project_root()
  if (!is.character(root) || length(root) != 1L || is.na(root) ||
      !dir.exists(root)) {
    stop("`root` must be an existing folder.", call. = FALSE)
  }
  path <- file.path(normalizePath(root, winslash = "/", mustWork = TRUE),
                    ".Renviron")
  if (file.exists(path)) {
    message("Using the existing file: ", path)
  } else {
    found <- geo_secret_names[nzchar(Sys.getenv(geo_secret_names))]
    if (length(found)) {
      message("A key is already set in this R session (", found[[1L]],
              "), so no file is needed.")
      return(invisible(NULL))
    }
    writeLines(geo_key_template, path)
    message("Created ", path)
  }
  message("Paste your key after the = sign, save the file, then restart R.")
  if (isTRUE(open)) {
    shown <- requireNamespace("rstudioapi", quietly = TRUE) &&
      rstudioapi::isAvailable() && rstudioapi::hasFun("navigateToFile") &&
      !inherits(try(rstudioapi::navigateToFile(path), silent = TRUE),
                "try-error")
    if (!shown) try(utils::file.edit(path), silent = TRUE)
  }
  invisible(path)
}
