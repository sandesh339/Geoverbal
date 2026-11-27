\name{geo_setup_key}
\alias{geo_setup_key}
\title{Create the file that holds your API key}
\usage{geo_setup_key(root = NULL, open = interactive())}
\arguments{
\item{root}{Folder for the file. Defaults to the active RStudio project, or the working directory.}
\item{open}{If \code{TRUE}, open the file for editing. Defaults to \code{TRUE} in an interactive session.}
}
\value{Invisibly, the path to the file, or \code{NULL} when no file is needed.}
\description{Writes a \code{.Renviron} file with an empty \code{OPENAI_API_KEY=} line into the project folder and opens it, so the only step left is to paste your key after the \code{=} sign, save, and restart R. An existing \code{.Renviron} is never changed; it is only opened. If a key is already set in the R session, no file is created.}
\details{The file stays on your computer. Never commit or share it.}
