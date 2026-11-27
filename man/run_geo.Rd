\name{run_geo}
\alias{run_geo}
\title{Run a reviewed geospatial plan}
\usage{run_geo(plan, approved = FALSE, retries = 0L, output_dir = NULL,
  timeout = 120, worker = c("warm", "fresh"))}
\arguments{
  \item{plan}{A ready \code{geo_plan} returned by \code{ask_geo()}.}
  \item{approved}{Set to \code{TRUE} after reviewing the selected sources and code.}
  \item{retries}{Automatic model revisions after an error, from zero to three. The default is zero. A positive value authorizes revised code to run without separate review.}
  \item{output_dir}{Folder for code, plots, and results. Defaults to a timestamped folder under \code{.geoverbal-runs}.}
  \item{timeout}{Maximum seconds for each execution attempt.}
  \item{worker}{\code{"warm"} reuses the background R worker, so packages load once. \code{"fresh"} starts a new R process for this run.}
}
\value{A \code{geo_run} with the result, a text or table preview, every plot drawn, warnings and messages, output paths, and any error.}
\description{Runs generated R code in a separate R process and records code, selected sources, and attempts. Each run starts from a clean environment. This process has the user's normal filesystem permissions and is not a security sandbox.}
