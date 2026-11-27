\name{geo_clean_runs}
\alias{geo_clean_runs}
\title{Remove old run folders}
\usage{geo_clean_runs(root = NULL, keep = getOption("geoverbal.keep_runs", 30),
  max_mb = getOption("geoverbal.max_run_mb", 500))}
\arguments{
  \item{root}{Project folder. Defaults to the active RStudio project or the working directory.}
  \item{keep}{Number of newest runs to keep. Use \code{Inf} to keep everything.}
  \item{max_mb}{Total size cap in megabytes for the kept runs. The three newest runs are never removed. Use \code{Inf} for no size cap.}
}
\value{Invisibly, the folders that were removed.}
\description{Every run writes its code, plots, and result under \code{.geoverbal-runs} in the project. This keeps the newest runs and removes older ones. It is called automatically before each run that uses the default output folder.}
