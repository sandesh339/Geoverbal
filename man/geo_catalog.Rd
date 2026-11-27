\name{geo_catalog}
\alias{geo_catalog}
\title{Discover data in the project and R session}
\usage{geo_catalog(root = NULL, envir = .GlobalEnv, max_files = 200L,
  max_depth = 4L, extra = NULL)}
\arguments{
  \item{root}{Folder to inspect. Defaults to the active RStudio project, then \code{getwd()}.}
  \item{envir}{Environment containing loaded data.}
  \item{max_files}{Maximum candidate files to inspect.}
  \item{max_depth}{Maximum folder depth below \code{root}.}
  \item{extra}{Optional data frame of additional catalog rows, such as the result of a previous run. Mostly for internal use.}
}
\value{A \code{geo_catalog} object with \code{entries} and \code{root}.}
\description{Lists raster, vector, and tabular files and live R objects. The catalog contains metadata rather than full datasets: for vector files that includes the attribute field names, feature count, and geometry type. Single values and short vectors in the session are skipped.}
