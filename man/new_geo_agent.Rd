\name{new_geo_agent}
\alias{new_geo_agent}
\title{Create a geospatial agent with a model adapter}
\usage{new_geo_agent(planner, root = NULL, envir = .GlobalEnv, inspect = FALSE,
  background = NULL)}
\arguments{
  \item{planner}{Function that accepts a text request and returns a JSON reply.}
  \item{root}{Project folder. By default, the active RStudio project or working directory.}
  \item{envir}{Environment to inspect for loaded data.}
  \item{inspect}{If \code{TRUE}, the model may ask the package to read a few rows or summary statistics from cataloged sources. Those samples are sent to the model. Default \code{FALSE}.}
  \item{background}{Optional \code{list(fun = , args = )}. \code{fun(request, ...)} must be self-contained and return the model reply. When supplied, the chat pane makes model calls in a background R process so it stays responsive.}
}
\value{A \code{geo_agent} object.}
\description{Registers a model adapter for geospatial planning. This also supports testing without an API connection.}
