\name{geo_stop_workers}
\alias{geo_stop_workers}
\title{Stop the background R workers}
\usage{geo_stop_workers()}
\value{Invisibly \code{NULL}.}
\description{Geoverbal keeps one R process warm for running approved code and one for model calls. This closes both. They start again when next needed.}
