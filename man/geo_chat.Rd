\name{geo_chat}
\alias{geo_chat}
\title{Open the geospatial assistant in the R console}
\usage{geo_chat(agent = NULL)}
\arguments{\item{agent}{A \code{geo_agent}. By default, uses \code{geo_agent_openai()}.}}
\value{Invisibly returns the last \code{geo_plan} or \code{geo_run}.}
\description{Starts a console chat, displays proposed sources and code, and asks for approval before execution. It is also registered as an RStudio Addin.}
