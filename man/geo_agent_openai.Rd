\name{geo_agent_openai}
\alias{geo_agent_openai}
\title{Connect a geospatial agent to the OpenAI API}
\usage{geo_agent_openai(model = NULL, root = NULL, envir = .GlobalEnv,
  inspect = FALSE)}
\arguments{
  \item{model}{OpenAI model name. \code{NULL} uses ellmer's default.}
  \item{root}{Project folder. By default, the active RStudio project or working directory.}
  \item{envir}{Environment containing loaded data.}
  \item{inspect}{If \code{TRUE}, the model may request a few rows or summary statistics from cataloged sources, and those samples are sent to OpenAI. Default \code{FALSE}.}
}
\value{A \code{geo_agent} object.}
\description{A shortcut for \code{geo_agent_llm("openai", ...)}. Uses \code{ellmer} and the \code{OPENAI_API_KEY} environment variable to plan analyses. The request and catalog metadata are sent to the model.}
