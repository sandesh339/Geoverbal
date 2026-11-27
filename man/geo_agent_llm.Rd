\name{geo_agent_llm}
\alias{geo_agent_llm}
\title{Connect a geospatial agent to a model provider}
\usage{geo_agent_llm(provider = getOption("geoverbal.provider", "openai"),
  model = getOption("geoverbal.model"), root = NULL, envir = .GlobalEnv,
  inspect = FALSE)}
\arguments{
  \item{provider}{Provider name: the part after \code{chat_} in the matching \code{ellmer} function, for example \code{"openai"}, \code{"anthropic"}, \code{"google_gemini"}, \code{"mistral"}, \code{"groq"}, \code{"openrouter"}, or \code{"ollama"}.}
  \item{model}{Model name. \code{NULL} uses the provider's current default in \code{ellmer}.}
  \item{root}{Project folder. By default, the active RStudio project or working directory.}
  \item{envir}{Environment containing loaded data.}
  \item{inspect}{If \code{TRUE}, the model may request a few rows or summary statistics from cataloged sources, and those samples are sent to the provider. Default \code{FALSE}.}
}
\value{A \code{geo_agent} object.}
\description{Uses \code{ellmer} to plan analyses with the chosen provider. Put the provider's API key in \code{.Renviron} (for example \code{OPENAI_API_KEY} or \code{ANTHROPIC_API_KEY}) and restart R. The request and catalog metadata are sent to the model; data values are not, unless \code{inspect = TRUE}. Set \code{options(geoverbal.provider = , geoverbal.model = )} to change the default used by the chat pane.}
\examples{\dontrun{
agent <- geo_agent_llm("anthropic")
plan <- ask_geo("Map average rainfall by county", agent = agent)
}}
