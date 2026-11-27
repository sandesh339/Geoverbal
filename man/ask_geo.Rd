\name{ask_geo}
\alias{ask_geo}
\title{Plan an open-ended R request}
\usage{ask_geo(prompt, agent = NULL, sources = NULL, context = NULL,
  history = NULL, require_code = FALSE, inspect = NULL, previous = NULL)}
\arguments{
  \item{prompt}{A natural-language request.}
  \item{agent}{A \code{geo_agent}. By default, uses \code{geo_agent_llm()}.}
  \item{sources}{Optional catalog IDs chosen by the user.}
  \item{context}{Optional diagnostic context from a previous failed run. This is sent to the planner but is not part of the user's request.}
  \item{history}{Optional text summarizing the conversation so far, such as earlier questions, answers, code, and run outcomes. It is sent to the planner as context, not as instructions.}
  \item{require_code}{If \code{TRUE}, the model must return runnable code or a data question, not a text answer.}
  \item{inspect}{If \code{TRUE}, the model may ask for a few rows or summary statistics from cataloged sources, and those samples are sent to the model. \code{NULL} uses the agent's setting.}
  \item{previous}{Optional \code{geo_run} from an earlier \code{run_geo()} call. Its saved result is offered to the model as the source \code{result:last}, so a follow-up request can build on it.}
}
\value{A \code{geo_plan}. Its \code{status} is \code{"ready"} (proposed code and source IDs), \code{"needs_input"} (a data choice), or \code{"answer"} (a text reply in \code{plan$answer}).}
\description{Catalogs files and loaded objects, asks a language model for an R analysis or an explanation, and returns the result for review. No generated code runs in this function.}
\examples{\dontrun{
agent <- geo_agent_openai()
plan <- ask_geo("Map average rainfall by county", agent = agent)
print(plan)
if (identical(plan$status, "ready")) run <- run_geo(plan, approved = TRUE)
}}
