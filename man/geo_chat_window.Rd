\name{geo_chat_window}
\alias{geo_chat_window}
\title{Open the graphical geospatial chat pane}
\usage{geo_chat_window(agent = NULL, viewer = NULL)}
\arguments{
  \item{agent}{A \code{geo_agent}. \code{NULL} uses \code{geo_agent_llm()} when a request is submitted.}
  \item{viewer}{A Shiny viewer function. Defaults to the RStudio Viewer pane.}
}
\value{Invisibly returns the last \code{geo_run}, or \code{NULL} if no code was run.}
\description{Opens a local Shiny gadget in the RStudio Viewer pane with project data, source choices, text answers, a proposed R workflow, and results. Generated code runs only after the Run button is pressed. Model calls and runs happen in background R processes, so the pane stays responsive and a request can be stopped. The conversation is saved under \code{.geoverbal-runs} and restored next time; set \code{options(geoverbal.save_chat = FALSE)} to turn that off.}
