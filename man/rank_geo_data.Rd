\name{rank_geo_data}
\alias{rank_geo_data}
\title{Rank likely data sources}
\usage{rank_geo_data(prompt, catalog)}
\arguments{
  \item{prompt}{Natural-language request.}
  \item{catalog}{A \code{geo_catalog}.}
}
\value{Catalog entries sorted by a simple relevance score.}
\description{Ranks discovered data using names and metadata to create a shortlist for the planner.}
