\name{mod_consensus_controls_server}
\alias{mod_consensus_controls_server}
\title{Server logic for the Dynamic Consensus Controls module}
\usage{
mod_consensus_controls_server(id, consensus_df = shiny::reactive(data.frame()))
}
\arguments{
\item{id}{Shiny module id.}

\item{consensus_df}{Reactive returning the current resolved consensus data.frame.}
}
\value{
A list with reactive elements \code{config} and \code{status_filter}.
}
\description{
Manages consensus preset selection, threshold sliders/toggles, and live
status filter chip counts.
}
