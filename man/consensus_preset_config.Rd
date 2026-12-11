\name{consensus_preset_config}
\alias{consensus_preset_config}
\title{Preset configurations for dynamic CDS consensus}
\usage{
consensus_preset_config(preset = c("balanced", "strict", "exploratory"))
}
\arguments{
\item{preset}{Character preset name: \code{"balanced"}, \code{"strict"}, or \code{"exploratory"}.}
}
\value{
A named list of consensus threshold parameters.
}
\description{
Returns a named threshold configuration list corresponding to one of the
built-in consensus presets.
}
