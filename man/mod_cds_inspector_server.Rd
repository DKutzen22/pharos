\name{mod_cds_inspector_server}
\alias{mod_cds_inspector_server}
\title{Server logic for the CDS Evidence Inspector module}
\usage{
mod_cds_inspector_server(
  id,
  pool,
  genome_id,
  selected_row,
  on_curation_change = NULL
)
}
\arguments{
\item{id}{Shiny module id.}

\item{pool}{Database connection pool.}

\item{genome_id}{Reactive returning the active genome/phage id.}

\item{selected_row}{Reactive returning the selected consensus row data.frame.}

\item{on_curation_change}{Optional callback invoked after saving or resetting a curation.}
}
\value{
Shiny module server return value.
}
\description{
Displays the resolved consensus header, side-by-side Pharokka/Phold/Phynteny
evidence table, and inline manual curation form for a selected CDS.
}
