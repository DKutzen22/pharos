\name{export_consensus_tsv}
\alias{export_consensus_tsv}
\title{Export resolved CDS consensus table to TSV}
\usage{
export_consensus_tsv(consensus_df, output_file)
}
\arguments{
\item{consensus_df}{Data.frame returned by \code{\link{resolve_cds_consensus}}.}

\item{output_file}{Output TSV filepath.}
}
\value{
Invisibly returns \code{output_file}.
}
\description{
Writes the resolved consensus annotations, statuses, tiers, and evidence masks
to a tab-separated file.
}
