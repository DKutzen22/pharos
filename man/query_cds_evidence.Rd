\name{query_cds_evidence}
\alias{query_cds_evidence}
\title{Query raw multi-tool CDS evidence for a genome}
\usage{
query_cds_evidence(pool, genome_id)
}
\arguments{
\item{pool}{A database connection pool.}

\item{genome_id}{Integer phage/genome identifier.}
}
\value{
A data.frame of raw per-CDS evidence from \code{cds_evidence}.
}
\description{
Retrieves all raw Pharokka, Phold, and Phynteny evidence rows for the
specified genome.
}
