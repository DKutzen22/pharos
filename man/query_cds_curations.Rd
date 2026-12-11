\name{query_cds_curations}
\alias{query_cds_curations}
\title{Query manual CDS curations for a genome}
\usage{
query_cds_curations(pool, genome_id)
}
\arguments{
\item{pool}{A database connection pool.}

\item{genome_id}{Integer phage/genome identifier.}
}
\value{
A data.frame of manual curations from \code{cds_curations}.
}
\description{
Retrieves all manual CDS curation records for the specified genome.
}
