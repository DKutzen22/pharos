\name{delete_cds_curation}
\alias{delete_cds_curation}
\title{Delete a manual CDS curation record}
\usage{
delete_cds_curation(pool, genome_id, locus_tag)
}
\arguments{
\item{pool}{A database connection pool.}

\item{genome_id}{Integer phage/genome identifier.}

\item{locus_tag}{Character locus tag identifier.}
}
\value{
Invisibly returns the number of rows affected.
}
\description{
Removes a manual curation entry from \code{cds_curations} so the CDS reverts
to automated consensus resolution.
}
