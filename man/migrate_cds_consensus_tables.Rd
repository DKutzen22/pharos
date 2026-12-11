\name{migrate_cds_consensus_tables}
\alias{migrate_cds_consensus_tables}
\title{Ensure cds_evidence and cds_curations tables exist}
\usage{
migrate_cds_consensus_tables(pool)
}
\arguments{
\item{pool}{A database connection pool.}
}
\value{
Invisibly returns \code{TRUE}.
}
\description{
Idempotently creates the \code{cds_evidence} and \code{cds_curations} tables
and indexes in an existing Pharos SQLite database.
}
