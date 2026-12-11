\name{save_cds_curation}
\alias{save_cds_curation}
\title{Save or update a manual CDS curation record}
\usage{
save_cds_curation(
  pool,
  genome_id,
  locus_tag,
  curated_product,
  curated_category,
  curator_note = ""
)
}
\arguments{
\item{pool}{A database connection pool.}

\item{genome_id}{Integer phage/genome identifier.}

\item{locus_tag}{Character locus tag identifier.}

\item{curated_product}{Character curated product name.}

\item{curated_category}{Character curated PHROG functional category.}

\item{curator_note}{Optional character note explaining the curation.}
}
\value{
Invisibly returns \code{TRUE}.
}
\description{
Upserts a manual curation record into \code{cds_curations}.
}
