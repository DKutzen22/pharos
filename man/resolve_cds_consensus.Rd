\name{resolve_cds_consensus}
\alias{resolve_cds_consensus}
\title{Resolve dynamic multi-tool CDS annotation consensus}
\usage{
resolve_cds_consensus(
  evidence_df,
  curations_df = NULL,
  config = default_consensus_config()
)
}
\arguments{
\item{evidence_df}{Data.frame of raw per-CDS evidence from Pharokka, Phold, and Phynteny.}

\item{curations_df}{Optional data.frame of manual curations keyed by \code{locus_tag}.}

\item{config}{Named list of consensus thresholds from \code{\link{default_consensus_config}} or \code{\link{consensus_preset_config}}.}
}
\value{
The input \code{evidence_df} augmented with \code{consensus_product},
\code{consensus_phrog}, \code{consensus_category}, \code{consensus_status},
\code{consensus_tier}, and \code{evidence_mask}.
}
\description{
Evaluates the deterministic 9-state priority cascade in vectorized base R to
resolve per-CDS annotations from raw multi-tool evidence and manual curations.
}
