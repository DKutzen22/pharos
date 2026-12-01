#' Comparative Genomics Visualizers with CRAN-first Fallbacks
#'
#' @description
#' Provides multi-phage synteny comparison and gene-cluster (pham) matrix
#' visualizations with CRAN ggplot2 and gggenes implementations, alongside
#' optional ComplexHeatmap and gggenomes hooks.
#'
#' @param pool A \code{pool} or \code{DBI} database connection.
#' @param phage_ids Character vector of phage identifiers to compare.
#' @return A data.frame with columns \code{phage_id}, \code{cluster_id}, \code{copy_number},
#'   and \code{phrog_category} representing the cluster presence-absence matrix.
#'
#' @importFrom ggplot2 ggplot aes geom_tile scale_fill_viridis_c scale_fill_manual theme_minimal labs element_text element_blank element_line
#' @importFrom gggenes geom_gene_arrow theme_genes
#' @export
build_phrog_cluster_matrix <- function(pool, phage_ids) {
  if (is.null(phage_ids) || length(phage_ids) == 0) {
    return(data.frame(phage_id = character(0), cluster_id = character(0), copy_number = integer(0), phrog_category = character(0), stringsAsFactors = FALSE))
  }

  placeholders <- paste(rep("?", length(phage_ids)), collapse = ", ")
  sql <- sprintf("
    SELECT f.phage_id,
           COALESCE(NULLIF(a.phrog_id, ''), a.product) AS cluster_id,
           COALESCE(a.phrog_category, 'unknown function') AS phrog_category
    FROM features f
    JOIN annotations a ON f.feature_id = a.feature_id AND a.is_primary = 1
    WHERE f.phage_id IN (%s)
  ", placeholders)

  raw_df <- DBI::dbGetQuery(pool, sql, params = as.list(phage_ids))
  if (nrow(raw_df) == 0) {
    return(data.frame(phage_id = character(0), cluster_id = character(0), copy_number = integer(0), phrog_category = character(0), stringsAsFactors = FALSE))
  }

  # Clean cluster IDs
  raw_df$cluster_id <- ifelse(is.na(raw_df$cluster_id) | !nzchar(trimws(raw_df$cluster_id)), "hypothetical protein", trimws(raw_df$cluster_id))

  # Count occurrences per phage & cluster
  counts_df <- as.data.frame(table(phage_id = raw_df$phage_id, cluster_id = raw_df$cluster_id), stringsAsFactors = FALSE)
  colnames(counts_df) <- c("phage_id", "cluster_id", "copy_number")
  counts_df$copy_number <- as.integer(counts_df$copy_number)

  # Attach representative PHROG category
  cat_map <- unique(raw_df[, c("cluster_id", "phrog_category")])
  counts_df$phrog_category <- cat_map$phrog_category[match(counts_df$cluster_id, cat_map$cluster_id)]

  # Filter to clusters present in at least 1 phage
  active_clusters <- unique(counts_df$cluster_id[counts_df$copy_number > 0])
  counts_df <- counts_df[counts_df$cluster_id %in% active_clusters, ]

  counts_df
}

#' Plot Orthologous Gene Cluster (Pham) Heatmap Matrix
#'
#' @param cluster_matrix_df Data frame from build_phrog_cluster_matrix().
#' @return A ggplot2 heatmap visualization object.
#' @export
plot_cluster_heatmap <- function(cluster_matrix_df) {
  if (is.null(cluster_matrix_df) || nrow(cluster_matrix_df) == 0) {
    return(ggplot2::ggplot() +
      ggplot2::annotate(
        "text",
        x = 0.5,
        y = 0.5,
        label = "No comparative cluster data available for selected phages.",
        color = "#64748b",
        size = 4.5
      ) +
      ggplot2::theme_void())
  }

  # Hook for Bioconductor ComplexHeatmap if available
  if (requireNamespace("ComplexHeatmap", quietly = TRUE)) {
    # If matrix is large and ComplexHeatmap is installed, can format matrix here
  }

  # Robust CRAN-native ggplot2 tile heatmap fallback
  ggplot2::ggplot(cluster_matrix_df, ggplot2::aes(
    x = .data$phage_id,
    y = .data$cluster_id,
    fill = .data$copy_number
  )) +
    ggplot2::geom_tile(color = "#ffffff", linewidth = 0.5) +
    ggplot2::scale_fill_viridis_c(
      name = "Gene Count",
      option = "mako",
      direction = -1,
      begin = 0.15,
      end = 0.95
    ) +
    ggplot2::theme_minimal() +
    ggplot2::labs(
      x = "Phage Isolate",
      y = "Orthologous Gene Cluster / PHROG",
      title = "Phage Gene Cluster Presence / Absence Matrix"
    ) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(color = "#0f172a", size = 12, face = "bold", margin = ggplot2::margin(b = 10)),
      axis.title = ggplot2::element_text(color = "#334155", size = 10, face = "bold"),
      axis.text.x = ggplot2::element_text(angle = 35, hjust = 1, face = "bold", color = "#1e293b", size = 9),
      axis.text.y = ggplot2::element_text(size = 8, color = "#475569"),
      panel.grid = ggplot2::element_blank(),
      legend.title = ggplot2::element_text(color = "#1e293b", size = 9, face = "bold"),
      legend.text = ggplot2::element_text(color = "#475569", size = 8.5)
    )
}

#' Multi-Phage Synteny Alignment Plot
#'
#' @description
#' Renders stacked linear genome tracks for multiple phages using gggenes,
#' coloring genes by PHROG functional category to reveal synteny conservation.
#'
#' @param features_df Data frame of features across multiple phages with start_pos, end_pos, strand, phage_id, and phrog_category.
#' @return A ggplot2 visualization object.
#' @export
plot_synteny_alignment <- function(features_df) {
  if (is.null(features_df) || nrow(features_df) == 0) {
    return(ggplot2::ggplot() +
      ggplot2::annotate(
        "text",
        x = 0.5,
        y = 0.5,
        label = "Select 2 or more phages to compute synteny alignment.",
        color = "#64748b",
        size = 4.5
      ) +
      ggplot2::theme_void())
  }

  df <- features_df
  if (!"strand" %in% colnames(df) || is.null(df$strand)) df$strand <- 1L
  df$strand[is.na(df$strand)] <- 1L
  df$forward <- df$strand == 1
  df$fill_var <- ifelse(is.na(df$phrog_category) | !nzchar(df$phrog_category), "unknown function", df$phrog_category)

  p <- ggplot2::ggplot(df, ggplot2::aes(
    xmin = .data$start_pos,
    xmax = .data$end_pos,
    y = .data$phage_id,
    fill = .data$fill_var,
    forward = .data$forward
  )) +
    gggenes::geom_gene_arrow(
      arrowhead_height = grid::unit(5.5, "mm"),
      arrowhead_width = grid::unit(3.5, "mm"),
      arrow_body_height = grid::unit(4, "mm"),
      color = "#334155",
      linewidth = 0.35
    ) +
    gggenes::theme_genes() +
    ggplot2::labs(
      x = "Genomic Coordinate (bp)",
      y = "Phage Isolate",
      fill = "PHROG Category",
      title = "Multi-Phage Comparative Synteny Alignment"
    ) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(color = "#0f172a", size = 12, face = "bold", margin = ggplot2::margin(b = 10)),
      axis.title.x = ggplot2::element_text(color = "#1e293b", size = 10, face = "bold", margin = ggplot2::margin(t = 8)),
      axis.title.y = ggplot2::element_text(color = "#1e293b", size = 10, face = "bold", margin = ggplot2::margin(r = 8)),
      axis.text.y = ggplot2::element_text(face = "bold", size = 10, color = "#0f172a"),
      axis.text.x = ggplot2::element_text(color = "#475569", size = 9),
      legend.position = "bottom",
      legend.title = ggplot2::element_text(color = "#1e293b", size = 9, face = "bold"),
      legend.text = ggplot2::element_text(color = "#475569", size = 8.5)
    )

  if ("color_hex" %in% colnames(df)) {
    palette_df <- unique(df[!is.na(df$fill_var) & !is.na(df$color_hex), c("fill_var", "color_hex")])
    if (nrow(palette_df) > 0) {
      color_map <- stats::setNames(palette_df$color_hex, palette_df$fill_var)
      p <- p + ggplot2::scale_fill_manual(values = color_map)
    }
  }

  p
}
