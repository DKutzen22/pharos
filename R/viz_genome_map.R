#' Get High-Contrast Color Mapping for PHROG Functional Categories
#'
#' @description
#' Returns the standardized high-contrast color vector for PHROG categories,
#' ensuring WCAG AA contrast against white / alabaster viewer backgrounds.
#'
#' @return A named character vector of hex color codes.
#' @export
get_phrog_colors <- function() {
  phrog_color_map()
}

#' Linear Phage Genome Map and GC Track Visualizers
#'
#' @description
#' Generates ggplot2 and gggenes linear gene tracks colored by PHROG
#' category, with optional safety flag callouts and sliding GC tracks.
#'
#' @param features_df Data.frame of features containing start_pos, end_pos, strand, feature_type, and phrog_category.
#' @param safety_flags_df Optional data.frame of safety flags to overlay on features.
#' @param color_by Feature coloring scheme: \code{"phrog_category"}, \code{"strand"}, or \code{"feature_type"}.
#' @param start_pos Optional minimum genomic coordinate filter (bp).
#' @param end_pos Optional maximum genomic coordinate filter (bp).
#' @return A \code{ggplot} object representing the linear genome map.
#'
#' @importFrom ggplot2 ggplot aes geom_line geom_area scale_fill_manual theme_minimal labs coord_cartesian element_text element_line element_blank
#' @importFrom gggenes geom_gene_arrow theme_genes
#' @export
plot_linear_genome <- function(features_df,
                               safety_flags_df = NULL,
                               color_by = c("phrog_category", "strand", "feature_type"),
                               start_pos = NULL,
                               end_pos = NULL) {
  color_by <- match.arg(color_by)

  if (is.null(features_df) || nrow(features_df) == 0) {
    p <- ggplot2::ggplot() +
      ggplot2::annotate(
        "text",
        x = 0.5,
        y = 0.5,
        label = "No features available for selected coordinates.",
        color = "#64748b",
        size = 4.5
      ) +
      ggplot2::theme_void()
    return(p)
  }

  df <- features_df
  if (!is.null(start_pos) && !is.null(end_pos)) {
    df <- df[df$start_pos <= end_pos & df$end_pos >= start_pos, ]
  }

  if (nrow(df) == 0) {
    return(ggplot2::ggplot() +
      ggplot2::annotate("text", x = 0.5, y = 0.5, label = "Coordinates out of bounds.", color = "#64748b", size = 4.5) +
      ggplot2::theme_void())
  }

  df$forward <- df$strand == 1
  cat_col <- if ("consensus_category" %in% colnames(df)) df$consensus_category else df$phrog_category
  df$fill_var <- switch(color_by,
    "phrog_category" = ifelse(is.na(cat_col) | !nzchar(cat_col), "unknown function", cat_col),
    "strand" = ifelse(df$strand == 1, "+", "-"),
    "feature_type" = df$feature_type
  )

  has_cons <- "consensus_status" %in% colnames(df)
  if (has_cons) {
    st_vec <- ifelse(is.na(df$consensus_status), "", df$consensus_status)
    df$cons_alpha <- ifelse(st_vec %in% c("LOW_FOLD_SYNTENY", "RESCUED_SYNTENY"), 0.65,
                     ifelse(st_vec == "DARK_MATTER", 0.45, 1.0))
    df$cons_ltype <- ifelse(st_vec %in% c("LOW_FOLD_SYNTENY", "RESCUED_SYNTENY"), "dashed", "solid")
    df$cons_border <- ifelse(st_vec == "SAFETY_OVERRIDE", "#dc2626",
                      ifelse(st_vec == "CONFLICT", "#d97706", "#334155"))
    df$cons_lwd <- ifelse(st_vec %in% c("SAFETY_OVERRIDE", "CONFLICT"), 0.8, 0.35)
  }

  p <- ggplot2::ggplot(df, ggplot2::aes(
    xmin = .data$start_pos,
    xmax = .data$end_pos,
    y = .data$phage_id,
    fill = .data$fill_var,
    forward = .data$forward
  )) +
    (if (has_cons) {
      gggenes::geom_gene_arrow(
        ggplot2::aes(alpha = .data$cons_alpha, linetype = .data$cons_ltype),
        arrowhead_height = grid::unit(5.5, "mm"),
        arrowhead_width = grid::unit(3.5, "mm"),
        arrow_body_height = grid::unit(4, "mm"),
        color = df$cons_border,
        linewidth = df$cons_lwd
      )
    } else {
      gggenes::geom_gene_arrow(
        arrowhead_height = grid::unit(5.5, "mm"),
        arrowhead_width = grid::unit(3.5, "mm"),
        arrow_body_height = grid::unit(4, "mm"),
        color = "#334155",
        linewidth = 0.35
      )
    }) +
    (if (has_cons) ggplot2::scale_alpha_identity() else ggplot2::geom_blank()) +
    (if (has_cons) ggplot2::scale_linetype_identity() else ggplot2::geom_blank()) +
    gggenes::theme_genes() +
    ggplot2::labs(
      x = "Genomic Coordinate (bp)",
      y = NULL,
      fill = switch(color_by,
        "phrog_category" = "PHROG Category",
        "strand" = "Strand",
        "feature_type" = "Feature Type"
      )
    ) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(color = "#475569", size = 9),
      axis.title.x = ggplot2::element_text(color = "#1e293b", size = 10, face = "bold", margin = ggplot2::margin(t = 8)),
      axis.text.y = ggplot2::element_text(color = "#0f172a", size = 10, face = "bold"),
      legend.position = "bottom",
      legend.title = ggplot2::element_text(color = "#1e293b", size = 9, face = "bold"),
      legend.text = ggplot2::element_text(color = "#475569", size = 8.5)
    )

  if (color_by == "phrog_category") {
    if ("color_hex" %in% colnames(df)) {
      palette_df <- unique(df[!is.na(df$fill_var) & !is.na(df$color_hex), c("fill_var", "color_hex")])
      if (nrow(palette_df) > 0) {
        color_map <- stats::setNames(palette_df$color_hex, palette_df$fill_var)
        p <- p + ggplot2::scale_fill_manual(values = color_map)
      }
    } else {
      cmap <- get_phrog_colors()
      p <- p + ggplot2::scale_fill_manual(values = cmap)
    }
  }

  if (!is.null(start_pos) && !is.null(end_pos)) {
    p <- p + ggplot2::coord_cartesian(xlim = c(start_pos, end_pos))
  }

  p
}

#' Plot Pre-computed GC Content and Skew Tracks
#'
#' @param gc_df Data frame from query_gc_tracks().
#' @param metric Metric to plot ("gc_pct" or "gc_skew").
#' @param start_pos Optional start coordinate filter.
#' @param end_pos Optional end coordinate filter.
#' @return A ggplot2 object.
#' @export
plot_gc_track <- function(gc_df, metric = c("gc_pct", "gc_skew"), start_pos = NULL, end_pos = NULL) {
  metric <- match.arg(metric)

  if (is.null(gc_df) || nrow(gc_df) == 0) {
    return(ggplot2::ggplot() +
      ggplot2::annotate("text", x = 0.5, y = 0.5, label = "No GC track data available.", color = "#64748b", size = 4) +
      ggplot2::theme_void())
  }

  df <- gc_df
  if (!is.null(start_pos) && !is.null(end_pos)) {
    df <- df[df$window_start <= end_pos & df$window_end >= start_pos, ]
  }

  if (nrow(df) == 0) return(ggplot2::ggplot() + ggplot2::theme_void())

  df$midpoint <- (df$window_start + df$window_end) / 2
  df$y_val <- if (metric == "gc_pct") df$gc_pct else df$gc_skew

  line_color <- if (metric == "gc_pct") "#2563eb" else "#ef4444"
  fill_color <- if (metric == "gc_pct") "#eff6ff" else "#fef2f2"
  y_label <- if (metric == "gc_pct") "GC Content (%)" else "GC Skew"

  p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$midpoint, y = .data$y_val)) +
    ggplot2::geom_area(fill = fill_color, alpha = 0.6) +
    ggplot2::geom_line(color = line_color, linewidth = 0.75) +
    ggplot2::theme_minimal() +
    ggplot2::labs(x = "Genomic Position (bp)", y = y_label) +
    ggplot2::theme(
      axis.text = ggplot2::element_text(color = "#64748b", size = 8.5),
      axis.title = ggplot2::element_text(color = "#334155", size = 9.5, face = "bold"),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(color = "#f1f5f9", linewidth = 0.5)
    )

  if (!is.null(start_pos) && !is.null(end_pos)) {
    p <- p + ggplot2::coord_cartesian(xlim = c(start_pos, end_pos))
  }

  p
}
