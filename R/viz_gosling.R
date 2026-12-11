#' Gosling Multi-Track Genomic Visualizer & Circular Feature Normalizer
#'
#' @description
#' Provides data preparation, circular wrap-around coordinate normalization,
#' and multi-track Gosling.js interactive visualizations via shiny.gosling.
#'
#' @param features_df Data frame of genomic features with start_pos, end_pos, strand, locus_tag, etc.
#' @param genome_length Total length of the circular contig in base pairs.
#' @param mode Coordinate normalization mode: "split" (split origin-spanning features into two segments)
#'   or "virtual_linear" (compute virtual linear coordinates exceeding origin).
#' @return A normalized data frame with resolved start and end positions.
#' @export
normalize_circular_coordinates <- function(features_df,
                                           genome_length = 50000L,
                                           mode = c("split", "virtual_linear")) {
  mode <- match.arg(mode)

  if (is.null(features_df) || nrow(features_df) == 0) {
    return(data.frame(
      chromosome = character(0),
      start = integer(0),
      end = integer(0),
      strand = character(0),
      locus_tag = character(0),
      gene_symbol = character(0),
      product = character(0),
      phrog_category = character(0),
      color_hex = character(0),
      flag_type = character(0),
      safety_severity = character(0),
      is_partial = integer(0),
      origin_wrapped = logical(0),
      stringsAsFactors = FALSE
    ))
  }

  genome_length <- as.integer(genome_length)
  if (is.na(genome_length) || genome_length <= 0) genome_length <- 50000L

  df <- features_df
  if (!"is_partial" %in% colnames(df)) df$is_partial <- 0L
  if (!"origin_wrapped" %in% colnames(df)) df$origin_wrapped <- FALSE
  if (!"gene_symbol" %in% colnames(df)) df$gene_symbol <- ""
  if (!"flag_type" %in% colnames(df)) df$flag_type <- ""
  if (!"safety_severity" %in% colnames(df)) df$safety_severity <- ""
  if (!"phrog_category" %in% colnames(df)) df$phrog_category <- "unknown function"
  if ("consensus_category" %in% colnames(df)) {
    use_cc <- !is.na(df$consensus_category) & nzchar(df$consensus_category)
    df$phrog_category[use_cc] <- df$consensus_category[use_cc]
  }
  if ("consensus_product" %in% colnames(df)) {
    use_cp <- !is.na(df$consensus_product) & nzchar(df$consensus_product)
    df$product[use_cp] <- df$consensus_product[use_cp]
  }
  if (!"consensus_status" %in% colnames(df)) df$consensus_status <- "UNKNOWN"
  if (!"evidence_mask" %in% colnames(df)) df$evidence_mask <- "NONE"
  df$consensus_opacity <- ifelse(
    df$consensus_status %in% c("LOW_FOLD_SYNTENY", "RESCUED_SYNTENY"), 0.65,
    ifelse(df$consensus_status == "DARK_MATTER", 0.50, 1.0)
  )
  if (!"product" %in% colnames(df)) df$product <- ""
  if (!"locus_tag" %in% colnames(df)) {
    df$locus_tag <- if ("gene_id" %in% colnames(df)) {
      as.character(df$gene_id)
    } else {
      paste0("feat_", seq_len(nrow(df)))
    }
  }

  # Ensure default values for NAs
  df$gene_symbol[is.na(df$gene_symbol)] <- ""
  df$flag_type[is.na(df$flag_type)] <- ""
  df$safety_severity[is.na(df$safety_severity)] <- ""
  df$phrog_category[is.na(df$phrog_category) | !nzchar(df$phrog_category)] <- "unknown function"

  rows_list <- list()

  for (i in seq_len(nrow(df))) {
    row <- df[i, ]
    s_pos <- as.integer(row$start_pos)
    e_pos <- as.integer(row$end_pos)

    # Detect origin wrap-around where start is greater than end on circular contig
    is_wrap <- s_pos > e_pos

    if (is_wrap) {
      if (mode == "split") {
        # Part 1: from start_pos to genome_length
        seg1 <- row
        seg1$start_pos <- s_pos
        seg1$end_pos <- genome_length
        seg1$locus_tag <- paste0(row$locus_tag, "_part1")
        seg1$is_partial <- 1L
        seg1$origin_wrapped <- TRUE

        # Part 2: from origin (0) to end_pos
        seg2 <- row
        seg2$start_pos <- 0L
        seg2$end_pos <- e_pos
        seg2$locus_tag <- paste0(row$locus_tag, "_part2")
        seg2$is_partial <- 1L
        seg2$origin_wrapped <- TRUE

        rows_list[[length(rows_list) + 1]] <- seg1
        rows_list[[length(rows_list) + 1]] <- seg2
      } else {
        # Virtual linear mode: end extends beyond genome_length
        seg <- row
        seg$start_pos <- s_pos
        seg$end_pos <- genome_length + e_pos
        seg$origin_wrapped <- TRUE
        rows_list[[length(rows_list) + 1]] <- seg
      }
    } else {
      # Normal non-wrapping feature
      rows_list[[length(rows_list) + 1]] <- row
    }
  }

  norm_df <- do.call(rbind, rows_list)

  chr_id <- if ("phage_id" %in% colnames(norm_df) && nzchar(norm_df$phage_id[1])) {
    as.character(norm_df$phage_id[1])
  } else {
    "phage"
  }
  norm_df$chromosome <- chr_id
  norm_df$start <- as.integer(norm_df$start_pos)
  norm_df$end <- as.integer(norm_df$end_pos)
  norm_df$strand_label <- ifelse(norm_df$strand == 1, "+", "-")

  # Standardize color hex mapping if missing
  cmap <- phrog_color_map()
  if (!"color_hex" %in% colnames(norm_df) || any(is.na(norm_df$color_hex)) || any(!nzchar(norm_df$color_hex))) {
    norm_df$color_hex <- unname(cmap[norm_df$phrog_category])
    norm_df$color_hex[is.na(norm_df$color_hex)] <- "#64748b"
  }

  norm_df
}

#' Standard PHROG Category Color Palette Tokens
#'
#' @description
#' Returns the immutable high-contrast color mapping defined in DESIGN.md.
#'
#' @return A named character vector of hex color codes.
#' @export
phrog_color_map <- function() {
  c(
    # Structural / Virion
    "connector" = "#2563eb",
    "head and packaging" = "#1e40af",
    "tail" = "#0284c7",
    "structural" = "#1d4ed8",
    # DNA / Replication
    "DNA, RNA and nucleotide metabolism" = "#0f766e",
    "metabolism" = "#0f766e",
    "replication" = "#047857",
    # Lysis
    "lysis" = "#b45309",
    # Lysogeny / Integration
    "integration and excision" = "#6d28d9",
    "lysogeny" = "#6d28d9",
    # Transcription Regulation
    "transcription regulation" = "#4338ca",
    "regulation" = "#4338ca",
    # Moron / Auxiliary Metabolic
    "moron, auxiliary metabolic gene and host takeover" = "#15803d",
    "moron" = "#15803d",
    "amg" = "#15803d",
    # Other & Unknown
    "other" = "#b91c1c",
    "unknown function" = "#334155",
    "hypothetical" = "#334155"
  )
}

#' Alias for phrog_color_map
#' @return A named character vector of hex color codes.
#' @export
get_phrog_color_map <- function() {
  phrog_color_map()
}

#' Build Multi-Track Gosling Phage View
#'
#' @description
#' Generates an interactive multi-track Gosling.js visualization specification
#' supporting synchronized panning, zooming, PHROG color channels, safety alerts,
#' and sliding GC statistics.
#'
#' @param features_df Ingested feature records from SQLite or parse_genbank_record().
#' @param gc_tracks_df Pre-computed GC sliding-window tracks from query_gc_tracks().
#' @param gene_predictions_df Optional GeneMarkS prediction records from query_gene_predictions().
#' @param genome_length Total phage genome length in base pairs.
#' @param color_by Feature coloring channel: "phrog_category" or "strand".
#' @param show_genemarks Whether to include the GeneMarkS predictions track when data is present.
#' @param show_gc Whether to include the sliding GC percentage track.
#' @param show_skew Whether to include the sliding GC skew track.
#' @param circular_mode Wrap-around coordinate normalization mode ("split" or "virtual_linear").
#' @param component_id HTML identifier for the Gosling component.
#' @return A shiny.gosling component object ready for renderGosling().
#' @export
build_gosling_phage_view <- function(features_df,
                                     gc_tracks_df = NULL,
                                     gene_predictions_df = NULL,
                                     genome_length = 50000L,
                                     color_by = c("phrog_category", "strand"),
                                     show_genemarks = TRUE,
                                     show_gc = TRUE,
                                     show_skew = TRUE,
                                     circular_mode = c("split", "virtual_linear"),
                                     component_id = "gosling_viz") {
  color_by <- match.arg(color_by)
  circular_mode <- match.arg(circular_mode)

  # Check shiny.gosling availability
  if (!requireNamespace("shiny.gosling", quietly = TRUE)) {
    warning("shiny.gosling package is not available.")
    return(NULL)
  }

  genome_length <- as.integer(genome_length)
  if (is.na(genome_length) || genome_length <= 0) genome_length <- 50000L

  chr_name <- if (!is.null(features_df) && nrow(features_df) > 0 && "phage_id" %in% colnames(features_df) && nzchar(features_df$phage_id[1])) {
    as.character(features_df$phage_id[1])
  } else {
    "phage"
  }

  norm_feats <- normalize_circular_coordinates(
    features_df = features_df,
    genome_length = genome_length,
    mode = circular_mode
  )
  if (nrow(norm_feats) > 0) {
    norm_feats$chromosome <- chr_name
  }

  # Handle empty features gracefully with a placeholder track
  if (nrow(norm_feats) == 0) {
    empty_df <- data.frame(
      chromosome = chr_name,
      start = 0L,
      end = as.integer(genome_length),
      label = "No features available for this isolate",
      stringsAsFactors = FALSE
    )
    row.names(empty_df) <- NULL
    td <- shiny.gosling::track_data(
      type = "json",
      values = empty_df,
      chromosomeField = "chromosome",
      genomicFields = c("start", "end")
    )
    empty_track <- shiny.gosling::add_single_track(
      id = "empty_track",
      title = "No Annotated Features",
      data = td,
      mark = "rect",
      x = shiny.gosling::visual_channel_x("start", type = "genomic", axis = "bottom"),
      xe = shiny.gosling::visual_channel_x("end", type = "genomic"),
      color = shiny.gosling::visual_channel_color(value = "#f1f5f9"),
      height = 90,
      width = 700
    )
    composed_view <- shiny.gosling::compose_view(
      multi = TRUE,
      assembly = list(list(chr_name, as.integer(genome_length))),
      xDomain = list(interval = c(0, as.integer(genome_length))),
      tracks = shiny.gosling::add_multi_tracks(empty_track),
      layout = "linear"
    )
    return(shiny.gosling::gosling(component_id, composed_view))
  }

  tracks_list <- list()

  # -------------------------------------------------------------------------
  # TRACK 1: Gene Feature Track (Colored CDS rectangles with tooltips)
  # -------------------------------------------------------------------------
  row.names(norm_feats) <- NULL
  gene_track_data <- shiny.gosling::track_data(
    type = "json",
    values = norm_feats,
    chromosomeField = "chromosome",
    genomicFields = c("start", "end")
  )

  color_channel <- if (color_by == "phrog_category") {
    shiny.gosling::visual_channel_color(
      field = "phrog_category",
      type = "nominal",
      legend = TRUE
    )
  } else {
    shiny.gosling::visual_channel_color(
      field = "strand_label",
      type = "nominal",
      legend = TRUE
    )
  }

  tooltips <- shiny.gosling::visual_channel_tooltips(
    shiny.gosling::visual_channel_tooltip(field = "locus_tag", type = "nominal", alt = "Locus Tag"),
    shiny.gosling::visual_channel_tooltip(field = "gene_symbol", type = "nominal", alt = "Gene"),
    shiny.gosling::visual_channel_tooltip(field = "product", type = "nominal", alt = "Product"),
    shiny.gosling::visual_channel_tooltip(field = "phrog_category", type = "nominal", alt = "PHROG Category"),
    shiny.gosling::visual_channel_tooltip(field = "consensus_status", type = "nominal", alt = "Consensus Status"),
    shiny.gosling::visual_channel_tooltip(field = "evidence_mask", type = "nominal", alt = "Evidence Mask"),
    shiny.gosling::visual_channel_tooltip(field = "start", type = "genomic", alt = "Start Position (bp)"),
    shiny.gosling::visual_channel_tooltip(field = "end", type = "genomic", alt = "End Position (bp)"),
    shiny.gosling::visual_channel_tooltip(field = "strand_label", type = "nominal", alt = "Strand"),
    shiny.gosling::visual_channel_tooltip(field = "flag_type", type = "nominal", alt = "Safety Flag")
  )

  gene_track <- shiny.gosling::add_single_track(
    id = "track_genes",
    title = "Annotated Features (CDS / tRNA)",
    data = gene_track_data,
    mark = "rect",
    x = shiny.gosling::visual_channel_x("start", type = "genomic", axis = "bottom"),
    xe = shiny.gosling::visual_channel_x("end", type = "genomic"),
    color = color_channel,
    tooltip = tooltips,
    opacity = shiny.gosling::visual_channel_opacity(value = 0.9),
    stroke = shiny.gosling::visual_channel_stroke(value = "#334155"),
    strokeWidth = shiny.gosling::visual_channel_stroke_width(value = 0.5),
    height = 90,
    width = 700
  )
  tracks_list[[length(tracks_list) + 1]] <- gene_track

  # -------------------------------------------------------------------------
  # TRACK 2: Safety Alerts Highlight Track (if flags present)
  # -------------------------------------------------------------------------
  flagged_feats <- norm_feats[nzchar(norm_feats$flag_type), ]
  if (nrow(flagged_feats) > 0) {
    row.names(flagged_feats) <- NULL
    safety_data <- shiny.gosling::track_data(
      type = "json",
      values = flagged_feats,
      chromosomeField = "chromosome",
      genomicFields = c("start", "end")
    )
    safety_track <- shiny.gosling::add_single_track(
      id = "track_safety",
      title = "Safety & Virulence Alerts (CARD / VFDB / DefenseFinder)",
      data = safety_data,
      mark = "point",
      x = shiny.gosling::visual_channel_x("start", type = "genomic"),
      xe = shiny.gosling::visual_channel_x("end", type = "genomic"),
      color = shiny.gosling::visual_channel_color(value = "#ef4444"),
      size = shiny.gosling::visual_channel_size(value = 8),
      tooltip = shiny.gosling::visual_channel_tooltips(
        shiny.gosling::visual_channel_tooltip(field = "locus_tag", type = "nominal", alt = "Locus Tag"),
        shiny.gosling::visual_channel_tooltip(field = "flag_type", type = "nominal", alt = "Alert Type"),
        shiny.gosling::visual_channel_tooltip(field = "safety_severity", type = "nominal", alt = "Severity")
      ),
      height = 40,
      width = 700
    )
    tracks_list[[length(tracks_list) + 1]] <- safety_track
  }

  # -------------------------------------------------------------------------
  # TRACK 2B: GeneMarkS Predictions Track (Optional)
  # -------------------------------------------------------------------------
  if (isTRUE(show_genemarks) && !is.null(gene_predictions_df) && nrow(gene_predictions_df) > 0) {
    norm_gms <- normalize_circular_coordinates(
      features_df = gene_predictions_df,
      genome_length = genome_length,
      mode = circular_mode
    )
    if (nrow(norm_gms) > 0) {
      norm_gms$chromosome <- chr_name
      if (!"caller" %in% colnames(norm_gms)) norm_gms$caller <- "GeneMarkS"
      norm_gms$caller[is.na(norm_gms$caller) | !nzchar(norm_gms$caller)] <- "GeneMarkS"
      row.names(norm_gms) <- NULL

      gms_data <- shiny.gosling::track_data(
        type = "json",
        values = norm_gms,
        chromosomeField = "chromosome",
        genomicFields = c("start", "end")
      )

      gms_tooltips <- shiny.gosling::visual_channel_tooltips(
        shiny.gosling::visual_channel_tooltip(field = "locus_tag", type = "nominal", alt = "Prediction ID"),
        shiny.gosling::visual_channel_tooltip(field = "caller", type = "nominal", alt = "Caller"),
        shiny.gosling::visual_channel_tooltip(field = "start", type = "genomic", alt = "Start Position (bp)"),
        shiny.gosling::visual_channel_tooltip(field = "end", type = "genomic", alt = "End Position (bp)"),
        shiny.gosling::visual_channel_tooltip(field = "strand_label", type = "nominal", alt = "Strand")
      )

      track_genemarks <- shiny.gosling::add_single_track(
        id = "track_genemarks",
        title = "GeneMarkS Predictions",
        data = gms_data,
        mark = "rect",
        x = shiny.gosling::visual_channel_x("start", type = "genomic"),
        xe = shiny.gosling::visual_channel_x("end", type = "genomic"),
        color = shiny.gosling::visual_channel_color(value = "#7c3aed"),
        tooltip = gms_tooltips,
        opacity = shiny.gosling::visual_channel_opacity(value = 0.85),
        stroke = shiny.gosling::visual_channel_stroke(value = "#4c1d95"),
        strokeWidth = shiny.gosling::visual_channel_stroke_width(value = 0.5),
        height = 55,
        width = 700
      )
      tracks_list[[length(tracks_list) + 1]] <- track_genemarks
    }
  }

  # -------------------------------------------------------------------------
  # TRACK 3: Sliding GC Content Track (Optional)
  # -------------------------------------------------------------------------
  if (show_gc && !is.null(gc_tracks_df) && nrow(gc_tracks_df) > 0) {
    gc_clean <- data.frame(
      chromosome = chr_name,
      start = as.integer(gc_tracks_df$window_start),
      end = as.integer(gc_tracks_df$window_end),
      gc_pct = as.numeric(gc_tracks_df$gc_pct) * 100,
      stringsAsFactors = FALSE
    )
    row.names(gc_clean) <- NULL
    gc_data <- shiny.gosling::track_data(
      type = "json",
      values = gc_clean,
      chromosomeField = "chromosome",
      genomicFields = c("start", "end")
    )
    gc_track <- shiny.gosling::add_single_track(
      id = "track_gc_pct",
      title = "GC Content Track (%)",
      data = gc_data,
      mark = "line",
      x = shiny.gosling::visual_channel_x("start", type = "genomic"),
      xe = shiny.gosling::visual_channel_x("end", type = "genomic"),
      y = shiny.gosling::visual_channel_y("gc_pct", type = "quantitative", axis = "left"),
      color = shiny.gosling::visual_channel_color(value = "#2563eb"),
      strokeWidth = shiny.gosling::visual_channel_stroke_width(value = 1.2),
      height = 65,
      width = 700
    )
    tracks_list[[length(tracks_list) + 1]] <- gc_track
  }

  # -------------------------------------------------------------------------
  # TRACK 4: Sliding GC Skew Track (Optional)
  # -------------------------------------------------------------------------
  if (show_skew && !is.null(gc_tracks_df) && nrow(gc_tracks_df) > 0) {
    skew_clean <- data.frame(
      chromosome = chr_name,
      start = as.integer(gc_tracks_df$window_start),
      end = as.integer(gc_tracks_df$window_end),
      gc_skew = as.numeric(gc_tracks_df$gc_skew),
      stringsAsFactors = FALSE
    )
    row.names(skew_clean) <- NULL
    skew_data <- shiny.gosling::track_data(
      type = "json",
      values = skew_clean,
      chromosomeField = "chromosome",
      genomicFields = c("start", "end")
    )
    skew_track <- shiny.gosling::add_single_track(
      id = "track_gc_skew",
      title = "GC Skew (G-C)/(G+C)",
      data = skew_data,
      mark = "bar",
      x = shiny.gosling::visual_channel_x("start", type = "genomic"),
      xe = shiny.gosling::visual_channel_x("end", type = "genomic"),
      y = shiny.gosling::visual_channel_y("gc_skew", type = "quantitative", axis = "left"),
      color = shiny.gosling::visual_channel_color(value = "#ef4444"),
      height = 65,
      width = 700
    )
    tracks_list[[length(tracks_list) + 1]] <- skew_track
  }

  # Compose Synchronized Multi-Track View with explicit assembly and xDomain
  composed_view <- shiny.gosling::compose_view(
    multi = TRUE,
    assembly = list(list(chr_name, as.integer(genome_length))),
    xDomain = list(interval = c(0, as.integer(genome_length))),
    tracks = do.call(shiny.gosling::add_multi_tracks, tracks_list),
    layout = "linear"
  )

  shiny.gosling::gosling(component_id, composed_view)
}

#' Build Focused Micro-Track Gosling View for Protein Inspector
#'
#' @description
#' Generates a focused linear 3-track Gosling.js visualization centered on a
#' selected genomic feature, stacking the Primary CDS, overlapping GeneMarkS
#' predictions, and Alternative Start / RBS candidate markers.
#'
#' @param feature_row Single-row data frame describing the selected feature
#'   (requires \code{start_pos}, \code{end_pos}, and optionally \code{phage_id},
#'   \code{locus_tag}, \code{gene_symbol}, \code{product}, \code{strand}).
#' @param gene_predictions_df Optional data frame of overlapping GeneMarkS predictions.
#' @param alt_starts_df Optional data frame of alternative start candidates from
#'   \code{find_alternative_starts()}.
#' @param genome_length Total phage genome length in base pairs.
#' @param flank_bp Flanking window around the feature in base pairs (default 500L).
#' @param component_id HTML identifier for the Gosling component.
#' @param width Integer track width in pixels (default \code{1000L}).
#' @return A shiny.gosling component object ready for renderGosling(), or NULL if
#'   shiny.gosling is unavailable or \code{feature_row} is empty.
#' @export
build_gosling_feature_micro_track <- function(feature_row,
                                              gene_predictions_df = NULL,
                                              alt_starts_df = NULL,
                                              genome_length = 50000L,
                                              flank_bp = 500L,
                                              component_id = "inspector_gosling_micro",
                                              width = 1000L) {
  if (!requireNamespace("shiny.gosling", quietly = TRUE)) {
    warning("shiny.gosling package is not available.")
    return(NULL)
  }

  if (is.null(feature_row) || nrow(feature_row) == 0) {
    return(NULL)
  }

  track_width <- suppressWarnings(as.integer(width[1]))
  if (is.na(track_width) || track_width < 300L) track_width <- 1000L

  genome_length <- as.integer(genome_length)
  if (is.na(genome_length) || genome_length <= 0L) genome_length <- 50000L
  flank_bp <- as.integer(flank_bp)
  if (is.na(flank_bp) || flank_bp < 0L) flank_bp <- 500L

  f1 <- feature_row[1, , drop = FALSE]
  f_start <- as.integer(f1$start_pos[1])
  f_end <- as.integer(f1$end_pos[1])

  win_start <- max(0L, f_start - flank_bp)
  win_end <- min(genome_length, f_end + flank_bp)
  if (win_end <= win_start) {
    win_end <- win_start + 100L
  }
  assembly_len <- max(genome_length, win_end)

  if (!is.null(alt_starts_df) && nrow(alt_starts_df) > 0) {
    ext_vals <- integer(0)
    if ("pos" %in% colnames(alt_starts_df)) {
      ext_vals <- c(ext_vals, as.integer(alt_starts_df$pos))
    }
    if ("rbs_start" %in% colnames(alt_starts_df)) {
      ext_vals <- c(ext_vals, as.integer(alt_starts_df$rbs_start))
    }
    if ("rbs_end" %in% colnames(alt_starts_df)) {
      ext_vals <- c(ext_vals, as.integer(alt_starts_df$rbs_end))
    }
    ext_vals <- ext_vals[!is.na(ext_vals)]
    if (length(ext_vals) > 0) {
      win_start <- max(0L, min(win_start, min(ext_vals)))
      win_end <- min(assembly_len, max(win_end, max(ext_vals)))
    }
  }

  chr_name <- if ("phage_id" %in% colnames(f1) && !is.na(f1$phage_id[1]) && nzchar(f1$phage_id[1])) {
    as.character(f1$phage_id[1])
  } else {
    "phage"
  }

  # 1. Primary CDS Track (micro_primary_cds)
  cds_df <- data.frame(
    chromosome = chr_name,
    start = f_start,
    end = f_end,
    locus_tag = if ("locus_tag" %in% colnames(f1) && !is.na(f1$locus_tag[1])) as.character(f1$locus_tag[1]) else "feature",
    gene_symbol = if ("gene_symbol" %in% colnames(f1) && !is.na(f1$gene_symbol[1])) as.character(f1$gene_symbol[1]) else "",
    product = if ("product" %in% colnames(f1) && !is.na(f1$product[1])) as.character(f1$product[1]) else "",
    strand_label = if ("strand" %in% colnames(f1) && !is.na(f1$strand[1]) && f1$strand[1] %in% c(-1L, -1, "-")) "-" else "+",
    stringsAsFactors = FALSE
  )
  row.names(cds_df) <- NULL

  cds_data <- shiny.gosling::track_data(
    type = "json",
    values = cds_df,
    chromosomeField = "chromosome",
    genomicFields = c("start", "end")
  )

  track_primary <- shiny.gosling::add_single_track(
    id = "micro_primary_cds",
    title = "Primary CDS",
    data = cds_data,
    mark = "rect",
    x = shiny.gosling::visual_channel_x("start", type = "genomic"),
    xe = shiny.gosling::visual_channel_x("end", type = "genomic"),
    color = shiny.gosling::visual_channel_color(value = "#10b981"),
    stroke = shiny.gosling::visual_channel_stroke(value = "#065f46"),
    strokeWidth = shiny.gosling::visual_channel_stroke_width(value = 0.75),
    tooltip = shiny.gosling::visual_channel_tooltips(
      shiny.gosling::visual_channel_tooltip(field = "locus_tag", type = "nominal", alt = "Locus Tag"),
      shiny.gosling::visual_channel_tooltip(field = "gene_symbol", type = "nominal", alt = "Gene"),
      shiny.gosling::visual_channel_tooltip(field = "product", type = "nominal", alt = "Product"),
      shiny.gosling::visual_channel_tooltip(field = "start", type = "genomic", alt = "Start (bp)"),
      shiny.gosling::visual_channel_tooltip(field = "end", type = "genomic", alt = "End (bp)"),
      shiny.gosling::visual_channel_tooltip(field = "strand_label", type = "nominal", alt = "Strand")
    ),
    height = 52,
    width = track_width
  )

  # 2. GeneMarkS Calls Track (micro_genemarks) — only included when predictions exist
  has_gms <- !is.null(gene_predictions_df) && nrow(gene_predictions_df) > 0
  track_gms <- NULL
  if (has_gms) {
    gms_df <- data.frame(
      chromosome = rep(chr_name, nrow(gene_predictions_df)),
      start = as.integer(gene_predictions_df$start_pos),
      end = as.integer(gene_predictions_df$end_pos),
      gene_id = if ("gene_id" %in% colnames(gene_predictions_df)) {
        as.character(gene_predictions_df$gene_id)
      } else if ("locus_tag" %in% colnames(gene_predictions_df)) {
        as.character(gene_predictions_df$locus_tag)
      } else {
        paste0("gms_", seq_len(nrow(gene_predictions_df)))
      },
      caller = if ("caller" %in% colnames(gene_predictions_df)) {
        as.character(gene_predictions_df$caller)
      } else {
        rep("GeneMarkS", nrow(gene_predictions_df))
      },
      strand_label = if ("strand" %in% colnames(gene_predictions_df)) {
        ifelse(gene_predictions_df$strand %in% c(-1L, -1, "-"), "-", "+")
      } else {
        rep("+", nrow(gene_predictions_df))
      },
      stringsAsFactors = FALSE
    )
    row.names(gms_df) <- NULL

    gms_data <- shiny.gosling::track_data(
      type = "json",
      values = gms_df,
      chromosomeField = "chromosome",
      genomicFields = c("start", "end")
    )

    track_gms <- shiny.gosling::add_single_track(
      id = "micro_genemarks",
      title = "GeneMarkS Calls",
      data = gms_data,
      mark = "rect",
      x = shiny.gosling::visual_channel_x("start", type = "genomic"),
      xe = shiny.gosling::visual_channel_x("end", type = "genomic"),
      color = shiny.gosling::visual_channel_color(value = "#7c3aed"),
      opacity = shiny.gosling::visual_channel_opacity(value = 0.85),
      stroke = shiny.gosling::visual_channel_stroke(value = "#4c1d95"),
      strokeWidth = shiny.gosling::visual_channel_stroke_width(value = 0.5),
      tooltip = shiny.gosling::visual_channel_tooltips(
        shiny.gosling::visual_channel_tooltip(field = "gene_id", type = "nominal", alt = "Prediction ID"),
        shiny.gosling::visual_channel_tooltip(field = "caller", type = "nominal", alt = "Caller"),
        shiny.gosling::visual_channel_tooltip(field = "start", type = "genomic", alt = "Start (bp)"),
        shiny.gosling::visual_channel_tooltip(field = "end", type = "genomic", alt = "End (bp)"),
        shiny.gosling::visual_channel_tooltip(field = "strand_label", type = "nominal", alt = "Strand")
      ),
      height = 48,
      width = track_width
    )
  }

  # 3. Alt Starts & RBS Markers Track (micro_alt_starts)
  has_alt <- !is.null(alt_starts_df) && nrow(alt_starts_df) > 0
  if (has_alt) {
    alt_pos <- as.integer(alt_starts_df$pos)
    alt_df <- data.frame(
      chromosome = rep(chr_name, nrow(alt_starts_df)),
      start = alt_pos,
      end = alt_pos + 6L,
      codon = if ("codon" %in% colnames(alt_starts_df)) as.character(alt_starts_df$codon) else "ATG",
      status = if ("is_current" %in% colnames(alt_starts_df)) {
        ifelse(alt_starts_df$is_current, "Annotated Start", "Alternative Candidate")
      } else {
        rep("Candidate", nrow(alt_starts_df))
      },
      rbs = if ("rbs_motif" %in% colnames(alt_starts_df)) {
        ifelse(!is.na(alt_starts_df$rbs_motif) & alt_starts_df$rbs_motif != "-",
               as.character(alt_starts_df$rbs_motif), "None")
      } else {
        rep("None", nrow(alt_starts_df))
      },
      stringsAsFactors = FALSE
    )

    if (all(c("rbs_start", "rbs_end") %in% colnames(alt_starts_df))) {
      rbs_idx <- which(!is.na(alt_starts_df$rbs_start) & !is.na(alt_starts_df$rbs_end))
      if (length(rbs_idx) > 0) {
        rbs_s <- pmax(0L, as.integer(alt_starts_df$rbs_start[rbs_idx]))
        rbs_e <- pmin(assembly_len, as.integer(alt_starts_df$rbs_end[rbs_idx]))
        rbs_start_safe <- pmin(rbs_s, rbs_e)
        rbs_end_safe <- pmax(rbs_s, rbs_e)
        rbs_motif_vals <- if ("rbs_motif" %in% colnames(alt_starts_df)) {
          as.character(alt_starts_df$rbs_motif[rbs_idx])
        } else {
          rep("RBS", length(rbs_idx))
        }
        rbs_df <- data.frame(
          chromosome = rep(chr_name, length(rbs_idx)),
          start = rbs_start_safe,
          end = rbs_end_safe,
          codon = rbs_motif_vals,
          status = rep("RBS Motif", length(rbs_idx)),
          rbs = paste0(rbs_start_safe, "..", rbs_end_safe, " (", rbs_motif_vals, ")"),
          stringsAsFactors = FALSE
        )
        alt_df <- rbind(alt_df, rbs_df)
      }
    }
    row.names(alt_df) <- NULL

    alt_data <- shiny.gosling::track_data(
      type = "json",
      values = alt_df,
      chromosomeField = "chromosome",
      genomicFields = c("start", "end")
    )

    track_alt <- shiny.gosling::add_single_track(
      id = "micro_alt_starts",
      title = "Alt Starts & RBS Markers",
      data = alt_data,
      mark = "rect",
      x = shiny.gosling::visual_channel_x("start", type = "genomic", axis = "bottom"),
      xe = shiny.gosling::visual_channel_x("end", type = "genomic"),
      color = shiny.gosling::visual_channel_color(field = "status", type = "nominal", legend = TRUE),
      opacity = shiny.gosling::visual_channel_opacity(value = 0.9),
      stroke = shiny.gosling::visual_channel_stroke(value = "#1e293b"),
      strokeWidth = shiny.gosling::visual_channel_stroke_width(value = 0.5),
      tooltip = shiny.gosling::visual_channel_tooltips(
        shiny.gosling::visual_channel_tooltip(field = "status", type = "nominal", alt = "Status"),
        shiny.gosling::visual_channel_tooltip(field = "codon", type = "nominal", alt = "Start Codon"),
        shiny.gosling::visual_channel_tooltip(field = "start", type = "genomic", alt = "Position (bp)"),
        shiny.gosling::visual_channel_tooltip(field = "rbs", type = "nominal", alt = "RBS Motif")
      ),
      height = 52,
      width = track_width
    )
  } else {
    alt_empty_df <- data.frame(
      chromosome = chr_name,
      start = win_start,
      end = win_start + 1L,
      status = "No alternative starts detected",
      stringsAsFactors = FALSE
    )
    row.names(alt_empty_df) <- NULL

    alt_empty_data <- shiny.gosling::track_data(
      type = "json",
      values = alt_empty_df,
      chromosomeField = "chromosome",
      genomicFields = c("start", "end")
    )

    track_alt <- shiny.gosling::add_single_track(
      id = "micro_alt_starts",
      title = "Alt Starts & RBS Markers (None)",
      data = alt_empty_data,
      mark = "rect",
      x = shiny.gosling::visual_channel_x("start", type = "genomic", axis = "bottom"),
      xe = shiny.gosling::visual_channel_x("end", type = "genomic"),
      opacity = shiny.gosling::visual_channel_opacity(value = 0),
      height = 44,
      width = track_width
    )
  }

  micro_tracks <- Filter(Negate(is.null), list(track_primary, track_gms, track_alt))
  composed_view <- shiny.gosling::compose_view(
    multi = TRUE,
    assembly = list(list(chr_name, as.integer(assembly_len))),
    xDomain = list(interval = c(win_start, win_end)),
    tracks = do.call(shiny.gosling::add_multi_tracks, micro_tracks),
    layout = "linear"
  )

  shiny.gosling::gosling(component_id, composed_view)
}
