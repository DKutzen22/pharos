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
#' @param genome_length Total phage genome length in base pairs.
#' @param color_by Feature coloring channel: "phrog_category" or "strand".
#' @param show_gc Whether to include the sliding GC percentage track.
#' @param show_skew Whether to include the sliding GC skew track.
#' @param circular_mode Wrap-around coordinate normalization mode ("split" or "virtual_linear").
#' @param component_id HTML identifier for the Gosling component.
#' @return A shiny.gosling component object ready for renderGosling().
#' @export
build_gosling_phage_view <- function(features_df,
                                     gc_tracks_df = NULL,
                                     genome_length = 50000L,
                                     color_by = c("phrog_category", "strand"),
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
  norm_feats$chromosome <- chr_name

  # Handle empty features gracefully with a placeholder track
  if (nrow(norm_feats) == 0) {
    empty_df <- data.frame(
      chromosome = chr_name,
      start = 0L,
      end = as.integer(genome_length),
      label = "No features available for this isolate",
      stringsAsFactors = FALSE
    )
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
      width = 850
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
    width = 850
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
      width = 850
    )
    tracks_list[[length(tracks_list) + 1]] <- safety_track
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
      width = 850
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
      width = 850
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
