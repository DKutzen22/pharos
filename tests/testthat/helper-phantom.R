# Shared PHANTOM fixture helpers for testthat (automatically sourced by testthat)

create_mock_phantom_dbs <- function(db_base, tools = c("pharokka", "phold", "phynteny")) {
  for (tool in tools) {
    d <- file.path(db_base, tool)
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
    writeLines("ok", file.path(d, "db.ok"))
  }
  invisible(db_base)
}

create_mock_phantom_isolate <- function(root_dir,
                                        isolate_id = "ISO_1",
                                        pharokka_df = NULL) {
  iso_dir <- file.path(root_dir, isolate_id)
  pk_dir <- file.path(iso_dir, "pharokka")
  dir.create(pk_dir, recursive = TRUE, showWarnings = FALSE)
  if (is.null(pharokka_df)) {
    pharokka_df <- data.frame(
      gene = paste0(isolate_id, "_1"),
      start = 1L,
      stop = 300L,
      frame = "+",
      annot = "portal protein",
      phrog = "phrog_5",
      category = "head and packaging",
      stringsAsFactors = FALSE
    )
  }
  utils::write.table(
    pharokka_df,
    file = file.path(pk_dir, "pharokka_cds_final_merged_output.tsv"),
    sep = "\t",
    row.names = FALSE,
    quote = FALSE
  )
  invisible(iso_dir)
}
