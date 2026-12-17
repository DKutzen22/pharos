# Shared SQLite & seeding helpers for testthat (automatically sourced by testthat)

new_test_pool <- function(env = parent.frame()) {
  tmp_db <- tempfile(fileext = ".sqlite")
  pool <- pharos::get_db_pool(db_path = tmp_db)
  do.call(
    on.exit,
    list(
      substitute({
        try(pool::poolClose(pool), silent = TRUE)
        unlink(tmp_db)
      }, list(pool = pool, tmp_db = tmp_db)),
      add = TRUE
    ),
    envir = env
  )
  pool
}

seed_test_phage <- function(pool,
                            phage_id = "TEST_PHAGE_1",
                            accession = paste0(phage_id, ".1"),
                            organism = paste("Test Phage", phage_id),
                            length_bp = 45000L,
                            gc_content = 0.50,
                            topology = "circular",
                            source_type = "phantom",
                            genome_seq = NULL,
                            features_df = NULL,
                            annotations_df = NULL,
                            safety_flags_df = NULL,
                            cds_evidence_df = NULL) {
  phage_df <- data.frame(
    phage_id = phage_id,
    accession = accession,
    organism = organism,
    length_bp = as.integer(length_bp),
    gc_content = as.numeric(gc_content),
    topology = topology,
    source_type = source_type,
    genome_seq = if (is.null(genome_seq)) NA_character_ else genome_seq,
    stringsAsFactors = FALSE
  )
  pharos::db_insert_phage_transaction(
    pool = pool,
    phage_df = phage_df,
    features_df = features_df,
    annotations_df = annotations_df,
    safety_flags_df = safety_flags_df,
    cds_evidence_df = cds_evidence_df
  )
  invisible(phage_id)
}
