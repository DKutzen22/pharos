#' Database Connection and Schema Management for Pharos
#'
#' @description
#' Provides pooled SQLite connection lifecycle management with Write-Ahead
#' Logging (WAL), busy timeout configuration, and schema initialization.
#'
#' @param db_path Path to SQLite database file. If NULL or empty, defaults to
#'   environment variable \code{PHAROS_DB_PATH} or package inst/extdata.
#' @return A \code{pool::dbPool} connection pool object connected to the SQLite database.
#'
#' @importFrom DBI dbExecute dbListTables dbGetQuery dbListFields
#' @importFrom RSQLite SQLite
#' @importFrom pool dbPool poolWithTransaction
#' @export
get_db_pool <- function(db_path = NULL) {
  if (is.null(db_path) || db_path == "") {
    db_path <- Sys.getenv("PHAROS_DB_PATH", unset = "")
    if (db_path == "") {
      pkg_root <- tryCatch(here::here(), error = function(e) ".")
      is_dev_checkout <- file.exists(file.path(pkg_root, "DESCRIPTION")) &&
                         file.exists(file.path(pkg_root, "inst", "app", "ui.R"))
      db_dir <- if (is_dev_checkout) {
        file.path(pkg_root, "inst", "extdata")
      } else {
        tools::R_user_dir("pharos", which = "data")
      }
      if (!dir.exists(db_dir)) dir.create(db_dir, recursive = TRUE)
      db_path <- file.path(db_dir, "pharos.sqlite")
    }
  }

  pool <- pool::dbPool(
    drv = RSQLite::SQLite(),
    dbname = db_path,
    onCreate = function(con) {
      DBI::dbExecute(con, "PRAGMA journal_mode = WAL;")
      DBI::dbExecute(con, "PRAGMA busy_timeout = 5000;")
      DBI::dbExecute(con, "PRAGMA synchronous = NORMAL;")
      DBI::dbExecute(con, "PRAGMA foreign_keys = ON;")
    }
  )

  init_pharos_db(pool)
  pool
}

#' Initialize Pharos SQLite Database Schema
#'
#' @param pool A database pool or DBI connection.
#' @param schema_path Path to schema SQL script (optional).
#' @return Invisible TRUE on success.
#' @export
init_pharos_db <- function(pool, schema_path = NULL) {
  if (is.null(schema_path)) {
    schema_path <- system.file("extdata", "schema.sql", package = "pharos")
    if (schema_path == "" || !file.exists(schema_path)) {
      schema_path <- here::here("inst", "extdata", "schema.sql")
    }
  }

  if (!file.exists(schema_path)) {
    stop("Schema definition file not found at: ", schema_path)
  }

  lines <- readLines(schema_path, warn = FALSE)
  # Remove comment lines
  lines <- lines[!grepl("^\\s*--", lines)]
  sql_text <- paste(lines, collapse = "\n")
  statements <- unlist(strsplit(sql_text, ";"))
  statements <- trimws(statements)
  statements <- statements[nzchar(statements)]

  pool::poolWithTransaction(pool, function(con) {
    for (stmt in statements) {
      DBI::dbExecute(con, stmt)
    }

    # Schema migration: ensure checkv columns exist in existing phages table
    existing_cols <- tryCatch(
      DBI::dbListFields(con, "phages"),
      error = function(e) character(0)
    )
    if (length(existing_cols) > 0) {
      if (!("checkv_quality" %in% existing_cols)) {
        tryCatch(DBI::dbExecute(con, "ALTER TABLE phages ADD COLUMN checkv_quality TEXT;"), error = function(e) NULL)
      }
      if (!("checkv_completeness" %in% existing_cols)) {
        tryCatch(DBI::dbExecute(con, "ALTER TABLE phages ADD COLUMN checkv_completeness REAL;"), error = function(e) NULL)
      }
      if (!("kmer_freq" %in% existing_cols)) {
        tryCatch(DBI::dbExecute(con, "ALTER TABLE phages ADD COLUMN kmer_freq REAL;"), error = function(e) NULL)
      }
      if (!("notes" %in% existing_cols)) {
        tryCatch(DBI::dbExecute(con, "ALTER TABLE phages ADD COLUMN notes TEXT;"), error = function(e) NULL)
      }
      if (!("genome_seq" %in% existing_cols)) {
        tryCatch(DBI::dbExecute(con, "ALTER TABLE phages ADD COLUMN genome_seq TEXT;"), error = function(e) NULL)
      }
    }

    # Ensure annotations table has notes column
    annot_cols <- tryCatch(
      DBI::dbListFields(con, "annotations"),
      error = function(e) character(0)
    )
    if (length(annot_cols) > 0 && !("notes" %in% annot_cols)) {
      tryCatch(DBI::dbExecute(con, "ALTER TABLE annotations ADD COLUMN notes TEXT;"), error = function(e) NULL)
    }

    # Ensure phrog_categories table has standardized high-contrast colors
    has_cats <- tryCatch("phrog_categories" %in% DBI::dbListTables(con), error = function(e) FALSE)
    if (has_cats) {
      color_updates <- list(
        c("connector", "#2563eb"),
        c("DNA, RNA and nucleotide metabolism", "#0f766e"),
        c("head and packaging", "#1e40af"),
        c("integration and excision", "#6d28d9"),
        c("lysis", "#b45309"),
        c("moron, auxiliary metabolic gene and host takeover", "#15803d"),
        c("other", "#b91c1c"),
        c("tail", "#0284c7"),
        c("transcription regulation", "#4338ca"),
        c("unknown function", "#334155")
      )
      for (cu in color_updates) {
        tryCatch(
          DBI::dbExecute(con, sprintf("UPDATE phrog_categories SET color_hex = '%s' WHERE category_name = '%s';", cu[2], cu[1])),
          error = function(e) NULL
        )
      }
    }
  })

  # Run migrations for CHECK constraints and new tables
  migrate_annotations_tool_source(pool)
  migrate_annotations_metrics_json(pool)
  migrate_phages_topology(pool)
  migrate_phages_host(pool)
  migrate_gene_predictions_table(pool)
  migrate_annotation_history_table(pool)
  migrate_alternative_starts_table(pool)
  migrate_cds_consensus_tables(pool)

  invisible(TRUE)
}

#' Alias for init_pharos_db
#'
#' @param pool A database pool or DBI connection.
#' @param schema_path Path to schema SQL script (optional).
#' @return Invisible TRUE on success.
#' @export
init_db <- function(pool, schema_path = NULL) {
  init_pharos_db(pool, schema_path)
}

#' Migrate cds_evidence and cds_curations tables for dynamic consensus
#'
#' @param pool A database pool or DBI connection.
#' @return Invisible TRUE on success.
#' @export
migrate_cds_consensus_tables <- function(pool) {
  exec_migration <- function(con) {
    DBI::dbExecute(con, "
      CREATE TABLE IF NOT EXISTS cds_evidence (
        genome_id                TEXT NOT NULL,
        locus_tag                TEXT NOT NULL,
        contig                   TEXT,
        start                    INTEGER,
        end                      INTEGER,
        strand                   INTEGER,
        pk_annot                 TEXT,
        pk_category              TEXT,
        pk_phrog                 TEXT,
        pk_evalue                REAL,
        pk_pident                REAL,
        pk_qcov                  REAL,
        pk_card                  TEXT,
        pk_vfdb                  TEXT,
        pk_defensefinder         TEXT,
        pk_acr                   TEXT,
        ph_product               TEXT,
        ph_function              TEXT,
        ph_phrog                 TEXT,
        ph_annotation_confidence TEXT,
        ph_prostt5_conf          REAL,
        ph_evalue                REAL,
        ph_qcov                  REAL,
        ph_tcov                  REAL,
        py_function              TEXT,
        py_confidence            REAL,
        py_score                 REAL,
        PRIMARY KEY (genome_id, locus_tag),
        FOREIGN KEY (genome_id) REFERENCES phages(phage_id) ON DELETE CASCADE
      );
    ")
    DBI::dbExecute(con, "
      CREATE TABLE IF NOT EXISTS cds_curations (
        genome_id        TEXT NOT NULL,
        locus_tag        TEXT NOT NULL,
        curated_product  TEXT NOT NULL,
        curated_category TEXT NOT NULL,
        curator_note     TEXT,
        updated_at       TEXT NOT NULL DEFAULT (datetime('now')),
        PRIMARY KEY (genome_id, locus_tag),
        FOREIGN KEY (genome_id) REFERENCES phages(phage_id) ON DELETE CASCADE
      );
    ")
    invisible(TRUE)
  }
  if (inherits(pool, "Pool")) {
    pool::poolWithTransaction(pool, exec_migration)
  } else {
    exec_migration(pool)
  }
}

#' Migrate annotations table to add metrics_json column
#'
#' @param pool A database pool or DBI connection.
#' @return Invisible TRUE on success.
#' @export
migrate_annotations_metrics_json <- function(pool) {
  exec_migration <- function(con) {
    if (!("annotations" %in% DBI::dbListTables(con))) return(invisible(TRUE))
    cols <- DBI::dbListFields(con, "annotations")
    if (!("metrics_json" %in% cols)) {
      DBI::dbExecute(con, "ALTER TABLE annotations ADD COLUMN metrics_json TEXT;")
    }
    invisible(TRUE)
  }
  if (inherits(pool, "Pool")) {
    pool::poolWithTransaction(pool, exec_migration)
  } else {
    exec_migration(pool)
  }
}

#' Migrate annotations table to include 'curated' tool_source CHECK constraint
#'
#' @description
#' Checks whether the annotations table has the updated CHECK constraint
#' allowing 'curated' tool_source. If not, safely recreates the table within
#' a transaction while preserving data, foreign keys, and indexes.
#'
#' @param pool A database pool or DBI connection.
#' @return Invisible TRUE if migration was performed or already up-to-date.
#' @export
migrate_annotations_tool_source <- function(pool) {
  # Helper to execute on connection or pool
  exec_migration <- function(con) {
    # Check if annotations table exists
    tables <- DBI::dbListTables(con)
    if (!("annotations" %in% tables)) {
      return(invisible(TRUE))
    }

    # Check sqlite_master schema for annotations table
    res <- DBI::dbGetQuery(con, "SELECT sql FROM sqlite_master WHERE type = 'table' AND name = 'annotations';")
    if (nrow(res) == 0 || is.na(res$sql[1])) {
      return(invisible(TRUE))
    }

    schema_sql <- res$sql[1]
    # If 'curated' is already present in tool_source definition, skip
    if (grepl("tool_source.*'curated'", schema_sql, ignore.case = FALSE)) {
      return(invisible(TRUE))
    }

    # Check if annotations has notes column
    existing_cols <- DBI::dbListFields(con, "annotations")
    has_notes <- "notes" %in% existing_cols

    select_cols <- if (has_notes) {
      "annotation_id, feature_id, tool_source, product, phrog_id, phrog_category, evalue, bitscore, confidence_score, is_primary, notes"
    } else {
      "annotation_id, feature_id, tool_source, product, phrog_id, phrog_category, evalue, bitscore, confidence_score, is_primary, NULL AS notes"
    }

    # Perform table migration
    DBI::dbExecute(con, "PRAGMA foreign_keys = OFF;")
    on.exit(DBI::dbExecute(con, "PRAGMA foreign_keys = ON;"), add = TRUE)

    # Use transaction
    DBI::dbExecute(con, "BEGIN TRANSACTION;")
    tryCatch({
      create_new_sql <- "
        CREATE TABLE annotations_new (
            annotation_id       INTEGER PRIMARY KEY AUTOINCREMENT,
            feature_id          INTEGER NOT NULL,
            tool_source         TEXT NOT NULL CHECK(tool_source IN ('pharokka', 'phold', 'phynteny', 'genbank', 'consensus', 'curated')),
            product             TEXT NOT NULL DEFAULT 'hypothetical protein',
            phrog_id            TEXT,
            phrog_category      TEXT,
            evalue              REAL,
            bitscore            REAL,
            confidence_score    REAL CHECK(confidence_score IS NULL OR (confidence_score >= 0.0 AND confidence_score <= 1.0)),
            is_primary          INTEGER NOT NULL DEFAULT 0 CHECK(is_primary IN (0, 1)),
            notes               TEXT,
            FOREIGN KEY (feature_id) REFERENCES features(feature_id) ON DELETE CASCADE,
            FOREIGN KEY (phrog_category) REFERENCES phrog_categories(category_name) ON UPDATE CASCADE ON DELETE SET NULL
        );
      "
      DBI::dbExecute(con, create_new_sql)

      insert_sql <- sprintf("
        INSERT INTO annotations_new (annotation_id, feature_id, tool_source, product, phrog_id, phrog_category, evalue, bitscore, confidence_score, is_primary, notes)
          SELECT %s FROM annotations;
      ", select_cols)
      DBI::dbExecute(con, insert_sql)

      DBI::dbExecute(con, "DROP TABLE annotations;")
      DBI::dbExecute(con, "ALTER TABLE annotations_new RENAME TO annotations;")

      DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_annotations_feature ON annotations(feature_id);")
      DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_annotations_tool ON annotations(tool_source);")
      DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_annotations_phrog ON annotations(phrog_id);")
      DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_annotations_primary ON annotations(feature_id, is_primary);")

      DBI::dbExecute(con, "COMMIT;")
    }, error = function(e) {
      tryCatch(DBI::dbExecute(con, "ROLLBACK;"), error = function(e2) NULL)
      stop("Failed to migrate annotations table: ", conditionMessage(e))
    })

    invisible(TRUE)
  }

  if (inherits(pool, "Pool")) {
    con <- pool::poolCheckout(pool)
    on.exit(pool::poolReturn(con), add = TRUE)
    exec_migration(con)
  } else {
    exec_migration(pool)
  }

  invisible(TRUE)
}

#' Migrate phages table to include 'unknown' topology CHECK constraint
#'
#' @description
#' Checks whether the phages table has the updated CHECK constraint
#' allowing 'unknown' topology. If not, safely recreates the table within
#' a transaction while preserving data, foreign keys, and indexes.
#'
#' @param pool A database pool or DBI connection.
#' @return Invisible TRUE if migration was performed or already up-to-date.
#' @export
migrate_phages_topology <- function(pool) {
  exec_migration <- function(con) {
    tables <- DBI::dbListTables(con)
    if (!("phages" %in% tables)) {
      return(invisible(TRUE))
    }

    res <- DBI::dbGetQuery(con, "SELECT sql FROM sqlite_master WHERE type = 'table' AND name = 'phages';")
    if (nrow(res) == 0 || is.na(res$sql[1])) {
      return(invisible(TRUE))
    }

    schema_sql <- res$sql[1]
    if (grepl("topology.*'unknown'", schema_sql, ignore.case = FALSE)) {
      return(invisible(TRUE))
    }

    existing_cols <- DBI::dbListFields(con, "phages")
    opt_col <- function(col_name) {
      if (col_name %in% existing_cols) col_name else sprintf("NULL AS %s", col_name)
    }
    select_cols <- paste(
      c(
        "phage_id", "run_id", "accession", "organism", "length_bp", "gc_content",
        "topology", "source_type", "source_file", opt_col("genome_seq"),
        opt_col("checkv_quality"), opt_col("checkv_completeness"),
        opt_col("kmer_freq"), opt_col("notes"), "created_at"
      ),
      collapse = ", "
    )

    DBI::dbExecute(con, "PRAGMA foreign_keys = OFF;")
    on.exit(DBI::dbExecute(con, "PRAGMA foreign_keys = ON;"), add = TRUE)

    DBI::dbExecute(con, "BEGIN TRANSACTION;")
    tryCatch({
      create_new_sql <- "
        CREATE TABLE phages_new (
            phage_id            TEXT PRIMARY KEY,
            run_id              TEXT,
            accession           TEXT,
            organism            TEXT NOT NULL DEFAULT 'Bacteriophage',
            length_bp           INTEGER NOT NULL CHECK(length_bp > 0),
            gc_content          REAL NOT NULL CHECK(gc_content >= 0.0 AND gc_content <= 1.0),
            topology            TEXT NOT NULL DEFAULT 'unknown' CHECK(topology IN ('linear', 'circular', 'unknown')),
            source_type         TEXT NOT NULL CHECK(source_type IN ('phantom', 'genbank', 'ncbi_entrez')),
            source_file         TEXT,
            genome_seq          TEXT,
            checkv_quality      TEXT,
            checkv_completeness REAL,
            kmer_freq           REAL,
            notes               TEXT,
            created_at          TEXT NOT NULL DEFAULT (datetime('now')),
            FOREIGN KEY (run_id) REFERENCES phantom_runs(run_id) ON DELETE SET NULL
        );
      "
      DBI::dbExecute(con, create_new_sql)

      insert_sql <- sprintf("
        INSERT INTO phages_new (phage_id, run_id, accession, organism, length_bp, gc_content, topology, source_type, source_file, genome_seq, checkv_quality, checkv_completeness, kmer_freq, notes, created_at)
          SELECT %s FROM phages;
      ", select_cols)
      DBI::dbExecute(con, insert_sql)

      DBI::dbExecute(con, "DROP TABLE phages;")
      DBI::dbExecute(con, "ALTER TABLE phages_new RENAME TO phages;")

      DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_phages_accession ON phages(accession);")
      DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_phages_run ON phages(run_id);")

      DBI::dbExecute(con, "COMMIT;")
    }, error = function(e) {
      tryCatch(DBI::dbExecute(con, "ROLLBACK;"), error = function(e2) NULL)
      stop("Failed to migrate phages table: ", conditionMessage(e))
    })

    invisible(TRUE)
  }

  if (inherits(pool, "Pool")) {
    con <- pool::poolCheckout(pool)
    on.exit(pool::poolReturn(con), add = TRUE)
    exec_migration(con)
  } else {
    exec_migration(pool)
  }

  invisible(TRUE)
}

#' Migrate database to include gene_predictions table
#'
#' @description
#' Checks whether the \code{gene_predictions} table exists in the SQLite
#' database and creates it along with its indexes if missing.
#'
#' @param pool A database pool or DBI connection.
#' @return Invisible TRUE if migration was performed or already up-to-date.
#' @export
migrate_gene_predictions_table <- function(pool) {
  exec_migration <- function(con) {
    tables <- DBI::dbListTables(con)
    if ("gene_predictions" %in% tables) {
      return(invisible(TRUE))
    }

    DBI::dbExecute(con, "BEGIN TRANSACTION;")
    tryCatch({
      create_sql <- "
        CREATE TABLE IF NOT EXISTS gene_predictions (
            prediction_id       INTEGER PRIMARY KEY AUTOINCREMENT,
            phage_id            TEXT NOT NULL,
            caller              TEXT NOT NULL CHECK(caller IN ('genemarks', 'genemarks2', 'prodigal', 'phanotate', 'glimmer')),
            start_pos           INTEGER NOT NULL CHECK(start_pos >= 0),
            end_pos             INTEGER NOT NULL CHECK(end_pos > start_pos),
            strand              INTEGER NOT NULL CHECK(strand IN (1, -1)),
            score               REAL,
            start_codon         TEXT,
            frame               INTEGER CHECK(frame IS NULL OR frame IN (0, 1, 2)),
            notes               TEXT,
            FOREIGN KEY (phage_id) REFERENCES phages(phage_id) ON DELETE CASCADE
        );
      "
      DBI::dbExecute(con, create_sql)
      DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_gene_predictions_phage ON gene_predictions(phage_id);")
      DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_gene_predictions_coords ON gene_predictions(phage_id, start_pos, end_pos);")
      DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_gene_predictions_caller ON gene_predictions(phage_id, caller);")
      DBI::dbExecute(con, "COMMIT;")
    }, error = function(e) {
      tryCatch(DBI::dbExecute(con, "ROLLBACK;"), error = function(e2) NULL)
      stop("Failed to migrate gene_predictions table: ", conditionMessage(e))
    })

    invisible(TRUE)
  }

  if (inherits(pool, "Pool")) {
    con <- pool::poolCheckout(pool)
    on.exit(pool::poolReturn(con), add = TRUE)
    exec_migration(con)
  } else {
    exec_migration(pool)
  }

  invisible(TRUE)
}

#' Migrate database to include annotation_history table
#'
#' @description
#' Checks whether the \code{annotation_history} table exists in the SQLite
#' database and creates it along with its indexes if missing.
#'
#' @param pool A database pool or DBI connection.
#' @return Invisible TRUE if migration was performed or already up-to-date.
#' @export
migrate_annotation_history_table <- function(pool) {
  exec_migration <- function(con) {
    if ("annotation_history" %in% DBI::dbListTables(con)) {
      return(invisible(TRUE))
    }

    DBI::dbExecute(con, "BEGIN TRANSACTION;")
    tryCatch({
      DBI::dbExecute(con, "
        CREATE TABLE IF NOT EXISTS annotation_history (
            history_id          INTEGER PRIMARY KEY AUTOINCREMENT,
            feature_id          INTEGER NOT NULL,
            phage_id            TEXT NOT NULL,
            locus_tag           TEXT NOT NULL,
            action_type         TEXT NOT NULL CHECK(action_type IN ('initial', 'curated', 'alt_start', 'phantom_merge', 'custom_gene', 'rewind')),
            tool_source         TEXT NOT NULL,
            product             TEXT NOT NULL,
            phrog_id            TEXT,
            phrog_category      TEXT,
            evalue              REAL,
            bitscore            REAL,
            start_pos           INTEGER,
            end_pos             INTEGER,
            strand              INTEGER,
            notes               TEXT,
            created_at          DATETIME DEFAULT CURRENT_TIMESTAMP,
            FOREIGN KEY (feature_id) REFERENCES features(feature_id) ON DELETE CASCADE
        );
      ")
      DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_annot_history_feature ON annotation_history(feature_id, history_id DESC);")
      DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_annot_history_phage ON annotation_history(phage_id, locus_tag);")
      DBI::dbExecute(con, "COMMIT;")
    }, error = function(e) {
      tryCatch(DBI::dbExecute(con, "ROLLBACK;"), error = function(e2) NULL)
      stop("Failed to migrate annotation_history table: ", conditionMessage(e))
    })

    invisible(TRUE)
  }

  if (inherits(pool, "Pool")) {
    con <- pool::poolCheckout(pool)
    on.exit(pool::poolReturn(con), add = TRUE)
    exec_migration(con)
  } else {
    exec_migration(pool)
  }

  invisible(TRUE)
}

#' Migrate phages table to include host column
#'
#' @param pool A database pool or DBI connection.
#' @return Invisible TRUE if migration was performed or already up-to-date.
#' @export
migrate_phages_host <- function(pool) {
  exec_migration <- function(con) {
    if (!("phages" %in% DBI::dbListTables(con))) {
      return(invisible(TRUE))
    }
    cols <- DBI::dbListFields(con, "phages")
    if ("host" %in% cols) {
      return(invisible(TRUE))
    }
    DBI::dbExecute(con, "ALTER TABLE phages ADD COLUMN host TEXT;")
    invisible(TRUE)
  }

  if (inherits(pool, "Pool")) {
    con <- pool::poolCheckout(pool)
    on.exit(pool::poolReturn(con), add = TRUE)
    exec_migration(con)
  } else {
    exec_migration(pool)
  }

  invisible(TRUE)
}

#' Migrate database to include alternative_starts table
#'
#' @param pool A database pool or DBI connection.
#' @return Invisible TRUE if migration was performed or already up-to-date.
#' @export
migrate_alternative_starts_table <- function(pool) {
  exec_migration <- function(con) {
    if (!("alternative_starts" %in% DBI::dbListTables(con))) {
      DBI::dbExecute(con, "BEGIN TRANSACTION;")
      tryCatch({
        DBI::dbExecute(con, "
          CREATE TABLE IF NOT EXISTS alternative_starts (
              alt_start_id        INTEGER PRIMARY KEY AUTOINCREMENT,
              feature_id          INTEGER NOT NULL,
              phage_id            TEXT NOT NULL,
              is_current          INTEGER NOT NULL DEFAULT 0 CHECK(is_current IN (0, 1)),
              codon               TEXT NOT NULL,
              pos                 INTEGER NOT NULL,
              offset_bp           INTEGER NOT NULL,
              protein_len         INTEGER NOT NULL,
              rbs_motif           TEXT,
              rbs_spacer          INTEGER,
              rbs_quality         TEXT,
              rbs_start           INTEGER,
              rbs_end             INTEGER,
              aa_seq              TEXT,
              FOREIGN KEY (feature_id) REFERENCES features(feature_id) ON DELETE CASCADE
          );
        ")
        DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_alt_starts_feature ON alternative_starts(feature_id, protein_len DESC);")
        DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_alt_starts_phage ON alternative_starts(phage_id, feature_id);")
        DBI::dbExecute(con, "COMMIT;")
      }, error = function(e) {
        tryCatch(DBI::dbExecute(con, "ROLLBACK;"), error = function(e2) NULL)
        stop("Failed to migrate alternative_starts table: ", conditionMessage(e))
      })
    }

    invisible(TRUE)
  }

  if (inherits(pool, "Pool")) {
    con <- pool::poolCheckout(pool)
    on.exit(pool::poolReturn(con), add = TRUE)
    exec_migration(con)
  } else {
    exec_migration(pool)
  }

  invisible(TRUE)
}
