#' Database Connection and Schema Management for Pharos
#'
#' @description
#' Provides pooled SQLite connection lifecycle management with Write-Ahead
#' Logging (WAL), busy timeout configuration, and schema initialization.
#'
#' @importFrom DBI dbExecute dbListTables
#' @importFrom RSQLite SQLite
#' @importFrom pool dbPool
#' @export
get_db_pool <- function(db_path = NULL) {
  if (is.null(db_path) || db_path == "") {
    db_path <- Sys.getenv("PHAROS_DB_PATH", unset = "")
    if (db_path == "") {
      db_dir <- here::here("inst", "extdata")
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
  })

  invisible(TRUE)
}
