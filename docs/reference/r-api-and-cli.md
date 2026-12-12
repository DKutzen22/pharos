---
title: R API & CLI Reference
description: Reference for run_pharos_app(), key exported R functions, environment variables, and log file paths.
sidebar:
  label: R API & CLI
  order: 1
---

## Launching Pharos (`run_pharos_app`)

```r
pharos::run_pharos_app(
  db_path = NULL,
  host = "127.0.0.1",
  port = 3838,
  launch.browser = interactive(),
  auto_shutdown = FALSE
)
```

| Parameter | Default | Description |
| :--- | :--- | :--- |
| `db_path` | `NULL` | Path to the SQLite database. If `NULL`, resolves via `PHAROS_DB_PATH`, `inst/extdata/pharos.sqlite` (in a dev checkout), or `tools::R_user_dir("pharos", "data")/pharos.sqlite`. |
| `host` | `"127.0.0.1"` | Network IP to bind. |
| `port` | `3838` | Port to listen on. If Pharos is already running on `host:port`, opens the browser to it; if another service occupies the port, binds a random fallback port via `httpuv::randomPort()`. |
| `launch.browser` | `interactive()` | Whether to automatically open the system browser. |
| `auto_shutdown` | `FALSE` | If `TRUE` (and `PHAROS_NO_AUTO_STOP != "1"`), stops the Shiny server if no browser connects within 30s of startup or 5s after the last tab closes. |

### Self-Update Functions

- `check_pharos_update(repo = "DKutzen22/pharos", current_version = NULL)` — Checks GitHub Releases (falling back to tags) for a newer version.
- `update_pharos(repo = "DKutzen22/pharos", ref = "*release", detached_on_windows = TRUE)` — Installs the latest release via `pak::pak()` (or `remotes::install_github()`).

## Key Exported R Functions

### Pipeline & Ingestion
- `detect_phantom_installation(phantom_root = NULL, backend = c("auto", "local", "wsl", "docker", "ssh"), backend_opts = list())`
- `install_phantom_from_github(repo = "DKutzen22/phantom", ...)`
- `check_phantom_databases(phantom_root = NULL, db_dir = NULL, db_version = NULL)`
- `start_phantom_db_install(phantom_root = NULL, log_file = NULL)` / `discover_active_db_install()`
- `start_phantom_job(isolate_id, input_file_path, ..., executor = c("local", "slurm", "k8s"), program = c("all", "phold_phynteny", "pharokka", "phold", "phynteny"), backend = c("auto", "local", "wsl", "docker", "ssh"))`
- `poll_phantom_job(job_handle)` / `cancel_phantom_job(job_handle)` / `discover_pending_phantom_jobs(phantom_root = NULL)` / `mark_phantom_job_ingested(job_handle)`
- `read_job_log_tail(job_handle, n_lines = 50)` / `summarize_phantom_failure(job_handle)` / `detect_pipeline_milestone(log_lines)`
- `ingest_phantom_dir(run_dir)` / `parse_genbank_record(...)` / `fetch_ncbi_genbank(...)` / `parse_genemarks_file(...)`

### Dynamic Consensus & Curation
- `default_consensus_config()` / `consensus_preset_config(preset = c("balanced", "strict", "exploratory"))`
- `resolve_cds_consensus(evidence_df, curations_df = NULL, config = default_consensus_config())`
- `save_cds_curation(...)` / `delete_cds_curation(...)` / `query_cds_evidence(...)` / `query_cds_curations(...)`
- `curate_feature_annotation(...)` / `curate_feature_start(...)` / `insert_custom_gene(...)` / `rewind_annotation_history(...)`
- `find_alternative_starts(...)` / `find_rbs_motif(...)` / `run_ncbi_blast(...)` / `resolve_feature_structure(...)`

### Visualization & Export
- `build_gosling_phage_view(...)` / `normalize_circular_coordinates(features_df, genome_length = 50000L, mode = c("split", "virtual_linear"))`
- `plot_linear_genome(...)` / `plot_gc_track(...)` / `plot_cluster_heatmap(...)` / `plot_synteny_alignment(...)`
- `export_phage_to_genbank(...)` / `export_phage_to_gff3(...)` / `stream_fasta_export(...)` / `export_excel_sheets(...)` / `export_consensus_tsv(...)`

## Environment Variables

| Variable | Purpose |
| :--- | :--- |
| `PHAROS_DB_PATH` | Override path to `pharos.sqlite`. |
| `PHAROS_PORT` | Port used by `Pharos.app` on macOS (default `3838`). |
| `PHAROS_NO_AUTO_STOP` | Set to `"1"` to disable `auto_shutdown` even when `auto_shutdown = TRUE`. |
| `PHAROS_STRUCTURE_CACHE` | Base directory for cached `.pdb`/`.cif` files (defaults to `tools::R_user_dir("pharos", "cache")/structures`). |
| `PHAROS_FOLD_ENDPOINT` | Optional HTTP endpoint URL for de novo protein folding (ESMFold). |
| `PHAROS_FOLD_API_KEY` | Optional API key for `PHAROS_FOLD_ENDPOINT`. |
| `PHAROS_FOLD_CMD` | Optional local CLI command for de novo folding. |
| `NCBI_API_KEY` | Optional NCBI Entrez/BLAST API key for higher rate limits. |

## Log & State File Paths

| Platform | Path | Contents |
| :--- | :--- | :--- |
| **macOS** | `~/Library/Logs/pharos-install.log` | Output of `install_pharos.sh` |
| **macOS** | `~/Library/Logs/pharos-app.log` | Output of `Pharos.app` (`launch_pharos.sh`) |
| **Unix** | `~/.local/share/pharos/phantom_db_install.log` | Background `phantom db install` log |
| **Unix** | `~/.local/share/pharos/db_install_state.json` | Active DB install PID & metadata |
| **All** | `<run_dir>/pharos_job.json` | Detached PHANTOM job PID, paths, and `ingested` flag |
| **All** | `<run_dir>/logs/` | Snakemake and per-rule tool logs |
