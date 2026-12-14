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

| Function | Parameters (Type & Default) | Return Value |
| :--- | :--- | :--- |
| `detect_phantom_installation(phantom_root = NULL, backend = c("auto", "local", "wsl", "docker", "ssh"), backend_opts = list())` | `phantom_root` (`character`/`NULL`): explicit PHANTOM root path; `backend` (`character`): `"auto"`, `"local"`, `"wsl"`, `"docker"`, or `"ssh"`; `backend_opts` (`list`): named options (`wsl_distro`, `docker_image`, `ssh_host`, `ssh_user`). | Named `list` with `installed` (`logical`), `backend`, `executable`, `phantom_root`, and `reason`. |
| `install_phantom_from_github(repo = "DKutzen22/phantom", install_dir = NULL, backend = c("local", "wsl", "docker"), backend_opts = list(), async = FALSE)` | `repo` (`character`): GitHub slug; `install_dir` (`character`/`NULL`): target install path; `backend` (`character`): `"local"`, `"wsl"`, or `"docker"`; `backend_opts` (`list`): `wsl_distro`, `docker_image`; `async` (`logical`): run in background via `processx`. | Named `list` with `installed`, `install_dir`, `version`, `backend`, and (when `async = TRUE`) `status`, `process`, `pid`, `log_file`. |
| `check_phantom_databases(phantom_root = NULL, db_dir = NULL, db_version = NULL)` | `phantom_root` (`character`/`NULL`): PHANTOM root; `db_dir` (`character`/`NULL`): base DB directory override; `db_version` (`character`/`NULL`): version subdir override (e.g. `"v1.0.0"`). | Named `list` with `ready` (`logical`), `db_path` (`character`), and `missing` (`character` vector of missing tools). |
| `start_phantom_db_install(phantom_root = NULL, log_file = NULL)` | `phantom_root` (`character`/`NULL`): PHANTOM root; `log_file` (`character`/`NULL`): stdout/stderr log path. | Job handle `list` with `process`, `pid`, `log_file`, `state_file`, `phantom_root`, `started_at`, and `status`. |
| `discover_active_db_install()` | *(none)* | Active DB install `list` (`pid`, `log_file`, `state_file`, `phantom_root`, `started_at`, `status = "running"`) if alive, or `NULL`. |
| `start_phantom_job(isolate_id, input_file_path, phantom_root = NULL, settings_override = NULL, output_root = NULL, cores = 4, device = "auto", executor = c("local", "slurm", "k8s"), program = c("all", "phold_phynteny", "pharokka", "phold", "phynteny"), backend = c("auto", "local", "wsl", "docker", "ssh"), backend_opts = list())` | `isolate_id` (`character`): phage ID; `input_file_path` (`character`): input FASTA/FASTQ path; `phantom_root` (`character`/`NULL`); `settings_override` (`list`/`NULL`); `output_root` (`character`/`NULL`); `cores` (`integer`): CPU threads; `device` (`character`): `"auto"`, `"cpu"`, or `"cuda"`; `executor` (`character`): `"local"`, `"slurm"`, `"k8s"`; `program` (`character`): target workflow; `backend` (`character`); `backend_opts` (`list`). | Job handle `list` containing `process`, `pid`, `run_dir`, `log_file`, `events_file`, `manifest_file`, `backend`, and `status`. |
| `poll_phantom_job(job_handle)` | `job_handle` (`list`): handle returned by `start_phantom_job()`. | Updated `job_handle` `list` with `status` (`"running"`, `"completed"`, or `"failed"`), progress, and stage. |
| `cancel_phantom_job(job_handle)` | `job_handle` (`list`): active job handle. | Updated `job_handle` `list` with `status = "failed"` and `current_stage = "Cancelled by user"`. |
| `discover_pending_phantom_jobs(phantom_root = NULL)` | `phantom_root` (`character`/`NULL`): optional PHANTOM root path. | `list` of un-ingested job handles (`ingested == FALSE`), sorted newest first. |
| `mark_phantom_job_ingested(job_handle)` | `job_handle` (`list`): job handle list. | Updated `job_handle` `list` with `ingested = TRUE` persisted to `pharos_job.json`. |
| `read_job_log_tail(job_handle, n_lines = 50)` | `job_handle` (`list`): job handle; `n_lines` (`integer`): trailing lines to read. | `character` vector of recent ANSI-stripped log lines (including latest failed rule log tail if failed). |
| `summarize_phantom_failure(job_handle)` | `job_handle` (`list`): failed job handle. | Named `list` with `failed_step`, `root_cause`, `tool_log_file`, and `has_partial_pharokka` (`logical`). |
| `detect_pipeline_milestone(log_lines)` | `log_lines` (`character`): vector of log lines from `read_job_log_tail()`. | Named `list` with `stage` (`character`) and `detail` (`character`). |
| `ingest_phantom_dir(run_dir)` | `run_dir` (`character`): path to a single-isolate or parent batch PHANTOM output directory. | Named `list` of parsed data frames ready for `db_insert_phage_transaction()`. |
| `parse_genbank_record(gbk_path, source_type = c("genbank", "ncbi_entrez", "phantom"))` | `gbk_path` (`character`): path to `.gbk`/`.gbff` file; `source_type` (`character`): `"genbank"`, `"ncbi_entrez"`, or `"phantom"`. | Named `list` with `phage`, `features`, `annotations`, and `gc_tracks` `data.frame`s. |
| `fetch_ncbi_genbank(accession, api_key = Sys.getenv("NCBI_API_KEY", unset = ""), max_retries = 3, base_delay = 1.0)` | `accession` (`character`): NCBI accession; `api_key` (`character`): optional Entrez API key; `max_retries` (`integer`); `base_delay` (`numeric`, seconds). | Raw GenBank flatfile `character` string on success. |
| `parse_genemarks_file(file_path, phage_id, caller = NULL)` | `file_path` (`character`): path to `.gff`/`.gff3`/`.gtf`/`.lst`; `phage_id` (`character`); `caller` (`character`/`NULL`): `"genemarks"`, `"genemarks2"`, `"prodigal"`, `"phanotate"`, or `"glimmer"`. | `data.frame` formatted for the `gene_predictions` SQLite table. |

### Dynamic Consensus & Curation

| Function | Parameters (Type & Default) | Return Value |
| :--- | :--- | :--- |
| `default_consensus_config()` | *(none)* | Named `list` of default thresholds (`pk_max_evalue`, `pk_min_qcov`, `pk_high_pident`, `ph_allowed_tiers`, `py_min_conf`, `allow_low_fold_synteny`, `enforce_safety_overrides`). |
| `consensus_preset_config(preset = c("balanced", "strict", "exploratory"))` | `preset` (`character`): `"balanced"`, `"strict"`, or `"exploratory"`. | Named `list` matching `default_consensus_config()`. |
| `resolve_cds_consensus(evidence_df, curations_df = NULL, config = default_consensus_config())` | `evidence_df` (`data.frame`): raw rows from `cds_evidence`; `curations_df` (`data.frame`/`NULL`): rows from `cds_curations`; `config` (`list`): threshold config. | `evidence_df` augmented with `consensus_product`, `consensus_phrog`, `consensus_category`, `consensus_status`, `consensus_tier`, and `evidence_mask`. |
| `save_cds_curation(pool, genome_id, locus_tag, curated_product, curated_category, curator_note = "")` | `pool` (`pool`/DBI conn); `genome_id` (`character`); `locus_tag` (`character`); `curated_product` (`character`); `curated_category` (`character`); `curator_note` (`character`). | Invisibly returns `TRUE` on success. |
| `delete_cds_curation(pool, genome_id, locus_tag)` | `pool` (`pool`/DBI conn); `genome_id` (`character`); `locus_tag` (`character`). | Invisibly returns `TRUE` on success (or `FALSE` on invalid input). |
| `query_cds_evidence(pool, genome_id)` | `pool` (`pool`/DBI conn); `genome_id` (`character`: `phages.phage_id`). | `data.frame` of `cds_evidence` rows ordered by `start ASC` (or empty `data.frame`). |
| `query_cds_curations(pool, genome_id)` | `pool` (`pool`/DBI conn); `genome_id` (`character`: `phages.phage_id`). | `data.frame` of `cds_curations` rows (or empty `data.frame`). |
| `curate_feature_annotation(pool, locus_tag, chosen_product, chosen_accession = NULL, evalue = NULL, bitscore = NULL, notes = "User-curated via NCBI BLAST", phrog_category = NULL)` | `pool` (`pool`/DBI conn); `locus_tag` (`character`); `chosen_product` (`character`); `chosen_accession` (`character`/`NULL`); `evalue` (`numeric`/`NULL`); `bitscore` (`numeric`/`NULL`); `notes` (`character`); `phrog_category` (`character`/`NULL`, auto-inferred if `NULL`). | Invisibly returns `TRUE` on success. |
| `curate_feature_start(pool, locus_tag, new_start, new_end, new_aa_seq, new_nt_seq = NULL, notes = "Start codon re-annotated by user")` | `pool` (`pool`/DBI conn); `locus_tag` (`character`); `new_start` (`integer`, 0-based); `new_end` (`integer`, 0-based); `new_aa_seq` (`character`); `new_nt_seq` (`character`/`NULL`); `notes` (`character`). | Invisibly returns `TRUE` on success. |
| `insert_custom_gene(pool, phage_id, locus_tag, start_pos, end_pos, strand = 1L, product = "hypothetical protein", nt_seq = NULL, aa_seq = NULL, gene_symbol = NULL, feature_type = "CDS")` | `pool` (`pool`/DBI conn); `phage_id` (`character`); `locus_tag` (`character`); `start_pos`, `end_pos` (`integer`); `strand` (`1L` or `-1L`); `product` (`character`); `nt_seq`, `aa_seq`, `gene_symbol` (`character`/`NULL`); `feature_type` (`character`). | Invisibly returns the new `feature_id` (`integer`). |
| `rewind_annotation_history(pool, history_id)` | `pool` (`pool`/DBI conn); `history_id` (`integer`): snapshot ID from `annotation_history`. | Invisibly returns `TRUE` on success. |
| `find_alternative_starts(nt_seq, current_start, current_end, strand = 1L, genome_seq = NULL, window_bp = Inf)` | `nt_seq` (`character`); `current_start`, `current_end` (`integer`, 0-based); `strand` (`1L`/`-1L`); `genome_seq` (`character`/`NULL`); `window_bp` (`numeric`). | Tidy `data.frame` with `is_current`, `codon`, `pos`, `offset_bp`, `protein_len`, `rbs_motif`, `rbs_spacer`, `rbs_quality`, `rbs_start`, `rbs_end`, `aa_seq`. |
| `find_rbs_motif(upstream_seq, min_spacer = 3, max_spacer = 15, detect_non_sd = TRUE)` | `upstream_seq` (`character`, 5'→3' upstream of start); `min_spacer`, `max_spacer` (`integer`, bp); `detect_non_sd` (`logical`). | Named `list` with `motif`, `spacer`, `score` (`0`–`27`), `quality` (`"Strong"`, `"Medium"`, `"Weak"`, `"Non-SD"`, `"None"`), `spacer_bin`, `rbs_bin`, `is_non_sd`. |
| `run_ncbi_blast(sequence, program = c("blastp", "blastx", "blastn"), database = c("nr_cluster_seq", ...), max_hits = 10, api_key = NULL, poll_interval = 15, max_poll_time = 300, mock_fallback = FALSE, progress_callback = NULL, tool = "pharos", email = "dalton@kutzen.org", megablast = TRUE)` | `sequence` (`character`); `program` (`character`); `database` (`character`); `max_hits` (`integer`); `api_key` (`character`/`NULL`); `poll_interval`, `max_poll_time` (`numeric`, sec); `mock_fallback` (`logical`); `progress_callback` (`function`/`NULL`); `tool`, `email` (`character`); `megablast` (`logical`). | `data.frame` with `accession`, `title`, `evalue`, `bitscore`, `identity_pct`, and `query_coverage`. |
| `resolve_feature_structure(locus_tag, gene_symbol = NULL, phage_id = NULL, phantom_dir = NULL, custom_dir = NULL, product = NULL, aa_seq = NULL, cache_dir = NULL, use_cache = TRUE, fold_endpoint = NULL, fold_cmd = NULL, allow_remote = TRUE, phold_hit_id = NULL, annotation_notes = NULL, preferred_source = c("auto", "pdb", "esmfold"))` | `locus_tag` (`character`); optional metadata (`gene_symbol`, `phage_id`, `phantom_dir`, `custom_dir`, `product`, `aa_seq`); `cache_dir` (`character`/`NULL`); `use_cache`, `allow_remote` (`logical`); `fold_endpoint`, `fold_cmd`, `phold_hit_id`, `annotation_notes` (`character`/`NULL`); `preferred_source` (`"auto"`, `"pdb"`, `"esmfold"`). | Named `list` with `found` (`logical`), `source`, `format` (`"pdb"`/`"cif"`/`NULL`), `data_type` (`"url"`/`"content"`/`"none"`), `data`, `label`, `error`, `has_aa_for_fold`, `esmfold_skipped_reason`. |

### Visualization & Export

| Function | Parameters (Type & Default) | Return Value |
| :--- | :--- | :--- |
| `build_gosling_phage_view(features_df, gc_tracks_df = NULL, gene_predictions_df = NULL, genome_length = 50000L, color_by = c("phrog_category", "strand"), show_genemarks = TRUE, show_gc = TRUE, show_skew = TRUE, circular_mode = c("split", "virtual_linear"), component_id = "gosling_viz")` | `features_df` (`data.frame`); `gc_tracks_df`, `gene_predictions_df` (`data.frame`/`NULL`); `genome_length` (`integer`); `color_by` (`character`); `show_genemarks`, `show_gc`, `show_skew` (`logical`); `circular_mode` (`"split"`/`"virtual_linear"`); `component_id` (`character`). | `shiny.gosling` component object for `renderGosling()`, or `NULL` if `shiny.gosling` is unavailable. |
| `normalize_circular_coordinates(features_df, genome_length = 50000L, mode = c("split", "virtual_linear"))` | `features_df` (`data.frame`); `genome_length` (`integer`, bp); `mode` (`character`: `"split"` or `"virtual_linear"`). | Normalized `data.frame` with resolved `start` and `end` positions. |
| `plot_linear_genome(features_df, safety_flags_df = NULL, color_by = c("phrog_category", "strand", "feature_type"), start_pos = NULL, end_pos = NULL)` | `features_df` (`data.frame`); `safety_flags_df` (`data.frame`/`NULL`); `color_by` (`character`); `start_pos`, `end_pos` (`numeric`/`NULL`, bp). | `ggplot` object rendering the linear gene map. |
| `plot_gc_track(gc_df, metric = c("gc_pct", "gc_skew"), start_pos = NULL, end_pos = NULL)` | `gc_df` (`data.frame` from `query_gc_tracks()`); `metric` (`"gc_pct"` or `"gc_skew"`); `start_pos`, `end_pos` (`numeric`/`NULL`). | `ggplot` object rendering the sliding-window GC or GC-skew track. |
| `plot_cluster_heatmap(cluster_matrix_df)` | `cluster_matrix_df` (`data.frame` from `build_phrog_cluster_matrix()`). | `ggplot` heatmap object showing PHROG cluster copy numbers across isolates. |
| `plot_synteny_alignment(features_df)` | `features_df` (`data.frame` of multi-phage features). | `ggplot` object rendering stacked multi-phage synteny tracks. |
| `export_phage_to_genbank(pool, phage_id, output_file = NULL, consensus_df = NULL)` | `pool` (`pool`/DBI conn); `phage_id` (`character`); `output_file` (`character`/`NULL`); `consensus_df` (`data.frame`/`NULL`). | Invisibly returns `output_file` if provided; otherwise returns the GenBank flatfile `character` string. |
| `export_phage_to_gff3(pool, phage_id, output_file, consensus_df = NULL)` | `pool` (`pool`/DBI conn); `phage_id` (`character`); `output_file` (`character`); `consensus_df` (`data.frame`/`NULL`). | Invisibly returns `output_file`. |
| `stream_fasta_export(pool, phage_ids, seq_type = c("aa", "nt"), output_file, chunk_size = 500, phrog_category = NULL, phrog_id = NULL, product_query = NULL)` | `pool` (`pool`/DBI conn); `phage_ids` (`character` vector); `seq_type` (`"aa"`/`"nt"`); `output_file` (`character`); `chunk_size` (`integer`); optional filters `phrog_category`, `phrog_id`, `product_query`. | Invisibly returns `output_file`. |
| `export_excel_sheets(data_list, output_file)` | `data_list` (`list` of named `data.frame`s, one per sheet); `output_file` (`character`). | Invisibly returns `output_file`. |
| `export_consensus_tsv(consensus_df, output_file)` | `consensus_df` (`data.frame` from `resolve_cds_consensus()`); `output_file` (`character`). | Invisibly returns `output_file`. |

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
