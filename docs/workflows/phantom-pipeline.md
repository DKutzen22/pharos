---
title: PHANTOM Pipeline
description: Launch, monitor, re-attach, and troubleshoot detached PHANTOM Snakemake runs across local, WSL2, Docker, and SSH backends.
sidebar:
  label: PHANTOM Pipeline
  order: 1
---

Pharos includes a built-in asynchronous pipeline orchestrator (`R/pipeline_runner.R`, `R/mod_ingest.R`) under **Import & Pipelines → PHANTOM Pipeline** with three sub-tabs: **Run Pipeline**, **Parameters**, and **Import Results**.

## Supported Backends & Executors

When launching a job (`start_phantom_job()`), you can select both an **Execution Environment** (`local`, `slurm`, `k8s`) and a **PHANTOM Backend**:

:::tip[Recommended for beginners: leave Backend on `auto`]
If you are running Pharos on your own computer, leave **Execution Environment** on `local` and **PHANTOM Backend** on `auto`. Pharos will automatically pick the best available runner (`wsl`, `docker`, or `local` on Windows; `local` or `docker` on macOS/Linux) without extra configuration.
:::

| Backend | Detection & Execution Details | Optional Settings |
| :--- | :--- | :--- |
| `auto` | Probes `wsl`, `docker`, `local` on Windows; `local`, `docker` on Unix | — |
| `local` | Native CLI (`phantom` or `python3 -m phantom`) | Verifies `pharokka`, `phold`, and `phynteny` DBs |
| `wsl` | Runs inside WSL2 (`wsl bash -lc ...`) with Windows-to-WSL path translation | `WSL Distro (optional)` (e.g., `Ubuntu`) |
| `docker` | Runs inside a container with `/data` volume mapping | `Docker Image` (default: `ghcr.io/dkutzen22/phantom:latest`) |
| `ssh` | Stages FASTA and `run_config.json` to a remote host via `ssh` | `SSH Host (user@server)`, `Remote Work Dir` (`~/phantom_runs`) |

### Target Workflow Scopes

- **Full Pipeline (Phold + Phynteny + Safety)** (`phold_phynteny`, default)
- **Pharokka Only (Fast Baseline)** (`pharokka`)
- **Phold Only (3D Structural Homology)** (`phold`)
- **Phynteny Only (Syntenic Context)** (`phynteny`)

## Tuning Pipeline Parameters

Before launching, open **PHANTOM Pipeline → Parameters** to edit PHANTOM's `config.yaml` (`read_phantom_config()`, `write_phantom_config_settings()`):

- **Pharokka:** Gene predictor (`phanotate`, `prodigal`, `prodigal-gv`, `pyrodigal-rv`, `genbank`), genetic code (`1`–`25` supported by PHANTOM's `config_schema.py`, default `11` for Standard Bacterial/Archaeal/Viral; the Pharos UI dropdown exposes `11` and `4`), PHROG (phage protein family) HMM E-value cutoff (`1e-05`, where smaller E-values mean stricter matches), terminase (`terL`) orientation (`pos`, `neg`, `none`), metagenomic mode, and multi-contig splitting.
- **Phold:** Foldseek E-value cutoff (`1e-03`), minimum bitscore (`50.0`), and Foldseek search sensitivity (`0.1`–`1.0`, default `0.6`).
- **Phynteny:** Minimum Transformer confidence cutoff (`0.0`–`1.0`; PHANTOM's `config_schema.py` default is `0.5`, while Pharos's UI slider initializes at `0.20` for exploratory recall) and model category weights (`all`).
- **QC & Safety:** CheckV minimum contig length (`1000` bp), CARD AMR screening, and VFDB virulence factor screening.

Click **Save Parameters** to persist changes or **Reset to Defaults** to restore defaults.

## Detached Execution & Re-Attachment

PHANTOM jobs are launched in the background ("detached" via `processx::process$new(..., cleanup = FALSE, cleanup_tree = FALSE)`), which means they keep running even if you close your browser tab or restart Pharos.

```mermaid
flowchart LR
    A["start_phantom_job()"] --> B["Stage FASTA + run_config.json"]
    B --> C["Write pharos_job.json (PID, paths, status)"]
    C --> D["Detached processx execution"]
    D --> E{"Session Restart?"}
    E -- Yes --> F["discover_pending_phantom_jobs()"]
    F --> G["is_pid_alive(pid) + poll_phantom_job()"]
    E -- No --> G
    G --> H["Auto-ingest into SQLite + mark_phantom_job_ingested()"]
```

- **Run Directory Resolution:** `start_phantom_job()` stages the uploaded FASTA and `run_config.json` into `~/projects/phage/runs/<isolate_id>` (if `~/projects/phage/runs` exists), otherwise `<phantom_root>/Output/<isolate_id>`, `~/.local/share/pharos/runs/<isolate_id>` (Unix), or `tools::R_user_dir("pharos", "data")/runs/<isolate_id>` (Windows).
- **Job Metadata:** Each run writes `pharos_job.json` containing the `job_id`, `isolate_id`, `pid`, `run_dir`, `log_file`, `events_file`, `manifest_file`, `backend`, and `ingested` flag.
- **Automatic Re-Attachment:** On startup, `mod_ingest_server()` calls `discover_pending_phantom_jobs()` to find any `pharos_job.json` with `ingested == false`, checks `is_pid_alive(pid)`, and re-attaches live log polling or recovers completed runs.

## Live Logs, Failure Diagnostics & Partial-Run Import

- **Execution Console & Milestone Logs:** Expands the live tail (`read_job_log_tail()`) and parses active stages via `detect_pipeline_milestone()` (`Initializing`, `QC / CheckV`, `Running Pharokka`, `Running Phold`, `Phold Finished`, `Running Phynteny`, `Phynteny Finished`).
- **Failure Summary:** If a job exits with an error, `summarize_phantom_failure()` scans `<run_dir>/logs/` for the most recent non-empty rule log, extracts the root-cause error line, and identifies the failed Snakemake step.
- **Partial-Run Import:** If Phold or Phynteny fails after Pharokka has already produced `pharokka_cds_final_merged_output.tsv` or `pharokka.gbk`, Pharos displays an **Import Partial Results** button (`btn_import_partial_phantom`) so you can still ingest the completed Pharokka baseline annotations into SQLite.
