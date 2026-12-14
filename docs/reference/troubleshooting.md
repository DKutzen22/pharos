---
title: Troubleshooting
description: Solutions for macOS installer/Gatekeeper issues, port conflicts, PHANTOM database errors, Snakemake failures, and SQLite issues.
sidebar:
  label: Troubleshooting
  order: 3
---

## macOS `Pharos.app` & Installer Issues

### Installer Fails with `sudo` Error
`install_pharos.sh` refuses to run as root (`EUID == 0`) on macOS to prevent root-owned files in `~/Applications/Pharos.app` and `~/Library/Logs`. Re-run without `sudo`:

```bash
bash scripts/install_pharos.sh
```

### `Pharos.app` Fails to Start or Shows No Window
Inspect the startup log written by `Contents/Resources/launch_pharos.sh`:

```bash
cat ~/Library/Logs/pharos-app.log
```

And check the installation log if a dependency failed to compile:

```bash
cat ~/Library/Logs/pharos-install.log
```

If R package compilation failed during installation, ensure Xcode Command Line Tools are installed:

```bash
xcode-select --install
```

### Port `3838` Already in Use
- If **Pharos** is already running on `127.0.0.1:3838`, `Pharos.app` and `run_pharos_app()` will open a new browser tab to the existing instance.
- If **another service** occupies `3838`, `run_pharos_app()` automatically falls back to a random available port via `httpuv::randomPort()`, or you can pin a different port with `PHAROS_PORT=3840` or `run_pharos_app(port = 3840)`.

### App Shuts Down Unexpectedly When Closing Tabs
`Pharos.app` launches with `auto_shutdown = TRUE`, which stops the R process 5 seconds after the last browser tab closes (or 30 seconds if no browser connects). To keep the server running, launch from R with `auto_shutdown = FALSE` or set `PHAROS_NO_AUTO_STOP=1`.

## PHANTOM Pipeline & Snakemake Issues

### Missing PHANTOM Reference Databases
If `start_phantom_job()` raises a `phantom_db_missing` error on the `local` backend, one or more of `pharokka`, `phold`, or `phynteny` database directories are empty or missing. Click **Install Reference DBs** in the **Run Pipeline** banner (or run `phantom db install`), and monitor progress in `~/.local/share/pharos/phantom_db_install.log`.

### Snakemake Lockfiles or Interrupted Runs
If a previous Snakemake run was killed mid-execution and left a `.snakemake/locks` directory inside `<run_dir>`, unlock or clean the run directory before re-running that `isolate_id`:

```bash
rm -rf ~/.local/share/pharos/phantom/Output/<isolate_id>/.snakemake/locks
```

*(If you installed PHANTOM standalone via `install_phantom.sh`, check `~/.local/share/phantom/Output/<isolate_id>/.snakemake/locks` instead; on Windows, check `tools::R_user_dir("pharos", "data")/runs/<isolate_id>/.snakemake/locks`.)*

### Recovering Annotations After a Failed Run
If Phold or Phynteny fails after Pharokka has already completed, check the **Failure Summary** card in **Run Pipeline**. When `pharokka_cds_final_merged_output.tsv` or `pharokka.gbk` is present, click **Import Partial Results** to ingest the Pharokka baseline annotations into SQLite.

## SQLite & Visualization Issues

### `shiny.gosling` Permission Error on Read-Only Working Directory
`shiny.gosling` writes a `.gosling` directory in the current working directory. `run_pharos_app()` automatically switches to `tools::R_user_dir("pharos", "cache")` if `getwd()` is `/` or non-writable. If launching directly via `shiny::runApp()`, ensure your working directory is writable.

### Database Locked Errors
Pharos configures SQLite with `WAL` mode and `busy_timeout = 5000`. If you access `pharos.sqlite` externally while Pharos is running, avoid exclusive file locks or set `PHAROS_DB_PATH` to a dedicated copy for batch scripts.
