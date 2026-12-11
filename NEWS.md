# pharos 1.4.1

* **Per-Tool Metric Info Tooltips:** Added `bslib::tooltip()` info icons to **Bitscore**, **E-value**, and **Confidence Score** in the **Annotation Consensus** cards (Pharokka, Phold, Phynteny) and to **% Identity**, **% Coverage**, **E-value**, and **Bitscore** in the **NCBI BLAST** results table.

# pharos 1.4.0

* **macOS Installer & Detached Auto-Shutdown:** Hardened `scripts/install_pharos.sh` to reject `sudo` on macOS, discover Homebrew/CRAN `R.framework` `PATH`s, stream install logs via `tee`, build a signed `osacompile` `Pharos.app` launcher with `Pharos.icns` that exits immediately to avoid Finder locks, verify Pharos on the pinned port, ensure a writable working directory for `shiny.gosling` (`.gosling`), and add tab-bound `auto_shutdown` in `run_pharos_app()` / `inst/app/server.R`.
* **PHANTOM Runner, Async Setup & Recovery:** Made `install_phantom_from_github()` (`async = TRUE`), `start_phantom_db_install()`, and `discover_active_db_install()` non-blocking with live log tails and persistent error banners; added `check_phantom_databases()` preflight and `database` config in `run_config.json`; expanded `discover_pending_phantom_jobs()` to auto-ingest completed background runs on startup; added `summarize_phantom_failure()` and one-click partial Pharokka import on failed runs.
* **Unified Flagging, Curation & Custom Genes:** Added `R/feature_flags.R` (biosafety, longer alt-start, normalized tool disagreement, sequence QC, unannotated hypothetical, and persistent `feature_flag_reviews` dismissal); added inline manual annotation curation, session BLAST caching, triage filter + Prev/Next/Next Flagged stepper, and editable `organism` in `update_phage_metadata()`; hardened `insert_custom_gene()` with `length_bp` bounds + circular origin-spanning slicing, non-CDS types, location-aware locus tag suggestions, and live overlap/QC previews.
* **Full Tool Metrics & PHROG Standardization:** Added `annotations.metrics_json` (`migrate_annotations_metrics_json()`) to capture Pharokka (`evalue`, `bitscore`, `pident`, `qcov`, `tcov`, `Method`, `top_hit`), Phold (`qcov`, `tcov`, `alntmscore`, `lddt`, `prostt5_confidence`), and Phynteny (`phynteny_score`) metrics with labeled Consensus badges, and standardized `phrog_id` to bare numerics.

# pharos 1.3.6

* **macOS Launcher & Port Handling:** Added `LSUIElement` and `lsregister` in `scripts/install_pharos.sh` to prevent Dock bouncing, suppressed noisy terminal output during macOS install via `~/Library/Logs/pharos-install.log` and native notifications, and updated `run_pharos_app()` to open the browser to an already-running instance (or fall back to a free port) instead of failing with `address already in use`.
* **PHANTOM Local Runner & Installer:** Updated `install_phantom_from_github()`, `detect_phantom_installation()`, and `start_phantom_job()` to use an isolated `.venv` (avoiding macOS PEP 668 `--user` pip errors) and detect `UI/cli.py` / `.venv/bin/phantom`.
* **Dynamic Navbar Version & Tests:** Updated the top-left navbar version pill in `inst/app/ui.R` to read `packageVersion("pharos")`, and fixed test failures in `test-alternative_starts.R` and `insert_custom_gene()`.

# pharos 0.1.0

* Initial release of **pharos**, an R Shiny interactive browser, visualization hub, and SQLite frontend for bacteriophage genome annotations from the PHANTOM pipeline, GenBank files, and NCBI Entrez.
* **Genome Visualization:** Interactive multi-track genome browser (`shiny.gosling`) and static `ggplot2` tracks for PHROG-colored CDS annotations, AMR/virulence/defense calls, sliding-window GC content/skew, and circular origin-spanning features.
* **Catalog & Curation:** Filterable phage and feature tables with nucleotide/amino-acid sequence inspection, alternative start-codon curation, and NCBI BLAST integration.
* **Comparative Genomics & Export:** PHROG functional cluster heatmaps, pairwise synteny maps, and batch export to `.xlsx`, FASTA, and CSV.
* **Cross-Platform Installers:** Added `install_pharos.sh` (macOS/Linux/Git Bash) and `install_pharos.ps1` (Windows PowerShell) with desktop/app launcher shortcuts.
