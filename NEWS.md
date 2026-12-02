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
