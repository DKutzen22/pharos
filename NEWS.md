# pharos 0.1.0

* Initial release of **pharos**, an R Shiny interactive browser, visualization hub, and SQLite frontend for bacteriophage genome annotations from the PHANTOM pipeline, GenBank files, and NCBI Entrez.
* **Genome Visualization:** Interactive multi-track genome browser (`shiny.gosling`) and static `ggplot2` tracks for PHROG-colored CDS annotations, AMR/virulence/defense calls, sliding-window GC content/skew, and circular origin-spanning features.
* **Catalog & Curation:** Filterable phage and feature tables with nucleotide/amino-acid sequence inspection, alternative start-codon curation, and NCBI BLAST integration.
* **Comparative Genomics & Export:** PHROG functional cluster heatmaps, pairwise synteny maps, and batch export to `.xlsx`, FASTA, and CSV.
* **Cross-Platform Installers:** Added `install_pharos.sh` (macOS/Linux/Git Bash) and `install_pharos.ps1` (Windows PowerShell) with desktop/app launcher shortcuts.
