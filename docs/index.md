---
title: Pharos
description: Interactive R Shiny phage genome browser, dynamic multi-tool consensus workbench, and PHANTOM pipeline UI.
template: splash
hero:
  title: Pharos
  tagline: Interactive bacteriophage genome browser, dynamic multi-tool consensus workbench, and PHANTOM pipeline UI.
  actions:
    - text: Quick Start
      link: /getting-started/quick-start/
      icon: right-arrow
      variant: primary
    - text: Installation
      link: /getting-started/installation/
      icon: setting
      variant: secondary
---

## Overview

**Pharos** (`v1.4.4`) is an R Shiny application and SQLite database frontend for exploring, curating, and comparing bacteriophage genomes annotated by the **PHANTOM** pipeline (Pharokka, Phold, Phynteny, CheckV, CARD, VFDB, DefenseFinder, and Anti-CRISPR screening) as well as standard GenBank and NCBI Entrez records.

## Core Capabilities

- **PHANTOM Pipeline Orchestration:** Launch, monitor, and re-attach to detached PHANTOM Snakemake runs across `local`, `wsl`, `docker`, and `ssh` backends, or import completed and partial run directories.
- **Dynamic Multi-Tool Consensus:** Tune Pharokka, Phold, and Phynteny thresholds in real time using a vectorized 9-state priority cascade with `balanced`, `strict`, and `exploratory` presets, safety overrides, and persistent manual curations.
- **Interactive Genome Browser & Inspector:** Explore circular and linear genomes via `shiny.gosling` and `gggenes`, inspect 3D protein structures in PDBe Mol*, evaluate alternative start codons and Shine-Dalgarno RBS motifs, run live NCBI BLAST, and create or rewind gene curations.
- **Comparative Genomics & Batch Export:** Generate PHROG homology matrices and synteny alignments across isolates, and export GenBank (`.gbk`), GFF3 (`.gff`), amino acid/nucleotide FASTA (`.faa`/`.fna`), multi-sheet Excel (`.xlsx`), CSV, and consensus TSV files.

## Navigation

| Section | Focus |
| :--- | :--- |
| [Installation](/getting-started/installation/) | One-line installers, macOS `Pharos.app`, R package & Docker setup, PHANTOM DBs |
| [Quick Start](/getting-started/quick-start/) | Launching Pharos, importing or running a phage, navigating the 5 workbench tabs |
| [PHANTOM Pipeline](/workflows/phantom-pipeline/) | Backends (`local`, `wsl`, `docker`, `ssh`), detached runs, partial-run import |
| [Data Import](/workflows/data-import/) | PHANTOM output dirs, FASTA/GenBank batch import, NCBI Entrez, GeneMarkS |
| [Dynamic Consensus](/workflows/dynamic-consensus/) | 9-state cascade, threshold sliders, status chips, manual curation |
| [Genome Browser & Curation](/workflows/genome-browser-and-curation/) | Gosling/ggplot2 tracks, 3D Mol*, alt starts/RBS, custom genes, NCBI BLAST |
| [Comparative & Export](/workflows/comparative-and-export/) | PHROG heatmaps, synteny plots, GenBank/GFF3/FASTA/Excel/CSV/TSV exports |
| [R API & CLI Reference](/reference/r-api-and-cli/) | Exported R functions, `run_pharos_app()`, environment variables, log paths |
| [SQLite Schema](/reference/sqlite-schema/) | Relational tables, constraints, and automatic schema migrations |
| [Troubleshooting](/reference/troubleshooting/) | macOS Gatekeeper/logs, port conflicts, Snakemake locks, partial runs |
