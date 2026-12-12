---
title: Quick Start
description: Launch Pharos, import or annotate your first phage genome, and navigate the five workbench panels.
sidebar:
  label: Quick Start
  order: 2
---

## 1. Launch Pharos

- **macOS:** Open **Pharos** from `~/Applications/Pharos.app` (or Spotlight).
- **Linux / Windows:** Use the desktop shortcut (`pharos.desktop` / `Pharos.lnk` / `Pharos.bat`), or launch from R:

```r
pharos::run_pharos_app(port = 3838, host = "127.0.0.1", launch.browser = TRUE)
```

:::tip[Single-instance port reuse]
If Pharos is already listening on `host:port`, calling `run_pharos_app()` (or clicking `Pharos.app`) opens a browser tab to the running instance instead of failing. If another service occupies port `3838`, Pharos binds a random available fallback port via `httpuv::randomPort()`.
:::

## 2. Navigate the Workbench

The top navigation bar (`inst/app/ui.R`) provides five primary panels plus **Updates** and **Quit** controls:

1. **Phage Catalog:** Search and filter isolates, drill down into per-CDS annotations, tune dynamic multi-tool consensus thresholds, inspect 3D structures, evaluate alternative start codons/RBS motifs, run NCBI BLAST, and curate annotations.
2. **Genome Map:** Interactive `shiny.gosling` canvas or publication-ready `ggplot2`/`gggenes` linear tracks with PHROG category coloring, circular wrap-around handling, GC content/skew, and optional GeneMarkS overlays.
3. **Comparative Genomics:** Multi-isolate PHROG homology cluster heatmaps and pairwise/multi-genome synteny alignments.
4. **Import & Pipelines:** Run PHANTOM on raw FASTA/FASTQ files, tune `config.yaml` parameters, import completed PHANTOM directories, batch-import FASTA/GenBank files, fetch from NCBI Entrez, or attach GeneMarkS predictions.
5. **Export:** Download GenBank (`.gbk`), GFF3 (`.gff`), amino acid/nucleotide FASTA (`.faa`/`.fna`), multi-sheet Excel (`.xlsx`), or CSV files with optional PHROG/product filters.

## 3. Import or Annotate Your First Phage

### Option A: Fetch a Reference Phage from NCBI

1. Open **Import & Pipelines → Fetch from NCBI**.
2. Enter an NCBI accession (e.g., `NC_001416.1` or `OL539454`).
3. Click **Fetch & Import Genome**. Pharos downloads the GenBank record via `rentrez`, parses features and translations, computes sliding-window GC tracks, and stores the isolate in SQLite.

### Option B: Import Existing GenBank or PHANTOM Outputs

- **GenBank / GBFF:** Open **Import & Pipelines → Upload FASTA / GenBank**, select a folder or upload `.gbk`/`.gbff`/`.gb` files, and click **Import GenBank(s)**.
- **PHANTOM Output Directory:** Open **Import & Pipelines → PHANTOM Pipeline → Import Results**, enter a single-isolate or multi-isolate PHANTOM output directory path, and click **Import Annotations**.

### Option C: Run PHANTOM Directly

1. Open **Import & Pipelines → PHANTOM Pipeline → Run Pipeline**.
2. Upload a `.fasta`, `.fa`, `.fna`, `.fastq`, `.fq`, or `.gz` file and optionally specify a **Phage Isolate Identifier**.
3. Choose **Target Workflow Scope** (default: `phold_phynteny`), **CPU Cores / Threads**, **Execution Environment** (`local`, `slurm`, or `k8s`), and **PHANTOM Backend** (`auto`, `local`, `wsl`, `docker`, or `ssh`).
4. Click **Launch Pipeline**. Pharos runs PHANTOM in the background, streams milestone logs, and automatically ingests the completed genome into SQLite.

## 4. Explore & Curate

1. Switch to **Phage Catalog**, select an isolate row, and click **View Features Table** (or **View in Genome Map**).
2. In the Features view, adjust the **Dynamic Multi-Tool Consensus** preset (`Balanced`, `Strict`, `Exploratory`) or threshold sliders and click status chips (`Concordant`, `Rescued`, `Conflicts`, `Safety Flags`, `Dark Matter`) to triage CDS calls.
3. Click a feature and choose **Inspect Feature** to open the **Protein Inspector** with tabs for **Annotation Consensus**, **3D Structure**, **Alternative Starts & RBS**, **BLAST & Curation**, **Sequences**, **Dynamic Consensus**, and **Annotation History**.
