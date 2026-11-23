# Pharos <img src="inst/app/www/logo.png" align="right" height="138" alt="Pharos Logo" onerror="this.style.display='none'"/>

<!-- badges: start -->
[![R-CMD-check](https://github.com/DKutzen22/pharos/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/DKutzen22/pharos/actions/workflows/R-CMD-check.yaml)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](https://opensource.org/licenses/MIT)
[![Shiny](https://img.shields.io/badge/Shiny-v1.9+-2563eb.svg)](https://shiny.posit.co/)
[![shiny.gosling](https://img.shields.io/badge/shiny.gosling-interactive_genomics-10b981.svg)](https://github.com/Appsilon/shiny.gosling)
<!-- badges: end -->

**Pharos** is an interactive, production-grade R Shiny genomic analytics hub designed for the **PHANTOM** automated bacteriophage annotation pipeline. Built upon modern UI architecture, SQLite WAL pooling, and GPU-accelerated visualization via `shiny.gosling`, Pharos transforms complex phage datasets into interactive, actionable research views.

---

## 🌟 Key Features

### 1. Modern SaaS UI & Design System (`DESIGN.md`)
- **Design Tokens:** Strict typography hierarchy using **Inter** and **JetBrains Mono**, a systematic 4px/8px spatial scale, and a refined Slate (`slate-50` to `slate-900`) neutral palette.
- **Surface Elevation:** Clean white surfaces, subtle drop shadows, and glassmorphic navigation components.
- **PHROG Color System:** Standardized, immutable hex palette tokens for all functional categories (lysis, head/packaging, tail, DNA metabolism, integration/excision, etc.).

### 2. High-Performance Interactive Genome Visualizer
- **Gosling.js GPU Engine:** Powered by [`shiny.gosling`](https://github.com/Appsilon/shiny.gosling) with synchronized multi-track panning, semantic zooming, and rich tooltips.
- **Circular Genome Wrap-Around Handling:** Robust normalization algorithms (`normalize_circular_coordinates()`) supporting:
  - **Split Mode:** Automatically splits origin-spanning features (e.g. `48500..350`) into linked segments (`_part1` and `_part2`) flagged with `is_partial = 1`.
  - **Virtual Linear Mode:** Calculates virtual coordinates exceeding contig boundaries for continuous linear rendering.
- **Multi-Track Stacking:** Stacks gene annotations, safety/virulence alerts (AMR, VFDB virulence factors, DefenseFinder), and sliding-window GC content & GC skew tracks.
- **Dual-Engine Flexibility:** Seamless one-click switching between Gosling interactive WebGL tracks and static `ggplot2` tracks.

### 3. Phage Catalog & Detailed Feature Drill-Down
- **Filter & Query Parameters:** Search across isolates, accessions, taxonomy, and genome size with unconstrained floating menus.
- **DataTables Integration:** High-performance tabular explorer with search highlighting, column formatting, and responsive pagination.
- **Full Sequence Inspector:** Deep dive into specific coding sequences with embedded protein (FASTA aa) and nucleotide (CDS nt) sequence inspectors.

### 4. Comparative Phage Genomics Hub
- **PHROG Cluster Heatmap:** Interactive presence/absence and copy-number matrix across multiple phage genomes to identify shared or divergent functional cassettes.
- **Synteny & Alignment Maps:** Dual-phage synteny visualizer connecting homologous CDS across contigs.

### 5. Multi-Source Ingestion & Batch Export
- **PHANTOM Ingestion:** Direct parsing of Snakemake run directories (Pharokka, Phold, Phynteny, and safety screening TSVs).
- **External Data:** One-click ingestion of NCBI Entrez accessions or local GenBank (`.gbk`/`.gb`) flat files.
- **Multi-Format Export:** Batch export filtered isolates and CDS annotations to multi-tab Excel (`.xlsx`), streaming FASTA files, and CSVs.

---

## 🚀 Getting Started

### Prerequisites
- R (>= 4.2.0)
- Suggested: RStudio or Positron

### Installation

Install the package directly from GitHub:

```r
# If pak is not installed: install.packages("pak")
pak::pak("DKutzen22/pharos")
```

Or clone and build locally:

```bash
git clone https://github.com/DKutzen22/pharos.git
cd pharos
R CMD INSTALL .
```

### Launching the Application

Run the bundled Shiny application with a single command:

```r
library(pharos)

# Launch Pharos on localhost:3838
run_pharos_app(port = 3838, host = "127.0.0.1")
```

---

## 🏗️ Architecture & Database

Pharos is designed for concurrency and portability:
- **Connection Pooling:** Uses [`pool`](https://github.com/r-lib/pool) paired with `RSQLite` in **WAL (Write-Ahead Logging)** mode for lock-free concurrent reads during background data ingestion.
- **Decoupled Architecture:** Clean separation of database schemas, transactional I/O helpers, analytical computation, and Shiny UI/server modules.
- **Relative Path Portability:** Strictly managed via `here::here()` to ensure consistent execution across interactive sessions and HPC containers.

```
pharos/
├── R/
│   ├── app_run.R           # Launch wrapper for Shiny app
│   ├── calc_gc.R           # Sliding-window GC content & skew
│   ├── db_io.R             # Database query and ingestion transactions
│   ├── db_schema.R         # SQLite schema initialization and pool management
│   ├── export_data.R       # Excel workbook and FASTA streaming exporters
│   ├── ingest_gbk.R        # GenBank record parser
│   ├── ingest_ncbi.R       # NCBI Entrez nucleotide fetcher
│   ├── ingest_phantom.R    # PHANTOM Snakemake directory ingestion
│   ├── mod_browser.R       # Catalog table & feature drill-down module
│   ├── mod_comparative.R   # PHROG clustering & synteny module
│   ├── mod_export.R        # Batch export module
│   ├── mod_genome_viz.R    # Interactive Gosling & ggplot genome track module
│   ├── mod_ingest.R        # Data upload and ingestion module
│   ├── viz_comparative.R   # Cluster matrix & synteny plotting
│   ├── viz_genome_map.R    # Linear ggplot2 genome track
│   └── viz_gosling.R       # Gosling multi-track builder & circular normalizer
├── inst/
│   ├── app/                # Shiny application shell (ui.R, server.R, global.R)
│   │   └── www/custom.css  # Production SaaS stylesheet
│   └── extdata/            # Schema DDL and example PHANTOM fixtures
└── tests/testthat/         # Complete unit testing suite (62 tests)
```

---

## 🧪 Testing & Verification

Run the testthat test suite locally:

```r
testthat::test_local()
```

Run R package check:

```bash
R CMD check . --as-cran
```

---

## 🗺️ Roadmap & Upcoming Milestones

- [ ] **Dedicated Protein Inspector View:** Deep-dive per-protein inspector comparing separate annotation calls side-by-side across all upstream tools (Pharokka, Phold, Phynteny), displaying 3D molecular structures, and triaging safety flags.
- [ ] **In-App NCBI BLAST & Functional Curation:** Direct in-app NCBI BLAST querying for any selected protein sequence, allowing researchers to evaluate hits and save the chosen record as the canonical final functional annotation.
- [ ] **Hierarchical GenBank (.gbk) Export Engine:** Full export pipeline prioritizing user-curated BLAST annotations over automated calls, falling back to the highest tool confidence scores for remaining features.

---

## 📄 License

This project is licensed under the MIT License — see the [LICENSE](LICENSE) file for details.
