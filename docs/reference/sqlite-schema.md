---
title: SQLite Schema
description: Relational SQLite tables, foreign keys, constraints, and automatic migrations in Pharos.
sidebar:
  label: SQLite Schema
  order: 2
---

Pharos stores all phage genomes, features, multi-tool evidence, curations, and audit history in a single SQLite database (`inst/extdata/schema.sql`) opened in **WAL mode** (`PRAGMA journal_mode = WAL; PRAGMA busy_timeout = 5000; PRAGMA foreign_keys = ON;`).

## Entity-Relationship Overview

```mermaid
erDiagram
    phantom_runs ||--o{ phages : "run_id"
    phages ||--o{ features : "phage_id"
    phages ||--o{ safety_flags : "phage_id"
    phages ||--o{ gc_tracks : "phage_id"
    phages ||--o{ gene_predictions : "phage_id"
    phages ||--o{ cds_evidence : "genome_id"
    phages ||--o{ cds_curations : "genome_id"
    features ||--o{ annotations : "feature_id"
    features ||--o{ safety_flags : "feature_id"
    features ||--o{ annotation_history : "feature_id"
    features ||--o{ alternative_starts : "feature_id"
    phrog_categories ||--o{ annotations : "category_name"
```

## Core Tables, Constraints & Foreign Keys

### `phantom_runs` (Primary Key: `run_id TEXT`)
Provenance for PHANTOM Snakemake runs.

- **Columns:** `run_id TEXT PRIMARY KEY`, `run_name TEXT NOT NULL`, `run_date TEXT NOT NULL DEFAULT (datetime('now'))`, `pipeline_version TEXT NOT NULL DEFAULT '1.0.0'`, `snakemake_dir TEXT`, `pharokka_version TEXT`, `phold_version TEXT`, `phynteny_version TEXT`, `safety_db_version TEXT`, `notes TEXT`.

### `phages` (Primary Key: `phage_id TEXT`)
Isolate metadata, assembly metrics, and genome sequence.

- **Columns:** `phage_id TEXT PRIMARY KEY`, `run_id TEXT`, `accession TEXT`, `organism TEXT NOT NULL DEFAULT 'Bacteriophage'`, `host TEXT`, `length_bp INTEGER NOT NULL`, `gc_content REAL NOT NULL`, `topology TEXT NOT NULL DEFAULT 'unknown'`, `source_type TEXT NOT NULL`, `source_file TEXT`, `genome_seq TEXT`, `checkv_quality TEXT`, `checkv_completeness REAL`, `kmer_freq REAL`, `notes TEXT`, `created_at TEXT NOT NULL DEFAULT (datetime('now'))`.
- **`CHECK` Constraints:**
  - `length_bp > 0`
  - `gc_content >= 0.0 AND gc_content <= 1.0`
  - `topology IN ('linear', 'circular', 'unknown')`
  - `source_type IN ('phantom', 'genbank', 'ncbi_entrez')`
- **Foreign Keys:** `run_id` → `phantom_runs(run_id)` **`ON DELETE SET NULL`**.

### `features` (Primary Key: `feature_id INTEGER AUTOINCREMENT`)
Structural genomic elements (`CDS`, `tRNA`, `tmRNA`, `CRISPR`, `repeat_region`).

- **Columns:** `feature_id INTEGER PRIMARY KEY AUTOINCREMENT`, `phage_id TEXT NOT NULL`, `locus_tag TEXT NOT NULL`, `feature_type TEXT NOT NULL`, `start_pos INTEGER NOT NULL`, `end_pos INTEGER NOT NULL`, `strand INTEGER NOT NULL`, `is_partial INTEGER NOT NULL DEFAULT 0`, `nt_seq TEXT`, `aa_seq TEXT`, `gene_symbol TEXT`.
- **`CHECK` Constraints:**
  - `feature_type IN ('CDS', 'tRNA', 'tmRNA', 'CRISPR', 'repeat_region')`
  - `start_pos >= 0`
  - `end_pos > start_pos`
  - `strand IN (1, -1)`
  - `is_partial IN (0, 1)`
- **Foreign Keys:** `phage_id` → `phages(phage_id)` **`ON DELETE CASCADE`**.

### `phrog_categories` (Primary Key: `category_id INTEGER AUTOINCREMENT`)
Lookup table pre-populated with the 10 standard PHROG functional categories and WCAG AA hex colors.

- **Columns:** `category_id INTEGER PRIMARY KEY AUTOINCREMENT`, `category_name TEXT NOT NULL UNIQUE`, `color_hex TEXT NOT NULL`, `description TEXT`.
- **`CHECK` Constraints:** `length(color_hex) = 7 AND substr(color_hex, 1, 1) = '#'`.

### `annotations` (Primary Key: `annotation_id INTEGER AUTOINCREMENT`)
Functional calls per feature across tools.

- **Columns:** `annotation_id INTEGER PRIMARY KEY AUTOINCREMENT`, `feature_id INTEGER NOT NULL`, `tool_source TEXT NOT NULL`, `product TEXT NOT NULL DEFAULT 'hypothetical protein'`, `phrog_id TEXT`, `phrog_category TEXT`, `evalue REAL`, `bitscore REAL`, `confidence_score REAL`, `is_primary INTEGER NOT NULL DEFAULT 0`, `notes TEXT`, `metrics_json TEXT`.
- **`CHECK` Constraints:**
  - `tool_source IN ('pharokka', 'phold', 'phynteny', 'genbank', 'consensus', 'curated')`
  - `confidence_score IS NULL OR (confidence_score >= 0.0 AND confidence_score <= 1.0)`
  - `is_primary IN (0, 1)`
- **Foreign Keys:**
  - `feature_id` → `features(feature_id)` **`ON DELETE CASCADE`**
  - `phrog_category` → `phrog_categories(category_name)` **`ON UPDATE CASCADE ON DELETE SET NULL`**

### `safety_flags` (Primary Key: `flag_id INTEGER AUTOINCREMENT`)
Biosafety screening hits (AMR, toxins, integrases, virulence, defense systems).

- **Columns:** `flag_id INTEGER PRIMARY KEY AUTOINCREMENT`, `phage_id TEXT NOT NULL`, `feature_id INTEGER`, `flag_type TEXT NOT NULL`, `severity TEXT NOT NULL`, `gene_name TEXT`, `database_source TEXT NOT NULL`, `hit_accession TEXT`, `identity_pct REAL`, `coverage_pct REAL`, `evalue REAL`, `description TEXT`.
- **`CHECK` Constraints:**
  - `flag_type IN ('toxin', 'amr', 'integrase', 'virulence', 'defense_system')`
  - `severity IN ('critical', 'warning', 'info')`
- **Foreign Keys:**
  - `phage_id` → `phages(phage_id)` **`ON DELETE CASCADE`**
  - `feature_id` → `features(feature_id)` **`ON DELETE CASCADE`**

### `gc_tracks` (Primary Key: `track_id INTEGER AUTOINCREMENT`)
Pre-computed sliding-window GC content and GC skew intervals per phage.

- **Columns:** `track_id INTEGER PRIMARY KEY AUTOINCREMENT`, `phage_id TEXT NOT NULL`, `window_start INTEGER NOT NULL`, `window_end INTEGER NOT NULL`, `gc_pct REAL NOT NULL`, `gc_skew REAL NOT NULL`.
- **Foreign Keys:** `phage_id` → `phages(phage_id)` **`ON DELETE CASCADE`**.

### `gene_predictions` (Primary Key: `prediction_id INTEGER AUTOINCREMENT`)
Ab-initio gene caller predictions (GeneMarkS, Prodigal, PHANOTATE, Glimmer).

- **Columns:** `prediction_id INTEGER PRIMARY KEY AUTOINCREMENT`, `phage_id TEXT NOT NULL`, `caller TEXT NOT NULL`, `start_pos INTEGER NOT NULL`, `end_pos INTEGER NOT NULL`, `strand INTEGER NOT NULL`, `score REAL`, `start_codon TEXT`, `frame INTEGER`, `notes TEXT`.
- **`CHECK` Constraints:**
  - `caller IN ('genemarks', 'genemarks2', 'prodigal', 'phanotate', 'glimmer')`
  - `start_pos >= 0` and `end_pos > start_pos`
  - `strand IN (1, -1)`
  - `frame IS NULL OR frame IN (0, 1, 2)`
- **Foreign Keys:** `phage_id` → `phages(phage_id)` **`ON DELETE CASCADE`**.

### `annotation_history` (Primary Key: `history_id INTEGER AUTOINCREMENT`)
Chronological audit log and rewind snapshots per feature.

- **Columns:** `history_id INTEGER PRIMARY KEY AUTOINCREMENT`, `feature_id INTEGER NOT NULL`, `phage_id TEXT NOT NULL`, `locus_tag TEXT NOT NULL`, `action_type TEXT NOT NULL`, `tool_source TEXT NOT NULL`, `product TEXT NOT NULL`, `phrog_id TEXT`, `phrog_category TEXT`, `evalue REAL`, `bitscore REAL`, `start_pos INTEGER`, `end_pos INTEGER`, `strand INTEGER`, `notes TEXT`, `created_at DATETIME DEFAULT CURRENT_TIMESTAMP`.
- **`CHECK` Constraints:** `action_type IN ('initial', 'curated', 'alt_start', 'phantom_merge', 'custom_gene', 'rewind')`.
- **Foreign Keys:** `feature_id` → `features(feature_id)` **`ON DELETE CASCADE`**.

### `alternative_starts` (Primary Key: `alt_start_id INTEGER AUTOINCREMENT`)
Precomputed in-frame start candidates and Shine-Dalgarno RBS scores.

- **Columns:** `alt_start_id INTEGER PRIMARY KEY AUTOINCREMENT`, `feature_id INTEGER NOT NULL`, `phage_id TEXT NOT NULL`, `is_current INTEGER NOT NULL DEFAULT 0`, `codon TEXT NOT NULL`, `pos INTEGER NOT NULL`, `offset_bp INTEGER NOT NULL`, `protein_len INTEGER NOT NULL`, `rbs_motif TEXT`, `rbs_spacer INTEGER`, `rbs_quality TEXT`, `rbs_start INTEGER`, `rbs_end INTEGER`, `aa_seq TEXT`.
- **`CHECK` Constraints:** `is_current IN (0, 1)`.
- **Foreign Keys:** `feature_id` → `features(feature_id)` **`ON DELETE CASCADE`**.

### `cds_evidence` (Composite Primary Key: `(genome_id TEXT, locus_tag TEXT)`)
Raw Pharokka (`pk_*`), Phold (`ph_*`), and Phynteny (`py_*`) metrics used by `resolve_cds_consensus()`.

- **Columns:** `genome_id TEXT NOT NULL`, `locus_tag TEXT NOT NULL`, `contig TEXT`, `start INTEGER`, `end INTEGER`, `strand INTEGER`, `pk_annot TEXT`, `pk_category TEXT`, `pk_phrog TEXT`, `pk_evalue REAL`, `pk_pident REAL`, `pk_qcov REAL`, `pk_card TEXT`, `pk_vfdb TEXT`, `pk_defensefinder TEXT`, `pk_acr TEXT`, `ph_product TEXT`, `ph_function TEXT`, `ph_phrog TEXT`, `ph_annotation_confidence TEXT`, `ph_prostt5_conf REAL`, `ph_evalue REAL`, `ph_qcov REAL`, `ph_tcov REAL`, `py_function TEXT`, `py_confidence REAL`, `py_score REAL`.
- **Foreign Keys:** `genome_id` → `phages(phage_id)` **`ON DELETE CASCADE`**.

### `cds_curations` (Composite Primary Key: `(genome_id TEXT, locus_tag TEXT)`)
Persistent manual curations that take priority `1` in the 9-state cascade.

- **Columns:** `genome_id TEXT NOT NULL`, `locus_tag TEXT NOT NULL`, `curated_product TEXT NOT NULL`, `curated_category TEXT NOT NULL`, `curator_note TEXT`, `updated_at TEXT NOT NULL DEFAULT (datetime('now'))`.
- **Foreign Keys:** `genome_id` → `phages(phage_id)` **`ON DELETE CASCADE`**.

:::note[How `genome_id` relates to `phages`]
In both `cds_evidence` and `cds_curations`, `genome_id` is a foreign key referencing **`phages(phage_id)`** (the primary key isolate/contig identifier), **not** `phages(accession)`. When a phage is deleted from `phages`, its `cds_evidence` and `cds_curations` rows are automatically removed via `ON DELETE CASCADE`.
:::

## Automatic Schema Migrations

Every time `get_db_pool()` initializes a connection, `init_pharos_db()` executes `schema.sql` (`CREATE TABLE IF NOT EXISTS`) and runs non-destructive migrations (`R/db_schema.R`):

- `migrate_cds_consensus_tables()`
- `migrate_annotations_metrics_json()`
- `migrate_annotations_tool_source()`
- `migrate_phages_topology()`
- `migrate_gene_predictions_table()`
- `migrate_annotation_history_table()`
- `migrate_phages_host()`
- `migrate_alternative_starts_table()`

:::tip[Database Location]
In a local package checkout (`DESCRIPTION` + `inst/app/ui.R` present), Pharos defaults to `inst/extdata/pharos.sqlite`. In an installed package, it defaults to `tools::R_user_dir("pharos", which = "data")/pharos.sqlite`, unless `PHAROS_DB_PATH` is set.
:::
