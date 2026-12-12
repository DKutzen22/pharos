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

## Core Tables

| Table | Primary Key | Purpose |
| :--- | :--- | :--- |
| `phantom_runs` | `run_id` | Provenance for PHANTOM Snakemake runs (`run_name`, `run_date`, `pipeline_version`, `snakemake_dir`, tool versions). |
| `phages` | `phage_id` | Isolate metadata (`accession`, `organism`, `host`, `length_bp`, `gc_content`, `topology` in `linear`/`circular`/`unknown`, `source_type` in `phantom`/`genbank`/`ncbi_entrez`, `genome_seq`, `checkv_quality`, `checkv_completeness`, `kmer_freq`). |
| `features` | `feature_id` | Genomic elements (`phage_id`, `locus_tag`, `feature_type` in `CDS`/`tRNA`/`tmRNA`/`CRISPR`/`repeat_region`, `start_pos`, `end_pos`, `strand` in `1`/`-1`, `is_partial`, `nt_seq`, `aa_seq`, `gene_symbol`). |
| `phrog_categories` | `category_id` | Lookup table of the 10 standard PHROG functional categories and WCAG AA hex colors. |
| `annotations` | `annotation_id` | Functional calls per feature (`tool_source` in `pharokka`/`phold`/`phynteny`/`genbank`/`consensus`/`curated`, `product`, `phrog_id`, `phrog_category`, `evalue`, `bitscore`, `confidence_score`, `is_primary`, `metrics_json`). |
| `safety_flags` | `flag_id` | Biosafety screening hits (`flag_type` in `toxin`/`amr`/`integrase`/`virulence`/`defense_system`, `severity` in `critical`/`warning`/`info`, `database_source`, `hit_accession`, `identity_pct`, `coverage_pct`, `evalue`). |
| `gc_tracks` | `track_id` | Pre-computed sliding-window `gc_pct` and `gc_skew` intervals per phage. |
| `gene_predictions` | `prediction_id` | Ab-initio caller predictions (`caller` in `genemarks`/`genemarks2`/`prodigal`/`phanotate`/`glimmer`, coordinates, `strand`, `score`, `start_codon`, `frame`). |
| `annotation_history` | `history_id` | Chronological audit snapshots (`action_type` in `initial`/`curated`/`alt_start`/`phantom_merge`/`custom_gene`/`rewind`) for per-feature rewind. |
| `alternative_starts` | `alt_start_id` | Precomputed in-frame start candidates (`codon`, `pos`, `offset_bp`, `protein_len`, `rbs_motif`, `rbs_spacer`, `rbs_quality`, `aa_seq`). |
| `cds_evidence` | `(genome_id, locus_tag)` | Raw Pharokka (`pk_*`), Phold (`ph_*`), and Phynteny (`py_*`) metrics used by `resolve_cds_consensus()`. |
| `cds_curations` | `(genome_id, locus_tag)` | Persistent manual curations (`curated_product`, `curated_category`, `curator_note`, `updated_at`). |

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
