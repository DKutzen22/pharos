---
title: Data Import
description: Import completed PHANTOM directories, local FASTA/GenBank files, NCBI Entrez records, and GeneMarkS predictions into Pharos.
sidebar:
  label: Data Import
  order: 2
---

Beyond launching live PHANTOM runs, **Import & Pipelines** supports four ingestion channels that normalize genomes, features, annotations, safety flags, GC tracks, and `cds_evidence` into SQLite.

## 1. Completed PHANTOM Output Directories

Open **Import & Pipelines → PHANTOM Pipeline → Import Results** and provide a path to either:

- A **single-isolate directory** (containing `pharos_manifest.json`, `pharokka/pharokka_cds_final_merged_output.tsv`, `pharokka/pharokka.gbk`, or `defense_finder/*.tsv`), or
- A **parent batch directory** containing multiple isolate subdirectories.

Under the hood, `ingest_phantom_dir()` parses:

- Contig metadata, topology (`infer_phantom_topology()`), and nucleotide sequences (`pharokka/pharokka.gbk` or `pharokka_length_gc_cds_density.tsv`).
- Per-tool annotations from Pharokka, Phold, and Phynteny (including `phynteny.gbk` via `parse_phynteny_gbk_map()`).
- Raw multi-tool metrics into `cds_evidence` (`.build_cds_evidence_for_isolate()`), enabling the Dynamic Multi-Tool Consensus engine.
- Biosafety screening hits (CARD, VFDB, DefenseFinder, Anti-CRISPR) into `safety_flags`.
- Sliding-window GC content and GC skew (strand asymmetry `(G - C) / (G + C)`) into `gc_tracks`.

## 2. Local FASTA & GenBank Batch Import

Open **Import & Pipelines → Upload FASTA / GenBank**:

- **FASTA Genomes (Batch or Single):** Provide a folder path containing `.fasta`, `.fa`, or `.fna` files, or upload one or more `.fasta`/`.fa`/`.fna`/`.fas` files directly. Unannotated FASTAs can be stored in the catalog and later sent to the PHANTOM runner.
- **Annotated GenBank (`.gbk` / `.gbff` / `.gb`):** Provide a folder path or upload files. `parse_genbank_record()` extracts `locus_tag`, coordinates, strand, partial/origin-wrapped flags (for genes that cross position `0` on circular genomes), nucleotide/amino-acid sequences, product annotations, and sliding-window GC tracks.

## 3. Fetch from NCBI Entrez

Open **Import & Pipelines → Fetch from NCBI**:

1. Enter an **NCBI Accession / GI** (e.g., `NC_001416.1` or `OL539454`).
2. Optionally supply an **NCBI API Key** (or set the `NCBI_API_KEY` environment variable) to raise Entrez rate limits.
3. Click **Fetch & Import Genome**. `fetch_ncbi_genbank()` retrieves the GenBank record via `rentrez::entrez_fetch()` with automated exponential backoff retry and ingests it with `source_type = "ncbi_entrez"`.

## 4. GeneMarkS Predictions Upload

Open **Import & Pipelines → Upload GeneMarkS (.gff/.lst)**:

1. Select a **Target Phage Isolate** already in the Pharos database.
2. Upload a GeneMarkS or GeneMarkS-2 output file (`.gff`, `.gff3`, `.gtf`, or `.lst`).
3. Optionally check **Replace existing predictions from the same caller** (enabled by default).
4. Click **Import GeneMarkS Predictions**.

`parse_genemarks_file()` (`parse_genemarks_gff()` / `parse_genemarks_lst()`) parses ab initio coordinates, strand, start codon, reading frame, and score into the `gene_predictions` table (`db_insert_gene_predictions()`). These predictions can then be overlaid on the **Genome Map** and compared against existing CDS calls in the **Protein Inspector**.
