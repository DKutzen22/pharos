---
title: Genome Browser & Curation
description: Explore circular and linear genome maps, inspect 3D protein structures in Mol*, evaluate alternative start codons and RBS motifs, run NCBI BLAST, and curate features.
sidebar:
  label: Genome Browser & Curation
  order: 4
---

Pharos connects visual genome exploration (**Genome Map**) directly to per-feature evidence inspection and curation (**Phage Catalog → Features View → Protein Inspector**).

## Genome Map (`mod_genome_viz`)

Open the **Genome Map** tab and select an isolate from the top toolbar:

- **Rendering Engines:**
  - **Interactive Canvas (Recommended):** GPU-accelerated `shiny.gosling` multi-track browser (`build_gosling_phage_view()`) with synchronized pan, zoom, and hover tooltips. Clicking any feature opens its **Feature Overview** card with a direct jump to the Protein Inspector.
  - **Publication Plot (`ggplot2`):** Static `gggenes::geom_gene_arrow` linear map (`plot_linear_genome()`) with a **Genomic Window (bp)** range slider and optional stacked **Sliding-Window GC Content (%)** and **GC Skew** panels.
- **Coloring & Circular Layout:**
  - Color features by **Functional Category (PHROG)**, **Strand (+ / -)**, or **Feature Type**.
  - **Circular Genome Layout:** Choose **Split Spanning Features** (`mode = "split"` in `normalize_circular_coordinates()`, splitting origin-wrapping genes—genes that cross the `0`/end boundary of a circular genome—into `_part1` and `_part2`) or **Linear Continuous** (`mode = "virtual_linear"`).
- **Sequence Metrics & GeneMarkS:** Toggle **GC Content (%)**, **GC Skew ((G-C)/(G+C))** (strand asymmetry between G and C bases), and **GeneMarkS** overlays (when predictions have been imported for the isolate).

:::note[Dynamic consensus styling on tracks]
When consensus status is present, `LOW_FOLD_SYNTENY` and `RESCUED_SYNTENY` features render with reduced opacity (`0.65`) and dashed borders (in `ggplot2`), `DARK_MATTER` renders at `0.45`–`0.50` opacity, `SAFETY_OVERRIDE` features are outlined in red (`#dc2626`), and `CONFLICT` features are outlined in amber (`#d97706`).
:::

## Phage Catalog & Features View (`mod_browser`)

In **Phage Catalog**, filter isolates by keyword, source (`phantom`, `ncbi_entrez`, `genbank`), or genome length, then click **View Features Table**.

From the Features View you can:

- Tune **Dynamic Multi-Tool Consensus** thresholds and filter by status chips.
- Edit phage metadata (organism, host, topology, notes) or delete an isolate.
- Click **Create Gene** (`btn_add_custom_gene` → `insert_custom_gene()`) to manually add a custom CDS/feature with suggested locus tags (`suggest_custom_locus_tag()`), coordinates, strand, product, and PHROG category.
- Navigate features sequentially in the **Protein Inspector** using **Prev**, **Next**, and **Next Flagged** (`btn_next_flagged_feature`).

## Protein Inspector Tabs

Selecting a feature and clicking **Inspect Feature** opens the **Protein Inspector** with the following tabs:

### 1. Annotation Consensus
Displays a manual curation form alongside a 3-column comparison of **Pharokka** (sequence), **Phold** (structure), and **Phynteny** (synteny) annotations.

### 2. 3D Structure (PDBe Mol*)
Renders interactive 3D protein structures via `pdbe-molstar@3.12.0` (`resolve_feature_structure()`). Choose the resolution strategy:
- **Auto (`Local -> Homologs -> ESMFold`):** Checks local/cached `.pdb`/`.cif` files (`PHAROS_STRUCTURE_CACHE`), queries structural homologs (PDB / AlphaFold / UniProt), and optionally falls back to de novo folding.
- **Homologs only (`PDB / AlphaFold / UniProt`)**
- **De novo folding only (`ESMFold, 20-400 aa`):** Uses `PHAROS_FOLD_ENDPOINT` / `PHAROS_FOLD_CMD` when configured.

Displays mean **pLDDT** (*predicted Local Distance Difference Test*, `0`–`100` per-residue structural confidence) badges (`compute_pdb_mean_plddt()`), a pLDDT color legend, and a **Download `.pdb`/`.cif`** button.

### 3. Alternative Starts & RBS
Scans in-frame alternative start codons (`ATG`, `GTG`, `TTG` under genetic code Table 11) via `find_alternative_starts()` and detects upstream **Shine-Dalgarno RBS** (*Ribosome Binding Site*—a short purine-rich motif where the ribosome attaches to start translation) motifs and spacer distances via `find_rbs_motif()`. You can promote an alternative start coordinate directly (`curate_feature_start()`), which updates coordinates, `nt_seq`, and `aa_seq` in SQLite and records an `alt_start` snapshot.

### 4. BLAST & Curation
Runs remote NCBI QBlast (`run_ncbi_blast()`) directly from the inspector:
- **Programs:** `blastp` (Protein → Protein) or `blastn` (Nucleotide → NT).
- **Databases:** `nr_cluster_seq` (ClusteredNR, default for `blastp`), `swissprot`, `refseq_protein`, `nr`, `pdb` (and `nt`, `core_nt`, `refseq_representative_genomes` for `blastn`).
- **Max Hits:** `5`, `10`, `25`, `50`, or `100`.

You can promote any BLAST hit directly into SQLite as a curated primary annotation.

### 5. Sequences, Dynamic Consensus & Annotation History
- **Sequences:** Inspect nucleotide (`nt_seq`) and translated amino-acid (`aa_seq`) sequences with sequence QC checks (`evaluate_feature_seq_qc()`).
- **Dynamic Consensus:** Embeds `mod_cds_inspector_ui()` for 3-tool metric inspection and persistent `cds_curations` editing.
- **Annotation History:** Displays a chronological audit trail (`annotation_history`) of `initial`, `curated`, `alt_start`, `phantom_merge`, `custom_gene`, and `rewind` events, allowing you to restore any previous snapshot via `rewind_annotation_history()`.
