# Active Roadmap

- [x] Scaffold Synapse workspace state (`.synapse/`)
- [x] Scaffold R package layout with decoupled Shiny app (`inst/app`)
- [x] Implement canonical SQLite schema with WAL and connection pooling (`inst/extdata/schema.sql`, `R/db_schema.R`)
- [x] Implement transactional DB I/O & query helpers (`R/db_io.R`)
- [x] Implement robust GenBank parser for NCBI records and local files (`R/ingest_gbk.R`)
- [x] Implement real PHANTOM Snakemake directory ingestion (`R/ingest_phantom.R`)
- [x] Implement real comparative clustering matrix & synteny alignment (`R/viz_comparative.R`, `R/mod_comparative.R`)
- [x] Implement interactive gene click inspector card in `mod_genome_viz.R`
- [x] Refactor and elevate UI to modern SaaS production standard (custom CSS system, bslib theme, glassmorphic navbar, interactive states)
- [x] Author comprehensive immutable design system specification (`DESIGN.md`)
- [x] Integrate `shiny.gosling` GPU-accelerated multi-track visualizer (`R/viz_gosling.R`, `R/mod_genome_viz.R`)
- [x] Implement circular genome wrap-around coordinate normalization (`normalize_circular_coordinates()`)
- [x] Fix Gosling track registration, catalog DT rendering targets, and card dropdown overflow clipping
- [x] All 62/62 unit tests passing in `testthat`

## Phase 1: Finalize & Expand DESIGN.md
- [ ] Operational & UX States:
  - Loading & skeletons: `shinycssloaders::withSpinner()` with brand primary `#2563eb`.
  - Empty states: Centered card layouts with descriptive helper text and calls-to-action.
  - Error banners: Dismissible alert containers using semantic `--danger` tokens.
- [ ] URL State Bookmarking:
  - Reactive synchronization of active filters, selected phage accessions, and zoom coordinates via `updateQueryString()` for shareable sessions.
- [ ] Responsive & Accessibility (A11y) Standards:
  - Sidebar collapse behavior on smaller viewports and fluid container scaling for Gosling tracks.
  - WCAG AA color contrast compliance for badges and clear keyboard focus rings.

## Future Milestones: Comprehensive Protein Inspector, Curation & Export
- [x] Dedicated Protein Inspector View:
  - Multi-source annotation comparison displaying separate calls from all ingested tools (Pharokka, Phold, Phynteny).
  - 3D biomolecular structure visualization and safety flag triage (AMR, VFDB virulence, DefenseFinder).
- [x] In-App NCBI BLAST & Functional Annotation Curation:
  - Integrated NCBI BLAST sequence search (`nr_cluster_seq` / `nt`) executed directly within Pharos.
  - Interactive curation tool allowing researchers to save a chosen BLAST search hit as the canonical final functional annotation.
- [x] Hierarchical GenBank (.gbk) Export Engine & Import Prioritization:
  - Export curated and automated annotations into standard GenBank format (`select_hierarchical_annotation()`).
  - Matching 4-tier evidence prioritization applied during PHANTOM import (`assign_primary_annotations()`).

## Next: Feature Inspection Flags Tab & Non-PHANTOM Pipeline Handoff
- [x] Conditional **Flags** tab in Feature Inspection (`R/mod_browser.R`), visible only when the selected feature has >= 1 flag:
  - Biosafety alerts (`amr`, `virulence`, `toxin`, `integrase`, `defense_system`).
  - Alternative start codon candidates that would extend the gene longer than the current call.
  - Annotation disagreements across `pharokka` (sequence), `phold` (structure), and `phynteny` (synteny), excluding `curated` and GenBank import calls.
  - Rename the features table **Biosafety Alert** column and the phage catalog **Safety Alerts** column (`R/mod_browser.R`) to **Flags**, summarizing all feature flags and connecting/navigating to the **Flags** tab.
- [x] **Run PHANTOM** button for phages whose source is not `phantom`, navigating to and pre-populating the Pipeline Runner page for that phage, with **merge/enrich in-place** re-ingestion (`R/db_io.R`):
  - Update `phages` metadata (`source_type = 'phantom'`, `run_id`, CheckV metrics, and `topology` if previously `'unknown'`).
  - Match incoming features by `(start_pos, end_pos, strand)` (or `locus_tag`), preserving existing `curated` annotations (`is_primary = 1`) and non-overlapping custom genes while attaching Pharokka/Phold/Phynteny calls and refreshing `safety_flags`, `gc_tracks`, and `gene_predictions`.
- [x] Editable `accession`, `phage_id`, and `topology` (`circular`/`linear`/`unknown`) for phages not imported from NCBI, plus editable `host` (with `/host`, `/lab_host`, and organism inference on GenBank/NCBI imports).
- [x] Add custom genes/features to a phage (coordinates or sequence) with validation (unique `locus_tag` non-colliding with PHANTOM tags, valid coordinates/strand, `transl_table = 11` `aa_seq` translation) and run NCBI BLAST + curation directly on them.
- [x] Per-gene **Annotation History** in Feature Inspection (`annotation_history` table in `inst/extdata/schema.sql` + `R/db_io.R` + `R/mod_browser.R`): record timestamped snapshots for curations, alt-start edits, and **Run PHANTOM** merge/enrich re-ingestion (appending on top of prior history), with one-click rewind to any previous annotation.
- [x] **3D Structure Viewer** improvements (`R/structure_resolver.R`, `R/mod_browser.R`):
  - Pass `phantom_dir` from `phages`/`phantom_runs` to `resolve_feature_structure()` and fix missing `action-button` class on the mounted **Reload** and **Retry Structure Search** buttons.
  - Resolve Phold's matched structural hit ID directly when available.
  - Add `.pdb`/`.cif` download button, pLDDT confidence legend/mean score, explicit `> 400 aa` ESMFold skip notice, homolog (RCSB PDB) vs. de novo (ESMFold) model selector, and `shiny::addResourcePath()` serving for cached structures.
  - Match viewer `idle`/`loading`/`not_found` dialog theming to Pharos's light `#f8fafc` surfaces and high-contrast slate typography, with light/dark Mol* canvas `bgColor` option.

## Next: Comparative Genomics & Phage Therapy Suite (`R/mod_comparative.R`, `R/viz_comparative.R`)
- [ ] **Linear Genome & Synteny (`gggenomes` / `plot_synteny_alignment`)**: Connect homologous genes (`phrog_id` / `product`) with ribbons/links, support anchor alignment (`terL` / strand flip for reverse-oriented genomes), always apply canonical `phrog_color_map()`, and add a toggleable `safety_flags` overlay (AMR, VFDB, integrase, DefenseFinder).
- [ ] **Clustered PHROG, Distance & Therapeutic Safety Heatmaps (`ComplexHeatmap` / `plot_cluster_heatmap`)**: Add cluster filtering (exclude `"hypothetical protein"`, Core / Shared / Unique), hierarchical row/column clustering (completing the `ComplexHeatmap` hook), and a phage-to-phage shared-PHROG Jaccard/ANI similarity + therapy safety screening matrix (CheckV quality/completeness, BACPHLIP lifestyle, lysogeny/integrase markers, CARD, VFDB, DefenseFinder).
- [ ] **Companion Summary Table & UX (`mod_comparative.R`)**: Add a `DT` summary table (per-phage stats, core/accessory cluster breakdown, safety summary) and scale plot height dynamically with selected genome/cluster count.
- [ ] **Phylogeny (`ggtree`) & Marker/RBP Alignment (`ggmsa`)**: Tiered styling controls (layout, tip labels, branch lengths, alignment, scale, color palettes) for evolutionary and cocktail receptor-diversity analysis.
- [ ] **Publication & Poster Export Engine**: Configurable dimensions (in/cm), DPI (300/600), font/legend/palette controls, vector **SVG/PDF** + high-DPI **PNG/TIFF** `downloadHandler()` exports, CSV/TSV matrix export, and optional reproducible R script export.
