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
- [ ] Dedicated Protein Inspector View:
  - Multi-source annotation comparison displaying separate calls from all ingested tools (Pharokka, Phold, Phynteny).
  - 3D biomolecular structure visualization and safety flag triage (AMR, VFDB virulence, DefenseFinder).
- [ ] In-App NCBI BLAST & Functional Annotation Curation:
  - Integrated NCBI BLAST sequence search executed directly within Pharos.
  - Interactive curation tool allowing researchers to save a chosen BLAST search hit as the canonical final functional annotation.
- [ ] Hierarchical GenBank (.gbk) Export Engine:
  - Export curated and automated annotations into standard GenBank format.
  - Evidence prioritization logic: user-selected BLAST annotations strictly override all automated calls; remaining uncurated features prioritize strongest tool confidence scores.
