# Session Handoff State

## Active Repo & Branch
* **Repo:** `pharos`
* **Branch:** `main`
* **Last Updated:** 2026-11-22 21:30

## Current Objective
* Elevate Pharos UI/UX to SaaS standards, integrate `shiny.gosling` with circular wrap-around normalization, fix Gosling track registration, resolve catalog display and dropdown cut-offs, and outline the protein inspection and BLAST annotation curation roadmap.

## Completed This Session
* **Gosling & Data Engine Fixes:**
  - Resolved `unknown track type: gosling-track` by formatting `shiny.gosling::track_data()` with named parameters (`type = "json"`, `values = ...`, `chromosomeField = "chromosome"`, `genomicFields = c("start", "end")`).
  - Removed duplicate `use_gosling()` from `<head>` in `inst/app/ui.R`, keeping it properly mounted in the DOM.
* **Catalog & Filter UI Refinements:**
  - Fixed DataTables 0-indexed column targets (`targets = c(1, 3, 4, 5, 6, 7, 8)`) and empty state fallbacks in `R/mod_browser.R`.
  - Added defensive validation in `query_phage_catalog()` (`R/db_io.R`) against `NULL`/`NA` filter parameters.
  - Removed top summary KPI cards from the browser page per user request.
  - Resolved dropdown clipping by setting `options = list(dropdownParent = "body")` and enforcing `overflow: visible !important;` on cards and layout grids.
* **Roadmap & Architecture Definition:**
  - Integrated future roadmap for dedicated Protein Inspector page (multi-source comparison across Pharokka/Phold/Phynteny, structure, safety flags).
  - Outlined in-app NCBI BLAST curation workflow (saving chosen BLAST hits as canonical annotations).
  - Defined hierarchical GenBank (.gbk) export engine prioritizing curated BLAST annotations over automated calls.
* **Verification:**
  - All 62 unit tests passing in `testthat::test_local()`. App actively verified on `http://127.0.0.1:3838`.

## Blockers / Failing Checks
* None. All 62 tests passing cleanly.

## Next Concrete Action
* Design and scaffold the Protein Inspector view module, supporting multi-app annotation comparisons, structure rendering, and in-app NCBI BLAST query integration.

## Modified Files
* `DESIGN.md`
* `DESCRIPTION`
* `NAMESPACE`
* `app.R`
* `.gitignore`
* `R/db_io.R`
* `R/viz_gosling.R`
* `R/mod_browser.R`
* `R/mod_genome_viz.R`
* `inst/app/ui.R`
* `inst/app/www/custom.css`
* `tests/testthat/test-viz_gosling.R`
* `.synapse/active-roadmap.md`
* `.synapse/handoff.md`
* `.synapse/state.json`
