# Session Handoff State

## Active Repo & Branch
* **Repo:** `pharos`
* **Branch:** `main`
* **Last Updated:** 2026-11-30 20:08

## Current Objective
* Implemented all queued Feature Inspection, PHANTOM merge/enrich re-ingestion, Annotation History, Custom Genes, Host metadata, and 3D Structure Viewer upgrades.

## Completed This Session
* CI & Docs: Fixed `R-CMD-check.yaml` (`biocViews:` + `Remotes: Appsilon/shiny.gosling` in `DESCRIPTION`, `release` only per OS), streamlined `README.md`, fixed `mod_comparative.R` reactive mismatch, and removed `white-space: pre-wrap;` in `custom.css`.
* BLAST & Import: Switched `blastp` default to ClusteredNR (`nr_cluster_seq`), enabled Megablast for `blastn`, enforced QBlast rate limits (`poll_interval = 15`, `TOOL`/`EMAIL`/`User-Agent`), stripped `[Species]` on curation, and added `assign_primary_annotations()` to `ingest_phantom.R`.
* Flags, History, Metadata, Custom Genes & Host: Added `annotation_history` & `phages.host` (`schema.sql`, `db_schema.R`), `db_merge_phantom_phage()`, `query_annotation_history()`, `rewind_annotation_history()`, `update_phage_metadata()`, `insert_custom_gene()` (`db_io.R`, `blast_curation.R`), `/host` + `/lab_host` GenBank/NCBI inference (`ingest_gbk.R`), and wired `mod_browser.R`, `mod_ingest.R`, and `server.R` (conditional `Flags` tab, `Flags` columns, enriched consensus cards, `History` tab, `Run PHANTOM` button, `Edit Metadata`/`Edit Host`, custom gene modal).
* 3D Structure Viewer: Added Phold hit ID lookup, `preferred_source` (`auto`/`pdb`/`esmfold`), `compute_pdb_mean_plddt()`, `>400 aa` ESMFold skip notice, `.pdb`/`.cif` download, `addResourcePath()` serving, `action-button` Reload/Retry fixes, and light-theme dialog contrast + Light/Dark Mol* `bgColor` toggle.

## Blockers / Failing Checks
* `Rscript` is not installed in this sandbox environment, so `devtools::document()` and `testthat::test_local()` must be run locally or via GitHub Actions CI.

## Next Concrete Action
* Run `devtools::document()` and `testthat::test_local()`, untrack `inst/extdata/pharos.sqlite` (`git rm --cached inst/extdata/pharos.sqlite` + `.gitignore`), and verify the new UI flows in `shiny::runApp()`.

## Modified Files
* `.github/workflows/R-CMD-check.yaml`
* `.synapse/active-roadmap.md`
* `.synapse/handoff.md`
* `DESCRIPTION`
* `NAMESPACE`
* `R/blast_curation.R`
* `R/db_io.R`
* `R/db_schema.R`
* `R/ingest_gbk.R`
* `R/ingest_phantom.R`
* `R/mod_browser.R`
* `R/mod_comparative.R`
* `R/mod_ingest.R`
* `R/structure_resolver.R`
* `README.md`
* `inst/app/server.R`
* `inst/app/www/custom.css`
* `inst/extdata/schema.sql`
* `man/run_ncbi_blast.Rd`
* `tests/testthat/test-curation.R`
* `tests/testthat/test-ingest.R`
* `tests/testthat/test-structure_resolver.R`
