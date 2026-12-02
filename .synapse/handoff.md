# Session Handoff State

## Active Repo & Branch
* **Repo:** `pharos` (plus `phantom` workflow updates)
* **Branch:** `main`
* **Last Updated:** 2026-12-01 11:44

## Current Objective
* Upgraded RBS/genome storage & Annotation History, removed GeneMarkS from PHANTOM while adding all Pharokka gene callers, and scoped the Comparative Genomics & Phage Therapy redesign (`PhageR` notes), keeping `shiny.gosling` as the genome browser.

## Completed This Session
* **Annotation History & App Lifecycle**: Added `#<history_id>` column and `Date / Time` header in `mod_browser.R`, timestamped rewind notes in `db_io.R`, and changed `server.R` auto-stop delay from 3s to 10s.
* **3D Structure Viewer**: Generalized title/subtitle, removed Dark Canvas toggle, widened explanatory method selector, and added reactive `build_structure_external_link()` (RCSB sequence search, AlphaFold entry, ESMFold).
* **Genome Storage, Prodigal RBS & Alt Starts**: Added `phages.genome_seq` (`schema.sql`, `db_schema.R`, `ingest_gbk.R`, `ingest_phantom.R`, `db_io.R`, `seq_utils.R`), implemented Prodigal's 28-bin RBS table + Non-SD A-rich fallback in `find_rbs_motif()`, fixed Case B `rbs_start`/`rbs_end`, flipped `offset_bp` (+ = add, - = remove), and sorted isoforms longest-to-shortest.
* **Gene Callers & GeneMarkS Cleanup**: Hid GeneMarkS UI when no predictions exist (`mod_genome_viz.R`, `mod_browser.R`), removed `genemarks` rule/config/tests from `phantom/`, and added all 5 Pharokka callers (`phanotate`, `prodigal`, `prodigal-gv`, `pyrodigal-rv`, `genbank`) in `mod_ingest.R`, `config_schema.py`, and `annotation.smk`.
* **UI & bslib Fixes**: Wrapped `tagList` / `withSpinner` children in `div`/`span` (`ui.R`, `mod_browser.R`, `mod_genome_viz.R`, `mod_comparative.R`) and kept `shiny.gosling` (`viz_gosling.R`).

## Blockers / Failing Checks
* `Rscript` and `pytest` are not in the sandbox `PATH`; run `devtools::document()`, `testthat::test_local()`, and `pytest` locally.
* Verify whether the startup `bindFillRole()` warning persists in `shiny::runApp("inst/app")` and trace with `withCallingHandlers(...)` if needed.

## Next Concrete Action
* Build out the **Comparative Genomics & Phage Therapy** page (`R/mod_comparative.R`, `R/viz_comparative.R`) based on the `PhageR` notes: `gggenomes` synteny (PHROG colors + safety flag overlay), `ComplexHeatmap` ANI/Mash distance & therapeutic safety matrix (CheckV, BACPHLIP, integrase, CARD, VFDB, DefenseFinder), `ggtree` phylogeny, `ggmsa` marker/RBP alignment, and configurable vector (SVG/PDF) + raster (300/600 DPI PNG) exports for papers/posters.

## Modified Files
* `pharos/`: `DESCRIPTION`, `NAMESPACE`, `R/db_io.R`, `R/db_schema.R`, `R/ingest_gbk.R`, `R/ingest_phantom.R`, `R/mod_browser.R`, `R/mod_comparative.R`, `R/mod_genome_viz.R`, `R/mod_ingest.R`, `R/seq_utils.R`, `R/structure_resolver.R`, `R/viz_gosling.R`, `inst/app/server.R`, `inst/app/ui.R`, `inst/app/www/pharos.css`, `inst/extdata/schema.sql`, `tests/testthat/test-alternative_starts.R`, `tests/testthat/test-curation.R`
* `phantom/`: `UI/cli.py`, `workflow/Snakefile`, `workflow/config.yaml`, `workflow/config_schema.py`, `workflow/rules/annotation.smk`, `tests/test_integration_workflow.py`, `tests/test_unit_cli.py`, `tests/test_unit_config_schema.py`
