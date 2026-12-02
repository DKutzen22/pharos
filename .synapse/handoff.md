# Session Handoff State

## Active Repo & Branch
* **Repo:** `pharos` (`main`, tag `v1.3.0`)
* **Branch:** `main`
* **Last Updated:** 2026-12-01 18:41

## Current Objective
* Resolve the 4 failing `testthat` tests and upgrade the Comparative Genomics & Phage Therapy page (`R/mod_comparative.R`, `R/viz_comparative.R`), keeping `shiny.gosling` as the sole genome browser.

## Completed This Session
* Confirmed `pharos` uses `shiny.gosling` exclusively (`R/viz_gosling.R`, `R/mod_genome_viz.R`, `R/mod_browser.R`) and removed stale `JBrowseR` references from `.synapse/handoff.md`.
* Audited `R/mod_comparative.R` and `R/viz_comparative.R` and scoped all Comparative Genomics upgrades into `.synapse/active-roadmap.md` (synteny ribbons/anchoring/safety overlay, clustered PHROG & Jaccard/ANI + therapy safety heatmaps, companion `DT` table + dynamic sizing, and SVG/PDF/PNG/CSV exports).
* Identified a test mismatch in `tests/testthat/test-alternative_starts.R:414` (`"TTTGGAGGAGAAAAAAA"` matches `GGAGG` Bin 24 before `AGGAG` Bin 22).

## Blockers / Failing Checks
* 4 `testthat` tests reported failing (`Rscript` is not on sandbox `PATH`; run `testthat::test_local()` locally to capture full failure list).
* `LICENSE` is deleted in git working tree (`D LICENSE`).

## Next Concrete Action
* Run `testthat::test_local()` locally to capture and fix all 4 failing tests (including `test-alternative_starts.R:414`), restore `LICENSE` if needed, then implement the Comparative Genomics upgrades in `R/mod_comparative.R` and `R/viz_comparative.R`.

## Modified Files
* `pharos/`: `.synapse/handoff.md`, `.synapse/active-roadmap.md`
