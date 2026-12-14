---
title: Dynamic Consensus
description: Understand and tune Pharos's vectorized 9-state multi-tool consensus engine, presets, status chips, and manual curations.
sidebar:
  label: Dynamic Consensus
  order: 3
---

Instead of locking phage genomes to a single static annotation at import time, Pharos stores raw per-CDS evidence from **Pharokka**, **Phold**, and **Phynteny** in `cds_evidence` and resolves consensus annotations dynamically in memory via `resolve_cds_consensus()` (`R/consensus_engine.R`).

## 9-State Priority Cascade

When multiple annotation tools inspect the same gene, they can agree, disagree, or only one tool may find a match. `resolve_cds_consensus()` resolves this using a **9-state priority cascade**—an ordered 9-step rule list from highest priority (`1`, manual curations and safety flags) down to lowest (`9`, uncharacterized "dark matter"):

```mermaid
flowchart TD
    S1["1. MANUAL_CURATION (CURATED)"] --> S2["2. SAFETY_OVERRIDE (CRITICAL)"]
    S2 --> S3["3. CONCORDANT (HIGH)"]
    S3 --> S4["4. RESCUED_STRUCTURE (HIGH / MODERATE)"]
    S4 --> S5["5. SEQUENCE_ONLY (HIGH)"]
    S5 --> S6["6. CONFLICT (REVIEW)"]
    S6 --> S7["7. LOW_FOLD_SYNTENY (MODERATE)"]
    S7 --> S8["8. RESCUED_SYNTENY (MODERATE / LOW)"]
    S8 --> S9["9. DARK_MATTER (NONE)"]
```

| Priority | Status (`consensus_status`) | Tier (`consensus_tier`) | Condition & Resolution |
| :---: | :--- | :--- | :--- |
| **1** | `MANUAL_CURATION` | `CURATED` | Entry exists in `cds_curations` for `(genome_id, locus_tag)`. Overrides all automated calls. |
| **2** | `SAFETY_OVERRIDE` | `CRITICAL` | `enforce_safety_overrides = TRUE` and CDS has a CARD, VFDB, DefenseFinder, or Anti-CRISPR hit, or matches safety keywords (`integrase`, `excisionase`, `recombinase`, `transposase`, `repressor`, `toxin`). |
| **3** | `CONCORDANT` | `HIGH` | Pharokka valid (`pk_valid`), Phold strong (`ph_strong`), and `pk_category == ph_function`. Uses Pharokka product if `pk_pident >= pk_high_pident`, else Phold product. |
| **4** | `RESCUED_STRUCTURE` | `HIGH` / `MODERATE` | `!pk_valid` and `ph_strong`. Adopts Phold product, PHROG, and functional category (`HIGH` if Phold tier is `high`, `MODERATE` if `medium`). |
| **5** | `SEQUENCE_ONLY` | `HIGH` | `pk_valid` and `!ph_strong`. Adopts Pharokka product, PHROG, and category. |
| **6** | `CONFLICT` | `REVIEW` | `pk_valid` and `ph_strong`, but `pk_category != ph_function`. Uses Phynteny (`py_valid`) as a tie-breaker if `py_function == pk_category`; otherwise defaults to Phold and flags for review. |
| **7** | `LOW_FOLD_SYNTENY` | `MODERATE` | `allow_low_fold_synteny = TRUE`, `!pk_valid`, Phold tier is `low`, and `py_valid` with `ph_function == py_function`. |
| **8** | `RESCUED_SYNTENY` | `MODERATE` / `LOW` | `!pk_valid`, `!ph_strong`, and `py_valid`. Labels as `hypothetical protein (putative <py_function>)` (`MODERATE` if `py_confidence >= 0.90`, else `LOW`). |
| **9** | `DARK_MATTER` | `NONE` | No tool meets active thresholds. Falls back to `hypothetical protein` / `No_PHROG` / `unknown function`. |

Each CDS also receives an `evidence_mask` summarizing active signals (e.g., `SEQ+STR+SYN`, `SEQ+STR`, `STR`, or `NONE`).

## Presets & Threshold Controls

In **Phage Catalog → View Features Table**, the **Dynamic Multi-Tool Consensus** panel (`mod_consensus_controls_ui()`) provides three presets (`consensus_preset_config()`) and live sliders:

| Parameter | Balanced (Default) | Strict | Exploratory |
| :--- | :---: | :---: | :---: |
| `pk_max_evalue` (Pharokka E-value; smaller = stricter) | `1e-10` | `1e-15` | `1e-5` |
| `pk_min_qcov` (Pharokka Min qCov %; % of query protein aligned) | `70.0` | `85.0` | `50.0` |
| `pk_high_pident` (Pharokka High % ID) | `35.0` | `50.0` | `25.0` |
| `ph_allowed_tiers` (Phold Confidence) | `high`, `medium` | `high` | `high`, `medium` |
| `py_min_conf` (Phynteny Min Conf) | `0.80` | `0.92` | `0.65` |
| `allow_low_fold_synteny` | `TRUE` | `FALSE` | `TRUE` |
| `enforce_safety_overrides` | `TRUE` | `TRUE` | `TRUE` |

## Live Status Filter Chips

Below the sliders, Pharos renders live-counted filter chips that filter the Features table in real time:

- **All** — Every CDS in the isolate
- **Concordant** — `CONCORDANT`
- **Rescued** — `RESCUED_STRUCTURE`, `LOW_FOLD_SYNTENY`, and `RESCUED_SYNTENY`
- **Conflicts** — `CONFLICT` (sequence vs. structure disagreement)
- **Safety Flags** — `SAFETY_OVERRIDE`
- **Dark Matter** — `DARK_MATTER`

## Manual Curation & Persistence

To override any CDS call:

1. Open the feature in the **Protein Inspector** and select the **Dynamic Consensus** tab (`mod_cds_inspector_ui()`).
2. Inspect the side-by-side **Pharokka**, **Phold**, and **Phynteny** table (product, category, PHROG ID, E-value, `pident`, `qcov`, ProstT5 confidence, Phynteny score).
3. Enter a **Product**, select a **PHROG Category**, add an optional **Note**, and click **Save** (`save_cds_curation()`).
4. The curation is persisted in `cds_curations` and immediately promoted to state `1. MANUAL_CURATION`. Click **Reset** (`delete_cds_curation()`) at any time to revert to the automated cascade.
