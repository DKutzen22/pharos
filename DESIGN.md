# Pharos Design System: "Fresnel Optics" Precision Genome Workbench (`DESIGN.md`)

## 1. Architectural Philosophy
Pharos is a precision bioinformatics IDE and genomic exploration workbench for bacteriophage biology and the **PHANTOM** automated annotation pipeline.

Departing from generic administrative dashboards (characterized by floating cards, oversized border radii, and heavy drop shadows), Pharos adopts a **locked-viewport (`100vh`) split-pane workbench** architecture inspired by Benchling, Geneious, and Linear.

### Visual Identity: "Fresnel Optics"
The design language incorporates the optical precision of lighthouse lenses (Fresnel optics):
* **Cool Alabaster Surfaces:** Pure white tracks flanked by subtle slate borders.
* **Optical Cyan Accent (`#0284C7`):** Guiding the eye to active genomic coordinates and selections.
* **Beacon Amber (`#D97706`):** Pinpointing highlighted locus tags, alternative start codons, and safety alerts.
* **Tabular Alignment:** Monospace numbers (`JetBrains Mono`) aligned strictly in tabular format for base pair coordinates, E-values, and GC percentages.

---

## 2. Core Design Tokens

### 2.1 Color Palette
| Token | CSS Variable | Value | Purpose |
| :--- | :--- | :--- | :--- |
| **Canvas Background** | `--bg-canvas` | `#F8FAFC` | App-wide background |
| **Surface** | `--bg-surface` | `#FFFFFF` | Genome tracks, cards, and inspector panels |
| **Subtle Fill** | `--bg-subtle` | `#F1F5F9` | Toolbars, table headers, hover highlights |
| **Hairline Border** | `--border-hairline` | `#E2E8F0` | `1px solid` flush panel dividers (zero drop shadow) |
| **Deep Maritime Slate** | `--text-primary` | `#0F172A` | Primary text and headers |
| **Muted Steel** | `--text-secondary` | `#475569` | Metadata, coordinates, descriptions |
| **Optical Cyan** | `--accent-primary` | `#0284C7` | Primary buttons, active tabs, selected tracks |
| **Beacon Amber** | `--accent-beacon` | `#D97706` | Selected locus tag beacon, RBS motifs, start codon alerts |

### 2.2 Curated Phage Functional Category Colors
| PHROG Functional Class | Hex Token | Visual Role |
| :--- | :--- | :--- |
| **Structural / Virion** | `#2563EB` | Head, tail, neck, connector, baseplate |
| **DNA / Replication** | `#0D9488` | Polymerases, helicases, primases, ligases |
| **Lysis** | `#D97706` | Endolysins, holins, spanins |
| **Lysogeny / Integration** | `#7C3AED` | Integrases, excisionases, repressors |
| **Transcription Regulation** | `#4F46E5` | Promoters, antiterminators, sigma factors |
| **Moron / Auxiliary Metabolic (AMG)** | `#16A34A` | Host takeover, virulence, auxiliary genes |
| **Hypothetical / Unknown** | `#94A3B8` | Uncharacterized open reading frames |

---

## 3. Structural Layout: Locked Split-Pane Workbench
1. **Top Command Bar (`44px` height):**
   - Minimalist inline SVG Fresnel lighthouse logo.
   - Tight-tracked `PHAROS` wordmark with version/db indicator badge.
   - Mode switcher tabs (*Genome Browser*, *Genome Visualizer*, *Comparative Hub*, *Pipeline & Ingestion*, *Batch Export*).
2. **Left Collapsible Rail (`280px` width):**
   - Phage selection, rapid metadata badges, and comparison queue.
   - Micro uppercase tracked section labels (`11px`).
3. **Center Genome Canvas:**
   - Docked **View Toolbar (`36px`)** for zoom, coordinate scrubbing, and strand toggles.
   - High-performance `shiny.gosling` GPU genomic tracks with wrap-around circular normalization.
4. **Contextual Right Inspector Drawer (`340px` width):**
   - Multi-tool annotation consensus (Pharokka vs. Phold vs. Phynteny).
   - Alternative Start Codons & Shine-Dalgarno RBS scanner.
   - In-app NCBI BLAST runner and one-click curation engine.
   - 3D Mol* biomolecular viewer hook.

---

## 4. Component Rules
- **No Heavy Drop Shadows:** Use flush `1px solid var(--border-hairline)` borders instead of floating shadows.
- **Dense Scientific Controls:** Inputs (`selectInput`, `textInput`, `numericInput`) and buttons are compact (`30px` height, `12px`–`12.5px` font size).
- **Tabular Figures:** All biological numbers (bp, aa, E-value, % GC) must use `.tabular-nums` or `font-monospace`.
