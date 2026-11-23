# Pharos Design System & UI/UX Architecture Specification (`DESIGN.md`)

## 1. Overview & Architectural Philosophy
Pharos is the interactive genomic exploration and comparative analysis dashboard for the **PHANTOM** phage annotation pipeline. This document establishes the immutable design tokens, layout rules, and architectural standards for the application.

All future Shiny UI modules, custom HTML components, visualizations, and CSS rules **must strictly adhere** to the tokens and guidelines defined here. Hardcoded hex colors, ad-hoc inline styling, and unconstrained floating elements are strictly prohibited across the codebase.

---

## 2. Immutable Design Tokens

### 2.1 Color Palette
Pharos uses a refined, modern SaaS palette based on the Tailwind Slate neutral scale with a high-contrast primary blue accent and clear semantic states.

#### Neutral Canvas & Slate Scale
| Token | CSS Variable | Hex Code | Usage |
|---|---|---|---|
| `slate-50` | `--bg-app` | `#f8fafc` | Primary application canvas background |
| `slate-100` | `--surface-hover` | `#f1f5f9` | Row hover highlights, subtle card backgrounds |
| `slate-200` | `--border-subtle` | `#e2e8f0` | Standard card, input, and container borders |
| `slate-300` | `--border-strong` | `#cbd5e1` | Input borders, slider tracks, active dividers |
| `slate-400` | `--text-subtle` | `#94a3b8` | Placeholder text, micro-labels, disabled text |
| `slate-500` | `--text-muted` | `#64748b` | Secondary labels, descriptions, metadata |
| `slate-700` | `--text-body` | `#334155` | Secondary body text, table secondary headers |
| `slate-900` | `--text-main` | `#0f172a` | Primary headings, prominent values, active titles |

#### Brand & Semantic Accents
| Role | CSS Variable | Hex Code | Light Surface / Pill BG | Usage |
|---|---|---|---|---|
| **Primary** | `--primary` | `#2563eb` | `#eff6ff` (border `#bfdbfe`) | Action buttons, active navigation, key highlights |
| **Primary Hover** | `--primary-hover` | `#1d4ed8` | — | Hover/focus states on primary controls |
| **Success** | `--success` | `#10b981` | `#ecfdf5` (border `#a7f3d0`) | Successful ingestions, healthy status beacons |
| **Warning** | `--warning` | `#f59e0b` | `#fffbeb` (border `#fde68a`) | Moderate alerts, warnings, intermediate triage |
| **Danger** | `--danger` | `#ef4444` | `#fef2f2` (border `#fecaca`) | Safety flags (AMR, virulence, toxins), error alerts |
| **Info** | `--info` | `#0284c7` | `#f0f9ff` (border `#bae6fd`) | Informational badges, metric counters |

#### PHROG Functional Category Palette
To ensure visual harmony and high readability across both static and dynamic (Gosling) tracks, functional gene categories are mapped to standardized tokens:

| PHROG Category | Hex Token | CSS Badge Class |
|---|---|---|
| `connector` | `#2563eb` | `.badge-connector` |
| `DNA, RNA and nucleotide metabolism` | `#0284c7` | `.badge-metabolism` |
| `head and packaging` | `#ea580c` | `.badge-head-packaging` |
| `integration and excision` | `#d97706` | `.badge-integration` |
| `lysis` | `#059669` | `.badge-lysis` |
| `moron, auxiliary metabolic gene and host takeover`| `#16a34a` | `.badge-moron` |
| `other` | `#dc2626` | `.badge-other` |
| `tail` | `#db2777` | `.badge-tail` |
| `transcription regulation` | `#7c3aed` | `.badge-regulation` |
| `unknown function` | `#64748b` | `.badge-unknown` |

---

### 2.2 Typography & Scale
Typography must project clarity, precision, and high biological data density without visual clutter.

* **Primary Font Stack:** `'Inter', -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif`
* **Monospace Font Stack:** `'JetBrains Mono', ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace`
* **Font Smoothing:** Enforce `-webkit-font-smoothing: antialiased; -moz-osx-font-smoothing: grayscale;`
* **Tracking & Line-Height:**
  - Body: `line-height: 1.5; letter-spacing: -0.011em; font-weight: 400;`
  - Headings (H1–H6): `font-weight: 600; letter-spacing: -0.025em; line-height: 1.25;`
  - Micro-Labels / KPI Titles: `font-size: 0.75rem; font-weight: 600; text-transform: uppercase; letter-spacing: 0.05em;`
  - Monospace Identifiers: `font-weight: 500; font-size: 0.8125rem;`

---

### 2.3 Spatial Grid & Layout Architecture
All layout measurements must follow a strict **4px/8px incremental grid**:

* **4px (`0.25rem`):** Micro-spacing between icon and badge label, badge padding.
* **8px (`0.5rem`):** Standard control padding, button padding, gap between related inline items.
* **12px (`0.75rem`):** Form field vertical padding, small card gap.
* **16px (`1.0rem`):** Standard component padding, gutter margins.
* **20px (`1.25rem`):** Card body padding, section margins.
* **24px (`1.5rem`):** Primary card margin-bottom, layout column gutters.
* **32px (`2.0rem`):** Major page section separators.

#### Constrained Responsive Shell
All view panels must be wrapped inside a centered, constrained layout container:
* Max Width: `1440px`
* Centered Margins: `margin: 0 auto;`
* Horizontal Padding: `1.5rem` (desktop), `0.75rem` (mobile).

---

### 2.4 Surfaces, Borders & Elevation

* **Card Surfaces:**
  - Background: `#ffffff`
  - Border: `1px solid var(--border-subtle)` (`#e2e8f0`)
  - Border Radius: `0.75rem` (12px / `rounded-xl`)
  - Subtle Ambient Shadow: `0 1px 3px 0 rgba(15, 23, 42, 0.06), 0 1px 2px -1px rgba(15, 23, 42, 0.06)`
* **Hover State Elevation:**
  - Border transition: `border-color 0.2s ease, box-shadow 0.2s ease`
  - Hover Shadow: `0 4px 6px -1px rgba(15, 23, 42, 0.08), 0 2px 4px -2px rgba(15, 23, 42, 0.05)`
  - Hover Border: `#cbd5e1`
* **Interactive Controls (Buttons, Inputs, Selects):**
  - Radius: `0.5rem` (8px / `rounded-lg`)
  - Focus Ring: `box-shadow: 0 0 0 3px rgba(37, 99, 235, 0.25); outline: none;`
  - Micro-Interaction: `transition: all 0.15s cubic-bezier(0.4, 0, 0.2, 1);`

---

## 3. High-Performance Genomic Visualizer Specification (`shiny.gosling`)

### 3.1 Architectural Role
The genomic visualizer in `mod_genome_viz.R` provides high-resolution linear and comparative tracks driven by Gosling.js via `shiny.gosling`:

1. **Multi-Track Stacking:**
   - **Feature Track:** Gene arrows colored by PHROG functional category with forward/reverse orientation.
   - **Safety Annotation Track:** Highlighting AMR (CARD), virulence factors (VFDB), and antiviral defense systems.
   - **GC Dynamics Tracks:** Sliding-window GC percentage and GC skew.
2. **Interactive Synchronization:** Native Gosling zoom, pan, and tooltip synchronization across all stacked tracks.
3. **Resilience & Fallback:** A dual-engine design where `shiny.gosling` renders high-performance interactive tracks when available, paired with clean CRAN-native fallbacks.

### 3.2 Circular Genome Wrap-Around Handling
Phage genomes are circular DNA molecules. Features overlapping the origin (e.g. `start = 48500`, `end = 350` on a 49,000 bp genome) pose display challenges on linear coordinate systems:

* **Split-Segment Standard:** Origin-spanning features are split into two complementary segments:
  - Part A: `[start_pos, length_bp]`
  - Part B: `[1, end_pos]`
  - Both parts share the same `locus_tag`, `gene_symbol`, and `product`, but are flagged with `is_partial = 1` and explicit `segment_part` markers (`A` and `B`).
* **Virtual Coordinate Option:** For continuous visualization, Gosling tracks can map Part B coordinates to `[length_bp + 1, length_bp + end_pos]`.

---

## 4. Strict Compliance Mandates

1. **No Arbitrary Hex Values:** Hardcoded inline hex values (e.g. `style="background: #1f77b4"`) are strictly forbidden in UI functions. All colors must reference CSS custom properties (`var(--primary)`, `var(--text-muted)`) or semantic classes (`.badge-soft-primary`, `.badge-phrog`).
2. **Relative Paths via `here::here()`:** All filesystem paths for databases, assets, schemas, and test fixtures must resolve portably using `here::here()`.
3. **Layer Separation:**
   - Database operations remain strictly within `R/db_io.R` and `R/db_schema.R`.
   - Data transformation (e.g. Gosling track JSON generation) remains pure and functional in `R/viz_gosling.R`.
   - Presentation logic lives exclusively in `R/mod_*.R`.
