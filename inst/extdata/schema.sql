-- ============================================================================
-- Canonical Pharos Relational SQLite Schema
-- Optimized for R Shiny + PHANTOM Phage Annotation Workflow
-- ============================================================================

PRAGMA foreign_keys = ON;

-- ----------------------------------------------------------------------------
-- 1. Pipeline Runs: Provenance for PHANTOM Snakemake pipeline executions
-- ----------------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS phantom_runs (
    run_id              TEXT PRIMARY KEY,                     -- UUID or timestamp
    run_name            TEXT NOT NULL,                        -- Label (e.g. 'batch_2026_isolate_run')
    run_date            TEXT NOT NULL DEFAULT (datetime('now')),
    pipeline_version    TEXT NOT NULL DEFAULT '1.0.0',
    snakemake_dir       TEXT,                                 -- Relative path to run dir
    pharokka_version    TEXT,
    phold_version       TEXT,
    phynteny_version    TEXT,
    safety_db_version   TEXT,
    notes               TEXT
);

-- ----------------------------------------------------------------------------
-- 2. Phages: Phage metadata, assembly metrics, and provenance
-- ----------------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS phages (
    phage_id            TEXT PRIMARY KEY,                     -- Contig / isolate ID
    run_id              TEXT,                                 -- Optional FK to phantom_runs
    accession           TEXT,                                 -- INSDC / GenBank accession if present
    organism            TEXT NOT NULL DEFAULT 'Bacteriophage',
    host                TEXT,                                 -- Bacterial host genus/species
    length_bp           INTEGER NOT NULL CHECK(length_bp > 0),
    gc_content          REAL NOT NULL CHECK(gc_content >= 0.0 AND gc_content <= 1.0),
    topology            TEXT NOT NULL DEFAULT 'unknown' CHECK(topology IN ('linear', 'circular', 'unknown')),
    source_type         TEXT NOT NULL CHECK(source_type IN ('phantom', 'genbank', 'ncbi_entrez')),
    source_file         TEXT,
    genome_seq          TEXT,                                 -- Full contig/genome nucleotide sequence
    checkv_quality      TEXT,                                 -- CheckV quality assessment
    checkv_completeness REAL,                                 -- CheckV estimated completeness (0-100)
    kmer_freq           REAL,                                 -- CheckV kmer frequency
    notes               TEXT,                                 -- Optional notes or metadata JSON
    created_at          TEXT NOT NULL DEFAULT (datetime('now')),
    FOREIGN KEY (run_id) REFERENCES phantom_runs(run_id) ON DELETE SET NULL
);

CREATE INDEX IF NOT EXISTS idx_phages_accession ON phages(accession);
CREATE INDEX IF NOT EXISTS idx_phages_run ON phages(run_id);

-- ----------------------------------------------------------------------------
-- 3. Features: Structural genomic elements (CDS, tRNA, tmRNA, repeat_regions)
-- ----------------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS features (
    feature_id          INTEGER PRIMARY KEY AUTOINCREMENT,
    phage_id            TEXT NOT NULL,
    locus_tag           TEXT NOT NULL,
    feature_type        TEXT NOT NULL CHECK(feature_type IN ('CDS', 'tRNA', 'tmRNA', 'CRISPR', 'repeat_region')),
    start_pos           INTEGER NOT NULL CHECK(start_pos >= 0),
    end_pos             INTEGER NOT NULL CHECK(end_pos > start_pos),
    strand              INTEGER NOT NULL CHECK(strand IN (1, -1)),
    is_partial          INTEGER NOT NULL DEFAULT 0 CHECK(is_partial IN (0, 1)), -- 1 if origin-split or truncated
    nt_seq              TEXT,
    aa_seq              TEXT,
    gene_symbol         TEXT,
    FOREIGN KEY (phage_id) REFERENCES phages(phage_id) ON DELETE CASCADE
);

CREATE INDEX IF NOT EXISTS idx_features_phage_id ON features(phage_id);
CREATE INDEX IF NOT EXISTS idx_features_locus_tag ON features(locus_tag);
CREATE INDEX IF NOT EXISTS idx_features_coords ON features(phage_id, start_pos, end_pos);
CREATE INDEX IF NOT EXISTS idx_features_type ON features(feature_type);

-- ----------------------------------------------------------------------------
-- 4. PHROG Categories Lookup Table
-- ----------------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS phrog_categories (
    category_id         INTEGER PRIMARY KEY AUTOINCREMENT,
    category_name       TEXT NOT NULL UNIQUE,
    color_hex           TEXT NOT NULL CHECK(length(color_hex) = 7 AND substr(color_hex, 1, 1) = '#'),
    description         TEXT
);

INSERT OR IGNORE INTO phrog_categories (category_id, category_name, color_hex, description) VALUES
(1,  'connector',                                      '#2563eb', 'Connector and head-to-tail interface proteins'),
(2,  'DNA, RNA and nucleotide metabolism',             '#0f766e', 'Replication, recombination, repair, and synthesis machinery'),
(3,  'head and packaging',                             '#1e40af', 'Capsid structural proteins and terminase packaging complex'),
(4,  'integration and excision',                       '#6d28d9', 'Integrases, excisionases, and site-specific recombinases'),
(5,  'lysis',                                          '#b45309', 'Endolysins, holins, spanins, and peptidoglycan hydrolases'),
(6,  'moron, auxiliary metabolic gene and host takeover','#15803d', 'AMGs, host immunity inhibitors, and toxin/antitoxin modules'),
(7,  'other',                                          '#b91c1c', 'Characterized phage proteins outside standard structural classes'),
(8,  'tail',                                           '#0284c7', 'Tail tube, fibers, baseplate, and receptor-binding proteins'),
(9,  'transcription regulation',                       '#4338ca', 'Sigma factors, repressors, antiterminators, and promoters'),
(10, 'unknown function',                               '#334155', 'Hypothetical proteins without verified functional assignment');

-- ----------------------------------------------------------------------------
-- 5. Annotations: Functional calls from Pharokka, Phold, Phynteny, or GenBank
-- ----------------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS annotations (
    annotation_id       INTEGER PRIMARY KEY AUTOINCREMENT,
    feature_id          INTEGER NOT NULL,
    tool_source         TEXT NOT NULL CHECK(tool_source IN ('pharokka', 'phold', 'phynteny', 'genbank', 'consensus', 'curated')),
    product             TEXT NOT NULL DEFAULT 'hypothetical protein',
    phrog_id            TEXT,
    phrog_category      TEXT,
    evalue              REAL,
    bitscore            REAL,
    confidence_score    REAL CHECK(confidence_score IS NULL OR (confidence_score >= 0.0 AND confidence_score <= 1.0)),
    is_primary          INTEGER NOT NULL DEFAULT 0 CHECK(is_primary IN (0, 1)),
    notes               TEXT,
    metrics_json        TEXT,
    FOREIGN KEY (feature_id) REFERENCES features(feature_id) ON DELETE CASCADE,
    FOREIGN KEY (phrog_category) REFERENCES phrog_categories(category_name) ON UPDATE CASCADE ON DELETE SET NULL
);

CREATE INDEX IF NOT EXISTS idx_annotations_feature ON annotations(feature_id);
CREATE INDEX IF NOT EXISTS idx_annotations_tool ON annotations(tool_source);
CREATE INDEX IF NOT EXISTS idx_annotations_phrog ON annotations(phrog_id);
CREATE INDEX IF NOT EXISTS idx_annotations_primary ON annotations(feature_id, is_primary);

-- ----------------------------------------------------------------------------
-- 6. Safety Flags: Therapeutic safety screening calls (AMR, toxins, virulence)
-- ----------------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS safety_flags (
    flag_id             INTEGER PRIMARY KEY AUTOINCREMENT,
    phage_id            TEXT NOT NULL,
    feature_id          INTEGER,
    flag_type           TEXT NOT NULL CHECK(flag_type IN ('toxin', 'amr', 'integrase', 'virulence', 'defense_system')),
    severity            TEXT NOT NULL CHECK(severity IN ('critical', 'warning', 'info')),
    gene_name           TEXT,
    database_source     TEXT NOT NULL,
    hit_accession       TEXT,
    identity_pct        REAL,
    coverage_pct        REAL,
    evalue              REAL,
    description         TEXT,
    FOREIGN KEY (phage_id) REFERENCES phages(phage_id) ON DELETE CASCADE,
    FOREIGN KEY (feature_id) REFERENCES features(feature_id) ON DELETE CASCADE
);

CREATE INDEX IF NOT EXISTS idx_safety_phage ON safety_flags(phage_id);
CREATE INDEX IF NOT EXISTS idx_safety_feature ON safety_flags(feature_id);
CREATE INDEX IF NOT EXISTS idx_safety_type ON safety_flags(flag_type, severity);

-- ----------------------------------------------------------------------------
-- 7. GC Tracks: Pre-computed sliding-window GC content and skew
-- ----------------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS gc_tracks (
    track_id            INTEGER PRIMARY KEY AUTOINCREMENT,
    phage_id            TEXT NOT NULL,
    window_start        INTEGER NOT NULL,
    window_end          INTEGER NOT NULL,
    gc_pct              REAL NOT NULL,
    gc_skew             REAL NOT NULL,
    FOREIGN KEY (phage_id) REFERENCES phages(phage_id) ON DELETE CASCADE
);

CREATE INDEX IF NOT EXISTS idx_gc_tracks_phage ON gc_tracks(phage_id, window_start);

-- ----------------------------------------------------------------------------
-- 8. Gene Predictions: Ab-initio gene caller predictions (GeneMarkS, etc.)
-- ----------------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS gene_predictions (
    prediction_id       INTEGER PRIMARY KEY AUTOINCREMENT,
    phage_id            TEXT NOT NULL,
    caller              TEXT NOT NULL CHECK(caller IN ('genemarks', 'genemarks2', 'prodigal', 'phanotate', 'glimmer')),
    start_pos           INTEGER NOT NULL CHECK(start_pos >= 0),
    end_pos             INTEGER NOT NULL CHECK(end_pos > start_pos),
    strand              INTEGER NOT NULL CHECK(strand IN (1, -1)),
    score               REAL,
    start_codon         TEXT,
    frame               INTEGER CHECK(frame IS NULL OR frame IN (0, 1, 2)),
    notes               TEXT,
    FOREIGN KEY (phage_id) REFERENCES phages(phage_id) ON DELETE CASCADE
);

CREATE INDEX IF NOT EXISTS idx_gene_predictions_phage ON gene_predictions(phage_id);
CREATE INDEX IF NOT EXISTS idx_gene_predictions_coords ON gene_predictions(phage_id, start_pos, end_pos);
CREATE INDEX IF NOT EXISTS idx_gene_predictions_caller ON gene_predictions(phage_id, caller);

-- ----------------------------------------------------------------------------
-- 9. Annotation History: Per-gene audit log & rewind snapshots
-- ----------------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS annotation_history (
    history_id          INTEGER PRIMARY KEY AUTOINCREMENT,
    feature_id          INTEGER NOT NULL,
    phage_id            TEXT NOT NULL,
    locus_tag           TEXT NOT NULL,
    action_type         TEXT NOT NULL CHECK(action_type IN ('initial', 'curated', 'alt_start', 'phantom_merge', 'custom_gene', 'rewind')),
    tool_source         TEXT NOT NULL,
    product             TEXT NOT NULL,
    phrog_id            TEXT,
    phrog_category      TEXT,
    evalue              REAL,
    bitscore            REAL,
    start_pos           INTEGER,
    end_pos             INTEGER,
    strand              INTEGER,
    notes               TEXT,
    created_at          DATETIME DEFAULT CURRENT_TIMESTAMP,
    FOREIGN KEY (feature_id) REFERENCES features(feature_id) ON DELETE CASCADE
);

CREATE INDEX IF NOT EXISTS idx_annot_history_feature ON annotation_history(feature_id, history_id DESC);
CREATE INDEX IF NOT EXISTS idx_annot_history_phage ON annotation_history(phage_id, locus_tag);

-- ----------------------------------------------------------------------------
-- 10. Alternative Starts & RBS: Precomputed per-feature start candidates
-- ----------------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS alternative_starts (
    alt_start_id        INTEGER PRIMARY KEY AUTOINCREMENT,
    feature_id          INTEGER NOT NULL,
    phage_id            TEXT NOT NULL,
    is_current          INTEGER NOT NULL DEFAULT 0 CHECK(is_current IN (0, 1)),
    codon               TEXT NOT NULL,
    pos                 INTEGER NOT NULL,
    offset_bp           INTEGER NOT NULL,
    protein_len         INTEGER NOT NULL,
    rbs_motif           TEXT,
    rbs_spacer          INTEGER,
    rbs_quality         TEXT,
    rbs_start           INTEGER,
    rbs_end             INTEGER,
    aa_seq              TEXT,
    FOREIGN KEY (feature_id) REFERENCES features(feature_id) ON DELETE CASCADE
);

CREATE INDEX IF NOT EXISTS idx_alt_starts_feature ON alternative_starts(feature_id, protein_len DESC);
CREATE INDEX IF NOT EXISTS idx_alt_starts_phage ON alternative_starts(phage_id, feature_id);

-- ----------------------------------------------------------------------------
-- 11. CDS Evidence & Curations: Raw multi-tool metrics for dynamic consensus
-- ----------------------------------------------------------------------------
CREATE TABLE IF NOT EXISTS cds_evidence (
    genome_id                TEXT NOT NULL,
    locus_tag                TEXT NOT NULL,
    contig                   TEXT,
    start                    INTEGER,
    end                      INTEGER,
    strand                   INTEGER,
    pk_annot                 TEXT,
    pk_category              TEXT,
    pk_phrog                 TEXT,
    pk_evalue                REAL,
    pk_pident                REAL,
    pk_qcov                  REAL,
    pk_card                  TEXT,
    pk_vfdb                  TEXT,
    pk_defensefinder         TEXT,
    pk_acr                   TEXT,
    ph_product               TEXT,
    ph_function              TEXT,
    ph_phrog                 TEXT,
    ph_annotation_confidence TEXT,
    ph_prostt5_conf          REAL,
    ph_evalue                REAL,
    ph_qcov                  REAL,
    ph_tcov                  REAL,
    py_function              TEXT,
    py_confidence            REAL,
    py_score                 REAL,
    PRIMARY KEY (genome_id, locus_tag),
    FOREIGN KEY (genome_id) REFERENCES phages(phage_id) ON DELETE CASCADE
);

CREATE TABLE IF NOT EXISTS cds_curations (
    genome_id        TEXT NOT NULL,
    locus_tag        TEXT NOT NULL,
    curated_product  TEXT NOT NULL,
    curated_category TEXT NOT NULL,
    curator_note     TEXT,
    updated_at       TEXT NOT NULL DEFAULT (datetime('now')),
    PRIMARY KEY (genome_id, locus_tag),
    FOREIGN KEY (genome_id) REFERENCES phages(phage_id) ON DELETE CASCADE
);
