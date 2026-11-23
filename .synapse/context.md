# Project Context & Architecture: Pharos

## Stack Overview
- **Core Languages & Tools:** R (R package), Shiny, SQLite, DBI, Rentrez
- **Package Manager:** APM (Agent Package Manager) / renv
- **Upstream Agent Framework:** Synapse (`dkutzen22/synapse`)

## Project Purpose
`pharos` is an R package and Shiny application designed to download phage GenBank records from NCBI, parse features and annotations, normalize them into relational SQLite schemas, and provide interactive filtering, search, and export capabilities.

## Active Schemas & Architecture
- **Canonical Schema:** Consult `apm_modules/dkutzen22/synapse/context/sqlite-phage-schema.sql` for canonical database tables (`phages`, `features`, `annotations`, `phrog_annotations`).
- **GenBank & PHROG Specifications:** Consult `apm_modules/dkutzen22/synapse/context/genbank-and-phrog-specs.md` for qualifier mapping and edge-case handling.
