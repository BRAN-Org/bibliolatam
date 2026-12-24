# CRAN Submission Comments

## Package: bibliolatam 1.1.0

## Release Summary

This is a minor feature and compatibility update to `bibliolatam` (`1.0.0 -> 1.1.0`):

1. **New data sources & SPELL v2 API**:
   - Added Dialnet (`download_dialnet()`, `read_dialnet()`) and TESEO (`download_teseo()`, `read_teseo()`) via OpenAlex and local RIS/BibTeX/CSV/HTML parsers.
   - Added `download_spell()` querying Crossref with a curated ISSN catalog (`inst/extdata/spell_issns.csv`), plus academic degree filtering in `download_bdtd()`.
2. **Structured query engine & exporters**:
   - Added `build_bibliolatam_query()`, `expand_query_multilingual()`, `read_bibliolatam()`, `export_ris()`, `export_bibtex()`, `export_prisma_report()`, and `bibliolatam_last_run()`.
   - Escaped LaTeX special characters (`&`, `%`, `_`) in `export_bibtex()` text fields and ensured POSIX trailing newline in `export_prisma_report()` JSON output.
3. **Redesigned standalone Shiny workbench (`run_app()`)**:
   - Externalized modular CSS/JS assets under `inst/app/www/` via `htmltools::htmlDependency()`, split sidebar/inspector modules, added Simple vs. Advanced search modes, PRISMA 3-state screening, local sessions (redirected to `tempdir()` during `TESTTHAT` and `R CMD check`), and portable `.rds` snapshots.
4. **CRAN policy & `bibliometrix` compatibility fixes**:
   - Fixed mixed-case Latin American affiliation extraction in `as_bibliometrix()` (`AU_UN`, `AU1_UN`, `AU_CO`, `AU1_CO`) so `bibliometrix::biblioAnalysis()` runs cleanly without `Affiliation_frac$Frequency` errors.
   - Restored explicit `\value{}` documentation in `man/as_bibliometrix.Rd` (all exported function `.Rd` files include `\value{}`).
   - Replaced hardcoded package user-agent strings with dynamic `utils::packageVersion("bibliolatam")`.

### Rationale for `\donttest{}`

`\donttest{}` is used exclusively in the 9 functions that query remote public REST APIs over HTTP:
- `download_scielo_search()` (Crossref REST API)
- `download_scielo_jats()` (SciELO XML endpoint)
- `download_spell()` (Crossref REST API with curated ISSNs)
- `download_dialnet()` (OpenAlex REST API)
- `download_teseo()` (OpenAlex REST API)
- `download_bdtd()` (IBICT VuFind API)
- `download_oasisbr()` (IBICT VuFind API)
- `download_lareferencia()` (LA Referencia VuFind API)
- `omnisearch_bibliolatam()` (Federated multi-source queries across the endpoints above)

All local parsers, query builders, exporters, diagnostics, and merge routines execute unconditionally against bundled fixtures in `inst/extdata/` and temporary directories.

---

## Test Environments
- Ubuntu 24.04 LTS (x86_64-pc-linux-gnu), R-release & R-devel (Docker & GitHub Actions)
- Windows (x86_64-w64-mingw32), R-release (GitHub Actions)
- macOS (aarch64-apple-darwin), R-release (GitHub Actions)

## R CMD check Results
Status: 0 ERRORS | 0 WARNINGS | 0 NOTES

## Downstream Dependencies
There are currently no reverse dependencies.
