# CRAN Submission Comments

## Package: bibliolatam 1.1.1

## Release Summary

This submission updates `bibliolatam` on CRAN from `1.0.0` to `1.1.1` (`1.1.0` was an intermediate GitHub/Zenodo release immediately superseded by `1.1.1` before CRAN submission).

### Major Additions Since CRAN 1.0.0
- Added live search connectors for Dialnet and TESEO (via OpenAlex) and Oasisbr (via IBICT VuFind API), alongside structured boolean query compilation (`build_bibliolatam_query()`), optional cross-lingual PT/ES/EN expansion, and unified `omnisearch_bibliolatam()` retrieval.
- Added harmonized exports (`export_bibtex()`, `export_ris()`, `export_prisma_report()`, `export_vosviewer_thesaurus()`) and modular Shiny workbench (`run_app()`) with PRISMA screening and local session persistence.
- Added `bibliolatam_last_run()` diagnostic inspector for inspecting the last execution trace with API keys redacted.

### Hardening & Fixes in 1.1.1
1. **Deterministic cross-OS encoding & multilingual support**:
   - Promoted `bl_strip_accents_ascii()` (with `preserve_case` option) to `R/utils_sources.R` and replaced all remaining `iconv(..., to = "ASCII//TRANSLIT")` and `from = ""` calls across readers, query engine, and UI modules.
   - Added strict UTF-8 validation (`bl_is_valid_utf8_file()`, `bl_read_lines_utf8()`, `bl_read_csv_utf8()`) prior to any Latin-1 fallback to prevent silent corruption of multibyte UTF-8 files.
   - Preserved Unicode word tokens for non-Latin scripts in `normalize_title_str()` and guarded `detect_pt_es_lang()` against Catalan/Galician false positives.
2. **Language inference & filtering fix (Issue #50)**:
   - Removed hardcoded `"PORTUGUESE"` / `"SPANISH"` fallbacks in `parse_crossref_scielo_items()`, `parse_vufind_records()`, and `parse_openalex_works()`. Added `bl_infer_language_label()` with primary-title resolution for bilingual records and `NA_character_` on ambiguous text.
   - Added optional `languages` parameter to `download_dialnet()` and `download_teseo()` for native OpenAlex `language:` pushdown.
3. **HTTP resilience & OpenAlex cursor pagination**:
   - Unified `query_vufind_api()` and `download_scielo_search()` on `bl_http_get_text()` with exponential backoff retries and `HTTP 429` / `Retry-After` handling via `curl`.
   - Upgraded `query_openalex_works()` from `page=` to cursor-based pagination (`cursor=*` -> `meta$next_cursor`).
4. **Release notes modal, usability feedback & documentation**:
   - Added trilingual Release Notes & Usability Feedback modal (`R/release_notes.R`) and updated `About` tab (`R/shiny_info.R`) with source transparency notes.
   - Synchronized `README.md`, `README.pt-BR.md`, `README.es.md`, `NEWS.md`, `CHANGELOG.md`, `CITATION.cff`, and `.zenodo.json` for `1.1.1`.

### CRAN Policy Compliance
- **R version dependency**: Added `Depends: R (>= 4.0.0)` for `tools::R_user_dir()`.
- **Filesystem & cache isolation**: Saved sessions and diagnostic logs use `tools::R_user_dir("bibliolatam", which = "data"|"cache")` only in interactive sessions, with automatic pruning (`max_keep = 20`) for saved sessions, and fall back to `tempdir()` in all non-interactive sessions (without checking `_R_CHECK_*` environment variables).
- **Clipboard access**: `bibliolatam_last_run()` defaults to `copy = FALSE`, never touches the clipboard outside interactive sessions, and no longer passes `allow_non_interactive = TRUE` to `clipr::write_clip()`.
- **URL hygiene**: Replaced `/issues/new` (which redirects to GitHub login) with `/issues` across documentation and `bibliolatam_last_run()`.

### Rationale for `\donttest{}`

`\donttest{}` is used exclusively in the 9 functions that query remote public REST APIs over HTTP, each wrapped in `tryCatch()` with `timeout = 4` so `--run-donttest` executes cleanly and quickly:
- `download_scielo_search()` (Crossref REST API)
- `download_scielo_jats()` (SciELO XML endpoint)
- `download_spell()` (Crossref REST API with curated ISSNs)
- `download_dialnet()` (OpenAlex REST API)
- `download_teseo()` (OpenAlex REST API)
- `download_bdtd()` (IBICT VuFind API)
- `download_oasisbr()` (IBICT VuFind API)
- `download_lareferencia()` (LA Referencia VuFind API)
- `omnisearch_bibliolatam()` (Federated query restricted to `c("scielo", "bdtd")` with `timeout = 4`)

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
