# CRAN Submission Comments

## Package: bibliolatam 1.1.1

## Release Summary

This is a patch release (`1.1.0 -> 1.1.1`) addressing cross-OS encoding determinism, language-filtering accuracy (Issue #50), HTTP resilience, OpenAlex cursor pagination, and in-app release notes / usability feedback:

1. **Deterministic cross-OS encoding & multilingual support**:
   - Promoted `bl_strip_accents_ascii()` (with `preserve_case` option) to `R/utils_sources.R` and replaced all remaining `iconv(..., to = "ASCII//TRANSLIT")` and `from = ""` calls across `read_bdtd()`, `read_scielo()`, `read_spell()`, `read_dialnet()`, `read_redalyc()`, `read_teseo()`, `query_engine.R`, `mod_omnisearch_inspector.R`, and `shiny_omnisearch.R`.
   - Added strict UTF-8 validation (`bl_is_valid_utf8_file()`, `bl_read_lines_utf8()`, `bl_read_csv_utf8()`) prior to any Latin-1 fallback to prevent silent corruption of Catalan, Galician, Quechua, and other multibyte UTF-8 files.
   - Preserved Unicode word tokens for non-Latin scripts in `normalize_title_str()` and guarded `detect_pt_es_lang()` against Catalan/Galician false positives.
2. **Language inference & filtering fix (Issue #50)**:
   - Removed hardcoded `"PORTUGUESE"` / `"SPANISH"` language fallbacks in `parse_crossref_scielo_items()`, `parse_vufind_records()`, and `parse_openalex_works()`. Added `bl_infer_language_label()` with primary-title resolution for bilingual records and `NA_character_` on ambiguous text.
   - Added optional `languages` parameter to `download_dialnet()` and `download_teseo()` for native OpenAlex `language:` pushdown, and boosted per-source headroom in `omnisearch_bibliolatam()` when language filters are active.
3. **HTTP resilience & OpenAlex cursor pagination**:
   - Unified `query_vufind_api()` and `download_scielo_search()` on `bl_http_get_text()`, gaining exponential backoff retries and `HTTP 429` / `Retry-After` handling via `curl`.
   - Upgraded `query_openalex_works()` from `page=` to cursor-based pagination (`cursor=*` -> `meta$next_cursor`).
4. **Release notes modal, usability feedback & documentation**:
   - Added trilingual Release Notes & Usability Feedback modal (`R/release_notes.R`) accessible via the clickable version badge on the topbar (auto-shown once per package version) and embedded in the updated `About` tab (`R/shiny_info.R`) with source transparency notes.
   - Synchronized `README.md`, `README.pt-BR.md`, `README.es.md`, `NEWS.md`, `CHANGELOG.md`, `CITATION.cff`, and `.zenodo.json` for `1.1.1`.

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
