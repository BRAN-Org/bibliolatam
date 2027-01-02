# Changelog

Notable changes to `bibliolatam`. Format follows [Keep a Changelog](https://keepachangelog.com/en/1.0.0/) and [Semantic Versioning](https://semver.org/).

## [Unreleased]

### Changed
- Centralized source configuration (`R/search_registry.R`), unified HTTP client (`R/http_client.R`), and protocol backends (`R/backend_crossref.R`, `R/backend_openalex.R`, `R/backend_vufind.R`).
- Split `R/merge_bibliolatam.R` into `R/merge_normalize.R`, `R/merge_dedup.R`, and `R/merge_fuse.R`, with a shared `apply_merge_guardrails()` helper, `normalize_doc_type_token()`, hash/year blocking, and source-priority metadata fusion.
- Split `R/shiny_omnisearch.R` into six server submodules (`R/mod_omnisearch_*.R`) and split `components.css` into `sidebar.css`, `inspector.css`, `modals.css`, and `components.css`.
- Removed internal banner walls, leftover design-prompt references, unused locals flagged by `codetools`, and static inline `style = "..."` attributes in Omnisearch modules.
- Standardized repository guides, templates, code/test comments, and GitHub PR conventions in English (keeping translated user READMEs in `README.pt-BR.md` and `README.es.md`).

### Added
- Seven recorded API contract fixtures under `tests/testthat/fixtures/contracts/`, offline and opt-in live tests in `tests/testthat/test-api_contracts.R`, and weekly monitor `.github/workflows/api-contract-monitor.yml`.
- New vignette `vignettes/field-mapping-and-audit.Rmd` covering the `bibliometrixDB` field matrix, deduplication guardrails, source-priority fusion, and a reproducible offline example.
- Empirical SciELO baseline notes (`8edc506`) in `TODO.md` for 2027 connector testing.

### Removed
- Removed outdated duplicate `docs/todo.md`.

## [1.1.1] - 2026-12-28

### Fixed
- Issue #50: removed hardcoded `"PORTUGUESE"` / `"SPANISH"` fallbacks in online connectors; added `bl_infer_language_label()` and `bl_detect_text_lang()`, native OpenAlex `language:` pushdown, and per-source language filtering before `limit_per_source`.
- Cross-OS encoding: replaced remaining `iconv(..., "ASCII//TRANSLIT")` and `from = ""` calls with `bl_strip_accents_ascii()` and strict UTF-8 validation prior to Latin-1 fallback.
- HTTP and pagination: moved `query_vufind_api()` and `download_scielo_search()` onto `bl_http_get_text()` with `HTTP 429` / `Retry-After` backoff; migrated OpenAlex connectors to cursor pagination.
- CRAN policy compliance: added `Depends: R (>= 4.0.0)`, defaulted `bibliolatam_last_run(copy = FALSE)`, and isolated non-interactive storage in `tempdir()`.

### Added
- Trilingual release-notes and feedback modal (`R/release_notes.R`), opened from the version badge and embedded in the About tab with API source transparency notes.
- Unit tests in `tests/testthat/test-encoding_and_http.R`.

## [1.1.0] - 2026-12-23

### Added
- Boolean query builder (`build_bibliolatam_query()`) and optional PT/ES/EN term expansion (`expand_query_multilingual()` with static lexicon and optional Wikidata lookup).
- Dialnet and TESEO connectors via OpenAlex plus local RIS/BibTeX/CSV/HTML parsers (`download_dialnet`, `read_dialnet`, `download_teseo`, `read_teseo`).
- Online SPELL search via Crossref filtered by curated journal ISSNs (`download_spell`, `inst/extdata/spell_issns.csv`) and updated `read_spell`.
- Redesigned `run_app()` workbench with three resizable panes, simple/advanced search modes, per-source settings, light/dark themes, local sessions and `.rds` snapshots (`R/sessions.R`), three-state screening, and `bibliolatam_last_run()`.
- `read_bibliolatam()` auto-detecting importer, API status tab (`settingsUI`/`settingsServer`), and exporters `export_ris()`, `export_bibtex()`, and `export_prisma_report()`.

### Fixed
- Extracted uppercase `AU_UN`, `AU1_UN`, `AU_CO`, and `AU1_CO` in `as_bibliometrix()` while preserving `C1`.
- Escaped LaTeX specials in `export_bibtex()`, fixed `Query APIs` preview compilation, and added a trailing newline to `export_prisma_report()`.
- Added DOI conflict, document-type, series/part, PT/ES, Hispanic compound surname, and intra-source dedup guardrails in `merge_bibliolatam()` plus length-bound pruning and exact-match fast paths.

### CI
- Added multi-OS matrix (`ubuntu-latest` release/devel, `windows-latest`, `macos-latest`) and `node --check` in `.github/workflows/check.yml`.

## [1.0.0] - 2026-10-20

- Initial CRAN release with local readers (`read_scielo`, `read_scielo_jats`, `read_spell`, `read_bdtd`, `read_oasisbr`, `read_redalyc`), online clients (`download_scielo_search`, `download_scielo_jats`, `download_bdtd`, `download_oasisbr`, `download_lareferencia`, `omnisearch_bibliolatam`), `normalize_authors()`, `as_bibliometrix()`, `merge_bibliolatam()`, `export_biblioshiny()`, and trilingual Shiny UI (`run_app()`).
- Dual licensing: GNU GPL-3.0 for code and CC BY-NC-SA 4.0 for sample fixtures under `inst/extdata/`.
