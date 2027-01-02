# bibliolatam 1.1.1

## Bug fixes

- Removed hardcoded `"PORTUGUESE"` / `"SPANISH"` language fallbacks when APIs omit language metadata (`download_scielo_search()`, VuFind connectors, and OpenAlex connectors). Added `bl_infer_language_label()` and `bl_detect_text_lang()` to infer `LA` from title/abstract text, prefer the primary title on bilingual VuFind records, and leave ambiguous records as `NA` (Issue #50).
- Added optional `languages` pushdown to `download_dialnet()` and `download_teseo()` and applied per-source language filtering in `omnisearch_bibliolatam()` before `limit_per_source`.
- Replaced remaining `iconv(..., to = "ASCII//TRANSLIT")` and `from = ""` calls across local readers and UI helpers with `bl_strip_accents_ascii()` and explicit UTF-8 validation prior to Latin-1 fallback. Preserved non-Latin Unicode tokens during title normalization and guarded `detect_pt_es_lang()` against Catalan and Galician false positives.
- Migrated `query_vufind_api()` and `download_scielo_search()` onto `bl_http_get_text()`, adding `curl`-based HTTP status checks and `HTTP 429` / `Retry-After` backoff.
- Switched OpenAlex pagination in `download_dialnet()` and `download_teseo()` from `page=` to cursor pagination (`cursor=*` / `next_cursor`).

## New features

- Added a trilingual release-notes and feedback modal (`R/release_notes.R`) opened from the version badge in `run_app()` and embedded in the About tab with API source transparency notes.

## CRAN compliance & docs

- Set minimum R version to `R (>= 4.0.0)` and kept clipboard copying opt-in (`bibliolatam_last_run(copy = FALSE)`). Non-interactive sessions use `tempdir()` for diagnostics and local session storage.
- Updated `README.md`, `README.pt-BR.md`, `README.es.md`, `NEWS.md`, `CHANGELOG.md`, `CITATION.cff`, `.zenodo.json`, and `cran-comments.md`.

# bibliolatam 1.1.0

## New features

- Added `build_bibliolatam_query()` and backend compilation for Crossref, VuFind, and OpenAlex with `AND`/`OR`/`NOT` blocks, field scoping, and deterministic post-retrieval exclusions. Added `expand_query_multilingual()` with a PT/ES/EN lexicon and optional Wikidata lookup.
- Added Dialnet (`download_dialnet()`, `read_dialnet()`) and TESEO (`download_teseo()`, `read_teseo()`) via OpenAlex and local RIS/BibTeX/CSV/HTML parsers.
- Added `download_spell()` querying Crossref by curated SPELL journal ISSNs (`inst/extdata/spell_issns.csv`) and updated `read_spell()` for UTF-8 BOM, multi-file, RIS/BibTeX, and page splitting (`BP`/`EP`).
- Redesigned `run_app()` as a three-pane workbench with draggable splitters, simple/advanced search modes, per-source sub-settings, light/dark themes, text scaling, local auto-save and `.rds` project snapshots (`R/sessions.R`), three-state screening, and live progress diagnostics (`bibliolatam_last_run()`).
- Added `read_bibliolatam()` auto-detecting local file importer, `settingsUI()`/`settingsServer()` API check tab, and exporters `export_ris()`, `export_bibtex()`, and `export_prisma_report()`.

## Bug fixes

- Extracted uppercase `AU_UN`, `AU1_UN`, `AU_CO`, and `AU1_CO` in `as_bibliometrix()` while preserving `C1`.
- Escaped LaTeX specials in `export_bibtex()`, fixed the `Query APIs` preview to use `compile_query_for_backend()`, and added a trailing newline to `export_prisma_report()` JSON output.
- Fixed the Omnisearch panel toggle to preserve reactive state and added pagination, live text search, and source filtering to the results table.

# bibliolatam 1.0.1

- Added DOI conflict, document-type (`THESIS`/`DISSERTATION` vs. `ARTICLE`), ordinal series/part, and author-surname guardrails to `merge_bibliolatam()`, plus intra-source deduplication in `omnisearch_bibliolatam()`.
- Added uncomma'd Hispanic compound surname handling (`y`, `e`, `del`, `de la`) in `normalize_authors()`.
- Expanded `download_scielo_search()` with `collections` supporting six national DOI prefixes (`BR`, `CL`, `ES`, `CR`, `PE`, `UY`).
- Added length-bound pruning and exact-match fast paths in `merge_bibliolatam()`, plus adversarial merge benchmarks in `test-adversarial_merge_benchmark.R`.

# bibliolatam 1.0.0

- Initial CRAN release with local readers (`read_scielo()`, `read_scielo_jats()`, `read_spell()`, `read_bdtd()`, `read_oasisbr()`, `read_redalyc()`), online clients (`download_scielo_search()`, `download_scielo_jats()`, `download_bdtd()`, `download_oasisbr()`, `download_lareferencia()`, `omnisearch_bibliolatam()`), `normalize_authors()`, `as_bibliometrix()`, `merge_bibliolatam()`, `export_biblioshiny()`, and trilingual Shiny modules (`run_app()`).
- Dual licensing: GNU GPL-3.0 for code and CC BY-NC-SA 4.0 for sample files under `inst/extdata/`.
