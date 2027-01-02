# TODO - bibliolatam

## CRAN 1.1.1 release (`main` frozen at `ba727e9`)

- [x] Code and documentation checked on `main` (`ba727e9`, `R CMD check --as-cran` clean with 0 errors, warnings, or notes; 5/5 GitHub Actions checks green).
- [x] Local tarball `bibliolatam_1.1.1.tar.gz` ready.
- [ ] Run Win-Builder (`R-release` and `R-devel`) and submit `1.1.1` when CRAN reopens on January 8, 2027.
- [ ] Create GitHub release/tag `v1.1.1` and update Zenodo after CRAN acceptance.

## Completed on `development`

- [x] Issue #50: remove hardcoded `"PORTUGUESE"` / `"SPANISH"` fallbacks (`bl_infer_language_label()` / `bl_detect_text_lang()`), filter per source before `limit_per_source`, and push down `language:` in OpenAlex.
- [x] Cross-OS encoding (`bl_strip_accents_ascii()`, strict UTF-8 check before Latin-1 fallback), Catalan/Galician guard, and non-Latin Unicode token preservation.
- [x] Unified HTTP client (`R/http_client.R`) with `HTTP 429` / `Retry-After` backoff, VuFind and Crossref/SciELO migration, and OpenAlex cursor pagination.
- [x] Source registry (`R/search_registry.R`) and protocol backends (`R/backend_crossref.R`, `R/backend_openalex.R`, `R/backend_vufind.R`).
- [x] Modular merge (`R/merge_normalize.R`, `R/merge_dedup.R`, `R/merge_fuse.R`) with unified `apply_merge_guardrails()`, `normalize_doc_type_token()`, hash/year blocking, and source-priority fusion.
- [x] Modular Omnisearch (`R/mod_omnisearch_*.R`) and CSS split (`sidebar.css`, `inspector.css`, `modals.css`, `components.css`).
- [x] Seven recorded API contract fixtures in `tests/testthat/fixtures/contracts/`, offline/live tests in `test-api_contracts.R` (including `S4306401293`), and weekly monitor `.github/workflows/api-contract-monitor.yml`.
- [x] Cleanup of internal comments, banner headers, dead locals (`codetools`), static inline `style = "..."` attributes, and stale prompt references.
- [x] New `vignettes/field-mapping-and-audit.Rmd`, concise `README*` / `NEWS.md` / `CHANGELOG.md` / `.zenodo.json`, and English standardization of primary docs, templates, comments, and PRs.

## 2027 roadmap (toward `v2.0.0`)

- [x] Baseline benchmark of current SciELO connector (`development` @ `8edc506`, 6 Crossref DOI prefixes + JATS probe): `n = 45` records across 3 queries (`"saude publica"`, `"educacion superior"`, `"open science"`), ~`3.6s`/query, `DI/TI/AU/SO/PY = 100%`, `VL = 80%`, `BP = 36%`, `TC > 0 = 69%`, `LA = 98%` (`82%` `ENGLISH`), `C1 = 27%`, `AB = 13%`, `DE = 0%`, `CR = 0%`. On the JATS probe (`limit = 3`), 2/3 `10.1590` DOIs failed URL resolution (`7.37s`). Also observed a schema mismatch (`26` vs `30` columns when `AU_UN`/`AU1_UN`/`AU_CO`/`AU1_CO` are only added if `C1` is non-empty).
- [x] Emit `AU_UN`, `AU1_UN`, `AU_CO`, `AU1_CO`, and optional standard tags (`VL`, `IS`, `BP`, `EP`, `PU`) consistently in `as_bibliometrix()` (even when `C1` is empty) so `rbind()` works cleanly across connectors, and fix multi-row `SR` fallback when `VL`/`BP` are missing (`#61`).
- [ ] Bundle the official ISSN catalog of the 17 active SciELO Network collections (`articlemeta.scielo.org`, ~2,286 journals) in `inst/extdata/scielo_journals.csv` (`ar`, `bo`, `br`, `cl`, `co`, `cr`, `cu`, `ec`, `es`, `mx`, `pe`, `pt`, `py`, `sp`, `za`, `uy`, `ve`).
- [ ] Prototype a hybrid SciELO connector on an isolated branch (OpenAlex `primary_location.source.issn` + Crossref fallback + updated JATS resolution) and re-run the same 3-query benchmark (`AB >= 70%`, `DE >= 50%`, `>= 12/17` collections, JATS/CR `>= 80%`, latency `<= 6s`) before replacing the default.
- [ ] Evaluate additional regional sources (`Biblat/CLASE`, `LILACS/PePSIC`, `Latindex`).
- [ ] Run usability testing with researchers and refine the visual identity and menu layout before `v2.0.0`.
- [ ] Reduce AI-generated code during 2027 and perform manual connector review driven by GitHub issues.
