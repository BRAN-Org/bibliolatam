# Contributing

## Data fidelity and compatibility

- Do not fabricate metadata absent from the upstream file or API. Leave missing fields as `NA`.
- Every parser or converter should return `c("bibliometrixDB", "data.frame")` with the `dbsource` attribute set and remain compatible with `bibliometrix`.

## Language conventions

- Code, comments, commit messages, pull requests, issues, and primary repository documentation are written in English.
- Translated user-facing documentation lives in `README.pt-BR.md` and `README.es.md`; the Shiny UI supports English, Portuguese, and Spanish through `R/i18n.R`.

## Git workflow

- `main`: reserved for stable CRAN releases. Do not commit directly.
- `development`: active integration branch. Target all pull requests to `development`.
- Topic branches: branch off `development` using short kebab-case names (`feat/...`, `fix/...`, `refactor/...`, `docs/...`).
- Commits: use Conventional Commits (`feat:`, `fix:`, `docs:`, `test:`, `refactor:`, `chore:`).
- Keep one PR open at a time, fill out `.github/PULL_REQUEST_TEMPLATE.md`, and include tests under `tests/testthat/` for code changes.

## Local checks

```r
devtools::load_all()
devtools::document()
devtools::test()
```

Before opening a PR, run `R CMD check --as-cran --no-manual` (or `devtools::check()`). When adding support for a new local export format (CSV, RIS, BibTeX, XML), add a small sample file in `inst/extdata/` and cover it with a test.
