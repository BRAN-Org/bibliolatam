> [!WARNING]
> **bibliolatam is under active development** and not perfect yet — app usability will improve significantly and new features are on the way. Give the repo a **Star** ⭐ and **Watch** 👀 it to get notified when a new release lands.

<div align="center">

<img src="docs/assets/bibliolatam-logo-animated.svg" alt="bibliolatam" width="136" height="136" />

<h1>bibliolatam</h1>

<p>
  <strong>💎 Multi-database search across Latin American &amp; Iberian diamond open-access indexers, written in R<br />
  Query, deduplicate, and screen SciELO, SPELL, BDTD, Oasisbr, LA Referencia, Dialnet, TESEO, and Redalyc into <code>bibliometrixDB</code></strong>
</p>

<p>
  <a href="https://CRAN.R-project.org/package=bibliolatam"><img src="https://www.r-pkg.org/badges/version/bibliolatam" alt="CRAN status" /></a>
  <a href="https://CRAN.R-project.org/package=bibliolatam"><img src="https://cranlogs.r-pkg.org/badges/grand-total/bibliolatam" alt="CRAN downloads" /></a>
  <a href="https://doi.org/10.5281/zenodo.23623700"><img src="https://zenodo.org/badge/DOI/10.5281/zenodo.23623700.svg" alt="DOI" /></a>
  <img src="https://img.shields.io/badge/R-%3E%3D%204.0.0-276DC3" alt="R >= 4.0.0" />
  <a href="#license"><img src="https://img.shields.io/badge/license-GPLv3-blue" alt="License: GPL v3" /></a>
</p>

<p>
  <a href="README.md"><img src="https://img.shields.io/badge/English-007ec6?style=flat" alt="English" /></a>
  <a href="README.pt-BR.md"><img src="https://img.shields.io/badge/Portugu%C3%AAs-808080?style=flat" alt="Português" /></a>
  <a href="README.es.md"><img src="https://img.shields.io/badge/Espa%C3%B1ol-808080?style=flat" alt="Español" /></a>
</p>

</div>

`bibliolatam` normalizes Brazilian and Hispanic author names, removes duplicates across sources, and returns `bibliometrixDB` data frames using standard Web of Science column tags. It runs on its own in R or through a built-in Shiny interface (`run_app()`, without requiring `bibliometrix` installed). When [`bibliometrix`](https://github.com/massimoaria/bibliometrix) is available, the output goes straight into `biblioAnalysis()`, `biblioNetwork()`, and `biblioshiny`, complementing its built-in parsers for global indexes (see [bibliometrix issue #689](https://github.com/massimoaria/bibliometrix/issues/689)).

## Installation

From CRAN:

```r
install.packages("bibliolatam")
```

Development version from GitHub:

```r
# remotes
if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
remotes::install_github("BRAN-Org/bibliolatam")

# or pak
if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pkg_install("BRAN-Org/bibliolatam")
```

Requirements: `R (>= 4.0.0)` with `jsonlite`, `utils`, and `tools`. Install `shiny` to use `run_app()`. `bibliometrix (>= 4.0.0)` is optional and only needed for bibliometric metrics and network plots.

## Supported sources

| Source | Scope | Local files | Online search | Backend & notes |
|:---|:---|:---|:---|:---|
| SciELO | Latin America, Caribbean, Iberia | `read_scielo()`, `read_scielo_jats()` | `download_scielo_search()`, `download_scielo_jats()` | Crossref across 6 DOI prefixes (`BR`, `CL`, `ES`, `CR`, `PE`, `UY`); cited references (`CR`) come from JATS XML |
| SPELL (ANPAD) | Brazil (Management, Accounting, Tourism) | `read_spell()` | `download_spell()` | Crossref filtered by SPELL journal ISSNs (`inst/extdata/spell_issns.csv`), plus local CSV/RIS/BibTeX |
| Dialnet | Ibero-America | `read_dialnet()` | `download_dialnet()` | OpenAlex source `S4306401293` (cursor pagination) + local RIS/BibTeX/CSV |
| BDTD | Brazil (theses and dissertations) | `read_bdtd()` | `download_bdtd()` | IBICT VuFind API + CSV/TSV; maps advisors to `RP` and filters by degree |
| TESEO | Spain (doctoral theses) | `read_teseo()` | `download_teseo()` | OpenAlex Spanish dissertations + local CSV/HTML/RIS/BibTeX (`RP` advisor) |
| Oasisbr | Brazil (multidisciplinary OA) | `read_oasisbr()` | `download_oasisbr()` | IBICT VuFind API + CSV/TSV |
| LA Referencia | 12 countries (AR, BR, CL, CO, CR, EC, ES, MX, PA, PE, SV, UY) | — | `download_lareferencia()` | VuFind REST v1 across national repository networks |
| Redalyc / AmeliCA | Ibero-America | `read_redalyc()` | — | Local BibTeX, RIS, and CSV exports |

`omnisearch_bibliolatam()` queries the 7 online sources together, supports Boolean and optional PT/ES/EN term expansion, and deduplicates results with `merge_bibliolatam()`.

## Usage

### Interactive app

`run_app()` opens the Shiny interface in your browser (supports English, Portuguese, and Spanish):

```r
library(bibliolatam)

run_app()
# Or set port and starting language ("en", "pt", "es")
run_app(port = 7860, default_lang = "en")
```

What is included:
- Single Omnisearch screen with simple and advanced modes, Boolean blocks (`AND`, `OR`, `NOT`), optional PT/ES/EN expansion, and per-source settings.
- Three-state screening (`Include`, `Maybe`, `Exclude`), side inspector, local session auto-save (`tools::R_user_dir()`), and portable `.rds` project files.
- Batch local import via `read_bibliolatam()` and an API status check tab.
- Exports to CSV, `.RData` (`bibliometrix`), RIS, BibTeX, VOSviewer thesaurus, and PRISMA-S JSON reports.
- Light/dark themes, text scaling (`A-` / `A` / `A+`), and a version badge opening patch notes and feedback links.

### R scripts (without `bibliometrix`)

```r
library(bibliolatam)

df <- omnisearch_bibliolatam(
  query = "artificial intelligence health",
  sources = c("scielo", "bdtd", "oasisbr", "lareferencia"),
  limit_per_source = 50,
  years = c(2020, 2024),
  deduplicate = TRUE,
  progress = TRUE
)

table(df$DB)
write.csv(df, "latam_health_ai.csv", row.names = FALSE)

# Read mixed local exports into one table
local_df <- read_bibliolatam(c("scielo_export.csv", "redalyc_export.bib"))
```

### With `bibliometrix` and `biblioshiny`

Every table returned by `bibliolatam` carries the `bibliometrixDB` class:

```r
library(bibliolatam)
library(bibliometrix)

scielo_corpus <- download_scielo_search(
  query = "dengue vaccine",
  limit = 40,
  years = c(2018, 2024),
  enrich_references = TRUE
)

analysis <- biblioAnalysis(scielo_corpus)
summary(analysis, k = 10)

cocit_net <- biblioNetwork(
  scielo_corpus,
  analysis = "co-citation",
  network = "references",
  sep = ";"
)
networkPlot(cocit_net, n = 30, type = "fruchterman", size = TRUE)
```

To load a collection in `biblioshiny`, export it with `export_biblioshiny(df, "my_collection.RData")` and open it via *Data -> Load bibliometrix RData*. When `bibliolatam` is installed, its Shiny modules (`scieloUI`, `bdtdUI`, `omnisearchUI`) can also push tables straight into `values$M`.

## Metadata conventions and limitations

Output data frames use standard Web of Science tags (`TI`, `AU`, `SO`, `PY`, `DI`, `AB`, `DE`, `ID`, `C1`, `RP`, `CR`, `TC`, `LA`, `DT`, `DB`, `SR`, `SR_FULL`, `JI`, `J9`). Fields absent from the upstream source remain `NA` unless noted below:

- `CR` (cited references): extracted from `<ref-list>` in SciELO JATS XML (`read_scielo_jats()` or `download_scielo_search(enrich_references = TRUE)`), and OpenAlex work IDs for Dialnet/TESEO. VuFind (BDTD, Oasisbr, LA Referencia), SPELL, and Redalyc CSV exports do not expose structured reference lists.
- `TC` (times cited): filled from the upstream API when available (OpenAlex `cited_by_count` for Dialnet/TESEO; Crossref `is-referenced-by-count` for SciELO/SPELL). On sources without citation indexing (BDTD, Oasisbr, LA Referencia, local exports), `TC` is set to `0` so `bibliometrix` routines do not fail on `NA`. That `0` means unindexed in that source, not zero citations.
- `ID` (Keywords Plus): mirrors author keywords (`DE`) when the source has no Keywords Plus field, so conceptual-structure functions in `bibliometrix` work out of the box.

For the full field-by-source matrix, deduplication guardrails, and source-priority fusion rules, see:

```r
vignette("field-mapping-and-audit", package = "bibliolatam")
```

## Issues and feedback

The Omnisearch layout, initial search filters, and connectors are still being refined. If something breaks, returns the wrong language, or feels awkward to use, open an issue at [BRAN-Org/bibliolatam/issues](https://github.com/BRAN-Org/bibliolatam/issues) or email `gabrielngama@gmail.com`. For failed searches, include the output of:

```r
bibliolatam::bibliolatam_last_run(copy = TRUE)
```

## License

Source code is licensed under GNU GPL-3.0. Sample fixture files under `inst/extdata/` are distributed under [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/) for testing and validation.

## Citation

```bibtex
@manual{bibliolatam2026,
  title  = {bibliolatam: Latin American Bibliographic Data Parsers for 'bibliometrix'},
  author = {Gama, Gabriel and {BRAN Org}},
  year   = {2026},
  note   = {R package version 1.1.1},
  url    = {https://github.com/BRAN-Org/bibliolatam},
  doi    = {10.5281/zenodo.23623700}
}
```
