# bibliolatam: Latin American Bibliographic Data Adapters for 'bibliometrix'

<p align="left">
  <a href="https://github.com/BRAN-Org/bibliolatam/blob/main/README.md"><img src="https://raw.githubusercontent.com/BRAN-Org/bibliolatam/main/docs/assets/badge-english.svg" alt="English Version" height="28" /></a>
  <a href="https://github.com/BRAN-Org/bibliolatam/blob/main/README.pt-BR.md"><img src="https://raw.githubusercontent.com/BRAN-Org/bibliolatam/main/docs/assets/badge-portugues.svg" alt="Versão em Português" height="28" /></a>
  <a href="https://github.com/BRAN-Org/bibliolatam/blob/main/README.es.md"><img src="https://raw.githubusercontent.com/BRAN-Org/bibliolatam/main/docs/assets/badge-espanol.svg" alt="Versión en Español" height="28" /></a>
</p>

[![CRAN status](https://www.r-pkg.org/badges/version/bibliolatam)](https://CRAN.R-project.org/package=bibliolatam)
[![CRAN downloads](https://cranlogs.r-pkg.org/badges/grand-total/bibliolatam)](https://CRAN.R-project.org/package=bibliolatam)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.23623700.svg)](https://doi.org/10.5281/zenodo.23623700)
[![License: GPL v3](https://img.shields.io/badge/License-GPLv3-blue.svg)](#governance--principles)

`bibliolatam` is an R package designed to bridge Latin American, Caribbean, and Iberian open-access scientific repositories both for self-contained exploration (**Standalone Mode**) and for deep scientometric pipelines in [`bibliometrix`](https://github.com/massimoaria/bibliometrix) and [`biblioshiny`](https://github.com/massimoaria/bibliometrix).

---

## Why bibliolatam?

Mainstream bibliometric pipelines assume commercial, closed-access citation indexes from the Global North (Web of Science, Scopus). However, scientific production in Latin America, the Caribbean, and Iberia is historically published under non-commercial **Diamond Open Access** models (such as SciELO, Redalyc, and SPELL) and preserved in national thesis and dissertation repositories (such as BDTD and Oasisbr in Brazil, and the LA Referencia federation across 12 countries).

Because the core `bibliometrix` package deliberately restricts its native parsers to major international multidisciplinary indexes to keep maintenance sustainable (as documented in [bibliometrix issue #689](https://github.com/massimoaria/bibliometrix/issues/689)), `bibliolatam` serves as a modular, decoupled bridge. It enables researchers to harvest, deduplicate, normalize, and export regional data **100% autonomously** or convert them into the canonical S3 `bibliometrixDB` class for advanced bibliometric and network modeling.

---

## Two Operating Modes: Standalone or Integrated

`bibliolatam` is designed to be completely decoupled. You can use it in two distinct modes:

### 1. Standalone Mode (Independent)
* **No `bibliometrix` dependency**: Operates using only base R and lightweight packages (`shiny`, `jsonlite`, `utils`, `tools`).
* **Self-Contained Web App (`run_app()`)**: Features a complete interactive dashboard with **live trilingual support** (🇬🇧 English, 🇧🇷 Portuguese, and 🇪🇸 Spanish).
* **Flexible Harvesting & Ingestion**: Harvests live data from public REST APIs (SciELO, SPELL, Dialnet, BDTD, TESEO, Oasisbr, LA Referencia) or parses local files (JATS XML, CSV, TSV, RIS, BibTeX, HTML).
* **Regional Entity Resolution**: Vectorized normalization of Brazilian generational suffixes and Hispanic compound surnames, plus cross-database entity deduplication (canonical DOI + fuzzy title distance).
* **Universal Export, Sessions & Diagnostics**: Auto-saves local search history and PRISMA screening decisions (via `tools::R_user_dir`), exports/imports portable `.rds` project snapshots, exports harmonized datasets directly to `.csv`, `.RData`, `.ris`, `.bib`, and PRISMA JSON reports, and provides real-time progress tracking with `bibliolatam::bibliolatam_last_run()` terminal diagnostics for GitHub Issues.

### 2. Integrated Mode (with `bibliometrix` & `biblioshiny`)
* **Canonical S3 `bibliometrixDB` Contract**: Normalizes and validates all standard tags (`TI`, `AU`, `SO`, `PY`, `CR`, `DE`, `DI`, etc.) for seamless compatibility with `bibliometrix` routines.
* **Advanced Scientometric Analytics**: Direct execution of `biblioAnalysis()`, bibliometric laws (Bradford, Lotka), thematic evolution maps, and co-authorship networks.
* **Co-citation & Bibliographic Coupling**: Unlocked by full cited references (`CR`) extraction from SciELO NLM/JATS XML full texts.
* **Native Biblioshiny Extension**: 1-click reactive injection into the active `values$M` session inside `biblioshiny` or manual import of exported `.RData` files.

---

## Feature Comparison Matrix by Operating Mode

| Feature / Capability | Standalone Mode (`bibliolatam`) | Integrated Mode (`bibliolatam` + `bibliometrix`) |
|:---|:---:|:---:|
| **Requires `bibliometrix` installed?** | ❌ No (Only R + Shiny/jsonlite) | ✅ Yes (`bibliometrix` >= 4.0.0) |
| **Interactive Web Application** | ✅ `bibliolatam::run_app()` (Trilingual EN/PT/ES) | ✅ `biblioshiny` GUI |
| **Federated Online Search (Omnisearch)** | ✅ Yes (SciELO, SPELL, Dialnet, BDTD, TESEO, Oasisbr, LA Referencia) | ✅ Yes |
| **Local File Uploads (XML/CSV/RIS/BibTeX)** | ✅ Yes | ✅ Yes |
| **Cited References Extraction (`CR`)** | ✅ Yes (SciELO JATS XML) | ✅ Yes |
| **Regional Author Normalization** | ✅ Yes (`normalize_authors`) | ✅ Yes |
| **Cross-Database Deduplication & Fusion** | ✅ Yes (`merge_bibliolatam`) | ✅ Yes |
| **Direct CSV & .RData Exports** | ✅ Yes | ✅ Yes |
| **Bibliometric Analytics (`biblioAnalysis`, Bradford)** | ❌ Requires bibliometrix | ✅ Yes |
| **Co-citation & Coupling Networks (`biblioNetwork`)** | ❌ Requires bibliometrix | ✅ Yes |
| **Thematic Maps & Conceptual Structure** | ❌ Requires bibliometrix | ✅ Yes |

---

## Architecture & Data Flow

```text
[ Latin American & Iberian Repositories ]
├── SciELO          (Files: CSV, JATS XML      | APIs: Crossref works, NLM XMLs)
├── SPELL / ANPAD   (Files: CSV, RIS, BibTeX   | APIs: Crossref curated ISSNs)
├── Dialnet         (Files: RIS, BibTeX, CSV   | APIs: OpenAlex S4306401293)
├── BDTD / Oasisbr  (Files: CSV, TSV           | APIs: IBICT VuFind Solr)
├── TESEO           (Files: CSV, HTML, RIS/Bib | APIs: OpenAlex ES Dissertations)
├── LA Referencia   (APIs: VuFind REST v1 across 12 national networks)
└── Redalyc         (Files: BibTeX, RIS, CSV)
         │
         ▼
[ bibliolatam Engine (Independent) ]
├── REST Clients & Local Parsers (Pagination, defensive network handling)
├── Author Normalizer (Brazilian generational suffixes & Hispanic compound names)
├── Cross-Database Deduplication (Canonical DOI + fuzzy Levenshtein title matching)
└── Canonical Harmonizer (`as_bibliometrix`)
         │
         ├───▶ [ STANDALONE MODE (Without bibliometrix) ]
         │     ├── Dedicated Web App: `bibliolatam::run_app()` (Trilingual: EN, PT, ES)
         │     ├── Direct File Export: `.csv` and `.RData` files
         │     └── Data Manipulation: Base R / Tidyverse / Python / VOSviewer / Gephi
         │
         └───▶ [ INTEGRATED MODE (With bibliometrix) ]
               ├── Scientometric Analysis: `biblioAnalysis()`, Bradford, Lotka
               ├── Knowledge Networks: Co-citation (CR), Co-authorship, Coupling
               └── Biblioshiny Interface: Direct reactive injection into `values$M`
```

---

## Installation

Install the official release from CRAN:

```r
install.packages("bibliolatam")
```

Or install the development version from GitHub:

```r
# Using remotes
if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
remotes::install_github("BRAN-Org/bibliolatam")

# Or using pak
if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pkg_install("BRAN-Org/bibliolatam")
```

### Requirements & Dependencies

- **Mandatory for core**: R (>= 3.6.0), `jsonlite`, `utils`, `tools`.
- **For standalone interactive web GUI (`run_app()`)**: `shiny`.
- **For advanced scientometric modeling & networks (optional)**: `bibliometrix` (>= 4.0.0).

---

## Supported Sources & Access Methods

| Source | Geographic Scope | Typology | Ingestion Mode | Key Capabilities |
|:---|:---|:---|:---|:---|
| **SciELO** | Latin America, Caribbean, Iberia | Journal Articles | File (`read_scielo`, `read_scielo_jats`) & API (`download_scielo_search`, `download_scielo_jats`) | Cited references (`CR`) extracted from NLM/JATS XML; live search via Crossref across 6 national DOI prefixes (`BR`, `CL`, `ES`, `CR`, `PE`, `UY`). |
| **SPELL (ANPAD)** | Brazil | Management, Accounting & Tourism | File (`read_spell`) & API (`download_spell`) | Curated ISSN catalog via Crossref with area/ISSN filtering, quote-aware delimiter detection, and page splitting (`BP`/`EP`). |
| **Dialnet** | Ibero-America | Journals & Reviews | File (`read_dialnet`) & API (`download_dialnet`) | Live search via OpenAlex source `S4306401293` with open-access/work-type filtering and native RIS/BibTeX/CSV parsing. |
| **BDTD** | Brazil | Theses & Dissertations | File (`read_bdtd`) & REST API (`download_bdtd`) | Academic advisors (`RP`), degree filtering (`masterThesis`/`doctoralThesis`), IBICT VuFind Solr pagination. |
| **TESEO** | Spain | Doctoral Theses | File (`read_teseo`) & API (`download_teseo`) | Spanish doctoral dissertations via OpenAlex plus CSV/HTML/RIS/BibTeX parser mapping advisors to `RP`. |
| **Oasisbr** | Brazil | Articles, Theses, Reports | File (`read_oasisbr`) & REST API (`download_oasisbr`) | National open-access research portal, typology normalization. |
| **LA Referencia** | 12 Countries (AR, BR, CL, CO, CR, EC, ES, MX, PA, PE, SV, UY) | National Repository Networks | REST API (`download_lareferencia`) | Federated querying across Latin American national repository infrastructures. |
| **Redalyc / AmeliCA** | Ibero-America | Diamond OA Journals | File (`read_redalyc`) | BibTeX (`.bib`), RIS (`.ris`), and CSV formats with Hispanic compound author normalization. |
| **Omnisearch** | Regional (Multi-Source) | All Types | Federated Function & Shiny Workbench | Simultaneous querying across SciELO, SPELL, Dialnet, BDTD, TESEO, Oasisbr, and LA Referencia with Boolean/trilingual expansion, PRISMA screening, and CSV/RData/RIS/BibTeX/PRISMA-S exports. |

---

## Workflows & Examples

### Workflow 1: Standalone Trilingual Web Application

`bibliolatam` provides its own standalone interactive web application in Shiny. It does not require `bibliometrix` to run:

```r
library(bibliolatam)

# Launch the standalone interactive dashboard in your default browser
run_app()

# Or configure port and default interface language (en, pt, or es)
run_app(port = 7860, default_lang = "en")
```

**Standalone Workbench Features:**
* **Single Search Screen (Omnisearch)**: Simple and Advanced modes covering SciELO, SPELL, Dialnet, BDTD, TESEO, Oasisbr, and LA Referencia with a Boolean builder (`AND`, `OR`, `NOT`), optional PT/ES/EN term expansion, and per-source sub-settings.
* **Live Language Switcher, Theme & Scaling**: Toggle dynamically between English, Portuguese, and Spanish without losing typed inputs, switch light/dark themes, and adjust text scale (`A-` / `A` / `A+`) for laptop readability.
* **Pre-Download Screening & Local Sessions**: 3-state triage (`Include`, `Maybe`, `Exclude`), side inspector with abstract highlights and metadata checkboxes, automatic local session saving, and portable `.rds` project snapshots.
* **Batch Import, API Diagnostics & Exports**: Auto-detecting local file importer (`read_bibliolatam()`), live API health check (`APIs & Quotas`), real-time progress with `bibliolatam::bibliolatam_last_run()` diagnostics, and exports to CSV, `.RData` (`bibliometrix`), RIS, BibTeX, VOSviewer `thesaurus.txt`, and PRISMA-S reports.
* **Release Notes & Feedback**: Click the version badge in the top bar (or open the *About* tab) to read patch notes per version and send usability feedback via GitHub Issues, email, or a copied run log.

---

### Workflow 2: Standalone Scripting (Without bibliometrix)

You can perform batch querying, data harvesting, and deduplication using only `bibliolatam` functions:

```r
library(bibliolatam)

# 1. Federated query across 4 repositories simultaneously
unified_data <- omnisearch_bibliolatam(
  query = "artificial intelligence health",
  sources = c("scielo", "bdtd", "oasisbr", "lareferencia"),
  limit_per_source = 50,
  years = c(2020, 2024),
  deduplicate = TRUE,
  progress = TRUE
)

# 2. Inspect record counts by provenance
table(unified_data$DB)

# 3. Export directly to CSV for analysis in Python, Excel, or VOSviewer
write.csv(unified_data, "latam_health_ai.csv", row.names = FALSE)
```

---

### Workflow 3: Integrated Mode with bibliometrix (Scientometric Modeling)

When `bibliometrix` is installed, every data frame produced by `bibliolatam` is natively recognized as a `bibliometrixDB` object:

```r
library(bibliolatam)
library(bibliometrix)

# Harvest SciELO journal articles enriched with cited references (CR)
scielo_corpus <- download_scielo_search(
  query = "dengue vaccine",
  limit = 40,
  years = c(2018, 2024),
  enrich_references = TRUE
)

# 1. Global bibliometric summary
analysis <- biblioAnalysis(scielo_corpus)
summary(analysis, k = 10)

# 2. Reference co-citation network (powered by JATS XML CR extraction)
cocit_net <- biblioNetwork(
  scielo_corpus,
  analysis = "co-citation",
  network = "references",
  sep = ";"
)
networkPlot(cocit_net, n = 30, type = "fruchterman", size = TRUE)

# 3. Author collaboration network
collab_net <- biblioNetwork(
  scielo_corpus,
  analysis = "collaboration",
  network = "authors",
  sep = ";"
)
networkPlot(collab_net, n = 30, type = "sphere", Title = "Co-authorship")
```

---

### Workflow 4: Integrated Mode in Biblioshiny

You can bridge `bibliolatam` into `biblioshiny` using two complementary approaches:

1. **Exporting `.RData` for Manual Import**:
   ```r
   export_biblioshiny(unified_data, "my_collection.RData")
   ```
   Launch `biblioshiny::biblioshiny()`, navigate to *Data -> Load bibliometrix RData*, and select the exported file.

2. **Native Biblioshiny Extension Panels**:
   When `bibliolatam` is installed in your R library, its regional modules (`scieloUI`, `bdtdUI`, `omnisearchUI`) become accessible inside `biblioshiny` to push harvested data directly into the active `values$M` session without saving intermediate files.

---

## Analytics Compatibility & Known Data Limitations

Because Latin American repositories are managed by distinct public institutions with different indexing practices, not all metadata fields present in commercial databases (WoS/Scopus) are available across all regional sources.

Here is the exact compatibility matrix with `bibliometrix` routines:

| Analytical Module | Required Tags | Supported Regional Sources | Practical Behavior & Status |
|:---|:---|:---|:---|
| **Annual Production & Growth** | `PY`, `SO`, `DT` | **All** (SciELO, SPELL, Dialnet, BDTD, TESEO, Oasisbr, LA Referencia, Redalyc) | **Functional**. Annual production, Bradford's law, and source relevance run out of the box. |
| **Conceptual Structure & Topics** | `TI`, `AB`, `DE`, `ID` | **All** | **Functional**. Keyword co-occurrence networks, thematic maps (`thematicMap`), and MCA work directly. |
| **Author Collaboration Networks** | `AU`, `C1`, `RP` | **All** | **Functional**. Normalized via `normalize_authors()` (Brazilian suffixes and Hispanic compound surnames). BDTD and TESEO map advisors to `RP`. |
| **Intellectual Structure (Co-citation & Coupling)** | `CR` (Cited References) | **SciELO (via JATS XML)** | **Supported on SciELO**: `read_scielo_jats()` and `download_scielo_search(enrich_references = TRUE)` reconstruct `<ref-list>` into `CR`.<br>**Not available on BDTD / Oasisbr / LA Referencia / SPELL / Redalyc CSV**: those endpoints do not expose structured reference lists. |
| **Impact & Times Cited Metrics** | `TC` (Times Cited) | **Dialnet / TESEO (OpenAlex)** | **Source-dependent**: OpenAlex records (Dialnet/TESEO) carry `cited_by_count`. Other regional sources do not provide citation counts, so `TC` is set to `0` strictly for `bibliometrix` compatibility (it means unindexed in that source, not zero real citations). |

### Underlying API Index Transparency
- **SciELO**: Crossref works filtered by 6 national DOI prefixes (`BR`, `CL`, `ES`, `CR`, `PE`, `UY`), plus optional direct JATS XML download from SciELO for `CR`.
- **SPELL**: Crossref works filtered by the curated ISSN list in `inst/extdata/spell_issns.csv`, plus local CSV/RIS/BibTeX reading.
- **Dialnet & TESEO**: OpenAlex index (source `S4306401293` and Spanish dissertations) using cursor pagination, plus local RIS/BibTeX/CSV/HTML exports.
- **BDTD, Oasisbr & LA Referencia**: Official VuFind/Solr REST APIs with automatic retries on transient errors.
- **Redalyc**: Local exports only (BibTeX, RIS, CSV).

---

## Schema Contract: `bibliometrixDB`

Every data frame produced by `bibliolatam` inherits the S3 class `bibliometrixDB` and adheres to standard Web of Science field tags:

- `TI` (Title), `AU` (Authors: `LASTNAME INITIALS; ...`), `SO` (Publication Venue / Degree Institution).
- `PY` (Year, integer), `DE` (Author Keywords), `AB` (Abstract), `C1` (Affiliations), `RP` (Advisor/Reprint).
- `CR` (Cited References), `TC` (Times Cited), `DI` (Clean DOI), `DT` (Document Type), `LA` (Language).
- `DB` (Database Provenance), `SR` & `SR_FULL` (Standard references for matrix routines), `JI` & `J9` (Journal identifiers).

Missing tags are populated with `NA` (or `0` for numeric citations) without data fabrication.

---

## Principles & Dual Licensing

- **[FAIR Principles](https://www.gofair.foundation/fair-principles)**: Enhancing Findability, Accessibility, Interoperability, and Reusability for Global South scientific literature.
- **[BOAI](https://www.budapestopenaccessinitiative.org/)**: Dedicated to non-commercial, Diamond Open Access infrastructures.
- **Dual Licensing**:
  - **Source Code**: GNU General Public License v3.0 (GPL-3.0) - Free software copyleft guaranteeing open code.
  - **Sample Fixtures (`inst/extdata/`)**: [Creative Commons Attribution-NonCommercial-ShareAlike 4.0 (CC BY-NC-SA 4.0)](https://creativecommons.org/licenses/by-nc-sa/4.0/) - For academic validation and testing only, with anti-AI commercial scraping clauses.

---

## Feedback & Usability Testing

The single-screen Omnisearch workbench and initial search filters are under active refinement. If a control feels confusing, results come back in the wrong language, or a query fails, open an issue at [BRAN-Org/bibliolatam/issues](https://github.com/BRAN-Org/bibliolatam/issues) (you can also email `gabrielngama@gmail.com`) and attach the output of:

```r
bibliolatam::bibliolatam_last_run(copy = TRUE)
```

---

## Citation

If you use `bibliolatam` in your research or scientometric workflows, please cite:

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
