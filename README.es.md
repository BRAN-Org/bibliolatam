> [!WARNING]
> **bibliolatam está en desarrollo activo** y todavía no es perfecto — la usabilidad de la aplicación mejorará mucho y llegarán nuevas funcionalidades. Deja una **Star** ⭐ y activa **Watch** 👀 en el repositorio para recibir aviso en cada nueva versión.

<div align="center">

<img src="docs/assets/bibliolatam-logo-animated.svg" alt="bibliolatam" width="136" height="136" />

<h1>bibliolatam</h1>

<p>
  <strong>💎 Búsqueda multibase en indexadores de acceso abierto diamante de América Latina e Iberia, hecho en R<br />
  Consulta, deduplica y criba SciELO, SPELL, BDTD, Oasisbr, LA Referencia, Dialnet, TESEO y Redalyc en <code>bibliometrixDB</code></strong>
</p>

<p>
  <a href="https://CRAN.R-project.org/package=bibliolatam"><img src="https://www.r-pkg.org/badges/version/bibliolatam" alt="CRAN status" /></a>
  <a href="https://CRAN.R-project.org/package=bibliolatam"><img src="https://cranlogs.r-pkg.org/badges/grand-total/bibliolatam" alt="CRAN downloads" /></a>
  <a href="https://doi.org/10.5281/zenodo.23623700"><img src="https://zenodo.org/badge/DOI/10.5281/zenodo.23623700.svg" alt="DOI" /></a>
  <img src="https://img.shields.io/badge/R-%3E%3D%204.0.0-276DC3" alt="R >= 4.0.0" />
  <a href="#licencia"><img src="https://img.shields.io/badge/license-GPLv3-blue" alt="License: GPL v3" /></a>
</p>

<p>
  <a href="README.md"><img src="https://img.shields.io/badge/English-808080?style=flat" alt="English" /></a>
  <a href="README.pt-BR.md"><img src="https://img.shields.io/badge/Portugu%C3%AAs-808080?style=flat" alt="Português" /></a>
  <a href="README.es.md"><img src="https://img.shields.io/badge/Espa%C3%B1ol-007ec6?style=flat" alt="Español" /></a>
</p>

</div>

`bibliolatam` normaliza nombres de autores brasileños e hispanos, elimina duplicados entre fuentes y devuelve data frames `bibliometrixDB` con las etiquetas estándar de Web of Science. Funciona por sí solo en R o mediante su propia interfaz Shiny (`run_app()`, sin depender de `bibliometrix`). Si [`bibliometrix`](https://github.com/massimoaria/bibliometrix) está instalado, la salida entra directamente en `biblioAnalysis()`, `biblioNetwork()` y `biblioshiny`, complementando sus analizadores enfocados en índices globales (ver [issue #689 de bibliometrix](https://github.com/massimoaria/bibliometrix/issues/689)).

## Instalación

Desde CRAN:

```r
install.packages("bibliolatam")
```

Versión de desarrollo en GitHub:

```r
# remotes
if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
remotes::install_github("BRAN-Org/bibliolatam")

# o pak
if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pkg_install("BRAN-Org/bibliolatam")
```

Requisitos: `R (>= 4.0.0)` con `jsonlite`, `utils` y `tools`. Instale `shiny` para usar `run_app()`. `bibliometrix (>= 4.0.0)` es opcional y solo hace falta para indicadores bibliométricos y gráficos de redes.

## Fuentes soportadas

| Fuente | Ámbito | Archivos locales | Búsqueda en línea | Backend y notas |
|:---|:---|:---|:---|:---|
| SciELO | América Latina, Caribe, Iberia | `read_scielo()`, `read_scielo_jats()` | `download_scielo_search()`, `download_scielo_jats()` | Crossref en 6 prefijos DOI (`BR`, `CL`, `ES`, `CR`, `PE`, `UY`); referencias citadas (`CR`) desde XML JATS |
| SPELL (ANPAD) | Brasil (Administración, Contabilidad, Turismo) | `read_spell()` | `download_spell()` | Crossref filtrado por los ISSNs del catálogo SPELL (`inst/extdata/spell_issns.csv`), además de CSV/RIS/BibTeX locales |
| Dialnet | Iberoamérica | `read_dialnet()` | `download_dialnet()` | Fuente `S4306401293` en OpenAlex (paginación por cursor) + RIS/BibTeX/CSV locales |
| BDTD | Brasil (tesis y disertaciones) | `read_bdtd()` | `download_bdtd()` | API VuFind de IBICT + CSV/TSV; mapea directores a `RP` y filtra por grado |
| TESEO | España (tesis doctorales) | `read_teseo()` | `download_teseo()` | Tesis españolas vía OpenAlex + CSV/HTML/RIS/BibTeX locales (`RP` director) |
| Oasisbr | Brasil (acceso abierto multidisciplinario) | `read_oasisbr()` | `download_oasisbr()` | API VuFind de IBICT + CSV/TSV |
| LA Referencia | 12 países (AR, BR, CL, CO, CR, EC, ES, MX, PA, PE, SV, UY) | — | `download_lareferencia()` | API REST VuFind v1 sobre redes nacionales de repositorios |
| Redalyc / AmeliCA | Iberoamérica | `read_redalyc()` | — | Exportaciones locales en BibTeX, RIS y CSV |

`omnisearch_bibliolatam()` consulta las 7 fuentes en línea de forma conjunta, admite filtros booleanos con expansión opcional PT/ES/EN y deduplica registros con `merge_bibliolatam()`.

## Uso

### Aplicación interactiva

`run_app()` abre la interfaz Shiny en el navegador (disponible en español, portugués e inglés):

```r
library(bibliolatam)

run_app()
# O configurando puerto e idioma inicial ("en", "pt", "es")
run_app(port = 7860, default_lang = "es")
```

Incluye:
- Pantalla única de Omnisearch con modos simple y avanzado, bloques booleanos (`AND`, `OR`, `NOT`), expansión opcional PT/ES/EN y ajustes por fuente.
- Cribado de 3 estados (`Incluir`, `Duda`, `Excluir`), panel lateral, guardado automático de sesión (`tools::R_user_dir()`) y proyectos portátiles `.rds`.
- Importación local por lotes mediante `read_bibliolatam()` y pestaña para comprobar el estado de las APIs.
- Exportación a CSV, `.RData` (`bibliometrix`), RIS, BibTeX, tesauro VOSviewer e informe PRISMA-S en JSON.
- Tema claro/oscuro, escala de texto (`A-` / `A` / `A+`) e insignia de versión con notas de cambios y enlaces de feedback.

### Scripts R (sin `bibliometrix`)

```r
library(bibliolatam)

df <- omnisearch_bibliolatam(
  query = "inteligencia artificial salud",
  sources = c("scielo", "bdtd", "oasisbr", "lareferencia"),
  limit_per_source = 50,
  years = c(2020, 2024),
  deduplicate = TRUE,
  progress = TRUE
)

table(df$DB)
write.csv(df, "investigacion_salud_latam.csv", row.names = FALSE)

# Leer archivos locales de distintas fuentes en una sola tabla
local_df <- read_bibliolatam(c("scielo_export.csv", "redalyc_export.bib"))
```

### Con `bibliometrix` y `biblioshiny`

Toda tabla devuelta por `bibliolatam` lleva la clase `bibliometrixDB`:

```r
library(bibliolatam)
library(bibliometrix)

scielo_corpus <- download_scielo_search(
  query = "vacuna dengue",
  limit = 40,
  years = c(2018, 2024),
  enrich_references = TRUE
)

analisis <- biblioAnalysis(scielo_corpus)
summary(analisis, k = 10)

red_cocitacion <- biblioNetwork(
  scielo_corpus,
  analysis = "co-citation",
  network = "references",
  sep = ";"
)
networkPlot(red_cocitacion, n = 30, type = "fruchterman", size = TRUE)
```

Para abrir la colección en `biblioshiny`, expórtela con `export_biblioshiny(df, "mi_coleccion.RData")` y cárguela desde *Data -> Load bibliometrix RData*. Cuando el paquete está instalado, sus módulos Shiny (`scieloUI`, `bdtdUI`, `omnisearchUI`) también pueden cargar datos directo en `values$M`.

## Convenciones de metadatos y limitaciones

Los data frames emplean etiquetas estándar de Web of Science (`TI`, `AU`, `SO`, `PY`, `DI`, `AB`, `DE`, `ID`, `C1`, `RP`, `CR`, `TC`, `LA`, `DT`, `DB`, `SR`, `SR_FULL`, `JI`, `J9`). Los campos ausentes en la fuente quedan como `NA`, salvo en estos casos:

- `CR` (referencias citadas): extraído de `<ref-list>` en el XML JATS de SciELO (`read_scielo_jats()` o `download_scielo_search(enrich_references = TRUE)`) y de los IDs de obra de OpenAlex en Dialnet/TESEO. VuFind (BDTD, Oasisbr, LA Referencia), SPELL y los CSV de Redalyc no publican listas estructuradas de referencias.
- `TC` (citas recibidas): se completa cuando la API devuelve conteo (`cited_by_count` de OpenAlex en Dialnet/TESEO; `is-referenced-by-count` de Crossref en SciELO/SPELL). En fuentes sin índice de citas (BDTD, Oasisbr, LA Referencia y exportaciones locales), `TC` vale `0` para que `bibliometrix` no falle con `NA`. Ese `0` significa no indexado en la fuente, no cero citas reales.
- `ID` (Keywords Plus): copia las palabras clave del autor (`DE`) cuando la fuente no incluye Keywords Plus, para que las funciones conceptuales de `bibliometrix` funcionen sin ajustes manuales.

La matriz completa por fuente, las reglas de deduplicación y la prioridad en la fusión están en:

```r
vignette("field-mapping-and-audit", package = "bibliolatam")
```

## Problemas y feedback

La pantalla de Omnisearch, los filtros iniciales y los conectores siguen en revisión. Si algo falla, devuelve un idioma incorrecto o resulta confuso en la interfaz, abra una issue en [BRAN-Org/bibliolatam/issues](https://github.com/BRAN-Org/bibliolatam/issues) o escriba a `gabrielngama@gmail.com`. Si falló una búsqueda, adjunte la salida de:

```r
bibliolatam::bibliolatam_last_run(copy = TRUE)
```

## Licencia

El código fuente se distribuye bajo GNU GPL-3.0. Los archivos de muestra en `inst/extdata/` están bajo [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/) para pruebas y validación.

## Cómo citar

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
