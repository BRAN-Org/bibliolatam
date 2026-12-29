# ==============================================================================
# Central Editable Registry of External Bibliographic Sources & API Endpoints
# ==============================================================================
#
# HOW TO UPDATE A SOURCE MANUALLY IF AN UPSTREAM API CHANGES:
#   1. Endpoint URL changed (e.g., IBICT moved VuFind path):
#      Edit `base_url` (and `health_url` if used) inside `BL_SOURCE_REGISTRY`.
#   2. SciELO added a new national collection DOI prefix:
#      Add `cc = "10.xxxxx"` under `BL_SOURCE_REGISTRY$scielo$doi_prefixes`.
#   3. OpenAlex reassigned Dialnet's source ID:
#      Update `BL_SOURCE_REGISTRY$dialnet$openalex_source_id`.
#   4. VuFind changed returned field names or search type parameter:
#      Edit `vufind_fields` or `vufind_field_types` on the affected source.
#   5. Runtime override without editing package source (e.g., testing a mirror):
#      Use `bibliolatam_configure_source("bdtd", base_url = "https://...")`.
#
# Keep all strings in this file pure 7-bit ASCII for CRAN portability.
# ==============================================================================

#' Default Crossref Field Parameter Mapping
#' @noRd
BL_CROSSREF_FIELD_PARAMS <- c(
  all = "query",
  title = "query.title",
  abstract = "query.bibliographic",
  title_abstract = "query.bibliographic",
  author = "query.author",
  source = "query.container-title",
  subject = "query.bibliographic"
)

#' Default VuFind Search Field Type Mapping
#' @noRd
BL_VUFIND_FIELD_TYPES <- c(
  all = "AllFields",
  title = "Title",
  abstract = "AllFields",
  title_abstract = "AllFields",
  author = "Author",
  source = "AllFields",
  subject = "Subject"
)

#' Default VuFind Returned Metadata Fields
#' @noRd
BL_VUFIND_DEFAULT_FIELDS <- c(
  "title",
  "authors",
  "publicationDates",
  "institutions",
  "formats",
  "summary",
  "subjects",
  "urls",
  "id",
  "languages",
  "cleanDoi"
)

#' Default OpenAlex Field Search Filter Mapping
#' @noRd
BL_OPENALEX_FIELD_FILTERS <- c(
  all = "",
  title = "title.search",
  abstract = "abstract.search",
  title_abstract = "title_and_abstract.search",
  author = "raw_author_name.search",
  source = "",
  subject = "title_and_abstract.search"
)

#' Canonical Registry of Online Sources and Auxiliary Endpoints
#' @noRd
BL_SOURCE_REGISTRY <- list(
  scielo = list(
    id = "scielo",
    label = "SciELO (Crossref + JATS)",
    backend = "crossref",
    auxiliary = FALSE,
    enabled_default = TRUE,
    base_url = "https://api.crossref.org/works",
    health_url = "https://api.crossref.org/works?rows=1",
    health_label = "Crossref (SciELO/SPELL)",
    page_size = 50L,
    max_batch_size = 50L,
    default_timeout = 30,
    retries = 2L,
    doi_prefixes = c(
      br = "10.1590",
      cl = "10.4067",
      es = "10.4321",
      cr = "10.15517",
      pe = "10.17843",
      uy = "10.26461"
    ),
    crossref_field_params = BL_CROSSREF_FIELD_PARAMS
  ),
  spell = list(
    id = "spell",
    label = "SPELL / ANPAD (Crossref ISSN)",
    backend = "crossref",
    auxiliary = FALSE,
    enabled_default = FALSE,
    base_url = "https://api.crossref.org/works",
    health_url = "https://api.crossref.org/works?rows=1",
    health_label = "Crossref (SciELO/SPELL)",
    page_size = 50L,
    max_batch_size = 20L,
    default_timeout = 30,
    retries = 2L,
    crossref_field_params = BL_CROSSREF_FIELD_PARAMS
  ),
  dialnet = list(
    id = "dialnet",
    label = "Dialnet (via OpenAlex)",
    backend = "openalex",
    auxiliary = FALSE,
    enabled_default = FALSE,
    base_url = "https://api.openalex.org/works",
    health_url = "https://api.openalex.org/works?per-page=1",
    health_label = "OpenAlex (Dialnet/TESEO)",
    page_size = 50L,
    max_batch_size = 50L,
    default_timeout = 30,
    retries = 2L,
    openalex_source_id = "S4306401293",
    openalex_field_filters = BL_OPENALEX_FIELD_FILTERS
  ),
  teseo = list(
    id = "teseo",
    label = "TESEO (ES Dissertations via OpenAlex)",
    backend = "openalex",
    auxiliary = FALSE,
    enabled_default = FALSE,
    base_url = "https://api.openalex.org/works",
    health_url = "https://api.openalex.org/works?per-page=1",
    health_label = "OpenAlex (Dialnet/TESEO)",
    page_size = 50L,
    max_batch_size = 50L,
    default_timeout = 30,
    retries = 2L,
    openalex_base_filter = "type:dissertation,authorships.institutions.country_code:ES",
    openalex_field_filters = BL_OPENALEX_FIELD_FILTERS
  ),
  bdtd = list(
    id = "bdtd",
    label = "BDTD (IBICT)",
    backend = "vufind",
    auxiliary = FALSE,
    enabled_default = TRUE,
    base_url = "https://bdtd.ibict.br/vufind/api/v1/search",
    health_url = "https://bdtd.ibict.br/vufind/api/v1/search?lookfor=teste&limit=1",
    health_label = "BDTD (IBICT)",
    page_size = 50L,
    max_batch_size = 50L,
    default_timeout = 30,
    retries = 2L,
    vufind_fields = BL_VUFIND_DEFAULT_FIELDS,
    vufind_field_types = BL_VUFIND_FIELD_TYPES,
    vufind_year_field = "publishDate",
    vufind_degree_field = "format"
  ),
  oasisbr = list(
    id = "oasisbr",
    label = "Oasisbr (IBICT)",
    backend = "vufind",
    auxiliary = FALSE,
    enabled_default = TRUE,
    base_url = "https://oasisbr.ibict.br/vufind/api/v1/search",
    health_url = "https://oasisbr.ibict.br/vufind/api/v1/search?lookfor=teste&limit=1",
    health_label = "Oasisbr (IBICT)",
    page_size = 50L,
    max_batch_size = 50L,
    default_timeout = 30,
    retries = 2L,
    vufind_fields = BL_VUFIND_DEFAULT_FIELDS,
    vufind_field_types = BL_VUFIND_FIELD_TYPES,
    vufind_year_field = "publishDate",
    vufind_degree_field = "format"
  ),
  lareferencia = list(
    id = "lareferencia",
    label = "LA Referencia",
    backend = "vufind",
    auxiliary = FALSE,
    enabled_default = TRUE,
    base_url = "https://www.lareferencia.info/vufind/api/v1/search",
    health_url = "https://www.lareferencia.info/vufind/api/v1/search?lookfor=salud&limit=1",
    health_label = "LA Referencia",
    page_size = 50L,
    max_batch_size = 50L,
    default_timeout = 30,
    retries = 2L,
    vufind_fields = BL_VUFIND_DEFAULT_FIELDS,
    vufind_field_types = BL_VUFIND_FIELD_TYPES,
    vufind_year_field = "publishDate",
    vufind_degree_field = "format"
  ),
  scielo_jats = list(
    id = "scielo_jats",
    label = "SciELO JATS XML Resolver",
    backend = "jats",
    auxiliary = TRUE,
    enabled_default = FALSE,
    base_url = "https://www.scielo.br/scielo.php",
    crossref_works_url = "https://api.crossref.org/works/",
    health_url = NULL,
    health_label = NULL,
    page_size = 1L,
    max_batch_size = 1L,
    default_timeout = 25,
    retries = 2L
  ),
  wikidata = list(
    id = "wikidata",
    label = "Wikidata Multilingual Lexicon",
    backend = "mediawiki",
    auxiliary = TRUE,
    enabled_default = FALSE,
    base_url = "https://www.wikidata.org/w/api.php",
    health_url = "https://www.wikidata.org/w/api.php?action=wbsearchentities&search=dengue&language=pt&format=json&limit=1",
    health_label = "Wikidata (PT/ES/EN)",
    page_size = 2L,
    max_batch_size = 2L,
    default_timeout = 8,
    retries = 0L
  )
)

#' Retrieve Effective Configuration for a Registered Source
#'
#' Merges canonical defaults from `BL_SOURCE_REGISTRY` with any runtime overrides
#' set via [bibliolatam_configure_source()] (`getOption("bibliolatam.source_overrides")`).
#'
#' @param source_id Character scalar source identifier.
#' @return Named list with effective source configuration.
#' @noRd
bl_get_source_config <- function(source_id) {
  sid <- tolower(trimws(as.character(source_id[1L])))
  if (!sid %in% names(BL_SOURCE_REGISTRY)) {
    stop(sprintf("Fonte desconhecida no registro: '%s'. Opcoes validas: %s",
                 sid, paste(names(BL_SOURCE_REGISTRY), collapse = ", ")), call. = FALSE)
  }
  cfg <- BL_SOURCE_REGISTRY[[sid]]
  ov_all <- getOption("bibliolatam.source_overrides", list())
  if (is.list(ov_all) && !is.null(ov_all[[sid]]) && is.list(ov_all[[sid]])) {
    ov <- ov_all[[sid]]
    for (nm in names(ov)) {
      cfg[[nm]] <- ov[[nm]]
    }
  }
  cfg
}

#' List Registered Online Sources and API Endpoints
#'
#' Returns a summary table of all bibliographic APIs and optional auxiliary
#' endpoints configured in `bibliolatam`, including active runtime overrides.
#'
#' @param include_auxiliary Logical. If `TRUE`, includes auxiliary resolvers
#'   (`scielo_jats` and `wikidata`). Default is `FALSE`.
#' @return A `data.frame` with columns `id`, `label`, `backend`, `base_url`,
#'   `page_size`, `default_timeout`, `retries`, `enabled_default`, and `has_override`.
#' @export
#' @examples
#' bibliolatam_sources()
#' bibliolatam_sources(include_auxiliary = TRUE)
bibliolatam_sources <- function(include_auxiliary = FALSE) {
  ov_all <- getOption("bibliolatam.source_overrides", list())
  ids <- names(BL_SOURCE_REGISTRY)
  if (!isTRUE(include_auxiliary)) {
    ids <- ids[!vapply(BL_SOURCE_REGISTRY[ids], function(x) isTRUE(x$auxiliary), logical(1L))]
  }

  rows <- lapply(ids, function(sid) {
    cfg <- bl_get_source_config(sid)
    has_ov <- is.list(ov_all) && !is.null(ov_all[[sid]]) && length(ov_all[[sid]]) > 0L
    data.frame(
      id = as.character(cfg$id),
      label = as.character(cfg$label),
      backend = as.character(cfg$backend),
      base_url = as.character(cfg$base_url),
      page_size = as.integer(cfg$page_size),
      default_timeout = as.numeric(cfg$default_timeout),
      retries = as.integer(cfg$retries),
      enabled_default = isTRUE(cfg$enabled_default),
      has_override = isTRUE(has_ov),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

#' Override or Reset Runtime Configuration for a Bibliographic Source
#'
#' Allows updating an API endpoint, DOI prefix list, OpenAlex source ID, page size,
#' timeout, or retry count at runtime (via `options(bibliolatam.source_overrides = ...)`)
#' without editing package source code when an upstream service changes.
#'
#' @param source Character scalar source ID (see [bibliolatam_sources()]).
#' @param ... Named configuration fields to override (e.g., `base_url`,
#'   `openalex_source_id`, `doi_prefixes`, `default_timeout`, `retries`, `page_size`).
#' @param reset Logical. If `TRUE`, clears overrides for `source` and restores defaults.
#' @return Invisibly returns the effective configuration list for `source`.
#' @export
#' @examples
#' old <- getOption("bibliolatam.source_overrides")
#' bibliolatam_configure_source("dialnet", default_timeout = 45)
#' bibliolatam_sources()$default_timeout[bibliolatam_sources()$id == "dialnet"]
#' bibliolatam_configure_source("dialnet", reset = TRUE)
#' options(bibliolatam.source_overrides = old)
bibliolatam_configure_source <- function(source, ..., reset = FALSE) {
  if (!is.character(source) || length(source) != 1L || !nzchar(trimws(source))) {
    stop("O argumento 'source' deve ser uma string nao vazia.", call. = FALSE)
  }
  sid <- tolower(trimws(source))
  if (!sid %in% names(BL_SOURCE_REGISTRY)) {
    stop(sprintf("Fonte desconhecida: '%s'. Opcoes validas: %s",
                 sid, paste(names(BL_SOURCE_REGISTRY), collapse = ", ")), call. = FALSE)
  }

  ov_all <- getOption("bibliolatam.source_overrides", list())
  if (!is.list(ov_all)) ov_all <- list()

  if (isTRUE(reset)) {
    ov_all[[sid]] <- NULL
  } else {
    updates <- list(...)
    if (length(updates) == 0L || is.null(names(updates)) || any(!nzchar(names(updates)))) {
      stop("Forneca pares nomeados para sobrescrever (ex.: base_url = 'https://...').", call. = FALSE)
    }
    cur <- if (is.list(ov_all[[sid]])) ov_all[[sid]] else list()
    for (nm in names(updates)) {
      cur[[nm]] <- updates[[nm]]
    }
    ov_all[[sid]] <- cur
  }

  options(bibliolatam.source_overrides = ov_all)
  invisible(bl_get_source_config(sid))
}
