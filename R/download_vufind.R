# ==============================================================================
# Exported VuFind Search Connectors: BDTD, Oasisbr, and LA Referencia
# ==============================================================================
# Low-level HTTP transport and record parsing live in R/backend_vufind.R.
# Endpoint URLs and field mappings live in R/search_registry.R.
# ==============================================================================

#' Search and download records from BDTD (IBICT)
#'
#' Queries the official REST API of the Biblioteca Digital Brasileira de Teses e
#' Dissertacoes (BDTD / IBICT), retrieves metadata records for doctoral theses and
#' master's dissertations, and parses them into a standardized `bibliometrixDB` data frame.
#'
#' @param query Character. Search terms or query expression (e.g. `"inteligencia artificial"`).
#' @param limit Integer. Maximum number of records to retrieve. Default is 50.
#' @param years Numeric/Integer vector. Year range e.g. `c(2020, 2024)` or single year `2022`. Default is `NULL`.
#' @param convert Logical. If `TRUE` (default), transforms the result into a canonical
#'   `bibliometrixDB` data frame using [as_bibliometrix()].
#' @param progress Logical. If `TRUE` (default), prints progress messages during pagination.
#' @param normalize_authors Logical. If `TRUE` (default), normalizes author names.
#' @param timeout Numeric. Maximum seconds before connection timeout. Default is 30.
#' @param degree Character scalar. Degree filter: `"all"` (default), `"doctoralThesis"`
#'   (doctoral theses only), or `"masterThesis"` (master's dissertations only).
#' @param field Character scalar. Search scope pushed down to VuFind: `"all"` (default),
#'   `"title"`, `"abstract"`, `"title_abstract"`, `"author"`, `"source"`, or `"subject"`.
#' @return A data frame with class \code{c("bibliometrixDB", "data.frame")} (when \code{convert = TRUE})
#'   or a standard \code{data.frame} (when \code{convert = FALSE}) containing BDTD thesis and dissertation records.
#' @export
#' @examples
#' \donttest{
#' tryCatch({
#'   df <- download_bdtd("inteligencia artificial", limit = 3L, progress = FALSE, timeout = 4)
#'   head(df[, c("AU", "TI", "PY")])
#' }, error = function(e) message("Service temporarily unavailable."))
#' }
download_bdtd <- function(query,
                          limit = 50L,
                          years = NULL,
                          convert = TRUE,
                          progress = TRUE,
                          normalize_authors = TRUE,
                          timeout = 30,
                          degree = c("all", "doctoralThesis", "masterThesis"),
                          field = c("all", "title", "abstract", "title_abstract", "author", "source", "subject")) {
  if (!is.character(query) || length(query) != 1L || !nzchar(trimws(query))) {
    stop("O argumento 'query' deve ser uma string de busca nao vazia.", call. = FALSE)
  }

  limit <- as.integer(limit)
  if (is.na(limit) || limit <= 0L) {
    stop("O argumento 'limit' deve ser um inteiro positivo.", call. = FALSE)
  }

  degree <- match.arg(degree)
  field <- match.arg(field)
  cfg <- bl_get_source_config("bdtd")
  deg_flt <- if (degree == "all") NULL else paste0("filter[]=", cfg$vufind_degree_field, ":", degree)
  s_type <- unname(cfg$vufind_field_types[[field]])

  page_size <- min(limit, as.integer(cfg$page_size))
  accumulated_records <- list()
  page <- 1L

  while (length(accumulated_records) < limit) {
    current_limit <- min(page_size, limit - length(accumulated_records))
    if (isTRUE(progress)) {
      message(sprintf("[BDTD API] Consultando pagina %d (buscando ate %d registros)...", page, limit))
    }

    resp <- query_vufind_api(
      cfg$base_url,
      query = query,
      limit = current_limit,
      page = page,
      years = years,
      timeout = timeout,
      extra_filters = deg_flt,
      search_type = s_type,
      retries = as.integer(cfg$retries)
    )

    batch <- resp$records
    if (length(batch) == 0L) {
      break
    }

    accumulated_records <- c(accumulated_records, batch)

    total_available <- suppressWarnings(as.integer(resp$resultCount))
    if (!is.na(total_available) && length(accumulated_records) >= total_available) {
      break
    }

    page <- page + 1L
  }

  if (length(accumulated_records) == 0L) {
    warning("Nenhum registro encontrado na BDTD para a consulta fornecida.", call. = FALSE)
    return(data.frame())
  }

  df <- parse_vufind_records(accumulated_records, dbsource = "bdtd", normalize_authors_flag = normalize_authors)
  if (nrow(df) > 0L && "DT" %in% names(df)) {
    if (degree == "doctoralThesis") {
      df <- df[df$DT == "THESIS", , drop = FALSE]
    } else if (degree == "masterThesis") {
      df <- df[df$DT == "DISSERTATION", , drop = FALSE]
    }
  }
  if (nrow(df) == 0L) {
    warning("Nenhum registro encontrado na BDTD para o filtro de grau selecionado.", call. = FALSE)
    return(data.frame())
  }

  if (isTRUE(convert)) {
    df <- as_bibliometrix(df, dbsource = "bdtd")
  }

  df
}

#' Search and download records from Oasisbr (IBICT)
#'
#' Queries the official REST API of the Portal Brasileiro de Acesso Aberto (Oasisbr / IBICT),
#' retrieves metadata records across scientific articles, theses, books, and conference papers,
#' and parses them into a standardized `bibliometrixDB` data frame.
#'
#' @param query Character. Search terms or query expression.
#' @param limit Integer. Maximum number of records to retrieve. Default is 50.
#' @param years Numeric/Integer vector. Year range e.g. `c(2020, 2024)` or single year `2022`. Default is `NULL`.
#' @param convert Logical. If `TRUE` (default), transforms the result into a canonical
#'   `bibliometrixDB` data frame using [as_bibliometrix()].
#' @param progress Logical. If `TRUE` (default), prints progress messages during pagination.
#' @param normalize_authors Logical. If `TRUE` (default), normalizes author names.
#' @param timeout Numeric. Maximum seconds before connection timeout. Default is 30.
#' @param field Character scalar. Search scope pushed down to VuFind: `"all"` (default),
#'   `"title"`, `"abstract"`, `"title_abstract"`, `"author"`, `"source"`, or `"subject"`.
#' @return A data frame with class \code{c("bibliometrixDB", "data.frame")} (when \code{convert = TRUE})
#'   or a standard \code{data.frame} (when \code{convert = FALSE}) containing Oasisbr multidisciplinary records.
#' @export
#' @examples
#' \donttest{
#' tryCatch({
#'   df <- download_oasisbr("energia solar", limit = 3L, progress = FALSE, timeout = 4)
#'   head(df[, c("AU", "TI", "PY")])
#' }, error = function(e) message("Service temporarily unavailable."))
#' }
download_oasisbr <- function(query,
                             limit = 50L,
                             years = NULL,
                             convert = TRUE,
                             progress = TRUE,
                             normalize_authors = TRUE,
                             timeout = 30,
                             field = c("all", "title", "abstract", "title_abstract", "author", "source", "subject")) {
  if (!is.character(query) || length(query) != 1L || !nzchar(trimws(query))) {
    stop("O argumento 'query' deve ser uma string de busca nao vazia.", call. = FALSE)
  }

  limit <- as.integer(limit)
  if (is.na(limit) || limit <= 0L) {
    stop("O argumento 'limit' deve ser um inteiro positivo.", call. = FALSE)
  }

  field <- match.arg(field)
  cfg <- bl_get_source_config("oasisbr")
  s_type <- unname(cfg$vufind_field_types[[field]])

  page_size <- min(limit, as.integer(cfg$page_size))
  accumulated_records <- list()
  page <- 1L

  while (length(accumulated_records) < limit) {
    current_limit <- min(page_size, limit - length(accumulated_records))
    if (isTRUE(progress)) {
      message(sprintf("[Oasisbr API] Consultando pagina %d (buscando ate %d registros)...", page, limit))
    }

    resp <- query_vufind_api(
      cfg$base_url,
      query = query,
      limit = current_limit,
      page = page,
      years = years,
      timeout = timeout,
      search_type = s_type,
      retries = as.integer(cfg$retries)
    )

    batch <- resp$records
    if (length(batch) == 0L) {
      break
    }

    accumulated_records <- c(accumulated_records, batch)

    total_available <- suppressWarnings(as.integer(resp$resultCount))
    if (!is.na(total_available) && length(accumulated_records) >= total_available) {
      break
    }

    page <- page + 1L
  }

  if (length(accumulated_records) == 0L) {
    warning("Nenhum registro encontrado no Oasisbr para a consulta fornecida.", call. = FALSE)
    return(data.frame())
  }

  df <- parse_vufind_records(accumulated_records, dbsource = "oasisbr", normalize_authors_flag = normalize_authors)

  if (isTRUE(convert)) {
    df <- as_bibliometrix(df, dbsource = "oasisbr")
  }

  df
}

#' Search and download records from LA Referencia
#'
#' Queries the official REST API of LA Referencia (Red Federada de Repositorios
#' Institucionales de Publicaciones Cientificas), retrieving metadata records
#' across 12 Latin American national repository networks, and parses them into
#' a standardized `bibliometrixDB` data frame.
#'
#' @param query Character. Search terms or query expression (e.g. `"vacina dengue"`).
#' @param limit Integer. Maximum number of records to retrieve. Default is 50.
#' @param years Numeric/Integer vector. Year range e.g. `c(2020, 2024)` or single year `2022`. Default is `NULL`.
#' @param convert Logical. If `TRUE` (default), transforms the result into a canonical
#'   `bibliometrixDB` data frame using [as_bibliometrix()].
#' @param progress Logical. If `TRUE` (default), prints progress messages during pagination.
#' @param normalize_authors Logical. If `TRUE` (default), normalizes author names.
#' @param timeout Numeric. Maximum seconds before connection timeout. Default is 30.
#' @param field Character scalar. Search scope pushed down to VuFind: `"all"` (default),
#'   `"title"`, `"abstract"`, `"title_abstract"`, `"author"`, `"source"`, or `"subject"`.
#' @return A data frame with class \code{c("bibliometrixDB", "data.frame")} (when \code{convert = TRUE})
#'   or a standard \code{data.frame} (when \code{convert = FALSE}) containing LA Referencia records.
#' @export
#' @examples
#' \donttest{
#' tryCatch({
#'   df <- download_lareferencia("salud publica", limit = 3L, progress = FALSE, timeout = 4)
#'   head(df[, c("AU", "TI", "PY")])
#' }, error = function(e) message("Service temporarily unavailable."))
#' }
download_lareferencia <- function(query,
                                  limit = 50L,
                                  years = NULL,
                                  convert = TRUE,
                                  progress = TRUE,
                                  normalize_authors = TRUE,
                                  timeout = 30,
                                  field = c("all", "title", "abstract", "title_abstract", "author", "source", "subject")) {
  if (!is.character(query) || length(query) != 1L || !nzchar(trimws(query))) {
    stop("O argumento 'query' deve ser uma string de busca nao vazia.", call. = FALSE)
  }

  limit <- as.integer(limit)
  if (is.na(limit) || limit <= 0L) {
    stop("O argumento 'limit' deve ser um inteiro positivo.", call. = FALSE)
  }

  field <- match.arg(field)
  cfg <- bl_get_source_config("lareferencia")
  s_type <- unname(cfg$vufind_field_types[[field]])

  page_size <- min(limit, as.integer(cfg$page_size))
  accumulated_records <- list()
  page <- 1L

  while (length(accumulated_records) < limit) {
    current_limit <- min(page_size, limit - length(accumulated_records))
    if (isTRUE(progress)) {
      message(sprintf("[LA Referencia API] Consultando pagina %d (buscando ate %d registros)...", page, limit))
    }

    resp <- query_vufind_api(
      cfg$base_url,
      query = query,
      limit = current_limit,
      page = page,
      years = years,
      timeout = timeout,
      search_type = s_type,
      retries = as.integer(cfg$retries)
    )

    batch <- resp$records
    if (length(batch) == 0L) {
      break
    }

    accumulated_records <- c(accumulated_records, batch)

    total_available <- suppressWarnings(as.integer(resp$resultCount))
    if (!is.na(total_available) && length(accumulated_records) >= total_available) {
      break
    }

    page <- page + 1L
  }

  if (length(accumulated_records) == 0L) {
    warning("Nenhum registro encontrado na LA Referencia para a consulta fornecida.", call. = FALSE)
    return(data.frame())
  }

  df <- parse_vufind_records(accumulated_records, dbsource = "lareferencia", normalize_authors_flag = normalize_authors)

  if (isTRUE(convert)) {
    df <- as_bibliometrix(df, dbsource = "lareferencia")
  }

  df
}
