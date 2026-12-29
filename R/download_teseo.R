#' Search and Download Spanish Doctoral Theses (TESEO / OpenAlex ES Dissertations)
#'
#' Queries Spanish doctoral dissertation records via the OpenAlex REST API filtered by
#' `type:dissertation` and Spanish institutional affiliation (`country_code:ES`, configured
#' in [bibliolatam_sources()]), harmonizing titles, authors, universities (`SO`), abstracts,
#' descriptors, and years into canonical `bibliometrixDB` format with `DT = "THESIS"`
#' and `dbsource = "teseo"`.
#'
#' @param query Character. Search terms or boolean expression (e.g. `"inteligencia artificial"`).
#' @param limit Integer. Maximum number of records to retrieve. Default is 50.
#' @param years Numeric/Integer vector. Year range e.g. `c(2018, 2025)` or single year `2022`. Default is `NULL`.
#' @param api_key Optional character scalar OpenAlex API key for expanded daily quota.
#'   Defaults to `getOption("bibliolatam.openalex_api_key", NULL)`.
#' @param convert Logical. If `TRUE` (default), transforms output into `bibliometrixDB` via [as_bibliometrix()].
#' @param progress Logical. If `TRUE` (default), prints progress messages.
#' @param normalize_authors Logical. If `TRUE` (default), normalizes author names via [normalize_authors()].
#' @param timeout Numeric. Maximum seconds per HTTP request. Default is 30.
#' @param open_access_only Logical. If `TRUE`, restricts results to Open Access dissertations (`is_oa:true`). Default is `FALSE`.
#' @param languages Optional character vector of language labels/codes (e.g. `c("PORTUGUESE", "SPANISH")`)
#'   pushed down to OpenAlex's native `language:` filter. Default is `NULL`.
#' @param field Character scalar. Search scope pushed down to OpenAlex when supported:
#'   `"all"` (default), `"title"`, `"abstract"`, `"title_abstract"`, `"author"`, `"source"`, or `"subject"`.
#' @return A data frame with class `c("bibliometrixDB", "data.frame")` (when `convert = TRUE`)
#'   or a standard `data.frame` (when `convert = FALSE`) containing Spanish doctoral thesis records.
#' @export
#' @examples
#' \donttest{
#' tryCatch({
#'   df <- download_teseo("educacion", limit = 3L, progress = FALSE, timeout = 10)
#'   head(df[, c("AU", "TI", "PY", "SO")])
#' }, error = function(e) message("Service temporarily unavailable."))
#' }
download_teseo <- function(query,
                           limit = 50L,
                           years = NULL,
                           api_key = getOption("bibliolatam.openalex_api_key", NULL),
                           convert = TRUE,
                           progress = TRUE,
                           normalize_authors = TRUE,
                           timeout = 30,
                           open_access_only = FALSE,
                           languages = NULL,
                           field = c("all", "title", "abstract", "title_abstract", "author", "source", "subject")) {
  if (!is.character(query) || length(query) != 1L || !nzchar(trimws(query))) {
    stop("O argumento 'query' deve ser uma string de busca nao vazia.", call. = FALSE)
  }

  limit <- as.integer(limit)
  if (is.na(limit) || limit <= 0L) {
    stop("O argumento 'limit' deve ser um inteiro positivo.", call. = FALSE)
  }

  field <- match.arg(field)
  cfg <- bl_get_source_config("teseo")
  flt_parts <- as.character(cfg$openalex_base_filter)
  if (isTRUE(open_access_only)) {
    flt_parts <- paste0(flt_parts, ",is_oa:true")
  }

  items <- query_openalex_works(
    query = query,
    filter_expr = flt_parts,
    limit = limit,
    years = years,
    api_key = api_key,
    timeout = timeout,
    progress = progress,
    label = "TESEO",
    retries = as.integer(cfg$retries),
    languages = languages,
    field = field,
    base_url = cfg$base_url
  )

  if (length(items) == 0L) {
    warning("Nenhum registro encontrado para teses espanholas (TESEO) na consulta fornecida.", call. = FALSE)
    return(data.frame())
  }

  df <- parse_openalex_works(items, dbsource = "teseo", normalize_authors_flag = normalize_authors)
  df$DT <- "THESIS"
  if (nrow(df) > limit) {
    df <- df[seq_len(limit), , drop = FALSE]
  }

  if (isTRUE(convert) && nrow(df) > 0L) {
    df <- as_bibliometrix(df, dbsource = "teseo")
  }
  attr(df, "backend") <- "openalex_es_dissertations"
  df
}
