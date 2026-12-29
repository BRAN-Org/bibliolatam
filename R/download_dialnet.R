#' Search and Download Dialnet Records via OpenAlex Index
#'
#' Queries the OpenAlex REST API filtered by the official Dialnet (Universidad de
#' La Rioja) source identifier (`S4306401293`, configured in [bibliolatam_sources()]),
#' retrieving open bibliographic metadata for Ibero-American journals and proceedings
#' indexed in Dialnet and harmonizing them into canonical `bibliometrixDB` format.
#'
#' @param query Character. Search terms or boolean expression (e.g. `"inteligencia artificial"`).
#' @param limit Integer. Maximum number of records to retrieve. Default is 50.
#' @param years Numeric/Integer vector. Year range e.g. `c(2020, 2024)` or single year `2022`. Default is `NULL`.
#' @param api_key Optional character scalar OpenAlex API key for expanded daily quota.
#'   Defaults to `getOption("bibliolatam.openalex_api_key", NULL)`.
#' @param convert Logical. If `TRUE` (default), transforms output into `bibliometrixDB` via [as_bibliometrix()].
#' @param progress Logical. If `TRUE` (default), prints progress messages.
#' @param normalize_authors Logical. If `TRUE` (default), normalizes author names via [normalize_authors()].
#' @param timeout Numeric. Maximum seconds per HTTP request. Default is 30.
#' @param work_type Character scalar. OpenAlex work type filter: `"all"` (default),
#'   `"article"`, or `"article|review"`.
#' @param open_access_only Logical. If `TRUE`, restricts results to Open Access works (`is_oa:true`). Default is `FALSE`.
#' @param languages Optional character vector of language labels/codes (e.g. `c("PORTUGUESE", "SPANISH")`)
#'   pushed down to OpenAlex's native `language:` filter. Default is `NULL`.
#' @param field Character scalar. Search scope pushed down to OpenAlex when supported:
#'   `"all"` (default), `"title"`, `"abstract"`, `"title_abstract"`, `"author"`, `"source"`, or `"subject"`.
#' @return A data frame with class `c("bibliometrixDB", "data.frame")` (when `convert = TRUE`)
#'   or a standard `data.frame` (when `convert = FALSE`) containing Dialnet records.
#' @export
#' @examples
#' \donttest{
#' tryCatch({
#'   df <- download_dialnet("bibliometria", limit = 3L, progress = FALSE, timeout = 10)
#'   head(df[, c("AU", "TI", "PY", "SO")])
#' }, error = function(e) message("Service temporarily unavailable."))
#' }
download_dialnet <- function(query,
                             limit = 50L,
                             years = NULL,
                             api_key = getOption("bibliolatam.openalex_api_key", NULL),
                             convert = TRUE,
                             progress = TRUE,
                             normalize_authors = TRUE,
                             timeout = 30,
                             work_type = c("all", "article", "article|review"),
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

  work_type <- match.arg(work_type)
  field <- match.arg(field)
  cfg <- bl_get_source_config("dialnet")
  src_id <- as.character(cfg$openalex_source_id)

  flt_parts <- paste0("locations.source.id:", src_id)
  if (work_type != "all") {
    flt_parts <- c(flt_parts, paste0("type:", work_type))
  }
  if (isTRUE(open_access_only)) {
    flt_parts <- c(flt_parts, "is_oa:true")
  }

  items <- query_openalex_works(
    query = query,
    filter_expr = paste(flt_parts, collapse = ","),
    limit = limit,
    years = years,
    api_key = api_key,
    timeout = timeout,
    progress = progress,
    label = "Dialnet",
    retries = as.integer(cfg$retries),
    languages = languages,
    field = field,
    base_url = cfg$base_url
  )

  if (length(items) == 0L) {
    warning("Nenhum registro encontrado no Dialnet para a consulta fornecida.", call. = FALSE)
    return(data.frame())
  }

  df <- parse_openalex_works(items, dbsource = "dialnet", normalize_authors_flag = normalize_authors)
  if (nrow(df) > limit) {
    df <- df[seq_len(limit), , drop = FALSE]
  }

  if (isTRUE(convert) && nrow(df) > 0L) {
    df <- as_bibliometrix(df, dbsource = "dialnet")
  }
  attr(df, "backend") <- paste0("openalex_dialnet_", src_id)
  df
}
