#' Resolve SciELO collection codes or raw DOI prefixes
#'
#' Reads canonical national collection DOI prefixes from `BL_SOURCE_REGISTRY$scielo$doi_prefixes`
#' (honoring runtime overrides set via [bibliolatam_configure_source()]).
#'
#' @param collections Character vector of country codes (`"br"`, `"cl"`, `"es"`, `"cr"`, `"pe"`, `"uy"`),
#'   `"all"`, or raw Crossref DOI prefixes (e.g. `"10.1590"`).
#' @return Character vector of unique Crossref DOI prefixes.
#' @noRd
resolve_scielo_prefixes <- function(collections = names(bl_get_source_config("scielo")$doi_prefixes)) {
  sc_prefixes <- bl_get_source_config("scielo")$doi_prefixes
  if (is.null(collections) || !is.character(collections) || length(collections) == 0L) {
    stop("O argumento 'collections' deve especificar ao menos uma colecao ou prefixo DOI valido do SciELO.", call. = FALSE)
  }

  tokens <- tolower(trimws(collections))
  tokens <- tokens[nzchar(tokens)]
  if (length(tokens) == 0L) {
    stop("O argumento 'collections' deve especificar ao menos uma colecao ou prefixo DOI valido do SciELO.", call. = FALSE)
  }

  if ("all" %in% tokens) {
    return(unname(sc_prefixes))
  }

  resolved <- character(0L)
  for (tok in tokens) {
    if (tok %in% names(sc_prefixes)) {
      resolved <- c(resolved, unname(sc_prefixes[[tok]]))
    } else if (grepl("^10\\.[0-9]{4,}$", tok)) {
      resolved <- c(resolved, tok)
    }
  }

  resolved <- unique(resolved)
  if (length(resolved) == 0L) {
    stop(
      sprintf(
        "Nenhuma colecao SciELO valida especificada. Escolha entre: %s (ou 'all').",
        paste(names(sc_prefixes), collapse = ", ")
      ),
      call. = FALSE
    )
  }
  resolved
}

#' Search and download records from SciELO via Crossref API
#'
#' Queries the Crossref REST API filtered by official SciELO national DOI prefixes
#' (read from [bibliolatam_sources()]), retrieving metadata records for peer-reviewed
#' journal articles across SciELO collections and parsing them into a standardized
#' `bibliometrixDB` data frame (including `TC`, `C1`, `SN`, `IS`, `BP`/`EP`, and `PU`).
#'
#' @param query Character. Search terms or query expression (e.g. `"dengue vacina"`).
#' @param limit Integer. Maximum number of records to retrieve. Default is 50.
#' @param years Numeric/Integer vector. Year range e.g. `c(2020, 2024)` or single year `2022`. Default is `NULL`.
#' @param enrich_references Logical. If `TRUE`, retrieves full JATS XML for returned DOIs
#'   via [download_scielo_jats()] and enriches the `CR` (Cited References) field. Default is `FALSE`.
#' @param convert Logical. If `TRUE` (default), transforms the result into a canonical
#'   `bibliometrixDB` data frame using [as_bibliometrix()].
#' @param progress Logical. If `TRUE` (default), prints progress messages during pagination.
#' @param normalize_authors Logical. If `TRUE` (default), normalizes author names.
#' @param timeout Numeric. Maximum seconds before connection timeout. Default is 30.
#' @param collections Character vector. SciELO national collections to query. Supported codes:
#'   `"br"` (10.1590), `"cl"` (10.4067), `"es"` (10.4321), `"cr"` (10.15517),
#'   `"pe"` (10.17843), `"uy"` (10.26461), `"all"`, or raw Crossref DOI prefixes.
#'   Defaults to all configured collections.
#' @param field Character scalar. Search scope pushed down to Crossref: `"all"` (default),
#'   `"title"`, `"abstract"`, `"title_abstract"`, `"author"`, `"source"`, or `"subject"`.
#' @param mailto Optional contact email for the Crossref Polite Pool `User-Agent`.
#' @return A data frame with class \code{c("bibliometrixDB", "data.frame")} (when \code{convert = TRUE})
#'   or a standard \code{data.frame} (when \code{convert = FALSE}) containing retrieved SciELO records, optionally enriched with cited references (\code{CR}).
#' @export
#' @examples
#' \donttest{
#' tryCatch({
#'   df <- download_scielo_search("dengue", limit = 3L, progress = FALSE, timeout = 10)
#'   head(df[, c("AU", "TI", "PY")])
#' }, error = function(e) message("Service temporarily unavailable."))
#' }
download_scielo_search <- function(query,
                                   limit = 50L,
                                   years = NULL,
                                   enrich_references = FALSE,
                                   convert = TRUE,
                                   progress = TRUE,
                                   normalize_authors = TRUE,
                                   timeout = 30,
                                   collections = names(bl_get_source_config("scielo")$doi_prefixes),
                                   field = c("all", "title", "abstract", "title_abstract", "author", "source", "subject"),
                                   mailto = getOption("bibliolatam.crossref_mailto", "gabrielngama@gmail.com")) {
  if (!is.character(query) || length(query) != 1L || !nzchar(trimws(query))) {
    stop("O argumento 'query' deve ser uma string de busca nao vazia.", call. = FALSE)
  }

  limit <- as.integer(limit)
  if (is.na(limit) || limit <= 0L) {
    stop("O argumento 'limit' deve ser um inteiro positivo.", call. = FALSE)
  }

  field <- match.arg(field)
  cfg <- bl_get_source_config("scielo")
  scielo_prefixes <- resolve_scielo_prefixes(collections)
  prefix_filter <- paste0("prefix:", scielo_prefixes, collapse = ",")
  q_param <- unname(cfg$crossref_field_params[[field]])
  if (is.null(q_param) || is.na(q_param) || !nzchar(q_param)) q_param <- "query"

  accumulated_items <- query_crossref_works(
    base_url = cfg$base_url,
    queries = query,
    filter_expr = prefix_filter,
    limit = limit,
    years = years,
    query_param = q_param,
    mailto = mailto,
    timeout = timeout,
    retries = as.integer(cfg$retries),
    progress = progress,
    label = "SciELO"
  )

  if (length(accumulated_items) == 0L) {
    warning("Nenhum registro encontrado no SciELO para a consulta fornecida.", call. = FALSE)
    return(data.frame())
  }

  df <- parse_crossref_items(accumulated_items, normalize_authors_flag = normalize_authors)

  if (isTRUE(enrich_references) && nrow(df) > 0L) {
    valid_dois <- df$DI[!is.na(df$DI) & nzchar(trimws(df$DI))]
    if (length(valid_dois) > 0L) {
      if (isTRUE(progress)) {
        message(sprintf("[SciELO JATS] Enriquecendo %d artigos com referencias citadas (CR)...", length(valid_dois)))
      }
      enriched_jats <- tryCatch(
        download_scielo_jats(valid_dois, parse = TRUE, progress = progress, timeout = timeout),
        error = function(e) {
          warning(sprintf("Falha ao enriquecer referencias citadas via JATS: %s", e$message), call. = FALSE)
          NULL
        }
      )
      if (!is.null(enriched_jats) && "CR" %in% names(enriched_jats) && "DI" %in% names(enriched_jats)) {
        clean_jats_di <- toupper(trimws(as.character(enriched_jats$DI)))
        clean_df_di <- toupper(trimws(as.character(df$DI)))
        if (!"CR" %in% names(df)) {
          df$CR <- NA_character_
        }
        for (k in seq_len(nrow(df))) {
          curr_di <- clean_df_di[k]
          if (!is.na(curr_di) && nzchar(curr_di)) {
            match_idx <- which(clean_jats_di == curr_di)
            if (length(match_idx) > 0L) {
              cr_val <- enriched_jats$CR[match_idx[1]]
              if (!is.na(cr_val) && nzchar(trimws(as.character(cr_val)))) {
                df$CR[k] <- as.character(cr_val)
              }
            }
          }
        }
      }
    }
  }

  if (isTRUE(convert)) {
    df <- as_bibliometrix(df, dbsource = "scielo")
  }

  df
}
