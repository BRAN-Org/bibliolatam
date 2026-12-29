#' Default Curated ISSNs of Brazilian Management, Accounting & Tourism Journals Indexed in SPELL
#'
#' @noRd
SPELL_FALLBACK_ISSNS <- c(
  "1982-7849", "0034-7590", "1807-7692", "1679-3951", "1982-3134",
  "2531-0488", "1809-2276", "1984-9230", "1678-6971", "1808-057X",
  "1808-2386", "1413-2311", "1983-4659", "1984-8196", "1677-7387",
  "1984-6266", "1984-4867", "2178-9010", "2177-8736", "1982-6486",
  "2236-1197", "1809-3337", "1982-2596", "1807-1775", "2177-6652",
  "1981-982X", "2318-9975", "1679-1827", "2237-4558", "1984-3925",
  "2175-5787", "2177-4986", "1980-4431", "1982-8756", "2179-8753",
  "1983-716X", "1981-3686", "2316-5812", "2236-417X", "2175-8077",
  "2176-5308", "1983-9480", "1981-0407", "2178-938X", "1984-6606",
  "2176-0756", "1982-7342", "2237-3667", "2175-2885", "1984-7556",
  "2316-2090", "1981-5484", "2178-8030", "2238-7315", "2317-8302",
  "2237-0463", "1984-6975", "2238-9148", "1806-4892", "2175-8069"
)

#' Load Curated SPELL Journal ISSN List
#'
#' @param areas Optional character vector of SPELL areas (`"admin"`, `"contab"`, `"turismo"`).
#' @return Character vector of ISSNs.
#' @noRd
get_spell_issns <- function(areas = NULL) {
  area_map <- list(
    admin = c("Administracao", "Administracao Publica"),
    contab = "Contabilidade",
    turismo = "Turismo"
  )
  target_areas <- if (!is.null(areas) && length(areas) > 0L) {
    unique(unlist(area_map[intersect(tolower(as.character(areas)), names(area_map))], use.names = FALSE))
  } else {
    character(0L)
  }

  csv_path <- system.file("extdata", "spell_issns.csv", package = "bibliolatam")
  if (!nzchar(csv_path) || !file.exists(csv_path)) {
    cand <- file.path("inst", "extdata", "spell_issns.csv")
    if (file.exists(cand)) csv_path <- cand
  }
  if (nzchar(csv_path) && file.exists(csv_path)) {
    df_issn <- tryCatch(utils::read.csv(csv_path, stringsAsFactors = FALSE), error = function(e) NULL)
    if (!is.null(df_issn) && "issn" %in% names(df_issn)) {
      if (length(target_areas) > 0L && "area" %in% names(df_issn)) {
        df_issn <- df_issn[trimws(as.character(df_issn$area)) %in% target_areas, , drop = FALSE]
      }
      vals <- trimws(as.character(df_issn$issn))
      vals <- vals[grepl("^[0-9]{4}-[0-9]{3}[0-9Xx]$", vals)]
      if (length(vals) > 0L) return(unique(vals))
      if (length(target_areas) > 0L) return(character(0L))
    }
  }
  SPELL_FALLBACK_ISSNS
}

#' Resolve SPELL ISSNs from Area Filter or Custom ISSN Text Input
#'
#' @param areas Character vector of area codes (`"admin"`, `"contab"`, `"turismo"`).
#' @param custom_issns Optional character string of comma/semicolon/space-separated ISSNs.
#' @return Character vector of ISSNs, or `NULL` when full default catalog should be used.
#' @noRd
resolve_spell_issns <- function(areas = c("admin", "contab", "turismo"),
                                custom_issns = NULL) {
  if (!is.null(custom_issns) && length(custom_issns) > 0L) {
    raw_txt <- paste(as.character(custom_issns), collapse = ",")
    if (nzchar(trimws(raw_txt))) {
      tokens <- trimws(unlist(strsplit(raw_txt, "[,;\\s]+", perl = TRUE)))
      tokens <- toupper(tokens[grepl("^[0-9]{4}-[0-9]{3}[0-9Xx]$", tokens)])
      if (length(tokens) > 0L) return(unique(tokens))
    }
  }

  all_areas <- c("admin", "contab", "turismo")
  clean_areas <- if (!is.null(areas)) intersect(tolower(trimws(as.character(areas))), all_areas) else character(0L)
  if (length(clean_areas) > 0L && !all(all_areas %in% clean_areas)) {
    return(get_spell_issns(areas = clean_areas))
  }
  NULL
}

#' Search and Download SPELL-Indexed Journal Articles via Crossref ISSN Catalog
#'
#' Queries the Crossref REST API filtered by a curated catalog of Brazilian Management,
#' Accounting, and Tourism journals indexed in SPELL/ANPAD (`inst/extdata/spell_issns.csv`),
#' returning standardized records in canonical `bibliometrixDB` format without scraping
#' or bypassing web gates.
#'
#' @param query Character. Search terms or query expression (e.g. `"governanca corporativa"`).
#' @param limit Integer. Maximum number of records to retrieve. Default is 50.
#' @param years Numeric/Integer vector. Year range e.g. `c(2020, 2024)` or single year `2022`. Default is `NULL`.
#' @param issns Optional character vector of journal ISSNs to query. Defaults to the curated SPELL ISSN catalog.
#' @param convert Logical. If `TRUE` (default), converts output to `bibliometrixDB` via [as_bibliometrix()].
#' @param progress Logical. If `TRUE` (default), prints progress messages.
#' @param normalize_authors Logical. If `TRUE` (default), normalizes author names via [normalize_authors()].
#' @param timeout Numeric. Maximum seconds per HTTP request. Default is 30.
#' @param mailto Character. Contact email sent in the Crossref Polite Pool `User-Agent` header.
#' @param field Character scalar. Search scope pushed down to Crossref: `"all"` (default),
#'   `"title"`, `"abstract"`, `"title_abstract"`, `"author"`, `"source"`, or `"subject"`.
#' @return A data frame with class `c("bibliometrixDB", "data.frame")` (when `convert = TRUE`)
#'   or a standard `data.frame` (when `convert = FALSE`) containing SPELL-indexed journal records.
#' @export
#' @examples
#' \donttest{
#' tryCatch({
#'   df <- download_spell("governanca", limit = 3L, progress = FALSE, timeout = 10)
#'   head(df[, c("AU", "TI", "PY", "SO")])
#' }, error = function(e) message("Service temporarily unavailable."))
#' }
download_spell <- function(query,
                           limit = 50L,
                           years = NULL,
                           issns = NULL,
                           convert = TRUE,
                           progress = TRUE,
                           normalize_authors = TRUE,
                           timeout = 30,
                           mailto = getOption("bibliolatam.crossref_mailto", "gabrielngama@gmail.com"),
                           field = c("all", "title", "abstract", "title_abstract", "author", "source", "subject")) {
  if (!is.character(query) || length(query) != 1L || !nzchar(trimws(query))) {
    stop("O argumento 'query' deve ser uma string de busca nao vazia.", call. = FALSE)
  }

  limit <- as.integer(limit)
  if (is.na(limit) || limit <= 0L) {
    stop("O argumento 'limit' deve ser um inteiro positivo.", call. = FALSE)
  }

  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("O pacote 'jsonlite' e necessario para consultas a API do Crossref/SPELL.", call. = FALSE)
  }

  field <- match.arg(field)
  cfg <- bl_get_source_config("spell")
  q_param <- unname(cfg$crossref_field_params[[field]])
  if (is.null(q_param) || is.na(q_param) || !nzchar(q_param)) q_param <- "query"

  target_issns <- if (!is.null(issns) && length(issns) > 0L) {
    unique(trimws(as.character(issns)))
  } else {
    get_spell_issns()
  }
  target_issns <- target_issns[nzchar(target_issns)]
  if (length(target_issns) == 0L) {
    stop("Nenhum ISSN valido informado para consulta SPELL.", call. = FALSE)
  }

  yr_filter <- ""
  if (!is.null(years) && length(years) > 0L) {
    y_vals <- suppressWarnings(as.integer(years))
    y_vals <- y_vals[!is.na(y_vals) & y_vals > 1500L & y_vals < 2500L]
    if (length(y_vals) > 0L) {
      yr_filter <- paste0(",from-pub-date:", min(y_vals), ",until-pub-date:", max(y_vals))
    }
  }

  # Split ISSNs into safe URL-length chunks from source registry
  chunk_size <- as.integer(cfg$max_batch_size)
  chunks <- split(target_issns, ceiling(seq_along(target_issns) / chunk_size))
  per_chunk_rows <- min(max(ceiling(limit / length(chunks)) + 10L, 15L), as.integer(cfg$page_size))

  ua_contact <- if (!is.null(mailto) && nzchar(trimws(mailto))) trimws(mailto) else NULL
  headers <- c("User-Agent" = bl_user_agent(contact = ua_contact))

  urls <- vapply(chunks, function(ch) {
    issn_flt <- paste0("issn:", ch, collapse = ",")
    paste0(
      cfg$base_url, "?", q_param, "=", utils::URLencode(query, reserved = TRUE),
      "&filter=", issn_flt, yr_filter,
      "&rows=", as.integer(per_chunk_rows)
    )
  }, character(1L))

  if (isTRUE(progress)) {
    message(sprintf("[SPELL/Crossref API] Consultando %d periodicos em %d lote(s)...",
                    length(target_issns), length(urls)))
  }

  responses <- bl_http_get_batch(urls, headers = headers, timeout = timeout, retries = as.integer(cfg$retries))

  accumulated_items <- list()
  for (raw_txt in responses) {
    if (is.null(raw_txt) || !nzchar(raw_txt) || !grepl("^\\{", trimws(raw_txt))) next
    parsed <- tryCatch(jsonlite::fromJSON(raw_txt, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(parsed) && identical(parsed$status, "ok") && length(parsed$message$items) > 0L) {
      accumulated_items <- c(accumulated_items, parsed$message$items)
    }
  }

  if (length(accumulated_items) == 0L) {
    warning("Nenhum registro encontrado para os periodicos SPELL na consulta fornecida.", call. = FALSE)
    return(data.frame())
  }

  # Sort by Crossref relevance score descending when available
  scores <- vapply(accumulated_items, function(it) {
    sc <- suppressWarnings(as.numeric(it$score))
    if (length(sc) == 1L && !is.na(sc)) sc else 0
  }, numeric(1L))
  accumulated_items <- accumulated_items[order(scores, decreasing = TRUE)]

  df <- parse_crossref_items(accumulated_items, normalize_authors_flag = normalize_authors)
  if ("DI" %in% names(df) && nrow(df) > 1L) {
    has_di <- !is.na(df$DI) & nzchar(df$DI)
    keep <- !has_di | !duplicated(toupper(df$DI))
    df <- df[keep, , drop = FALSE]
  }

  if (nrow(df) > limit) {
    df <- df[seq_len(limit), , drop = FALSE]
  }
  rownames(df) <- NULL

  if (isTRUE(convert) && nrow(df) > 0L) {
    df <- as_bibliometrix(df, dbsource = "spell")
  }

  df
}
