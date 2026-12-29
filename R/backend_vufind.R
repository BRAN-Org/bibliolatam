# ==============================================================================
# VuFind / Solr REST API Backend (Shared by BDTD, Oasisbr, and LA Referencia)
# ==============================================================================

#' Internal helper to query VuFind REST API
#'
#' @param base_url Character. API endpoint URL.
#' @param query Character. Search terms.
#' @param limit Integer. Number of records requested.
#' @param page Integer. Page number.
#' @param years Optional numeric/integer vector of publication years.
#' @param timeout Numeric. Seconds before timeout.
#' @param extra_filters Optional character vector of extra `filter[]=` clauses.
#' @param search_type Optional VuFind search `type=` parameter (`"AllFields"`,
#'   `"Title"`, `"Author"`, `"Subject"`).
#' @param retries Integer retry attempts on transient errors.
#' @return A list with parsed VuFind response or stops on error.
#' @noRd
query_vufind_api <- function(base_url,
                             query,
                             limit = 20L,
                             page = 1L,
                             years = NULL,
                             timeout = 30,
                             extra_filters = NULL,
                             search_type = NULL,
                             retries = 2L) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("O pacote 'jsonlite' e necessario para consultas a API da BDTD/Oasisbr. Instale com install.packages('jsonlite').", call. = FALSE)
  }

  fields <- paste0("field[]=", BL_VUFIND_DEFAULT_FIELDS)

  yr_filter <- character(0L)
  if (!is.null(years) && length(years) > 0L) {
    y_vals <- suppressWarnings(as.integer(years))
    y_vals <- y_vals[!is.na(y_vals) & y_vals > 1500L & y_vals < 2500L]
    if (length(y_vals) > 0L) {
      y_min <- min(y_vals)
      y_max <- max(y_vals)
      yr_filter <- paste0("filter[]=publishDate:[", y_min, "%20TO%20", y_max, "]")
    }
  }

  extra_flt <- if (!is.null(extra_filters) && length(extra_filters) > 0L) {
    as.character(extra_filters[nzchar(trimws(as.character(extra_filters)))])
  } else {
    character(0L)
  }

  type_param <- if (!is.null(search_type) && nzchar(trimws(as.character(search_type[1L]))) &&
                    !identical(trimws(as.character(search_type[1L])), "AllFields")) {
    paste0("type=", utils::URLencode(trimws(as.character(search_type[1L])), reserved = TRUE))
  } else {
    character(0L)
  }

  params <- paste(
    c(
      paste0("lookfor=", utils::URLencode(query)),
      type_param,
      paste0("limit=", as.integer(limit)),
      paste0("page=", as.integer(page)),
      yr_filter,
      extra_flt,
      fields
    ),
    collapse = "&"
  )

  req_url <- paste0(base_url, "?", params)

  raw_txt <- tryCatch(
    bl_http_get_text(
      url = req_url,
      headers = c("User-Agent" = bl_user_agent()),
      timeout = timeout,
      retries = retries
    ),
    error = function(e) {
      stop(sprintf("Falha de conexao com o endpoint IBICT/VuFind (%s): %s", base_url, e$message), call. = FALSE)
    }
  )

  # Strip occasional PHP/VuFind notice lines before JSON payload
  clean_txt <- sub("^[^{]*(\\{.*)$", "\\1", raw_txt)

  if (!nzchar(clean_txt) || !grepl("^\\{", clean_txt)) {
    stop("Resposta invalida recebida do portal IBICT (formato nao-JSON).", call. = FALSE)
  }

  parsed <- tryCatch(
    jsonlite::fromJSON(clean_txt, simplifyVector = FALSE),
    error = function(e) {
      stop(sprintf("Falha ao interpretar resposta JSON do IBICT: %s", e$message), call. = FALSE)
    }
  )

  if (!identical(parsed$status, "OK")) {
    msg <- if (!is.null(parsed$status)) parsed$status else "Status desconhecido"
    stop(sprintf("A API IBICT retornou status de erro: %s", msg), call. = FALSE)
  }

  parsed
}

#' Convert VuFind Records List into Standardized Bibliometric Data Frame
#'
#' Maps primary authors to `AU`, secondary/advisor entries to `RP` (keeping
#' advisors separated from authors in thesis records), and rescues DOIs from
#' `urls` when `cleanDoi` is missing.
#'
#' @param records List of records from VuFind API.
#' @param dbsource Character. One of `"bdtd"`, `"oasisbr"`, or `"lareferencia"`.
#' @param normalize_authors_flag Logical.
#' @return A data.frame formatted for `as_bibliometrix()`.
#' @noRd
parse_vufind_records <- function(records, dbsource = c("bdtd", "oasisbr", "lareferencia"), normalize_authors_flag = TRUE) {
  dbsource <- match.arg(dbsource)

  if (length(records) == 0L) {
    return(data.frame())
  }

  n <- length(records)
  titles <- character(n)
  authors <- character(n)
  advisors <- character(n)
  sources <- character(n)
  years <- character(n)
  abstracts <- character(n)
  keywords <- character(n)
  doctypes <- character(n)
  languages <- character(n)
  identifiers <- character(n)
  dois <- character(n)

  for (i in seq_len(n)) {
    r <- records[[i]]

    # Title (TI)
    ti <- if (!is.null(r$title)) as.character(r$title) else NA_character_
    titles[i] <- if (!is.na(ti) && nzchar(ti)) ti else NA_character_

    # Authors (AU) vs Secondary/Advisors (RP)
    au_vec <- character(0L)
    rp_vec <- character(0L)
    if (!is.null(r$authors)) {
      if (!is.null(r$authors$primary) && length(r$authors$primary) > 0L) {
        au_vec <- c(au_vec, names(r$authors$primary))
      }
      if (!is.null(r$authors$secondary) && length(r$authors$secondary) > 0L) {
        rp_vec <- c(rp_vec, names(r$authors$secondary))
      }
      if (length(au_vec) == 0L && !is.null(r$authors$corporate) && length(r$authors$corporate) > 0L) {
        au_vec <- c(au_vec, names(r$authors$corporate))
      }
    }
    if (length(au_vec) > 0L) {
      au_str <- paste(au_vec, collapse = "; ")
      if (isTRUE(normalize_authors_flag)) {
        au_str <- normalize_authors(au_str)
      }
      authors[i] <- au_str
    } else {
      authors[i] <- "ANONYMOUS"
    }

    if (length(rp_vec) > 0L) {
      rp_str <- paste(unique(rp_vec), collapse = "; ")
      if (isTRUE(normalize_authors_flag)) {
        rp_str <- normalize_authors(rp_str)
      }
      advisors[i] <- rp_str
    } else {
      advisors[i] <- NA_character_
    }

    # Year (PY)
    py_val <- NA_character_
    if (!is.null(r$publicationDates) && length(r$publicationDates) > 0L) {
      py_cand <- paste(unlist(r$publicationDates), collapse = " ")
      m <- regmatches(py_cand, regexpr("[12][0-9]{3}", py_cand))
      if (length(m) > 0L && nzchar(m)) py_val <- m
    }
    years[i] <- py_val

    # Source / Institution (SO)
    inst_val <- NA_character_
    if (!is.null(r$institutions) && length(r$institutions) > 0L) {
      inst_val <- toupper(trimws(paste(unlist(r$institutions), collapse = "; ")))
    }
    if (is.na(inst_val) || !nzchar(inst_val)) {
      if (dbsource == "bdtd") {
        inst_val <- "BDTD/IBICT"
      } else if (dbsource == "oasisbr") {
        inst_val <- "OASISBR/IBICT"
      } else {
        country_val <- if (!is.null(r$country) && nzchar(trimws(r$country))) toupper(trimws(r$country)) else ""
        inst_val <- if (nzchar(country_val)) paste0("LA REFERENCIA (", country_val, ")") else "LA REFERENCIA"
      }
    }
    sources[i] <- inst_val

    # Abstract (AB)
    ab_val <- NA_character_
    if (!is.null(r$summary) && length(r$summary) > 0L) {
      ab_val <- paste(unlist(r$summary), collapse = "\n\n")
    }
    abstracts[i] <- ab_val

    # Subjects / Keywords (DE)
    de_val <- NA_character_
    if (!is.null(r$subjects) && length(r$subjects) > 0L) {
      de_items <- unlist(r$subjects)
      de_items <- de_items[nzchar(trimws(de_items))]
      if (length(de_items) > 0L) {
        de_val <- toupper(paste(unique(trimws(de_items)), collapse = "; "))
      }
    }
    keywords[i] <- de_val

    # Document Type (DT)
    fmt_raw <- if (!is.null(r$formats) && length(r$formats) > 0L) {
      toupper(paste(unlist(r$formats), collapse = " "))
    } else {
      ""
    }

    if (dbsource == "bdtd") {
      doctypes[i] <- if (grepl("DISSERTA|MESTRADO|MASTER", fmt_raw)) {
        "DISSERTATION"
      } else {
        "THESIS"
      }
    } else {
      if (grepl("DISSERTA|MESTRADO|MASTER", fmt_raw)) {
        doctypes[i] <- "DISSERTATION"
      } else if (grepl("TESE|DOUTORADO|DOCTOR|PHD", fmt_raw)) {
        doctypes[i] <- "THESIS"
      } else if (grepl("ARTICL|ARTIGO|PERIODIC", fmt_raw)) {
        doctypes[i] <- "ARTICLE"
      } else if (grepl("BOOK|LIVRO|LIBRO|CAPITULO|CHAPTER", fmt_raw)) {
        doctypes[i] <- "BOOK"
      } else if (grepl("CONFEREN|CONGRESS|ANAIS|EVENT", fmt_raw)) {
        doctypes[i] <- "CONFERENCE"
      } else {
        doctypes[i] <- "MISCELLANEOUS"
      }
    }

    # Language (LA) - no hardcoded Portuguese fallback; bilingual records prefer primary title language
    raw_langs <- if (!is.null(r$languages) && length(r$languages) > 0L) {
      unlist(r$languages, use.names = FALSE)
    } else {
      NULL
    }
    languages[i] <- bl_infer_language_label(
      raw_lang = raw_langs,
      title = titles[i],
      abstract = abstracts[i]
    )

    # URLs -> Identifier (UT) and DOI fallback
    all_urls <- character(0L)
    if (!is.null(r$urls) && length(r$urls) > 0L) {
      for (u_item in r$urls) {
        if (is.list(u_item) && !is.null(u_item$url)) {
          all_urls <- c(all_urls, as.character(u_item$url[1L]))
        } else if (is.character(u_item) && nzchar(trimws(u_item[1L]))) {
          all_urls <- c(all_urls, trimws(u_item[1L]))
        }
      }
    }
    ut_val <- if (length(all_urls) > 0L && nzchar(all_urls[1L])) all_urls[1L] else NA_character_
    if (is.na(ut_val) || !nzchar(ut_val)) {
      ut_val <- if (!is.null(r$id)) as.character(r$id) else NA_character_
    }
    identifiers[i] <- ut_val

    # DOI (DI) from cleanDoi or rescued from doi.org URLs (preserving original casing)
    doi_val <- NA_character_
    if (!is.null(r$cleanDoi) && length(r$cleanDoi) > 0L && nzchar(trimws(as.character(r$cleanDoi[[1L]])))) {
      doi_val <- trimws(as.character(r$cleanDoi[[1L]]))
    } else if (length(all_urls) > 0L) {
      doi_hits <- grep("doi\\.org/10\\.", all_urls, ignore.case = TRUE, value = TRUE)
      if (length(doi_hits) > 0L) {
        ext <- sub("^https?://(dx\\.)?doi\\.org/", "", doi_hits[1L], ignore.case = TRUE)
        ext <- sub("[?#].*$", "", trimws(ext))
        if (grepl("^10\\.[0-9]{4,}/", ext)) {
          doi_val <- ext
        }
      }
    }
    dois[i] <- doi_val
  }

  df <- data.frame(
    TI = titles,
    AU = authors,
    SO = sources,
    PY = years,
    AB = abstracts,
    DE = keywords,
    DT = doctypes,
    LA = languages,
    UT = identifiers,
    stringsAsFactors = FALSE
  )

  if (any(!is.na(advisors) & nzchar(advisors))) {
    df$RP <- advisors
  }
  if (any(!is.na(dois) & nzchar(dois))) {
    df$DI <- dois
  }

  df
}
