# ==============================================================================
# Crossref REST API Backend (Shared by SciELO and SPELL)
# ==============================================================================

#' Query Crossref Works REST API with Field Pushdown and Optional Sub-queries
#'
#' @param base_url Character scalar Crossref `/works` endpoint.
#' @param queries Character vector of positive search strings (up to 4 short
#'   sub-queries avoid BM25 dilution on multilingual OR expansions).
#' @param filter_expr Character scalar Crossref `filter=` value (e.g. DOI prefixes or ISSNs).
#' @param limit Integer maximum items to return.
#' @param years Optional numeric/integer vector of publication years.
#' @param query_param Character scalar Crossref search parameter (`"query"`,
#'   `"query.title"`, `"query.author"`, `"query.container-title"`, `"query.bibliographic"`).
#' @param mailto Optional contact email for the Crossref Polite Pool User-Agent.
#' @param timeout Numeric timeout in seconds.
#' @param retries Integer retry count.
#' @param progress Logical.
#' @param label Character label for progress messages.
#' @return List of Crossref work item lists (deduplicated by DOI and sorted by score when multi-query).
#' @noRd
query_crossref_works <- function(base_url = bl_get_source_config("scielo")$base_url,
                                 queries,
                                 filter_expr = "",
                                 limit = 50L,
                                 years = NULL,
                                 query_param = "query",
                                 mailto = getOption("bibliolatam.crossref_mailto", "gabrielngama@gmail.com"),
                                 timeout = 30,
                                 retries = 2L,
                                 progress = TRUE,
                                 label = "SciELO") {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop(sprintf("O pacote 'jsonlite' e necessario para consultas a API do Crossref/%s.", label), call. = FALSE)
  }

  q_vec <- unique(trimws(as.character(queries)))
  q_vec <- q_vec[nzchar(q_vec)]
  if (length(q_vec) == 0L) return(list())

  yr_filter <- ""
  if (!is.null(years) && length(years) > 0L) {
    y_vals <- suppressWarnings(as.integer(years))
    y_vals <- y_vals[!is.na(y_vals) & y_vals > 1500L & y_vals < 2500L]
    if (length(y_vals) > 0L) {
      yr_filter <- paste0(",from-pub-date:", min(y_vals), ",until-pub-date:", max(y_vals))
    }
  }

  flt_full <- paste0(filter_expr, yr_filter)
  flt_full <- sub("^,", "", flt_full)

  ua_contact <- if (!is.null(mailto) && nzchar(trimws(as.character(mailto[1L])))) {
    trimws(as.character(mailto[1L]))
  } else {
    NULL
  }
  headers <- c("User-Agent" = bl_user_agent(contact = ua_contact))

  # Single query: standard offset pagination
  if (length(q_vec) == 1L) {
    query <- q_vec[1L]
    page_size <- min(limit, 50L)
    accumulated_items <- list()
    offset <- 0L

    while (length(accumulated_items) < limit) {
      current_rows <- min(page_size, limit - length(accumulated_items))

      if (isTRUE(progress)) {
        message(sprintf("[%s API] Consultando registros %d a %d (buscando ate %d)...",
                        label, offset + 1L, offset + current_rows, limit))
      }

      req_url <- paste0(
        base_url,
        "?", query_param, "=", utils::URLencode(query),
        if (nzchar(flt_full)) paste0("&filter=", flt_full) else "",
        "&rows=", as.integer(current_rows),
        "&offset=", as.integer(offset)
      )

      raw_txt <- tryCatch(
        bl_http_get_text(req_url, headers = headers, timeout = timeout, retries = retries),
        error = function(e) {
          stop(sprintf("Falha de conexao com o endpoint Crossref/%s: %s", label, e$message), call. = FALSE)
        }
      )

      if (!nzchar(raw_txt) || !grepl("^\\{", trimws(raw_txt))) {
        stop(sprintf("Resposta invalida recebida da API %s/Crossref (formato nao-JSON).", label), call. = FALSE)
      }

      parsed <- tryCatch(
        jsonlite::fromJSON(raw_txt, simplifyVector = FALSE),
        error = function(e) {
          stop(sprintf("Falha ao interpretar JSON da API %s/Crossref: %s", label, e$message), call. = FALSE)
        }
      )

      if (!identical(parsed$status, "ok") || is.null(parsed$message$items)) {
        break
      }

      batch <- parsed$message$items
      if (length(batch) == 0L) {
        break
      }

      accumulated_items <- c(accumulated_items, batch)

      total_results <- suppressWarnings(as.integer(parsed$message[["total-results"]]))
      if (!is.na(total_results) && length(accumulated_items) >= total_results) {
        break
      }

      offset <- offset + length(batch)
    }

    return(accumulated_items)
  }

  # Multiple short sub-queries (e.g., multilingual OR terms): batch concurrently, dedup DOI, rank by score
  per_q_rows <- min(max(as.integer(ceiling(limit / length(q_vec)) + 10L), 15L), 50L)
  urls <- vapply(q_vec, function(q_sub) {
    paste0(
      base_url,
      "?", query_param, "=", utils::URLencode(q_sub),
      if (nzchar(flt_full)) paste0("&filter=", flt_full) else "",
      "&rows=", as.integer(per_q_rows)
    )
  }, character(1L))

  if (isTRUE(progress)) {
    message(sprintf("[%s API] Consultando %d variante(s) de busca em paralelo...", label, length(urls)))
  }

  responses <- bl_http_get_batch(urls, headers = headers, timeout = timeout, retries = retries)
  accumulated_items <- list()
  for (raw_txt in responses) {
    if (is.null(raw_txt) || !nzchar(raw_txt) || !grepl("^\\{", trimws(raw_txt))) next
    parsed <- tryCatch(jsonlite::fromJSON(raw_txt, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(parsed) && identical(parsed$status, "ok") && length(parsed$message$items) > 0L) {
      accumulated_items <- c(accumulated_items, parsed$message$items)
    }
  }

  if (length(accumulated_items) == 0L) return(list())

  scores <- vapply(accumulated_items, function(it) {
    sc <- suppressWarnings(as.numeric(it$score))
    if (length(sc) == 1L && !is.na(sc)) sc else 0
  }, numeric(1L))
  accumulated_items <- accumulated_items[order(scores, decreasing = TRUE)]

  dois_norm <- vapply(accumulated_items, function(it) {
    if (!is.null(it$DOI) && nzchar(trimws(as.character(it$DOI[1L])))) {
      toupper(trimws(as.character(it$DOI[1L])))
    } else {
      ""
    }
  }, character(1L))
  keep <- !nzchar(dois_norm) | !duplicated(dois_norm)
  accumulated_items <- accumulated_items[keep]

  if (length(accumulated_items) > limit) {
    accumulated_items <- accumulated_items[seq_len(limit)]
  }
  accumulated_items
}

#' Parse Crossref Work Items into Standardized Bibliometric Data Frame
#'
#' Extracts core bibliometric metadata plus citations (`TC`), affiliations (`C1`),
#' ISSN (`SN`), issue (`IS`), split page bounds (`BP`/`EP`), and publisher (`PU`).
#'
#' @param items List of work items returned by Crossref API.
#' @param normalize_authors_flag Logical.
#' @return A data.frame formatted for `as_bibliometrix()`.
#' @noRd
parse_crossref_items <- function(items, normalize_authors_flag = TRUE) {
  if (length(items) == 0L) {
    return(data.frame())
  }

  n <- length(items)
  titles <- character(n)
  authors <- character(n)
  affils <- character(n)
  sources <- character(n)
  publishers <- character(n)
  years <- character(n)
  abstracts <- character(n)
  keywords <- character(n)
  doctypes <- character(n)
  languages <- character(n)
  identifiers <- character(n)
  dois <- character(n)
  issns <- character(n)
  volumes <- character(n)
  issues <- character(n)
  bp <- character(n)
  ep <- character(n)
  cites <- numeric(n)

  for (i in seq_len(n)) {
    it <- items[[i]]

    # Title (TI)
    ti <- if (!is.null(it$title) && length(it$title) > 0L) {
      paste(unlist(it$title), collapse = " ")
    } else {
      NA_character_
    }
    titles[i] <- if (!is.na(ti) && nzchar(trimws(ti))) trimws(ti) else NA_character_

    # Authors (AU) & Affiliations (C1)
    au_vec <- character(0L)
    aff_vec <- character(0L)
    if (!is.null(it$author) && length(it$author) > 0L) {
      for (a in it$author) {
        if (!is.null(a$family) && nzchar(trimws(a$family))) {
          if (!is.null(a$given) && nzchar(trimws(a$given))) {
            au_vec <- c(au_vec, paste0(trimws(a$family), ", ", trimws(a$given)))
          } else {
            au_vec <- c(au_vec, trimws(a$family))
          }
        } else if (!is.null(a$name) && nzchar(trimws(a$name))) {
          au_vec <- c(au_vec, trimws(a$name))
        }
        if (!is.null(a$affiliation) && length(a$affiliation) > 0L) {
          for (af in a$affiliation) {
            if (is.list(af) && !is.null(af$name) && nzchar(trimws(as.character(af$name)))) {
              aff_vec <- c(aff_vec, trimws(as.character(af$name)))
            } else if (is.character(af) && nzchar(trimws(af[1L]))) {
              aff_vec <- c(aff_vec, trimws(af[1L]))
            }
          }
        }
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
    affils[i] <- if (length(aff_vec) > 0L) paste(unique(aff_vec), collapse = "; ") else NA_character_

    # Year (PY)
    py_val <- NA_character_
    issued_dates <- it$issued[["date-parts"]]
    pub_online <- it[["published-online"]][["date-parts"]]
    pub_print <- it[["published-print"]][["date-parts"]]
    created_dates <- it$created[["date-parts"]]

    date_src <- if (!is.null(issued_dates) && length(issued_dates) > 0L) {
      issued_dates[[1]]
    } else if (!is.null(pub_print) && length(pub_print) > 0L) {
      pub_print[[1]]
    } else if (!is.null(pub_online) && length(pub_online) > 0L) {
      pub_online[[1]]
    } else if (!is.null(created_dates) && length(created_dates) > 0L) {
      created_dates[[1]]
    } else {
      NULL
    }

    if (!is.null(date_src) && length(date_src) > 0L) {
      y_cand <- as.character(date_src[[1]])
      if (grepl("^[12][0-9]{3}$", y_cand)) {
        py_val <- y_cand
      }
    }
    years[i] <- py_val

    # Source / Journal (SO) & Publisher (PU)
    so_val <- NA_character_
    if (!is.null(it[["container-title"]]) && length(it[["container-title"]]) > 0L) {
      so_val <- toupper(trimws(it[["container-title"]][[1]]))
    } else if (!is.null(it[["short-container-title"]]) && length(it[["short-container-title"]]) > 0L) {
      so_val <- toupper(trimws(it[["short-container-title"]][[1]]))
    }
    if (is.na(so_val) || !nzchar(so_val)) {
      so_val <- "SCIELO"
    }
    sources[i] <- so_val
    publishers[i] <- if (!is.null(it$publisher) && nzchar(trimws(as.character(it$publisher[1L])))) {
      trimws(as.character(it$publisher[1L]))
    } else {
      NA_character_
    }

    # Abstract (AB)
    ab_val <- NA_character_
    if (!is.null(it$abstract) && nzchar(trimws(it$abstract))) {
      clean_ab <- gsub("<[^>]+>", " ", it$abstract)
      clean_ab <- gsub("\\s+", " ", clean_ab)
      ab_val <- trimws(clean_ab)
    }
    abstracts[i] <- ab_val

    # Subjects / Keywords (DE)
    de_val <- NA_character_
    if (!is.null(it$subject) && length(it$subject) > 0L) {
      subj_items <- unlist(it$subject)
      subj_items <- subj_items[nzchar(trimws(subj_items))]
      if (length(subj_items) > 0L) {
        de_val <- toupper(paste(unique(trimws(subj_items)), collapse = "; "))
      }
    }
    keywords[i] <- de_val

    # Document Type (DT)
    type_raw <- if (!is.null(it$type)) tolower(trimws(it$type)) else ""
    dt_val <- if (grepl("journal-article|article", type_raw)) {
      "ARTICLE"
    } else if (grepl("book-chapter", type_raw)) {
      "BOOK_CHAPTER"
    } else if (grepl("book", type_raw)) {
      "BOOK"
    } else if (grepl("proceedings|conference", type_raw)) {
      "CONFERENCE"
    } else {
      "ARTICLE"
    }
    doctypes[i] <- dt_val

    # Language (LA) - no hardcoded Portuguese fallback when Crossref omits language
    languages[i] <- bl_infer_language_label(
      raw_lang = it$language,
      title = titles[i],
      abstract = abstracts[i]
    )

    # DOI (DI), URL (UT), ISSN (SN)
    doi_val <- if (!is.null(it$DOI) && nzchar(trimws(it$DOI))) trimws(it$DOI) else NA_character_
    dois[i] <- doi_val
    identifiers[i] <- if (!is.na(doi_val)) paste0("https://doi.org/", doi_val) else NA_character_
    issns[i] <- if (!is.null(it$ISSN) && length(it$ISSN) > 0L && nzchar(trimws(as.character(it$ISSN[[1L]])))) {
      trimws(as.character(it$ISSN[[1L]]))
    } else {
      NA_character_
    }

    # Volume (VL), Issue (IS), Pages (BP/EP), Times Cited (TC)
    volumes[i] <- if (!is.null(it$volume) && nzchar(trimws(as.character(it$volume[1L])))) trimws(as.character(it$volume[1L])) else NA_character_
    issues[i] <- if (!is.null(it$issue) && nzchar(trimws(as.character(it$issue[1L])))) trimws(as.character(it$issue[1L])) else NA_character_

    pg_raw <- if (!is.null(it$page) && nzchar(trimws(as.character(it$page[1L])))) trimws(as.character(it$page[1L])) else NA_character_
    if (!is.na(pg_raw) && grepl("[-\u2013\u2014]", pg_raw)) {
      pg_parts <- strsplit(pg_raw, "[-\u2013\u2014]")[[1L]]
      bp[i] <- trimws(pg_parts[1L])
      ep_cand <- if (length(pg_parts) >= 2L) trimws(pg_parts[2L]) else ""
      ep[i] <- if (nzchar(ep_cand)) ep_cand else NA_character_
    } else {
      bp[i] <- pg_raw
      ep[i] <- NA_character_
    }

    tc_raw <- it[["is-referenced-by-count"]]
    cites[i] <- if (!is.null(tc_raw) && is.numeric(tc_raw) && !is.na(tc_raw[1L])) {
      as.numeric(tc_raw[1L])
    } else {
      0
    }
  }

  data.frame(
    TI = titles,
    AU = authors,
    SO = sources,
    PY = years,
    AB = abstracts,
    DE = keywords,
    DT = doctypes,
    LA = languages,
    UT = identifiers,
    DI = dois,
    SN = issns,
    VL = volumes,
    IS = issues,
    BP = bp,
    EP = ep,
    TC = cites,
    C1 = affils,
    PU = publishers,
    stringsAsFactors = FALSE
  )
}

#' Backward-compatible internal alias used by existing unit tests
#' @noRd
parse_crossref_scielo_items <- parse_crossref_items
