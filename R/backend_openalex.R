# ==============================================================================
# OpenAlex Works REST API Backend (Shared by Dialnet and TESEO)
# ==============================================================================

#' Reconstruct Plain Text Abstract from OpenAlex Inverted Index
#'
#' @param inv_idx Named list mapping tokens to 0-based integer positions.
#' @return Character scalar abstract or `NA_character_`.
#' @noRd
reconstruct_openalex_abstract <- function(inv_idx) {
  if (is.null(inv_idx) || !is.list(inv_idx) || length(inv_idx) == 0L) {
    return(NA_character_)
  }
  positions <- unlist(inv_idx, use.names = FALSE)
  if (length(positions) == 0L) return(NA_character_)
  positions <- suppressWarnings(as.integer(positions))
  positions <- positions[!is.na(positions) & positions >= 0L]
  if (length(positions) == 0L) return(NA_character_)

  words <- character(max(positions) + 1L)
  for (tok in names(inv_idx)) {
    pos_vec <- suppressWarnings(as.integer(unlist(inv_idx[[tok]], use.names = FALSE)))
    pos_vec <- pos_vec[!is.na(pos_vec) & pos_vec >= 0L]
    if (length(pos_vec) > 0L) {
      words[pos_vec + 1L] <- tok
    }
  }
  words <- words[nzchar(words)]
  if (length(words) == 0L) return(NA_character_)
  paste(words, collapse = " ")
}

#' Query OpenAlex Works REST API with Cursor Pagination and Field Filters
#'
#' Uses cursor-based pagination (`cursor=*` -> `meta$next_cursor`) to bypass
#' OpenAlex's 10,000-result offset limit on `page=`, and supports native field
#' filters (`title.search`, `abstract.search`, `title_and_abstract.search`,
#' `raw_author_name.search`).
#'
#' @param query Character scalar search query.
#' @param filter_expr Character scalar OpenAlex filter expression.
#' @param limit Integer maximum number of works to fetch.
#' @param years Optional integer vector for publication year filter.
#' @param api_key Optional OpenAlex API key.
#' @param timeout Numeric timeout in seconds.
#' @param progress Logical.
#' @param label Character label for progress messages.
#' @param retries Integer retries.
#' @param languages Optional character vector of language labels/codes for native pushdown.
#' @param field Character scalar field scope (`"all"`, `"title"`, `"abstract"`, `"title_abstract"`, `"author"`, `"source"`, `"subject"`).
#' @param base_url Optional override for OpenAlex `/works` endpoint.
#' @return List of OpenAlex work objects.
#' @noRd
query_openalex_works <- function(query,
                                 filter_expr = NULL,
                                 limit = 50L,
                                 years = NULL,
                                 api_key = getOption("bibliolatam.openalex_api_key", NULL),
                                 timeout = 30,
                                 progress = TRUE,
                                 label = "OpenAlex",
                                 retries = 2L,
                                 languages = NULL,
                                 field = "all",
                                 base_url = bl_get_source_config("dialnet")$base_url) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("O pacote 'jsonlite' e necessario para consultas a API OpenAlex.", call. = FALSE)
  }

  filters <- character(0L)
  if (!is.null(filter_expr) && nzchar(trimws(filter_expr))) {
    filters <- c(filters, trimws(filter_expr))
  }
  if (!is.null(years) && length(years) > 0L) {
    y_vals <- suppressWarnings(as.integer(years))
    y_vals <- y_vals[!is.na(y_vals) & y_vals > 1500L & y_vals < 2500L]
    if (length(y_vals) > 0L) {
      filters <- c(filters, sprintf("publication_year:%d-%d", min(y_vals), max(y_vals)))
    }
  }
  iso_langs <- bl_map_lang_to_iso2(languages)
  if (length(iso_langs) > 0L) {
    filters <- c(filters, paste0("language:", paste(iso_langs, collapse = "|")))
  }

  # Apply native field filter when supported; otherwise keep standard full-text `search=`
  oa_field_key <- if (!is.null(field) && nzchar(as.character(field[1L]))) tolower(trimws(as.character(field[1L]))) else "all"
  field_filter_name <- if (oa_field_key %in% names(BL_OPENALEX_FIELD_FILTERS)) {
    unname(BL_OPENALEX_FIELD_FILTERS[[oa_field_key]])
  } else {
    ""
  }
  use_field_filter <- nzchar(field_filter_name) && !grepl("\\b(AND|OR|NOT)\\b", query)
  if (use_field_filter) {
    q_clean_flt <- gsub(",", " ", trimws(query), fixed = TRUE)
    filters <- c(filters, paste0(field_filter_name, ":", q_clean_flt))
  }

  page_size <- min(limit, as.integer(bl_get_source_config("dialnet")$page_size))
  accumulated <- list()
  cursor_val <- "*"
  page_num <- 1L
  headers <- c("User-Agent" = bl_user_agent())

  while (length(accumulated) < limit) {
    per_page <- min(page_size, limit - length(accumulated))
    if (isTRUE(progress)) {
      message(sprintf("[%s API] Consultando pagina %d (buscando ate %d registros)...",
                      label, page_num, limit))
    }

    params <- character(0L)
    if (!use_field_filter) {
      params <- c(params, paste0("search=", utils::URLencode(query, reserved = TRUE)))
    }
    params <- c(
      params,
      paste0("per-page=", as.integer(per_page)),
      paste0("cursor=", utils::URLencode(cursor_val, reserved = TRUE))
    )
    if (length(filters) > 0L) {
      params <- c(params, paste0("filter=", utils::URLencode(paste(filters, collapse = ","), reserved = FALSE)))
    }
    if (!is.null(api_key) && is.character(api_key) && nzchar(trimws(api_key[1L]))) {
      params <- c(params, paste0("api_key=", utils::URLencode(trimws(api_key[1L]), reserved = TRUE)))
    }

    req_url <- paste0(base_url, "?", paste(params, collapse = "&"))
    raw_txt <- tryCatch(
      bl_http_get_text(req_url, headers = headers, timeout = timeout, retries = retries),
      error = function(e) {
        stop(sprintf("Falha de conexao com %s/OpenAlex: %s", label, e$message), call. = FALSE)
      }
    )

    if (!nzchar(raw_txt) || !grepl("^\\{", trimws(raw_txt))) {
      stop(sprintf("Resposta invalida recebida de %s/OpenAlex (formato nao-JSON).", label), call. = FALSE)
    }

    parsed <- tryCatch(
      jsonlite::fromJSON(raw_txt, simplifyVector = FALSE),
      error = function(e) {
        stop(sprintf("Falha ao interpretar JSON de %s/OpenAlex: %s", label, e$message), call. = FALSE)
      }
    )

    batch <- parsed$results
    if (is.null(batch) || length(batch) == 0L) {
      break
    }

    accumulated <- c(accumulated, batch)

    total_count <- suppressWarnings(as.integer(parsed$meta$count))
    if (!is.na(total_count) && length(accumulated) >= total_count) {
      break
    }
    if (length(batch) < per_page) {
      break
    }

    next_cursor <- parsed$meta$next_cursor
    if (is.null(next_cursor) || !nzchar(trimws(as.character(next_cursor[1L])))) {
      break
    }
    cursor_val <- trimws(as.character(next_cursor[1L]))
    page_num <- page_num + 1L
  }

  accumulated
}

#' Parse OpenAlex Work Items into Canonical Bibliometric Data Frame
#'
#' @param items List of OpenAlex work objects.
#' @param dbsource Character scalar database tag.
#' @param normalize_authors_flag Logical.
#' @return A data.frame ready for `as_bibliometrix()`.
#' @noRd
parse_openalex_works <- function(items, dbsource = "dialnet", normalize_authors_flag = TRUE) {
  if (length(items) == 0L) return(data.frame())

  n <- length(items)
  titles <- character(n)
  authors <- character(n)
  corresp <- character(n)
  sources <- character(n)
  years <- character(n)
  abstracts <- character(n)
  keywords <- character(n)
  doctypes <- character(n)
  languages <- character(n)
  dois <- character(n)
  cites <- numeric(n)
  issns <- character(n)
  volumes <- character(n)
  issues <- character(n)
  bp <- character(n)
  ep <- character(n)
  affils <- character(n)
  uts <- character(n)

  safe_chr_val <- function(x) {
    if (is.null(x) || length(x) == 0L || (is.list(x) && length(x) == 0L)) return(NA_character_)
    v <- suppressWarnings(as.character(unlist(x, use.names = FALSE))[1L])
    if (is.na(v) || !nzchar(trimws(v))) return(NA_character_)
    trimws(v)
  }

  for (i in seq_len(n)) {
    it <- items[[i]]

    ti <- if (!is.null(it$title) && nzchar(trimws(as.character(it$title)))) {
      trimws(gsub("<[^>]+>", " ", as.character(it$title)))
    } else if (!is.null(it$display_name) && nzchar(trimws(as.character(it$display_name)))) {
      trimws(as.character(it$display_name))
    } else {
      NA_character_
    }
    titles[i] <- ti

    au_vec <- character(0L)
    rp_vec <- character(0L)
    aff_vec <- character(0L)
    if (!is.null(it$authorships) && length(it$authorships) > 0L) {
      for (aship in it$authorships) {
        nm <- if (!is.null(aship$author$display_name)) trimws(as.character(aship$author$display_name)) else ""
        if (nzchar(nm)) {
          au_vec <- c(au_vec, nm)
          if (isTRUE(aship$is_corresponding)) {
            rp_vec <- c(rp_vec, nm)
          }
        }
        if (!is.null(aship$institutions) && length(aship$institutions) > 0L) {
          for (inst in aship$institutions) {
            inm <- if (!is.null(inst$display_name)) trimws(as.character(inst$display_name)) else ""
            if (nzchar(inm)) aff_vec <- c(aff_vec, inm)
          }
        }
      }
    }
    if (length(au_vec) > 0L) {
      au_str <- paste(au_vec, collapse = "; ")
      if (isTRUE(normalize_authors_flag)) au_str <- normalize_authors(au_str)
      authors[i] <- au_str
    } else {
      authors[i] <- "ANONYMOUS"
    }
    if (length(rp_vec) > 0L) {
      rp_str <- paste(unique(rp_vec), collapse = "; ")
      if (isTRUE(normalize_authors_flag)) rp_str <- normalize_authors(rp_str)
      corresp[i] <- rp_str
    } else {
      corresp[i] <- NA_character_
    }
    affils[i] <- if (length(aff_vec) > 0L) paste(unique(aff_vec), collapse = "; ") else NA_character_

    # Source venue / institution
    so_val <- NA_character_
    sn_val <- NA_character_
    src_obj <- it$primary_location$source
    if (!is.null(src_obj) && !is.null(src_obj$display_name) && nzchar(trimws(src_obj$display_name))) {
      so_val <- toupper(trimws(as.character(src_obj$display_name)))
      if (!is.null(src_obj$issn_l) && nzchar(trimws(src_obj$issn_l))) {
        sn_val <- trimws(as.character(src_obj$issn_l))
      }
    }
    if ((is.na(so_val) || identical(so_val, "DIALNET (UNIVERSIDAD DE LA RIOJA)")) &&
        !is.null(it$locations) && length(it$locations) > 0L) {
      for (loc in it$locations) {
        sname <- if (!is.null(loc$source$display_name)) trimws(as.character(loc$source$display_name)) else ""
        if (nzchar(sname) && !grepl("^dialnet", sname, ignore.case = TRUE)) {
          so_val <- toupper(sname)
          if (is.na(sn_val) && !is.null(loc$source$issn_l)) {
            sn_val <- trimws(as.character(loc$source$issn_l))
          }
          break
        }
      }
    }
    if ((is.na(so_val) || !nzchar(so_val)) && length(aff_vec) > 0L) {
      so_val <- toupper(aff_vec[1L])
    }
    if (is.na(so_val) || !nzchar(so_val)) {
      so_val <- toupper(dbsource)
    }
    sources[i] <- so_val
    issns[i] <- sn_val

    years[i] <- if (!is.null(it$publication_year)) as.character(it$publication_year) else NA_character_
    abstracts[i] <- reconstruct_openalex_abstract(it$abstract_inverted_index)

    kw_vec <- character(0L)
    if (!is.null(it$keywords) && length(it$keywords) > 0L) {
      for (kw in it$keywords) {
        kn <- if (is.list(kw) && !is.null(kw$display_name)) kw$display_name else if (is.character(kw)) kw else ""
        if (nzchar(trimws(kn))) kw_vec <- c(kw_vec, toupper(trimws(kn)))
      }
    } else if (!is.null(it$concepts) && length(it$concepts) > 0L) {
      for (cp in utils::head(it$concepts, 6L)) {
        cn <- if (is.list(cp) && !is.null(cp$display_name)) cp$display_name else ""
        if (nzchar(trimws(cn))) kw_vec <- c(kw_vec, toupper(trimws(cn)))
      }
    }
    keywords[i] <- if (length(kw_vec) > 0L) paste(unique(kw_vec), collapse = "; ") else NA_character_

    raw_type <- if (!is.null(it$type)) tolower(trimws(as.character(it$type))) else "article"
    doctypes[i] <- if (raw_type == "dissertation" || dbsource == "teseo") {
      "THESIS"
    } else if (grepl("book-chapter", raw_type)) {
      "BOOK_CHAPTER"
    } else if (grepl("book", raw_type)) {
      "BOOK"
    } else if (grepl("proceedings", raw_type)) {
      "CONFERENCE"
    } else {
      "ARTICLE"
    }

    raw_lang <- safe_chr_val(it$language)
    languages[i] <- bl_infer_language_label(
      raw_lang = raw_lang,
      title = titles[i],
      abstract = abstracts[i]
    )

    doi_raw <- safe_chr_val(it$doi)
    dois[i] <- if (!is.na(doi_raw)) clean_doi(doi_raw) else NA_character_

    cites[i] <- if (!is.null(it$cited_by_count) && is.numeric(it$cited_by_count) && !is.na(it$cited_by_count[1L])) {
      as.numeric(it$cited_by_count[1L])
    } else {
      0
    }

    bib <- it$biblio
    volumes[i] <- safe_chr_val(bib$volume)
    issues[i] <- safe_chr_val(bib$issue)
    bp[i] <- safe_chr_val(bib$first_page)
    ep[i] <- safe_chr_val(bib$last_page)

    ut_cand <- safe_chr_val(it$primary_location$landing_page_url)
    if (is.na(ut_cand)) ut_cand <- safe_chr_val(it$id)
    uts[i] <- ut_cand
  }

  data.frame(
    TI = titles,
    AU = authors,
    RP = corresp,
    SO = sources,
    PY = years,
    AB = abstracts,
    DE = keywords,
    DT = doctypes,
    LA = languages,
    DI = dois,
    TC = cites,
    SN = issns,
    VL = volumes,
    IS = issues,
    BP = bp,
    EP = ep,
    C1 = affils,
    UT = uts,
    stringsAsFactors = FALSE
  )
}
