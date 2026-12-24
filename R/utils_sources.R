#' Strip UTF-8 Byte Order Mark (BOM) from Character Strings
#'
#' @param x Character vector.
#' @return Character vector without leading UTF-8 BOM.
#' @noRd
strip_utf8_bom <- function(x) {
  if (is.null(x) || length(x) == 0L) return(x)
  x <- as.character(x)
  x[1L] <- sub("^\ufeff", "", x[1L], useBytes = FALSE)
  x[1L] <- sub("^\xef\xbb\xbf", "", x[1L], useBytes = TRUE)
  x
}

#' Detect Delimiter of a Tabular Header Line Outside Quotes
#'
#' @param line Character scalar representing the header line.
#' @return Single character delimiter (`";"`, `"\\t"`, or `","`).
#' @noRd
detect_tabular_sep <- function(line) {
  if (is.null(line) || length(line) == 0L || is.na(line[1L])) return(",")
  s <- as.character(line[1L])
  # Strip quoted segments so delimiters inside quoted headers do not mislead
  stripped <- gsub('"[^"]*"', "", s)
  n_semi <- lengths(regmatches(stripped, gregexpr(";", stripped, fixed = TRUE)))
  n_tab <- lengths(regmatches(stripped, gregexpr("\t", stripped, fixed = TRUE)))
  n_comma <- lengths(regmatches(stripped, gregexpr(",", stripped, fixed = TRUE)))

  if (n_tab > 0L && n_tab >= n_semi && n_tab >= n_comma) return("\t")
  if (n_semi > 0L && n_semi >= n_comma) return(";")
  ","
}

#' Build Dynamic Package User-Agent String
#'
#' @param contact Character scalar contact string (email or repository URL).
#' @return Character scalar formatted as `"bibliolatam/<version> (<contact>)"`.
#' @noRd
bl_user_agent <- function(contact = "mailto:gabrielngama@gmail.com") {
  ver <- tryCatch(as.character(utils::packageVersion("bibliolatam")), error = function(e) "1.1.0")
  if (is.null(contact) || !nzchar(trimws(as.character(contact[1L])))) {
    contact <- "https://github.com/BRAN-Org/bibliolatam"
  }
  sprintf("bibliolatam/%s (%s)", ver, trimws(as.character(contact[1L])))
}

#' HTTP GET Text Helper with Retry and Backoff
#'
#' @param url Character scalar URL.
#' @param headers Named character vector of HTTP headers.
#' @param timeout Numeric timeout in seconds.
#' @param retries Integer number of retry attempts on transient errors.
#' @return Character scalar response body.
#' @noRd
bl_http_get_text <- function(url,
                             headers = c("User-Agent" = bl_user_agent()),
                             timeout = 30,
                             retries = 2L) {
  old_timeout <- getOption("timeout")
  on.exit(options(timeout = old_timeout), add = TRUE)
  options(timeout = max(as.numeric(timeout), 10))

  retries <- max(0L, as.integer(retries))
  last_err <- NULL

  for (attempt in seq.int(0L, retries)) {
    res <- tryCatch(
      {
        conn <- url(url, open = "rb", headers = headers)
        on.exit(try(close(conn), silent = TRUE), add = TRUE)
        lines <- readLines(conn, warn = FALSE, encoding = "UTF-8")
        paste(lines, collapse = "\n")
      },
      error = function(e) e
    )

    if (!inherits(res, "error")) {
      return(res)
    }
    last_err <- res
    if (attempt < retries) {
      Sys.sleep(min(0.4 * (2^attempt), 1.5))
    }
  }

  stop(last_err$message, call. = FALSE)
}

#' Concurrent HTTP GET Batch Using curl Multi-Pool with Sequential Fallback
#'
#' @param urls Character vector of URLs.
#' @param headers Named character vector of HTTP headers.
#' @param timeout Numeric timeout in seconds.
#' @param retries Integer retries for sequential fallback.
#' @return List of character scalars (or NULL for failed URLs).
#' @noRd
bl_http_get_batch <- function(urls,
                              headers = c("User-Agent" = bl_user_agent()),
                              timeout = 30,
                              retries = 1L) {
  if (length(urls) == 0L) return(list())

  if (length(urls) > 1L && requireNamespace("curl", quietly = TRUE)) {
    pool <- curl::new_pool(total_con = min(6L, length(urls)), host_con = 3L)
    out <- vector("list", length(urls))
    hdr_list <- as.list(headers)

    for (i in seq_along(urls)) {
      local({
        idx <- i
        h <- curl::new_handle()
        curl::handle_setopt(h, timeout = as.integer(max(timeout, 10)), followlocation = TRUE)
        if (length(hdr_list) > 0L) {
          curl::handle_setheaders(h, .list = hdr_list)
        }
        curl::curl_fetch_multi(
          url = urls[idx],
          done = function(res) {
            if (res$status_code >= 200L && res$status_code < 300L) {
              out[[idx]] <<- rawToChar(res$content)
              Encoding(out[[idx]]) <<- "UTF-8"
            }
          },
          fail = function(err) {
            out[[idx]] <<- NULL
          },
          pool = pool,
          handle = h
        )
      })
    }

    curl::multi_run(pool = pool)
    return(out)
  }

  lapply(urls, function(u) {
    tryCatch(
      bl_http_get_text(u, headers = headers, timeout = timeout, retries = retries),
      error = function(e) NULL
    )
  })
}

#' Parse RIS Lines into Standardized Bibliographic Data Frame
#'
#' @param lines Character vector of file lines.
#' @param default_source Character scalar fallback for SO when missing.
#' @return A data.frame with standard bibliometrix columns.
#' @noRd
parse_ris_lines <- function(lines, default_source = "UNKNOWN") {
  lines <- strip_utf8_bom(lines)
  records <- list()
  cur_rec <- list(AU = character(0L), RP = character(0L), KW = character(0L), C1 = character(0L))
  last_tag <- NULL

  flush_rec <- function(rec) {
    if (length(rec$AU) > 0L || !is.null(rec$TI)) {
      records[[length(records) + 1L]] <<- rec
    }
  }

  for (l in lines) {
    line <- trimws(l, which = "right")
    if (!nzchar(trimws(line))) next

    if (grepl("^ER\\s*-", line)) {
      flush_rec(cur_rec)
      cur_rec <- list(AU = character(0L), RP = character(0L), KW = character(0L), C1 = character(0L))
      last_tag <- NULL
      next
    }

    m <- regexec("^([A-Z0-9]{2})\\s*-\\s*(.*)$", line)
    match <- regmatches(line, m)[[1]]
    if (length(match) == 3L) {
      tag <- match[2]
      val <- trimws(match[3])
      last_tag <- tag

      if (tag %in% c("AU", "A1")) {
        if (nzchar(val)) cur_rec$AU <- c(cur_rec$AU, val)
      } else if (tag %in% c("A2", "A3", "ED")) {
        if (nzchar(val)) cur_rec$RP <- c(cur_rec$RP, val)
      } else if (tag %in% c("TI", "T1")) {
        cur_rec$TI <- if (is.null(cur_rec$TI)) val else paste(cur_rec$TI, val)
      } else if (tag %in% c("JO", "JF", "T2", "JA", "PB")) {
        if (is.null(cur_rec$SO) || tag %in% c("JO", "JF")) cur_rec$SO <- val
      } else if (tag %in% c("PY", "Y1")) {
        year_cand <- regmatches(val, regexpr("[12][0-9]{3}", val))
        cur_rec$PY <- if (length(year_cand) > 0L) year_cand else val
      } else if (tag %in% c("AB", "N2")) {
        cur_rec$AB <- if (is.null(cur_rec$AB)) val else paste(cur_rec$AB, val)
      } else if (tag %in% c("KW", "DE")) {
        if (nzchar(val)) {
          parts <- trimws(unlist(strsplit(val, "[;,]")))
          cur_rec$KW <- c(cur_rec$KW, parts[nzchar(parts)])
        }
      } else if (tag == "DO") {
        cur_rec$DI <- val
      } else if (tag == "SN") {
        cur_rec$SN <- val
      } else if (tag == "TY") {
        uval <- toupper(val)
        cur_rec$DT <- if (grepl("^JOUR|^EJOU", uval)) {
          "ARTICLE"
        } else if (grepl("^THES", uval)) {
          "THESIS"
        } else if (grepl("^CONF|^CPAPER", uval)) {
          "CONFERENCE"
        } else if (grepl("^CHAP", uval)) {
          "BOOK_CHAPTER"
        } else if (grepl("^BOOK", uval)) {
          "BOOK"
        } else {
          uval
        }
      } else if (tag == "VL") {
        cur_rec$VL <- val
      } else if (tag == "IS") {
        cur_rec$IS <- val
      } else if (tag == "SP") {
        if (grepl("-", val, fixed = TRUE)) {
          sp_parts <- strsplit(val, "-", fixed = TRUE)[[1]]
          cur_rec$BP <- trimws(sp_parts[1L])
          if (length(sp_parts) > 1L && nzchar(trimws(sp_parts[2L]))) cur_rec$EP <- trimws(sp_parts[2L])
        } else {
          cur_rec$BP <- val
        }
      } else if (tag == "EP") {
        cur_rec$EP <- val
      } else if (tag == "LA") {
        cur_rec$LA <- val
      } else if (tag %in% c("UR", "L1")) {
        if (is.null(cur_rec$UT)) cur_rec$UT <- val
      } else if (tag == "AD") {
        if (nzchar(val)) cur_rec$C1 <- c(cur_rec$C1, val)
      }
    } else if (!is.null(last_tag) && last_tag %in% c("AB", "N2", "TI", "T1")) {
      cont <- trimws(line)
      if (last_tag %in% c("AB", "N2")) {
        cur_rec$AB <- paste(cur_rec$AB, cont)
      } else {
        cur_rec$TI <- paste(cur_rec$TI, cont)
      }
    }
  }
  flush_rec(cur_rec)

  if (length(records) == 0L) return(data.frame())

  n <- length(records)
  pick <- function(field, default = NA_character_) {
    vapply(records, function(r) {
      val <- r[[field]]
      if (is.null(val) || length(val) == 0L || !nzchar(trimws(as.character(val[1L])))) default else as.character(val[1L])
    }, character(1L))
  }

  out_au <- vapply(records, function(r) {
    if (length(r$AU) > 0L) paste(r$AU, collapse = "; ") else "ANONYMOUS"
  }, character(1L))
  out_de <- vapply(records, function(r) {
    if (length(r$KW) > 0L) paste(unique(r$KW), collapse = "; ") else NA_character_
  }, character(1L))
  out_rp <- vapply(records, function(r) {
    if (length(r$RP) > 0L) paste(r$RP, collapse = "; ") else NA_character_
  }, character(1L))
  out_c1 <- vapply(records, function(r) {
    if (length(r$C1) > 0L) paste(r$C1, collapse = "; ") else NA_character_
  }, character(1L))

  data.frame(
    TI = pick("TI"),
    AU = out_au,
    SO = pick("SO", default_source),
    PY = pick("PY"),
    AB = pick("AB"),
    DE = out_de,
    DI = pick("DI"),
    SN = pick("SN"),
    DT = pick("DT", "ARTICLE"),
    VL = pick("VL"),
    IS = pick("IS"),
    BP = pick("BP"),
    EP = pick("EP"),
    LA = pick("LA"),
    RP = out_rp,
    C1 = out_c1,
    UT = pick("UT"),
    stringsAsFactors = FALSE
  )
}

#' Parse BibTeX Lines into Standardized Bibliographic Data Frame
#'
#' @param lines Character vector of file lines.
#' @param default_source Character scalar fallback for SO when missing.
#' @return A data.frame with standard bibliometrix columns.
#' @noRd
parse_bibtex_lines <- function(lines, default_source = "UNKNOWN") {
  lines <- strip_utf8_bom(lines)
  text <- paste(lines, collapse = "\n")
  entry_splits <- strsplit(paste0("\n", text), "\n@")[[1]]
  entry_splits <- entry_splits[nzchar(trimws(entry_splits))]
  if (length(entry_splits) == 0L) return(data.frame())

  records <- list()
  for (e in entry_splits) {
    if (!grepl("\\{", e)) next
    header_rest <- strsplit(e, "\\{", perl = TRUE)[[1]]
    if (length(header_rest) < 2L) next

    doc_type_raw <- toupper(trimws(gsub("^@", "", header_rest[1L])))
    doc_type <- if (grepl("ARTICLE", doc_type_raw)) {
      "ARTICLE"
    } else if (grepl("PHDTHESIS", doc_type_raw)) {
      "THESIS"
    } else if (grepl("MASTERSTHESIS", doc_type_raw)) {
      "DISSERTATION"
    } else if (grepl("INPROCEEDINGS|CONFERENCE|PROCEEDINGS", doc_type_raw)) {
      "CONFERENCE"
    } else if (grepl("INCOLLECTION|INBOOK", doc_type_raw)) {
      "BOOK_CHAPTER"
    } else if (grepl("BOOK", doc_type_raw)) {
      "BOOK"
    } else {
      doc_type_raw
    }

    body <- paste(header_rest[-1L], collapse = "{")
    # Collapse multiline whitespace while preserving fields
    body_flat <- gsub("[\r\n]+", " ", body)

    field_matches <- gregexpr("([a-zA-Z_-]+)\\s*=\\s*(\\{(?:[^{}]|\\{[^{}]*\\})*\\}|\"[^\"]*\"|[0-9]{4})", body_flat, perl = TRUE)
    matches <- regmatches(body_flat, field_matches)[[1]]

    rec <- list(DT = doc_type)
    for (m in matches) {
      kv <- regmatches(m, regexec("^([a-zA-Z_-]+)\\s*=\\s*(.*)$", m, perl = TRUE))[[1]]
      if (length(kv) >= 3L) {
        key <- tolower(trimws(kv[2L]))
        val <- trimws(kv[3L])
        val <- sub("^\\{(.*)\\}$", "\\1", val)
        val <- sub("^\"(.*)\"$", "\\1", val)
        val <- gsub("[{}]", "", val)
        val <- gsub("\\s+", " ", trimws(val))
        rec[[key]] <- val
      }
    }

    if (!is.null(rec$title) || !is.null(rec$author)) {
      records[[length(records) + 1L]] <- rec
    }
  }

  if (length(records) == 0L) return(data.frame())

  n <- length(records)
  out_ti <- character(n)
  out_au <- character(n)
  out_so <- character(n)
  out_py <- character(n)
  out_ab <- character(n)
  out_de <- character(n)
  out_di <- character(n)
  out_sn <- character(n)
  out_dt <- character(n)
  out_vl <- character(n)
  out_is <- character(n)
  out_bp <- character(n)
  out_ep <- character(n)
  out_la <- character(n)
  out_rp <- character(n)
  out_ut <- character(n)

  for (i in seq_len(n)) {
    r <- records[[i]]
    out_ti[i] <- if (!is.null(r$title)) r$title else NA_character_
    out_au[i] <- if (!is.null(r$author)) gsub("\\s+and\\s+", "; ", r$author, ignore.case = TRUE) else "ANONYMOUS"
    out_so[i] <- if (!is.null(r$journal)) {
      r$journal
    } else if (!is.null(r$booktitle)) {
      r$booktitle
    } else if (!is.null(r$school)) {
      r$school
    } else if (!is.null(r$institution)) {
      r$institution
    } else if (!is.null(r$publisher)) {
      r$publisher
    } else {
      default_source
    }
    out_py[i] <- if (!is.null(r$year)) r$year else NA_character_
    out_ab[i] <- if (!is.null(r$abstract)) r$abstract else NA_character_
    out_de[i] <- if (!is.null(r$keywords)) gsub(",\\s*", "; ", r$keywords) else NA_character_
    out_di[i] <- if (!is.null(r$doi)) r$doi else NA_character_
    out_sn[i] <- if (!is.null(r$issn)) r$issn else if (!is.null(r$isbn)) r$isbn else NA_character_
    out_dt[i] <- if (!is.null(r$DT)) r$DT else "ARTICLE"
    out_vl[i] <- if (!is.null(r$volume)) r$volume else NA_character_
    out_is[i] <- if (!is.null(r$number)) r$number else NA_character_
    if (!is.null(r$pages)) {
      pg_clean <- gsub("--", "-", r$pages, fixed = TRUE)
      if (grepl("-", pg_clean, fixed = TRUE)) {
        out_bp[i] <- trimws(gsub("-.*$", "", pg_clean))
        out_ep[i] <- trimws(gsub("^.*-", "", pg_clean))
      } else {
        out_bp[i] <- trimws(pg_clean)
        out_ep[i] <- NA_character_
      }
    } else {
      out_bp[i] <- NA_character_
      out_ep[i] <- NA_character_
    }
    out_la[i] <- if (!is.null(r$language)) toupper(r$language) else NA_character_
    out_rp[i] <- if (!is.null(r$advisor)) r$advisor else NA_character_
    out_ut[i] <- if (!is.null(r$url)) r$url else NA_character_
  }

  data.frame(
    TI = out_ti,
    AU = out_au,
    SO = out_so,
    PY = out_py,
    AB = out_ab,
    DE = out_de,
    DI = out_di,
    SN = out_sn,
    DT = out_dt,
    VL = out_vl,
    IS = out_is,
    BP = out_bp,
    EP = out_ep,
    LA = out_la,
    RP = out_rp,
    UT = out_ut,
    stringsAsFactors = FALSE
  )
}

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

#' Query OpenAlex Works REST API with Pagination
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
                                 retries = 2L) {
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

  base_url <- "https://api.openalex.org/works"
  page_size <- min(limit, 50L)
  accumulated <- list()
  page <- 1L
  headers <- c("User-Agent" = bl_user_agent())

  while (length(accumulated) < limit) {
    per_page <- min(page_size, limit - length(accumulated))
    if (isTRUE(progress)) {
      message(sprintf("[%s API] Consultando pagina %d (buscando ate %d registros)...",
                      label, page, limit))
    }

    params <- c(
      paste0("search=", utils::URLencode(query, reserved = TRUE)),
      paste0("per-page=", as.integer(per_page)),
      paste0("page=", as.integer(page))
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
    page <- page + 1L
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

  lang_map <- c(
    pt = "PORTUGUESE", por = "PORTUGUESE",
    es = "SPANISH", spa = "SPANISH",
    en = "ENGLISH", eng = "ENGLISH",
    fr = "FRENCH", fre = "FRENCH",
    ca = "CATALAN", gl = "GALICIAN", eu = "BASQUE"
  )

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
    aff_vec <- character(0L)
    if (!is.null(it$authorships) && length(it$authorships) > 0L) {
      for (aship in it$authorships) {
        nm <- if (!is.null(aship$author$display_name)) trimws(as.character(aship$author$display_name)) else ""
        if (nzchar(nm)) au_vec <- c(au_vec, nm)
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
    raw_lang <- if (!is.na(raw_lang)) tolower(raw_lang) else ""
    languages[i] <- if (raw_lang %in% names(lang_map)) {
      unname(lang_map[[raw_lang]])
    } else if (nzchar(raw_lang)) {
      toupper(raw_lang)
    } else {
      "SPANISH"
    }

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
