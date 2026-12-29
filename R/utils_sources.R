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

#' Transliterate Common Latin Accents to Pure ASCII Deterministically Across OSes
#'
#' Avoids platform-specific `iconv(..., to = "ASCII//TRANSLIT")` discrepancies on
#' macOS `libiconv` (which returns `NA` on typographic punctuation or inserts
#' apostrophes like `"secci'on"`).
#'
#' @param x Character vector.
#' @param preserve_case Logical. If `FALSE` (default), lowercases output.
#' @return ASCII-safe character vector (`NA` only where input is `NA`).
#' @noRd
bl_strip_accents_ascii <- function(x, preserve_case = FALSE) {
  if (is.null(x) || length(x) == 0L) return(character(0L))
  out <- as.character(x)
  is_na <- is.na(out)
  if (all(is_na)) return(out)
  s <- enc2utf8(out[!is_na])
  if (!isTRUE(preserve_case)) {
    s <- tolower(s)
  }
  from_chars <- paste0(
    "\u00e1\u00e0\u00e2\u00e3\u00e4\u00e5",
    "\u00c1\u00c0\u00c2\u00c3\u00c4\u00c5",
    "\u00e9\u00e8\u00ea\u00eb",
    "\u00c9\u00c8\u00ca\u00cb",
    "\u00ed\u00ec\u00ee\u00ef",
    "\u00cd\u00cc\u00ce\u00cf",
    "\u00f3\u00f2\u00f4\u00f5\u00f6",
    "\u00d3\u00d2\u00d4\u00d5\u00d6",
    "\u00fa\u00f9\u00fb\u00fc",
    "\u00da\u00d9\u00db\u00dc",
    "\u00e7\u00c7\u00f1\u00d1\u00fd\u00dd\u00ff",
    "\u0141\u0142\u010c\u010d\u0160\u0161\u017d\u017e\u0131"
  )
  to_chars <- paste0(
    "aaaaaa",
    "AAAAAA",
    "eeee",
    "EEEE",
    "iiii",
    "IIII",
    "ooooo",
    "OOOOO",
    "uuuu",
    "UUUU",
    "cCnNyYy",
    "LlCcSsZzi"
  )
  s <- chartr(from_chars, to_chars, s)
  s <- gsub("l\u00b7l", "ll", s, fixed = TRUE)
  s <- gsub("L\u00b7L", "LL", s, fixed = TRUE)
  s <- gsub("\u00df", "ss", s, fixed = TRUE)
  s <- gsub("\u00e6", "ae", s, fixed = TRUE)
  s <- gsub("\u00c6", "AE", s, fixed = TRUE)
  s <- gsub("\u0153", "oe", s, fixed = TRUE)
  s <- gsub("\u0152", "OE", s, fixed = TRUE)
  # Replace any remaining non-ASCII bytes/punctuation safely with spaces (never NA)
  s <- suppressWarnings(iconv(s, from = "UTF-8", to = "ASCII", sub = " "))
  s[is.na(s)] <- ""
  out[!is_na] <- s
  out
}

#' Check Whether a File Starts with Valid UTF-8 Bytes
#'
#' Prevents silent Latin-1 fallback on valid multibyte UTF-8 text (e.g., Catalan,
#' Galician, Quechua, Greek, Cyrillic).
#'
#' @param file Character scalar path.
#' @param max_bytes Integer maximum bytes to inspect. Default 65536L.
#' @return Logical scalar.
#' @noRd
bl_is_valid_utf8_file <- function(file, max_bytes = 65536L) {
  if (!is.character(file) || length(file) != 1L || !file.exists(file)) {
    return(FALSE)
  }
  raw_bytes <- tryCatch(
    readBin(file, what = "raw", n = as.integer(max_bytes)),
    error = function(e) raw(0L)
  )
  if (length(raw_bytes) == 0L) return(TRUE)
  # Strip UTF-8 BOM if present
  if (length(raw_bytes) >= 3L && identical(raw_bytes[1:3], as.raw(c(0xef, 0xbb, 0xbf)))) {
    raw_bytes <- raw_bytes[-(1:3)]
  }
  if (length(raw_bytes) == 0L) return(TRUE)
  # Drop embedded NUL bytes only? If NUL exists it is not plain UTF-8 text
  if (any(raw_bytes == as.raw(0x00))) return(FALSE)

  # Trim up to 3 trailing bytes if chunk cut through a multibyte sequence
  fsize <- tryCatch(file.info(file)$size, error = function(e) NA_real_)
  truncated <- !is.na(fsize) && fsize > as.numeric(max_bytes)
  for (trim_k in 0:3) {
    len_cur <- length(raw_bytes) - trim_k
    if (len_cur <= 0L) break
    buf <- if (trim_k == 0L) raw_bytes else raw_bytes[seq_len(len_cur)]
    txt <- tryCatch(rawToChar(buf), error = function(e) NULL)
    if (!is.null(txt)) {
      Encoding(txt) <- "UTF-8"
      if (isTRUE(validUTF8(txt))) return(TRUE)
    }
    if (!truncated || as.integer(raw_bytes[len_cur]) < 0x80L) break
  }
  FALSE
}

#' Read File Lines as UTF-8 with Strict Validation Before Latin-1 Fallback
#'
#' @param file Character scalar path.
#' @param n Integer maximum lines to read (-1L for all).
#' @return UTF-8 character vector without leading BOM.
#' @noRd
bl_read_lines_utf8 <- function(file, n = -1L) {
  if (bl_is_valid_utf8_file(file)) {
    lines <- suppressWarnings(readLines(file, n = n, encoding = "UTF-8", warn = FALSE))
    lines <- enc2utf8(lines)
  } else {
    raw_lines <- suppressWarnings(readLines(file, n = n, encoding = "bytes", warn = FALSE))
    lines <- suppressWarnings(iconv(raw_lines, from = "latin1", to = "UTF-8", sub = ""))
    lines[is.na(lines)] <- ""
    lines <- enc2utf8(lines)
  }
  strip_utf8_bom(lines)
}

#' Read Tabular CSV/TSV Using Validated UTF-8 Lines
#'
#' @param file Character scalar path.
#' @param sep Single-character delimiter.
#' @return A data.frame with `stringsAsFactors = FALSE` and `check.names = FALSE`.
#' @noRd
bl_read_csv_utf8 <- function(file, sep = ",") {
  lines <- bl_read_lines_utf8(file)
  if (length(lines) == 0L) return(data.frame())
  txt <- paste(lines, collapse = "\n")
  utils::read.csv(
    text = txt,
    sep = sep,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

#' Normalize Explicit Language Codes/Names to Canonical Uppercase Labels
#'
#' @param x Character scalar or vector.
#' @return Character vector with canonical labels (`"PORTUGUESE"`, `"SPANISH"`, etc.) or `NA_character_`.
#' @noRd
bl_normalize_lang_token <- function(x) {
  if (is.null(x) || length(x) == 0L) return(character(0L))
  vals <- tolower(trimws(as.character(x)))
  vals <- bl_strip_accents_ascii(vals)
  vals <- gsub("[^a-z]", "", vals)
  neutral <- c("", "na", "und", "mul", "zxx", "mis", "unknown", "none")
  map <- c(
    pt = "PORTUGUESE", por = "PORTUGUESE", ptbr = "PORTUGUESE", ptpt = "PORTUGUESE",
    portuguese = "PORTUGUESE", portugues = "PORTUGUESE",
    es = "SPANISH", spa = "SPANISH", eses = "SPANISH", esmx = "SPANISH", esar = "SPANISH",
    spanish = "SPANISH", espanol = "SPANISH", espanhol = "SPANISH", castellano = "SPANISH",
    en = "ENGLISH", eng = "ENGLISH", enus = "ENGLISH", engb = "ENGLISH",
    english = "ENGLISH", ingles = "ENGLISH",
    fr = "FRENCH", fre = "FRENCH", fra = "FRENCH", french = "FRENCH", frances = "FRENCH",
    ca = "CATALAN", cat = "CATALAN", catalan = "CATALAN", catala = "CATALAN",
    gl = "GALICIAN", glg = "GALICIAN", galician = "GALICIAN", galego = "GALICIAN", gallego = "GALICIAN",
    eu = "BASQUE", baq = "BASQUE", eus = "BASQUE", basque = "BASQUE", euskara = "BASQUE",
    it = "ITALIAN", ita = "ITALIAN", italian = "ITALIAN", italiano = "ITALIAN",
    de = "GERMAN", deu = "GERMAN", ger = "GERMAN", german = "GERMAN", aleman = "GERMAN", alemao = "GERMAN"
  )
  out <- rep(NA_character_, length(vals))
  for (i in seq_along(vals)) {
    v <- vals[i]
    if (is.na(v) || v %in% neutral) next
    if (v %in% names(map)) {
      out[i] <- unname(map[[v]])
    } else {
      out[i] <- toupper(v)
    }
  }
  out
}

#' Map Canonical Language Labels to OpenAlex ISO-2 Codes
#'
#' @param languages Character vector of language names or codes.
#' @return Character vector of unique ISO-2 codes (`"pt"`, `"es"`, `"en"`, etc.).
#' @noRd
bl_map_lang_to_iso2 <- function(languages) {
  if (is.null(languages) || length(languages) == 0L) return(character(0L))
  norm <- unique(bl_normalize_lang_token(languages))
  norm <- norm[!is.na(norm) & nzchar(norm)]
  iso_map <- c(
    PORTUGUESE = "pt",
    SPANISH = "es",
    ENGLISH = "en",
    FRENCH = "fr",
    CATALAN = "ca",
    GALICIAN = "gl",
    BASQUE = "eu",
    ITALIAN = "it",
    GERMAN = "de"
  )
  out <- unname(iso_map[norm])
  unique(out[!is.na(out) & nzchar(out)])
}

#' Detect Text Language (PT / ES / EN / CA) Using Deterministic Lexical Signals
#'
#' Returns `NA_character_` when text is too short or ambiguous (e.g., pure cognates).
#'
#' @param title Character scalar title.
#' @param abstract Character scalar abstract (optional).
#' @return Canonical uppercase language label or `NA_character_`.
#' @noRd
bl_detect_text_lang <- function(title = NA_character_, abstract = NA_character_) {
  score_text <- function(txt, weight) {
    if (is.null(txt) || length(txt) == 0L || is.na(txt[1L])) {
      return(c(PORTUGUESE = 0L, SPANISH = 0L, ENGLISH = 0L, CATALAN = 0L))
    }
    raw_low <- tolower(enc2utf8(trimws(as.character(txt[1L]))))
    if (!nzchar(raw_low)) {
      return(c(PORTUGUESE = 0L, SPANISH = 0L, ENGLISH = 0L, CATALAN = 0L))
    }
    ascii_low <- bl_strip_accents_ascii(raw_low)

    pt_s <- as.integer(grepl("[\u00e7\u00e3\u00f5\u00ea\u00f4]", raw_low)) * 2L +
      as.integer(grepl("(nh|lh)[aeiou]", ascii_low)) +
      as.integer(grepl("\\b[a-z]{3,}(cao|coes|mento)\\b", ascii_low)) * 2L +
      as.integer(grepl("\\b(da|das|na|nas|pela|pelas|pelo|pelos|uma|umas|com|nao|sao|ao|aos|para|saude|atencao|educacao|avaliacao|gestao|producao|vacinacao|populacao|informacao|inovacao|analise|pesquisa|estudo|brasileira|brasileiro|brasil|sobre)\\b", ascii_low)) +
      as.integer(grepl("\\b(dos|das|uma|nao|sao|com|pela|pelo|no|na)\\b", ascii_low))

    es_s <- as.integer(grepl("[\u00f1\u00bf\u00a1]", raw_low)) * 2L +
      as.integer(grepl("\\b[a-z]{3,}(cion|ciones|miento)\\b", ascii_low)) * 2L +
      as.integer(grepl("\\b(del|los|las|una|unas|con|por|el|al|su|sus|salud|atencion|educacion|evaluacion|gestion|produccion|vacunacion|poblacion|informacion|innovacion|analisis|investigacion|estudio|espanol|espanola|espana|mexico|chile|colombia|argentina|peru|uruguay|ninos|anos|aportes|hacia|desde)\\b", ascii_low)) +
      as.integer(grepl("\\b(en el|de la|de los|de las|en la|en los|en las)\\b", ascii_low)) * 2L

    # Shared PT/ES prepositions alone shouldn't tip EN; require clear EN tokens
    en_s <- as.integer(grepl("\\b(the|and|for|with|from|that|this|into|between|toward|towards|study|analysis|review|systematic|approach|based|using|effects|impact|health|public|policy|learning|machine|intelligence|brazil|latin|american)\\b", ascii_low))
    if (en_s > 0L) {
      en_s <- en_s + as.integer(grepl("\\b(of|in|to)\\b", ascii_low))
    }

    ca_s <- as.integer(grepl("l\u00b7l", raw_low, fixed = TRUE)) * 3L +
      as.integer(grepl("\\b(dels|pel|pels|amb|seva|seves|aquest|aquesta|recerca|catalunya|universitat|salut|educacio)\\b", ascii_low)) * 2L +
      as.integer(grepl("\\b[a-z]{3,}(acio|acions)\\b", ascii_low)) * 2L

    c(PORTUGUESE = pt_s, SPANISH = es_s, ENGLISH = en_s, CATALAN = ca_s) * as.integer(weight)
  }

  scores <- score_text(title, 2L) + score_text(abstract, 1L)
  ord <- sort(scores, decreasing = TRUE)
  if (ord[1L] < 2L) return(NA_character_)
  # Guard against Catalan/Galician ambiguity vs PT/ES
  if (scores[["CATALAN"]] >= 2L && scores[["CATALAN"]] >= ord[2L]) {
    return("CATALAN")
  }
  if (ord[1L] == ord[2L]) return(NA_character_)
  names(ord)[1L]
}

#' Infer Record Language Without Hardcoded Portuguese/Spanish Assumptions
#'
#' Resolves explicit single language codes directly. For multilingual records
#' (e.g. VuFind `c("por", "spa")`), prefers the language detected in the primary
#' title when it matches one of the declared languages. When language metadata is
#' missing or neutral (`"und"`, `"mul"`), runs lexical detection on title/abstract
#' and returns `NA_character_` if ambiguous.
#'
#' @param raw_lang Optional character vector of declared language codes/names.
#' @param title Character scalar title.
#' @param abstract Character scalar abstract.
#' @return Canonical uppercase language label or `NA_character_`.
#' @noRd
bl_infer_language_label <- function(raw_lang = NULL, title = NA_character_, abstract = NA_character_) {
  norm <- unique(bl_normalize_lang_token(raw_lang))
  norm <- norm[!is.na(norm) & nzchar(norm)]

  if (length(norm) == 1L) {
    return(norm[1L])
  }

  if (length(norm) > 1L) {
    ti_det <- bl_detect_text_lang(title = title, abstract = NA_character_)
    if (!is.na(ti_det) && ti_det %in% norm) {
      return(ti_det)
    }
    return(norm[1L])
  }

  bl_detect_text_lang(title = title, abstract = abstract)
}

#' Compute Retry Delay Respecting HTTP Retry-After Header
#'
#' @param retry_after_hdr Optional character scalar value of `Retry-After` header.
#' @param attempt Integer zero-based attempt index.
#' @param max_delay Numeric maximum sleep delay in seconds.
#' @return Numeric delay in seconds.
#' @noRd
bl_compute_retry_delay <- function(retry_after_hdr = NULL, attempt = 0L, max_delay = 10) {
  if (!is.null(retry_after_hdr) && length(retry_after_hdr) > 0L) {
    ra_raw <- trimws(as.character(retry_after_hdr[1L]))
    if (grepl("^[0-9]+(\\.[0-9]+)?$", ra_raw)) {
      sec <- suppressWarnings(as.numeric(ra_raw))
      if (!is.na(sec) && sec >= 0) {
        return(min(sec, as.numeric(max_delay)))
      }
    }
  }
  min(0.4 * (2^as.integer(attempt)), as.numeric(max_delay), 2.5)
}

#' Build Dynamic Package User-Agent String
#'
#' @param contact Character scalar contact string (email or repository URL).
#' @return Character scalar formatted as `"bibliolatam/<version> (<contact>)"`.
#' @noRd
bl_user_agent <- function(contact = "mailto:gabrielngama@gmail.com") {
  ver <- tryCatch(as.character(utils::packageVersion("bibliolatam")), error = function(e) "1.1.1")
  if (is.null(contact) || !nzchar(trimws(as.character(contact[1L])))) {
    contact <- "https://github.com/BRAN-Org/bibliolatam"
  }
  sprintf("bibliolatam/%s (%s)", ver, trimws(as.character(contact[1L])))
}

#' HTTP GET Text Helper with Retry, Exponential Backoff, and HTTP 429 Support
#'
#' @param url Character scalar URL.
#' @param headers Named character vector of HTTP headers.
#' @param timeout Numeric timeout in seconds.
#' @param retries Integer number of retry attempts on transient errors (HTTP 429/5xx or network).
#' @return Character scalar response body.
#' @noRd
bl_http_get_text <- function(url,
                             headers = c("User-Agent" = bl_user_agent()),
                             timeout = 30,
                             retries = 2L) {
  timeout_sec <- max(as.numeric(timeout), 10)
  retries <- max(0L, as.integer(retries))
  last_err <- NULL
  use_curl <- requireNamespace("curl", quietly = TRUE)

  if (use_curl) {
    for (attempt in seq.int(0L, retries)) {
      h <- curl::new_handle()
      curl::handle_setopt(h, timeout = as.integer(ceiling(timeout_sec)), followlocation = TRUE)
      if (!is.null(headers) && length(headers) > 0L) {
        curl::handle_setheaders(h, .list = as.list(headers))
      }

      res <- tryCatch(curl::curl_fetch_memory(url, handle = h), error = function(e) e)
      if (inherits(res, "error")) {
        last_err <- res
        if (attempt < retries) {
          Sys.sleep(bl_compute_retry_delay(NULL, attempt = attempt))
        }
        next
      }

      status <- as.integer(res$status_code)
      if (status >= 200L && status < 300L) {
        txt <- rawToChar(res$content)
        Encoding(txt) <- "UTF-8"
        return(txt)
      }

      hdr_list <- tryCatch(curl::parse_headers_list(res$headers), error = function(e) list())
      names(hdr_list) <- tolower(names(hdr_list))
      ra_hdr <- hdr_list[["retry-after"]]

      if (status == 429L || status >= 500L) {
        last_err <- simpleError(sprintf("HTTP %d ao consultar %s", status, url))
        if (attempt < retries) {
          Sys.sleep(bl_compute_retry_delay(ra_hdr, attempt = attempt))
        }
        next
      }

      stop(sprintf("HTTP %d ao consultar %s", status, url), call. = FALSE)
    }

    stop(last_err$message, call. = FALSE)
  }

  old_timeout <- getOption("timeout")
  on.exit(options(timeout = old_timeout), add = TRUE)
  options(timeout = timeout_sec)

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
      Sys.sleep(bl_compute_retry_delay(NULL, attempt = attempt))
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

#' Query OpenAlex Works REST API with Cursor Pagination
#'
#' Uses cursor-based pagination (`cursor=*` -> `meta$next_cursor`) to bypass
#' OpenAlex's 10,000-result offset limit on `page=`.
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
                                 languages = NULL) {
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

  base_url <- "https://api.openalex.org/works"
  page_size <- min(limit, 50L)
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

    params <- c(
      paste0("search=", utils::URLencode(query, reserved = TRUE)),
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
