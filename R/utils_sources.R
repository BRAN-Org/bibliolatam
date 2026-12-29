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
