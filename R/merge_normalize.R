# ==============================================================================
# Merge Normalization, Multilingual Token Helpers & Blocking Indexes
# ==============================================================================

#' Clean and standardize DOI strings
#'
#' @param doi Character vector of DOIs.
#' @return Cleaned uppercase DOI string or NA.
#' @noRd
clean_doi <- function(doi) {
  if (is.null(doi)) return(character(0L))
  d <- trimws(as.character(doi))
  d <- gsub("^https?://(dx\\.)?doi\\.org/", "", d, ignore.case = TRUE)
  d <- gsub("^doi:\\s*", "", d, ignore.case = TRUE)
  d <- gsub("[./]$", "", d)
  d <- toupper(trimws(d))
  d[!nzchar(d) | d == "NA"] <- NA_character_
  d
}

#' Check if two cleaned DOIs differ only by safe separator spelling
#'
#' Narrow exception to the explicit DOI conflict veto, inspired by Kara et al. (2025)
#' (BibexPy). Allows pairs whose registrant prefix and separator-free alphanumeric
#' suffix core are identical, with differing separators limited to 1-to-1 substitutions
#' (`-`, `.`, `_`) or internal insertions/deletions not splitting two adjacent digits
#' (strictly rejecting volume/page partitioning shifts such as `5.350` vs `53.50`).
#'
#' @param d1 Character scalar (cleaned uppercase DOI).
#' @param d2 Character scalar (cleaned uppercase DOI).
#' @return Logical scalar.
#' @noRd
is_doi_separator_variant <- function(d1, d2) {
  if (is.na(d1) || is.na(d2) || !nzchar(d1) || !nzchar(d2) || identical(d1, d2)) {
    return(FALSE)
  }
  s1 <- regexpr("/", d1, fixed = TRUE)
  s2 <- regexpr("/", d2, fixed = TRUE)
  if (s1 < 2L || s2 < 2L) return(FALSE)

  pref1 <- substr(d1, 1L, s1 - 1L)
  pref2 <- substr(d2, 1L, s2 - 1L)
  if (!identical(pref1, pref2)) return(FALSE)

  suf1 <- substr(d1, s1 + 1L, nchar(d1))
  suf2 <- substr(d2, s2 + 1L, nchar(d2))
  if (!nzchar(suf1) || !nzchar(suf2)) return(FALSE)

  profile_suffix <- function(suf) {
    chars <- strsplit(suf, "", fixed = TRUE)[[1]]
    core <- character(0L)
    gaps <- list()
    for (ch in chars) {
      if (ch %in% c("-", ".", "_")) {
        k <- as.character(length(core))
        gaps[[k]] <- paste0(if (!is.null(gaps[[k]])) gaps[[k]] else "", ch)
      } else {
        core <- c(core, ch)
      }
    }
    list(core = core, gaps = gaps)
  }

  p1 <- profile_suffix(suf1)
  p2 <- profile_suffix(suf2)
  if (!identical(p1$core, p2$core)) return(FALSE)

  core_len <- length(p1$core)
  all_pos <- union(names(p1$gaps), names(p2$gaps))
  for (k in all_pos) {
    x <- if (!is.null(p1$gaps[[k]])) p1$gaps[[k]] else ""
    y <- if (!is.null(p2$gaps[[k]])) p2$gaps[[k]] else ""
    if (identical(x, y)) next
    if (nchar(x) == 1L && nchar(y) == 1L) next
    if (nchar(x) > 1L || nchar(y) > 1L) return(FALSE)
    pos <- as.integer(k)
    if (pos <= 0L || pos >= core_len) return(FALSE)
    if (grepl("^[0-9]$", p1$core[pos]) && grepl("^[0-9]$", p1$core[pos + 1L])) {
      return(FALSE)
    }
  }
  TRUE
}

#' Clean numeric bibliographic locator (volume VL or beginning page BP)
#'
#' @param x Character/numeric vector.
#' @return Standardized uppercase locator string or NA.
#' @noRd
clean_bib_locator <- function(x) {
  if (is.null(x)) return(character(0L))
  s <- trimws(as.character(x))
  s[is.na(x) | !nzchar(s) | toupper(s) == "NA"] <- NA_character_
  s <- gsub("^([Vv][Oo][Ll]?\\.?|[Pp]{1,2}\\.?)\\s*", "", s)
  s <- gsub("\\.0+$", "", s)
  s <- sub("\\s*[-\u2013\u2014].*$", "", s)
  s <- toupper(trimws(s))
  s[!nzchar(s) | s == "NA"] <- NA_character_
  s
}

#' Normalize multilingual Document Type (DT) tokens for merge guardrails
#'
#' Maps Portuguese, Spanish, English, and Crossref/OpenAlex/VuFind document type
#' labels into canonical uppercase tags (`"THESIS"`, `"DISSERTATION"`, `"ARTICLE"`)
#' while preserving other non-empty types in uppercase.
#'
#' @param dt_vec Character vector of raw `DT` values.
#' @return Character vector of canonical uppercase `DT` tokens (or `NA_character_`).
#' @noRd
normalize_doc_type_token <- function(dt_vec) {
  if (is.null(dt_vec) || length(dt_vec) == 0L) return(character(0L))
  raw <- trimws(as.character(dt_vec))
  out <- rep(NA_character_, length(raw))
  valid <- !is.na(raw) & nzchar(raw) & toupper(raw) != "NA"
  if (!any(valid)) return(out)

  norm <- bl_strip_accents_ascii(raw[valid])
  norm <- gsub("[^a-z0-9]+", " ", norm)
  norm <- trimws(gsub("\\s+", " ", norm))
  res <- toupper(norm)
  res[!nzchar(res) | res == "NA"] <- NA_character_

  is_dissert <- !is.na(norm) & (
    norm %in% c(
      "dissertation", "dissertacao", "disertacion",
      "master thesis", "masterthesis", "masters thesis",
      "dissertacao de mestrado", "tesis de maestria", "traballo fin de mestrado"
    ) | grepl("\\b(dissertation|dissertacao|disertacion|masterthesis|master thesis)\\b", norm)
  )

  is_thesis <- !is_dissert & !is.na(norm) & (
    norm %in% c(
      "thesis", "tese", "tesis", "tesi",
      "doctoral thesis", "doctoralthesis", "phd thesis",
      "tese de doutorado", "tesis doctoral", "doctoral"
    ) | grepl("\\b(thesis|tese|tesis|doctoralthesis)\\b", norm)
  )

  is_article <- !is_dissert & !is_thesis & !is.na(norm) & (
    norm %in% c(
      "article", "journal article", "journal",
      "artigo", "articulo", "artigo de periodico", "articulo de revista",
      "review", "review article", "original article", "research article"
    )
  )

  res[is_dissert] <- "DISSERTATION"
  res[is_thesis] <- "THESIS"
  res[is_article] <- "ARTICLE"

  out[valid] <- res
  out
}

#' Normalize title strings for fuzzy comparison
#'
#' Uses deterministic ASCII transliteration for Latin scripts and preserves
#' lowercase Unicode word tokens for non-Latin scripts (e.g., Greek, Cyrillic)
#' so distinct non-Latin titles do not collapse into empty strings.
#'
#' @param titles Character vector of titles.
#' @return Normalized title strings.
#' @noRd
normalize_title_str <- function(titles) {
  if (is.null(titles)) return(character(0L))
  raw_in <- trimws(as.character(titles))
  t <- bl_strip_accents_ascii(raw_in)
  t <- gsub("[^a-z0-9]", " ", t)
  t <- gsub("\\s+", " ", t)
  t <- trimws(t)

  # Preserve non-Latin scripts (Greek, Cyrillic, etc.) when ASCII strip collapses the title
  raw_ok <- !is.na(raw_in) & nchar(raw_in) >= 3L
  non_latin <- raw_ok & nchar(gsub("[^a-z0-9]", "", t)) < 3L
  if (any(non_latin)) {
    nl <- tolower(enc2utf8(raw_in[non_latin]))
    nl <- gsub("[[:punct:][:cntrl:]]+", " ", nl, perl = TRUE)
    nl <- trimws(gsub("\\s+", " ", nl))
    nl[is.na(nl)] <- ""
    t[non_latin] <- nl
  }

  t <- gsub("\\bvol\\b", "volume", t)
  t <- gsub("\\bpt\\b", "parte", t)
  t <- gsub("\\bsecc?\\b", "secao", t)
  t[is.na(t)] <- ""
  trimws(t)
}

#' Extract normalized language segments from bilingual concatenated titles
#'
#' Handles OAI-PMH / DSpace / VuFind records that concatenate two language editions
#' in a single `TI` field (e.g., `"Titulo em Portugues / English Title"` or
#' `"Titulo = English Title"`).
#'
#' @param raw_titles Character vector of raw titles.
#' @return List of normalized character vectors (length >= 2 only when bilingual).
#' @noRd
extract_bilingual_segments <- function(raw_titles) {
  n <- length(raw_titles)
  out <- vector("list", n)
  if (n == 0L) return(out)
  s <- as.character(raw_titles)
  has_delim <- !is.na(s) & grepl("\\s+(/+|\\||=)\\s+", s)
  for (idx in which(has_delim)) {
    parts <- unlist(strsplit(s[idx], "\\s+(/+|\\||=)\\s+"))
    norm_parts <- unique(normalize_title_str(parts))
    norm_parts <- norm_parts[nchar(norm_parts) >= 15L]
    if (length(norm_parts) >= 2L) {
      out[[idx]] <- norm_parts
    }
  }
  out
}

#' Compute best normalized Levenshtein similarity across bilingual title segments
#'
#' @noRd
bilingual_title_sim <- function(t1, segs1_i, t2, segs2_j) {
  v1 <- unique(c(t1, segs1_i))
  v2 <- unique(c(t2, segs2_j))
  v1 <- v1[nchar(v1) >= 15L]
  v2 <- v2[nchar(v2) >= 15L]
  if (length(v1) == 0L || length(v2) == 0L) return(0)
  if (any(v1 %in% v2)) return(1)
  dmat <- utils::adist(v1, v2)
  lmat <- outer(nchar(v1), nchar(v2), pmax)
  max(1 - (dmat / lmat))
}

#' Detect unambiguous Portuguese vs Spanish language tag for PT<->ES cognate guard
#'
#' Uses explicit `LA` metadata (for non-bilingual titles) and falls back to
#' exclusive orthographic/lexical markers on raw titles. Returns `"pt"`, `"es"`,
#' or `NA_character_` (mixed/uncertain titles never block).
#'
#' @param raw_titles Character vector of raw titles.
#' @param la_col Optional character vector from `LA` column.
#' @param is_bilingual Optional logical vector flagging bilingual concatenated titles.
#' @return Character vector of `"pt"`, `"es"`, or `NA_character_`.
#' @noRd
detect_pt_es_lang <- function(raw_titles, la_col = NULL, is_bilingual = NULL) {
  n <- length(raw_titles)
  out <- rep(NA_character_, n)
  if (n == 0L) return(out)
  if (is.null(is_bilingual)) is_bilingual <- rep(FALSE, n)

  if (!is.null(la_col) && length(la_col) == n) {
    la_norm <- tolower(trimws(as.character(la_col)))
    is_pt_la <- !is.na(la_norm) & grepl("^(pt|por|portuguese|portugues|portugu\u00eas)$", la_norm)
    is_es_la <- !is.na(la_norm) & grepl("^(es|spa|spanish|espanol|espa\u00f1ol)$", la_norm)
    out[is_pt_la & !is_bilingual] <- "pt"
    out[is_es_la & !is_bilingual] <- "es"
  }

  need_detect <- is.na(out) & !is_bilingual & !is.na(raw_titles) & nzchar(trimws(as.character(raw_titles)))
  if (any(need_detect)) {
    raw_low <- tolower(as.character(raw_titles[need_detect]))
    ascii_low <- bl_strip_accents_ascii(raw_low)

    pt_ortho <- grepl("[\u00e7\u00e3\u00f5\u00ea\u00f4]", raw_low)
    pt_digraph <- grepl("(nh|lh)[aeiou]", ascii_low)
    pt_suffix <- grepl("\\b[a-z]{3,}(cao|coes)\\b", ascii_low)
    pt_words <- grepl("\\b(da|das|na|nas|pela|pelas|pelo|pelos|uma|umas|com|nao|sao|ao|aos|saude|atencao|educacao|avaliacao|gestao|producao|vacinacao|populacao|informacao|inovacao|analise|brasileira|brasileiro)\\b", ascii_low)
    pt_score <- as.integer(pt_ortho) * 2L + as.integer(pt_digraph) + as.integer(pt_suffix) * 2L + as.integer(pt_words)

    es_ortho <- grepl("[\u00f1\u00bf\u00a1]", raw_low)
    es_suffix <- grepl("\\b[a-z]{3,}(cion|ciones)\\b", ascii_low)
    es_words <- grepl("\\b(del|los|las|una|unas|con|salud|atencion|educacion|evaluacion|gestion|produccion|vacunacion|poblacion|informacion|innovacion|analisis|investigacion|espanol|espanola|ninos|anos)\\b", ascii_low)
    es_score <- as.integer(es_ortho) * 2L + as.integer(es_suffix) * 2L + as.integer(es_words)

    ca_gl_guard <- grepl("l\u00b7l", raw_low, fixed = TRUE) |
      grepl("\\b(dels|pel|pels|amb|seva|seves|aquest|aquesta|recerca|catalunya|universitat|unha|unhas|pola|polas|galicia|galego|galega)\\b", ascii_low) |
      grepl("\\b[a-z]{3,}(acio|acions)\\b", ascii_low)

    det <- rep(NA_character_, length(raw_low))
    det[pt_score >= 2L & es_score == 0L & !ca_gl_guard] <- "pt"
    det[es_score >= 2L & pt_score == 0L & !ca_gl_guard] <- "es"
    out[need_detect] <- det
  }

  out
}

#' Extract normalized series/part token from normalized title
#'
#' @param norm_title Normalized lowercase ASCII title string.
#' @return A character string identifier (e.g. "part_1", "part_2") or NA.
#' @noRd
extract_part_token <- function(norm_title) {
  if (is.null(norm_title) || is.na(norm_title) || !nzchar(norm_title)) return(NA_character_)

  roman_map <- c(
    "i" = "1", "ii" = "2", "iii" = "3", "iv" = "4", "v" = "5",
    "vi" = "6", "vii" = "7", "viii" = "8", "ix" = "9", "x" = "10"
  )

  m <- regexec("\\b(parte|part|volumen|volume|vol|secao|seccion|section|fase|phase|ensaio|tomo|entrega|capitulo)\\s+([0-9]+|[ivxlcdm]+|[a-z])\\b", norm_title)
  reg_res <- regmatches(norm_title, m)[[1]]
  if (length(reg_res) >= 3L) {
    indicator <- tolower(reg_res[2])
    val <- tolower(reg_res[3])

    if (indicator %in% c("part", "parte")) indicator <- "part"
    if (indicator %in% c("volume", "volumen", "vol")) indicator <- "vol"
    if (indicator %in% c("section", "secao", "seccion")) indicator <- "sec"
    if (indicator %in% c("phase", "fase")) indicator <- "phase"

    if (val %in% names(roman_map)) {
      val <- roman_map[[val]]
    }
    return(paste0(indicator, "_", val))
  }

  trailing_m <- regexec("\\s+(i|ii|iii|iv|v|vi|vii|viii|ix|x|[0-9]{1,2})$", norm_title)
  trailing_res <- regmatches(norm_title, trailing_m)[[1]]
  if (length(trailing_res) >= 2L) {
    val <- tolower(trailing_res[2])
    if (val %in% names(roman_map)) val <- roman_map[[val]]
    return(paste0("part_", val))
  }

  NA_character_
}

#' Extract clean uppercase author surnames from author string
#'
#' @param au_str Character scalar representing authors.
#' @return Character vector of distinct uppercase author surnames, or character(0).
#' @noRd
extract_author_surnames <- function(au_str) {
  if (is.null(au_str) || is.na(au_str) || !nzchar(trimws(au_str))) {
    return(character(0L))
  }
  raw_authors <- unlist(strsplit(as.character(au_str), ";", fixed = TRUE))
  surnames <- character(0L)

  sufixos <- c("junior", "jr", "filho", "neto", "sobrinho", "segundo", "terceiro")

  for (a in raw_authors) {
    a <- trimws(a)
    if (!nzchar(a)) next

    if (grepl(",", a, fixed = TRUE)) {
      comma_parts <- trimws(unlist(strsplit(a, ",", fixed = TRUE)))
      sn <- comma_parts[1]
      if (tolower(sn) %in% sufixos && length(comma_parts) >= 2L && nzchar(comma_parts[2])) {
        after_toks <- unlist(strsplit(comma_parts[2], "\\s+"))
        after_toks <- after_toks[nzchar(after_toks)]
        if (length(after_toks) > 0L) sn <- after_toks[length(after_toks)]
      }
    } else {
      tokens <- unlist(strsplit(a, "\\s+"))
      tokens <- tokens[nzchar(tokens)]
      if (length(tokens) == 0L) next
      if (length(tokens) == 1L) {
        sn <- tokens[1]
      } else {
        last_tok <- tolower(tokens[length(tokens)])
        if (last_tok %in% sufixos && length(tokens) >= 3L) {
          sn <- paste(tokens[length(tokens) - 1L], tokens[length(tokens)])
        } else if (grepl("^[A-Z]{1,4}$", tokens[length(tokens)]) && length(tokens) >= 2L) {
          sn <- paste(tokens[1L:(length(tokens) - 1L)], collapse = " ")
        } else {
          sn <- tokens[length(tokens)]
        }
      }
    }

    sn_norm <- bl_strip_accents_ascii(trimws(sn))
    sn_clean <- gsub("[^a-z]", "", sn_norm)
    non_distinctive <- c("anonymous", "anonimo", "desconhecido", "na", sufixos,
                         "san", "santa", "santo", "sao", "van", "von")
    if (nzchar(sn_clean) && !sn_clean %in% non_distinctive) {
      surnames <- c(surnames, toupper(sn_clean))
    }
    sn_words <- unlist(strsplit(sn_norm, "\\s+"))
    sn_words <- sn_words[!sn_words %in% c("da", "de", "do", "das", "dos", "del", "la", "las", "los", "y", "e",
                                          non_distinctive)]
    for (w in sn_words) {
      w_clean <- gsub("[^a-z]", "", w)
      if (nchar(w_clean) >= 3L && !w_clean %in% non_distinctive) {
        surnames <- c(surnames, toupper(w_clean))
      }
    }
  }
  unique(surnames)
}

#' Check if two sets of author surnames are compatible
#'
#' @param sn1 Character vector of surnames.
#' @param sn2 Character vector of surnames.
#' @return Logical TRUE if compatible, FALSE otherwise.
#' @noRd
surnames_compatible <- function(sn1, sn2) {
  if (length(sn1) == 0L || length(sn2) == 0L) return(FALSE)
  if (length(intersect(sn1, sn2)) > 0L) return(TRUE)
  for (s1 in sn1) {
    if (nchar(s1) < 4L) next
    dists <- utils::adist(s1, sn2)[1, ]
    if (any(dists <= 1L)) return(TRUE)
  }
  FALSE
}

#' Build Year Bucket Index for O(bucket_size) +-1 Year Candidate Lookup
#'
#' @param py Integer vector of publication years.
#' @return List with `buckets` (named list of integer indices), `na_idx`, and `n`.
#' @noRd
build_year_bucket_index <- function(py) {
  n <- length(py)
  na_idx <- which(is.na(py))
  valid_idx <- which(!is.na(py))
  buckets <- if (length(valid_idx) > 0L) {
    split(valid_idx, as.character(py[valid_idx]))
  } else {
    list()
  }
  list(buckets = buckets, na_idx = na_idx, n = n)
}

#' Build Inverted Word Index for Large Title Corpora (> 150 Rows)
#'
#' @param titles Character vector of normalized titles.
#' @return Hashed environment mapping 4+ char tokens to integer row indices, or `NULL`.
#' @noRd
build_word_inverted_index <- function(titles) {
  n <- length(titles)
  if (n <= 150L) return(NULL)
  matches <- regmatches(titles, gregexpr("[a-z0-9]{4,}", titles))
  idx_env <- new.env(hash = TRUE, parent = emptyenv())
  tmp <- list()
  row_ids <- integer(0L)
  tokens <- character(0L)
  lens <- lengths(matches)
  non_empty <- which(lens > 0L)
  if (length(non_empty) == 0L) return(idx_env)

  # Deduplicate tokens within each title before aggregating postings lists
  per_row_unique <- lapply(matches[non_empty], unique)
  row_ids <- rep.int(non_empty, lengths(per_row_unique))
  tokens <- unlist(per_row_unique, use.names = FALSE)
  tmp <- split(row_ids, tokens)
  for (tok in names(tmp)) {
    idx_env[[tok]] <- tmp[[tok]]
  }
  idx_env
}

#' Precompute Normalized Keys and Blocking Indexes for a Bibliographic Data Frame
#'
#' @param df Data frame conforming to `bibliometrixDB` tags.
#' @return Named list of precomputed vectors and lookup indexes.
#' @noRd
build_merge_context <- function(df) {
  n <- nrow(df)
  dois <- if ("DI" %in% names(df)) clean_doi(df$DI) else rep(NA_character_, n)
  titles <- normalize_title_str(df$TI)
  segs <- extract_bilingual_segments(df$TI)
  has_seg <- lengths(segs) >= 2L
  langs <- detect_pt_es_lang(
    df$TI,
    la_col = if ("LA" %in% names(df)) df$LA else NULL,
    is_bilingual = has_seg
  )
  parts <- vapply(titles, extract_part_token, character(1L), USE.NAMES = FALSE)
  au_surnames <- lapply(df$AU, extract_author_surnames)
  py <- suppressWarnings(as.integer(round(as.numeric(df$PY))))
  dt <- if ("DT" %in% names(df)) normalize_doc_type_token(df$DT) else rep(NA_character_, n)

  list(
    n = n,
    dois = dois,
    dois_core = gsub("[-._]", "", dois),
    titles = titles,
    titles_lens = nchar(titles),
    segs = segs,
    has_seg = has_seg,
    langs = langs,
    parts = parts,
    au_surnames = au_surnames,
    py = py,
    dt = dt,
    year_index = build_year_bucket_index(py),
    word_index = build_word_inverted_index(titles)
  )
}
