#' Internal helper to parse a single SPELL export file (.csv, .tsv, .ris, .bib)
#'
#' @param single_file Character scalar path.
#' @param normalize_authors_flag Logical.
#' @return A data.frame with raw SPELL fields.
#' @noRd
parse_single_spell_file <- function(single_file, normalize_authors_flag = TRUE) {
  raw_lines <- readLines(single_file, encoding = "UTF-8", warn = FALSE)
  raw_lines <- strip_utf8_bom(raw_lines)
  non_empty <- raw_lines[nzchar(trimws(raw_lines))]
  if (length(non_empty) == 0L) {
    stop("Arquivo vazio.", call. = FALSE)
  }

  first_chunk <- paste(utils::head(non_empty, 10L), collapse = "\n")

  if (grepl("^\\s*@[a-zA-Z]+\\s*\\{", first_chunk) || grepl("\\.bib$", single_file, ignore.case = TRUE)) {
    out <- parse_bibtex_lines(raw_lines, default_source = "SPELL")
    if (nrow(out) == 0L) {
      stop("Nenhum registro encontrado no arquivo BibTeX do SPELL.", call. = FALSE)
    }
  } else if (grepl("^[A-Z0-9]{2}\\s*-", first_chunk) || grepl("\\.ris$", single_file, ignore.case = TRUE)) {
    out <- parse_ris_lines(raw_lines, default_source = "SPELL")
    if (nrow(out) == 0L) {
      stop("Nenhum registro encontrado no arquivo RIS do SPELL.", call. = FALSE)
    }
  } else {
    primeira_linha <- non_empty[1L]
    sep <- detect_tabular_sep(primeira_linha)

    raw_df <- tryCatch(
      utils::read.csv(
        single_file,
        sep = sep,
        stringsAsFactors = FALSE,
        fileEncoding = "UTF-8-BOM",
        check.names = FALSE
      ),
      error = function(e) {
        tryCatch(
          utils::read.csv(
            single_file,
            sep = sep,
            stringsAsFactors = FALSE,
            encoding = "UTF-8",
            check.names = FALSE
          ),
          error = function(e2) {
            utils::read.csv(
              single_file,
              sep = sep,
              stringsAsFactors = FALSE,
              fileEncoding = "Latin1",
              check.names = FALSE
            )
          }
        )
      }
    )

    if (nrow(raw_df) == 0L) {
      stop("Nenhum registro encontrado no CSV do SPELL.", call. = FALSE)
    }

    cnames_raw <- strip_utf8_bom(names(raw_df))
    cnames_clean <- tolower(iconv(cnames_raw, to = "ASCII//TRANSLIT"))
    cnames_clean[is.na(cnames_clean)] <- tolower(cnames_raw[is.na(cnames_clean)])
    cnames_clean <- gsub("[^a-z0-9]", "", cnames_clean)

    mapa_tags <- list(
      TI = c("titulo", "title"),
      AU = c("autores", "autoria", "authors", "author"),
      SO = c("periodico", "revista", "journal", "source", "publicacao"),
      PY = c("ano", "year", "anopublicacao"),
      AB = c("resumo", "abstract"),
      DE = c("palavraschave", "keywords", "palavraschaves", "palavras"),
      DI = c("doi"),
      VL = c("volume", "vol"),
      IS = c("numero", "issue", "num"),
      PG = c("paginas", "pages", "pagina", "page"),
      SN = c("issn", "eissn"),
      LA = c("idioma", "language", "lingua"),
      C1 = c("afiliacao", "afiliacoes", "instituicao", "instituicoes", "affiliation", "affiliations"),
      UT = c("url", "link", "id", "identificador"),
      DT = c("tipo", "tipodocumento", "type", "categoria")
    )

    res_list <- list()
    for (tag in names(mapa_tags)) {
      pos <- which(cnames_clean %in% mapa_tags[[tag]])
      if (length(pos) > 0L) {
        val <- trimws(as.character(raw_df[[pos[1L]]]))
        val[!nzchar(val)] <- NA_character_
        res_list[[tag]] <- val
      }
    }

    out <- as.data.frame(res_list, stringsAsFactors = FALSE)

    req_cols <- c("AU", "TI", "SO", "PY")
    missing_req <- setdiff(req_cols, names(out))
    if (length(missing_req) > 0L) {
      stop(
        sprintf("Nao foi possivel mapear colunas obrigatorias do SPELL: %s", paste(missing_req, collapse = ", ")),
        call. = FALSE
      )
    }

    if ("PG" %in% names(out)) {
      pg_vals <- out$PG
      has_dash <- !is.na(pg_vals) & grepl("-", pg_vals, fixed = TRUE)
      out$BP <- ifelse(has_dash, trimws(sub("-.*$", "", pg_vals)), pg_vals)
      ep_vals <- ifelse(has_dash, trimws(sub("^.*-", "", pg_vals)), NA_character_)
      ep_vals[!is.na(ep_vals) & !nzchar(ep_vals)] <- NA_character_
      if (any(!is.na(ep_vals))) {
        out$EP <- ep_vals
      }
      out$PG <- NULL
    }

    if ("DT" %in% names(out)) {
      dt_low <- tolower(ifelse(is.na(out$DT), "", out$DT))
      out$DT <- ifelse(
        grepl("caso", dt_low), "CASE_STUDY",
        ifelse(grepl("resenha|review", dt_low), "REVIEW",
               ifelse(grepl("editorial", dt_low), "EDITORIAL", "ARTICLE"))
      )
    } else {
      out$DT <- "ARTICLE"
    }
  }

  if ("AU" %in% names(out) && isTRUE(normalize_authors_flag)) {
    out$AU <- normalize_authors(out$AU)
  }

  if ("DI" %in% names(out)) {
    out$DI <- gsub("^https?://(dx\\.)?doi\\.org/", "", out$DI, ignore.case = TRUE)
    out$DI <- trimws(out$DI)
    out$DI[!nzchar(out$DI)] <- NA_character_
  }

  if ("LA" %in% names(out)) {
    la_low <- tolower(ifelse(is.na(out$LA), "", out$LA))
    out$LA <- ifelse(
      grepl("^pt|^por", la_low), "PORTUGUESE",
      ifelse(grepl("^es|^spa|^esp", la_low), "SPANISH",
             ifelse(grepl("^en|^eng|^ing", la_low), "ENGLISH", toupper(out$LA)))
    )
  }

  out
}

#' Parse Export Files from SPELL / ANPAD
#'
#' Reads and standardizes one or more export files from SPELL / ANPAD in CSV, TSV,
#' RIS (`.ris`), or BibTeX (`.bib`) formats, handling UTF-8 BOM, Latin-1 encoding,
#' page range splitting (`BP`/`EP`), ISSN/language/affiliation mapping, and optional
#' Luso-Hispanic author normalization.
#'
#' @param file Character vector of one or more file paths exported from SPELL (`.csv`, `.tsv`, `.ris`, `.bib`).
#' @param convert Logical. If `TRUE` (default), directly wraps output with [as_bibliometrix()].
#' @param normalize_authors Logical. If `TRUE` (default), normalizes author names via [normalize_authors()].
#' @return A data frame with class `c("bibliometrixDB", "data.frame")` (when `convert = TRUE`)
#'   or a standard `data.frame` (when `convert = FALSE`) containing parsed SPELL/ANPAD article records.
#' @export
#' @examples
#' sample_file <- system.file("extdata", "spell_sample.csv", package = "bibliolatam")
#' if (nzchar(sample_file)) {
#'   df <- read_spell(sample_file, convert = TRUE)
#'   head(df[, c("AU", "TI", "PY", "SO")])
#' }
read_spell <- function(file, convert = TRUE, normalize_authors = TRUE) {
  if (!is.character(file) || length(file) == 0L || any(is.na(file)) || any(!file.exists(file))) {
    stop("Arquivo nao encontrado ou caminho invalido.", call. = FALSE)
  }

  dfs <- lapply(file, function(f) {
    parse_single_spell_file(f, normalize_authors_flag = normalize_authors)
  })

  if (length(dfs) == 1L) {
    out <- dfs[[1L]]
  } else {
    all_cols <- unique(unlist(lapply(dfs, names)))
    aligned <- lapply(dfs, function(d) {
      for (mc in setdiff(all_cols, names(d))) {
        d[[mc]] <- NA_character_
      }
      d[, all_cols, drop = FALSE]
    })
    out <- do.call(rbind, aligned)
    rownames(out) <- NULL
  }

  if (isTRUE(convert)) {
    out <- as_bibliometrix(out, dbsource = "spell")
  }

  out
}

# alias interno para compatibilidade
normalize_spell_authors <- normalize_authors
