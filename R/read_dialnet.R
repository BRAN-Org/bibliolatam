#' Parse Export Files from Dialnet (RIS, BibTeX, CSV/TSV)
#'
#' Reads and standardizes one or more bibliographic export files downloaded from
#' Dialnet (`dialnet.unirioja.es`) in RIS (`.ris`), BibTeX (`.bib`), or tabular
#' CSV/TSV formats, normalizing Hispanic/Portuguese author names and returning a
#' canonical `bibliometrixDB` object.
#'
#' @param file Character vector of one or more paths to `.ris`, `.bib`, `.csv`, or `.tsv` files.
#' @param convert Logical. If `TRUE` (default), converts output to `bibliometrixDB` via [as_bibliometrix()].
#' @param normalize_authors Logical. If `TRUE` (default), normalizes author names via [normalize_authors()].
#' @return A data frame with class `c("bibliometrixDB", "data.frame")` (when `convert = TRUE`)
#'   or a standard `data.frame` (when `convert = FALSE`) containing parsed Dialnet records.
#' @export
#' @examples
#' tmp <- tempfile(fileext = ".ris")
#' writeLines(c(
#'   "TY  - JOUR",
#'   "TI  - Cienciometria en Iberoamerica",
#'   "AU  - Garcia Perez, Maria",
#'   "JO  - Revista Espanola de Documentacion Cientifica",
#'   "PY  - 2023",
#'   "DO  - 10.3989/redc.2023.1",
#'   "ER  - "
#' ), tmp)
#' df <- read_dialnet(tmp, convert = TRUE)
#' head(df[, c("AU", "TI", "PY", "SO")])
#' unlink(tmp)
read_dialnet <- function(file, convert = TRUE, normalize_authors = TRUE) {
  if (!is.character(file) || length(file) == 0L || any(is.na(file)) || any(!file.exists(file))) {
    stop("Arquivo nao encontrado ou caminho invalido.", call. = FALSE)
  }

  parse_one <- function(f) {
    raw_lines <- readLines(f, encoding = "UTF-8", warn = FALSE)
    raw_lines <- strip_utf8_bom(raw_lines)
    non_empty <- raw_lines[nzchar(trimws(raw_lines))]
    if (length(non_empty) == 0L) {
      stop("Arquivo vazio.", call. = FALSE)
    }

    first_chunk <- paste(utils::head(non_empty, 10L), collapse = "\n")

    if (grepl("^\\s*@[a-zA-Z]+\\s*\\{", first_chunk) || grepl("\\.bib$", f, ignore.case = TRUE)) {
      df <- parse_bibtex_lines(raw_lines, default_source = "DIALNET")
    } else if (grepl("^[A-Z0-9]{2}\\s*-", first_chunk) || grepl("\\.ris$", f, ignore.case = TRUE)) {
      df <- parse_ris_lines(raw_lines, default_source = "DIALNET")
    } else {
      sep <- detect_tabular_sep(non_empty[1L])
      raw_df <- tryCatch(
        utils::read.csv(f, sep = sep, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM", check.names = FALSE),
        error = function(e) {
          utils::read.csv(f, sep = sep, stringsAsFactors = FALSE, fileEncoding = "Latin1", check.names = FALSE)
        }
      )
      if (nrow(raw_df) == 0L) {
        stop("Nenhum registro encontrado no arquivo Dialnet.", call. = FALSE)
      }

      cnames_raw <- strip_utf8_bom(names(raw_df))
      cnames_clean <- tolower(iconv(cnames_raw, to = "ASCII//TRANSLIT"))
      cnames_clean[is.na(cnames_clean)] <- tolower(cnames_raw[is.na(cnames_clean)])
      cnames_clean <- gsub("[^a-z0-9]", "", cnames_clean)

      mapping <- list(
        TI = c("titulo", "title", "articulo", "documento"),
        AU = c("autores", "autor", "authors", "author"),
        SO = c("revista", "journal", "fuente", "publicacion", "source", "editorial"),
        PY = c("ano", "anio", "year", "fecha", "fechapublicacion"),
        AB = c("resumen", "resumo", "abstract"),
        DE = c("materias", "descriptores", "palabrasclave", "keywords", "palavraschave"),
        DI = c("doi"),
        SN = c("issn", "isbn"),
        DT = c("tipo", "tipodocumento", "type"),
        LA = c("idioma", "language"),
        VL = c("volumen", "volume"),
        IS = c("numero", "issue"),
        UT = c("url", "enlace", "link", "id")
      )
      res_list <- list()
      for (tag in names(mapping)) {
        pos <- which(cnames_clean %in% mapping[[tag]])
        if (length(pos) > 0L) {
          val <- trimws(as.character(raw_df[[pos[1L]]]))
          val[!nzchar(val)] <- NA_character_
          res_list[[tag]] <- val
        }
      }
      df <- as.data.frame(res_list, stringsAsFactors = FALSE)
    }

    if (!is.data.frame(df) || nrow(df) == 0L) {
      stop("Nenhum registro bibliografico identificado no arquivo Dialnet.", call. = FALSE)
    }

    if (!"SO" %in% names(df)) df$SO <- "DIALNET"
    if (!"DT" %in% names(df)) df$DT <- "ARTICLE"
    if (!"LA" %in% names(df) || all(is.na(df$LA))) df$LA <- "SPANISH"

    if ("AU" %in% names(df) && isTRUE(normalize_authors)) {
      df$AU <- normalize_authors(df$AU)
    }
    if ("DI" %in% names(df)) {
      df$DI <- clean_doi(df$DI)
    }
    if ("PY" %in% names(df)) {
      py_vals <- as.character(df$PY)
      m <- regmatches(py_vals, regexpr("[12][0-9]{3}", py_vals))
      has_m <- grepl("[12][0-9]{3}", py_vals)
      py_vals[has_m] <- m
      df$PY <- py_vals
    }
    df
  }

  dfs <- lapply(file, parse_one)
  if (length(dfs) == 1L) {
    out <- dfs[[1L]]
  } else {
    all_cols <- unique(unlist(lapply(dfs, names)))
    aligned <- lapply(dfs, function(d) {
      for (mc in setdiff(all_cols, names(d))) d[[mc]] <- NA_character_
      d[, all_cols, drop = FALSE]
    })
    out <- do.call(rbind, aligned)
    rownames(out) <- NULL
  }

  if (isTRUE(convert)) {
    out <- as_bibliometrix(out, dbsource = "dialnet")
  }
  out
}
