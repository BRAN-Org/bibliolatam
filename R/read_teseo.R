#' Parse Exported TESEO Doctoral Thesis Files (CSV, TSV, RIS, BibTeX, or Saved HTML)
#'
#' Reads and standardizes Spanish doctoral thesis exports from the Ministry of
#' Universities TESEO database (`educacion.gob.es/teseo`), supporting CSV/TSV,
#' RIS, BibTeX, and saved TESEO HTML record/result pages. Maps `Director`/`Codirector`
#' to `RP`, `Universidad` to `SO`, `Descriptores UNESCO` to `DE`, and enforces `DT = "THESIS"`.
#'
#' @param file Character vector of one or more paths to `.csv`, `.tsv`, `.ris`, `.bib`, or `.html` files.
#' @param convert Logical. If `TRUE` (default), converts output to `bibliometrixDB` via [as_bibliometrix()].
#' @param normalize_authors Logical. If `TRUE` (default), normalizes author names via [normalize_authors()].
#' @return A data frame with class `c("bibliometrixDB", "data.frame")` (when `convert = TRUE`)
#'   or a standard `data.frame` (when `convert = FALSE`) containing parsed TESEO thesis records.
#' @export
#' @examples
#' tmp <- tempfile(fileext = ".csv")
#' row1 <- paste0(
#'   "\"Mineria de datos en educacion\",\"Lopez Garcia, Ana\",",
#'   "\"Martinez, Carlos\",\"Universidad de Granada\",2023,",
#'   "\"Ciencia de datos; Educacion\",\"Estudio doctoral.\""
#' )
#' writeLines(c("Titulo,Autor,Director,Universidad,Ano,Descriptores,Resumen", row1), tmp)
#' df <- read_teseo(tmp, convert = TRUE)
#' head(df[, c("AU", "TI", "RP", "SO", "PY")])
#' unlink(tmp)
read_teseo <- function(file, convert = TRUE, normalize_authors = TRUE) {
  if (!is.character(file) || length(file) == 0L || any(is.na(file)) || any(!file.exists(file))) {
    stop("Arquivo nao encontrado ou caminho invalido.", call. = FALSE)
  }

  parse_teseo_html <- function(lines) {
    if (!requireNamespace("xml2", quietly = TRUE)) {
      stop("O pacote 'xml2' e necessario para ler fichas HTML do TESEO.", call. = FALSE)
    }
    html_txt <- paste(lines, collapse = "\n")
    doc <- xml2::read_html(html_txt)

    extract_field <- function(labels) {
      # Match dt/dd or th/td or label/span pairs common in TESEO record pages
      dts <- xml2::xml_find_all(doc, "//dt | //th | //strong | //label")
      for (node in dts) {
        lbl <- bl_norm_ascii_lower(xml2::xml_text(node))
        lbl <- gsub("[:*]+$", "", lbl)
        if (any(vapply(labels, function(p) grepl(p, lbl, fixed = TRUE), logical(1L)))) {
          sib <- xml2::xml_find_first(node, "following-sibling::dd[1] | following-sibling::td[1] | following-sibling::span[1] | following-sibling::p[1]")
          if (!inherits(sib, "xml_missing")) {
            val <- trimws(xml2::xml_text(sib))
            if (nzchar(val)) return(val)
          }
        }
      }
      NA_character_
    }

    ti <- extract_field(c("titulo", "title"))
    au <- extract_field(c("autor", "doctorando"))
    rp <- extract_field(c("director", "codirector"))
    so <- extract_field(c("universidad"))
    dept <- extract_field(c("departamento", "centro"))
    py_raw <- extract_field(c("fecha de lectura", "curso academico", "ano", "year"))
    de <- extract_field(c("descriptores", "materias", "unesco", "palabras clave"))
    ab <- extract_field(c("resumen", "abstract"))
    ut <- extract_field(c("codigo", "identificador", "url"))

    py_val <- NA_character_
    if (!is.na(py_raw)) {
      m <- regmatches(py_raw, regexpr("[12][0-9]{3}", py_raw))
      if (length(m) > 0L && nzchar(m)) py_val <- m
    }

    if (is.na(ti) && is.na(au)) {
      return(data.frame())
    }

    data.frame(
      TI = ti,
      AU = if (!is.na(au)) au else "ANONYMOUS",
      RP = rp,
      SO = if (!is.na(so)) toupper(so) else "TESEO / ESPANA",
      C1 = dept,
      PY = py_val,
      DE = if (!is.na(de)) toupper(de) else NA_character_,
      AB = ab,
      UT = ut,
      DT = "THESIS",
      LA = "SPANISH",
      stringsAsFactors = FALSE
    )
  }

  parse_one <- function(f) {
    raw_lines <- readLines(f, encoding = "UTF-8", warn = FALSE)
    raw_lines <- strip_utf8_bom(raw_lines)
    non_empty <- raw_lines[nzchar(trimws(raw_lines))]
    if (length(non_empty) == 0L) {
      stop("Arquivo vazio.", call. = FALSE)
    }

    first_chunk <- paste(utils::head(non_empty, 15L), collapse = "\n")

    if (grepl("<html|<body|<dl|<table", first_chunk, ignore.case = TRUE) || grepl("\\.html?$", f, ignore.case = TRUE)) {
      df <- parse_teseo_html(raw_lines)
    } else if (grepl("^\\s*@[a-zA-Z]+\\s*\\{", first_chunk) || grepl("\\.bib$", f, ignore.case = TRUE)) {
      df <- parse_bibtex_lines(raw_lines, default_source = "TESEO")
    } else if (grepl("^[A-Z0-9]{2}\\s*-", first_chunk) || grepl("\\.ris$", f, ignore.case = TRUE)) {
      df <- parse_ris_lines(raw_lines, default_source = "TESEO")
    } else {
      sep <- detect_tabular_sep(non_empty[1L])
      raw_df <- tryCatch(
        utils::read.csv(f, sep = sep, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM", check.names = FALSE),
        error = function(e) {
          utils::read.csv(f, sep = sep, stringsAsFactors = FALSE, fileEncoding = "Latin1", check.names = FALSE)
        }
      )
      if (nrow(raw_df) == 0L) {
        stop("Nenhum registro encontrado no arquivo TESEO.", call. = FALSE)
      }

      cnames_raw <- strip_utf8_bom(names(raw_df))
      cnames_clean <- tolower(iconv(cnames_raw, to = "ASCII//TRANSLIT"))
      cnames_clean[is.na(cnames_clean)] <- tolower(cnames_raw[is.na(cnames_clean)])
      cnames_clean <- gsub("[^a-z0-9]", "", cnames_clean)

      mapping <- list(
        TI = c("titulo", "title", "titulodelatesis"),
        AU = c("autor", "autores", "doctorando", "author"),
        RP = c("director", "directores", "codirector", "orientador", "advisor"),
        SO = c("universidad", "universidade", "institucion", "source", "centro"),
        C1 = c("departamento", "facultad", "programa", "affiliation"),
        PY = c("ano", "anio", "fechadelectura", "cursoacademico", "year", "fecha"),
        DE = c("descriptores", "descriptoresunesco", "materias", "palabrasclave", "keywords"),
        AB = c("resumen", "resumo", "abstract"),
        LA = c("idioma", "language"),
        DI = c("doi"),
        UT = c("url", "codigo", "id", "identificador")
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
      stop("Nenhum registro bibliografico identificado no arquivo TESEO.", call. = FALSE)
    }

    if (!"SO" %in% names(df)) df$SO <- "TESEO / ESPANA"
    df$DT <- "THESIS"
    if (!"LA" %in% names(df) || all(is.na(df$LA))) df$LA <- "SPANISH"

    if ("AU" %in% names(df) && isTRUE(normalize_authors)) {
      df$AU <- normalize_authors(df$AU)
    }
    if ("RP" %in% names(df) && isTRUE(normalize_authors)) {
      has_rp <- !is.na(df$RP) & nzchar(trimws(df$RP))
      if (any(has_rp)) {
        df$RP[has_rp] <- normalize_authors(df$RP[has_rp])
      }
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
    out <- as_bibliometrix(out, dbsource = "teseo")
  }
  out
}
