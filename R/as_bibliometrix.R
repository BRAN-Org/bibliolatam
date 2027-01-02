#' Normalize Ibero-American Affiliation Strings for bibliometrix
#'
#' Preserves original `C1` casing while deriving uppercase `AU_UN`, `AU1_UN`,
#' `AU_CO`, and `AU1_CO` columns so CRAN `bibliometrix::biblioAnalysis()` does
#' not drop mixed-case Latin American affiliations or crash in
#' `order(-Affiliation_frac$Frequency)`.
#'
#' @param c1_vec Character vector of `C1` affiliation strings.
#' @param rp_vec Optional character vector of `RP` strings used as fallback.
#' @return Named list with character vectors `AU_UN`, `AU1_UN`, `AU_CO`, `AU1_CO`.
#' @noRd
bl_extract_aff_and_countries <- function(c1_vec, rp_vec = NULL) {
  n <- length(c1_vec)
  au_un <- rep(NA_character_, n)
  au1_un <- rep(NA_character_, n)
  au_co <- rep(NA_character_, n)
  au1_co <- rep(NA_character_, n)

  u_pat <- paste(
    c(
      "UNIV", "FAC", "INST", "CENTRO", "CENTER", "CENTRE", "HOSP",
      "ESC", "SCH", "COLL", "COL\\b", "DEP", "MINIST", "SECRET",
      "FUND", "FOUND", "LAB", "ASSOC", "CONSELHO", "COUNCIL",
      "EMBRAPA", "FIOCRUZ", "ACAD", "ECOLE"
    ),
    collapse = "|"
  )

  map_country <- function(raw_c) {
    if (is.na(raw_c) || !nzchar(trimws(raw_c))) return(NA_character_)
    s <- toupper(gsub("[ \t]+", " ", trimws(raw_c)))
    s <- gsub("[.]+$", "", s)
    # Strip common PT/ES diacritics for deterministic matching (pure ASCII escapes)
    s <- gsub("[\u00c1\u00c0\u00c2\u00c3\u00c4]", "A", s)
    s <- gsub("[\u00c9\u00c8\u00ca\u00cb]", "E", s)
    s <- gsub("[\u00cd\u00cc\u00ce\u00cf]", "I", s)
    s <- gsub("[\u00d3\u00d2\u00d4\u00d5\u00d6]", "O", s)
    s <- gsub("[\u00da\u00d9\u00db\u00dc]", "U", s)
    s <- gsub("\u00c7", "C", s)
    s <- gsub("\u00d1", "N", s)

    dict <- c(
      "BRASIL" = "BRAZIL",
      "BRAZIL" = "BRAZIL",
      "ESPANHA" = "SPAIN",
      "ESPANA" = "SPAIN",
      "SPAIN" = "SPAIN",
      "MEXICO" = "MEXICO",
      "URUGUAI" = "URUGUAY",
      "URUGUAY" = "URUGUAY",
      "PARAGUAI" = "PARAGUAY",
      "PARAGUAY" = "PARAGUAY",
      "EQUADOR" = "ECUADOR",
      "ECUADOR" = "ECUADOR",
      "PERU" = "PERU",
      "CHILE" = "CHILE",
      "ARGENTINA" = "ARGENTINA",
      "COLOMBIA" = "COLOMBIA",
      "VENEZUELA" = "VENEZUELA",
      "BOLIVIA" = "BOLIVIA",
      "COSTA RICA" = "COSTA RICA",
      "CUBA" = "CUBA",
      "PANAMA" = "PANAMA",
      "PORTUGAL" = "PORTUGAL",
      "ESTADOS UNIDOS" = "USA",
      "EEUU" = "USA",
      "EUA" = "USA",
      "USA" = "USA",
      "UNITED STATES" = "USA",
      "REINO UNIDO" = "UNITED KINGDOM",
      "INGLATERRA" = "UNITED KINGDOM",
      "UNITED KINGDOM" = "UNITED KINGDOM",
      "FRANCA" = "FRANCE",
      "FRANCIA" = "FRANCE",
      "FRANCE" = "FRANCE",
      "ALEMANHA" = "GERMANY",
      "ALEMANIA" = "GERMANY",
      "GERMANY" = "GERMANY",
      "ITALIA" = "ITALY",
      "ITALY" = "ITALY",
      "CANADA" = "CANADA"
    )
    if (s %in% names(dict)) {
      unname(dict[[s]])
    } else if (nzchar(s) && nchar(s) >= 3L && !grepl("[0-9]", s)) {
      s
    } else {
      NA_character_
    }
  }

  for (i in seq_len(n)) {
    raw_val <- c1_vec[i]
    if ((is.na(raw_val) || !nzchar(trimws(raw_val))) && !is.null(rp_vec) && i <= length(rp_vec)) {
      raw_val <- rp_vec[i]
    }
    if (is.na(raw_val) || !nzchar(trimws(raw_val))) next

    cleaned <- gsub("\\[.*?\\]\\s*", "", as.character(raw_val))
    parts <- trimws(unlist(strsplit(cleaned, ";", fixed = TRUE)))
    parts <- parts[nzchar(parts)]
    if (length(parts) == 0L) next

    insts <- character(0L)
    countries <- character(0L)

    for (p in parts) {
      segs <- trimws(unlist(strsplit(p, ",", fixed = TRUE)))
      segs <- segs[nzchar(segs)]
      if (length(segs) == 0L) next

      segs_up <- toupper(gsub("[ \t]+", " ", segs))
      hit <- grep(u_pat, segs_up)
      chosen <- if (length(hit) > 0L) segs_up[hit[1L]] else segs_up[1L]
      chosen <- trimws(gsub("[ \t]+", " ", chosen))
      if (nzchar(chosen)) {
        insts <- c(insts, chosen)
      }

      if (length(segs) >= 2L) {
        c_norm <- map_country(segs[length(segs)])
        if (!is.na(c_norm) && nzchar(c_norm)) {
          countries <- c(countries, c_norm)
        }
      }
    }

    if (length(insts) > 0L) {
      au_un[i] <- paste(insts, collapse = ";")
      au1_un[i] <- insts[1L]
    }
    if (length(countries) > 0L) {
      au_co[i] <- paste(countries, collapse = ";")
      au1_co[i] <- countries[1L]
    }
  }

  list(AU_UN = au_un, AU1_UN = au1_un, AU_CO = au_co, AU1_CO = au1_co)
}

#' Convert raw parsed data to a bibliometrix-compatible object
#'
#' @param df A data frame containing parsed bibliographic records.
#' @param dbsource Character string identifying the regional source (e.g. "spell", "scielo", "bdtd").
#' @details
#' \bold{Methodological Conventions & Downstream Compatibility:}
#' \itemize{
#'   \item \bold{Times Cited (TC = 0):} When \code{TC} is missing or \code{NA},
#'     \code{as_bibliometrix()} imputes \code{0}. This is a technical convention
#'     required by \code{bibliometrix} routines, which fail during matrix and network
#'     calculations if \code{TC} contains non-numeric or missing values. In regional
#'     sources without native citation indexing (such as BDTD, Oasisbr, LA Referencia,
#'     and SPELL), this indicates that citations are not indexed in that source,
#'     rather than confirming zero real-world citations.
#'   \item \bold{Keywords Plus (ID <- DE):} When \code{ID} (Keywords Plus) is absent,
#'     \code{as_bibliometrix()} mirrors \code{DE} (Author Keywords) into \code{ID}.
#'     This ensures that conceptual structure and co-word mapping functions in
#'     \code{bibliometrix} that query \code{ID} by default work without extra conversion.
#'   \item \bold{Cited References (CR):} In regional repositories that do not provide
#'     structured citation lists, \code{CR} remains \code{NA} unless enriched via
#'     SciELO NLM/JATS XML parsing (\code{read_scielo_jats()} or
#'     \code{download_scielo_jats(enrich_references = TRUE)}).
#' }
#' @return A data frame of class \code{c("bibliometrixDB", "data.frame")} containing
#'   standardized Web of Science / \code{bibliometrix} metadata tags (\code{AU}, \code{TI},
#'   \code{SO}, \code{PY}, \code{AB}, \code{DE}, \code{ID}, \code{DI}, \code{CR}, \code{C1},
#'   \code{AU_UN}, \code{AU1_UN}, \code{AU_CO}, \code{AU1_CO}, \code{RP}, \code{DT},
#'   \code{LA}, \code{TC}, \code{UT}, \code{DB}, \code{SR}, \code{SR_FULL}, \code{JI}, \code{J9}).
#' @export
#' @examples
#' df <- data.frame(
#'   AU = "SILVA J; SANTOS M",
#'   TI = "Bibliometrics in Latin America",
#'   SO = "Revista de Saude Publica",
#'   PY = 2023,
#'   stringsAsFactors = FALSE
#' )
#' bdf <- as_bibliometrix(df, dbsource = "scielo")
#' class(bdf)
as_bibliometrix <- function(df, dbsource = c("spell", "scielo", "bdtd", "oasisbr", "redalyc", "lareferencia", "dialnet", "teseo", "omnisearch")) {
  if (!is.data.frame(df)) {
    stop("df precisa ser um data.frame/tibble.", call. = FALSE)
  }

  if (nrow(df) == 0L) {
    stop("O argumento df esta vazio; nenhum registro para converter.", call. = FALSE)
  }

  dbsource <- match.arg(dbsource)

  # Minimal columns required by downstream bibliometrix functions
  req_cols <- c("AU", "TI", "SO", "PY")
  missing_req <- setdiff(req_cols, names(df))
  if (length(missing_req) > 0) {
    stop(
      sprintf("Faltam colunas essenciais no dataset: %s", paste(missing_req, collapse = ", ")),
      call. = FALSE
    )
  }

  # Standard WoS/Scopus tags expected by bibliometrix::convert2df
  std_tags <- c(
    "AU", "TI", "SO", "PY", "DE", "ID", "AB", "C1", "RP",
    "CR", "TC", "DI", "DT", "SN", "VL", "IS", "BP", "EP",
    "PU", "LA", "UT", "DB"
  )

  # Fill missing source tags with NA
  for (tag in std_tags) {
    if (!tag %in% names(df)) {
      df[[tag]] <- NA_character_
    }
  }

  n_rows <- nrow(df)

  # Coerce PY and TC to numeric so bibliometrix plot and network routines do not fail
  df$PY <- suppressWarnings(as.numeric(as.character(df$PY)))
  df$TC <- suppressWarnings(as.numeric(as.character(df$TC)))
  df$TC[is.na(df$TC)] <- 0

  # Keep text fields as character vectors
  char_tags <- c(
    "AU", "TI", "SO", "DE", "ID", "AB", "C1", "RP", "CR",
    "DI", "DT", "SN", "VL", "IS", "BP", "EP", "PU", "LA", "UT"
  )
  for (tag in char_tags) {
    if (tag %in% names(df) && is.factor(df[[tag]])) {
      df[[tag]] <- as.character(df[[tag]])
    }
  }

  # Generate SR (Standard Reference) required by cocMatrix and network builders
  if (!"SR" %in% names(df) || all(is.na(df$SR))) {
    first_author <- gsub(";.*$", "", as.character(df$AU))
    first_author <- trimws(first_author)
    first_author[is.na(first_author) | !nzchar(first_author)] <- "ANONYMOUS"

    py_val <- if ("PY" %in% names(df)) as.character(df$PY) else rep("", n_rows)
    py_val[is.na(py_val)] <- ""

    so_val <- if ("SO" %in% names(df)) trimws(as.character(df$SO)) else rep("", n_rows)
    so_val[is.na(so_val)] <- ""

    vl_raw <- if ("VL" %in% names(df)) trimws(as.character(df$VL)) else rep("", n_rows)
    vl_val <- ifelse(is.na(vl_raw) | !nzchar(vl_raw), "", paste0("V", vl_raw))

    bp_raw <- if ("BP" %in% names(df)) trimws(as.character(df$BP)) else rep("", n_rows)
    bp_val <- ifelse(is.na(bp_raw) | !nzchar(bp_raw), "", paste0("P", bp_raw))

    di_raw <- if ("DI" %in% names(df)) trimws(as.character(df$DI)) else rep("", n_rows)
    di_val <- ifelse(is.na(di_raw) | !nzchar(di_raw), "", paste0("DOI ", di_raw))

    sr_vec <- character(n_rows)
    for (i in seq_len(n_rows)) {
      parts <- c(first_author[i], py_val[i], so_val[i], vl_val[i], bp_val[i], di_val[i])
      parts <- parts[!is.na(parts) & nzchar(parts)]
      sr_vec[i] <- paste(parts, collapse = ", ")
    }
    df$SR <- make.unique(toupper(sr_vec), sep = "-")
  }

  if (!"SR_FULL" %in% names(df) || all(is.na(df$SR_FULL))) {
    df$SR_FULL <- df$SR
  }
  if (!"JI" %in% names(df) || all(is.na(df$JI))) {
    df$JI <- df$SO
  }
  if (!"J9" %in% names(df) || all(is.na(df$J9))) {
    df$J9 <- substr(toupper(df$SO), 1, 29)
  }

  # Mirror DE (Author Keywords) into ID (Keywords Plus) when ID is absent
  if ("DE" %in% names(df) && (all(is.na(df$ID)) || !any(nzchar(df$ID[!is.na(df$ID)])))) {
    df$ID <- df$DE
  }

  # Normalize C1 and always emit AU_UN/AU1_UN/AU_CO/AU1_CO so rbind() stays consistent
  c1_chr <- as.character(df$C1)
  c1_trim <- trimws(c1_chr)
  df$C1 <- ifelse(
    is.na(c1_chr) | !nzchar(c1_trim),
    NA_character_,
    gsub("[ \t]+", " ", c1_trim)
  )

  aff_cols <- c("AU_UN", "AU1_UN", "AU_CO", "AU1_CO")
  for (col in aff_cols) {
    if (!col %in% names(df)) {
      df[[col]] <- rep(NA_character_, n_rows)
    } else if (is.factor(df[[col]])) {
      df[[col]] <- as.character(df[[col]])
    }
  }

  rp_has_vals <- "RP" %in% names(df) && any(!is.na(df$RP) & nzchar(trimws(as.character(df$RP))))
  c1_has_vals <- any(!is.na(df$C1))
  if (c1_has_vals || rp_has_vals) {
    aff_info <- bl_extract_aff_and_countries(df$C1, rp_vec = if ("RP" %in% names(df)) df$RP else NULL)
    for (col in aff_cols) {
      cur <- as.character(df[[col]])
      if (all(is.na(cur) | !nzchar(trimws(cur)))) {
        df[[col]] <- aff_info[[col]]
      }
    }
    # Clear unparseable C1 entries when no AU_UN could be extracted so biblioAnalysis() skips empty aggregation
    if (c1_has_vals && all(is.na(df$AU_UN))) {
      df$C1[is.na(df$AU_UN)] <- NA_character_
    }
  }

  # Set database tag and S3 class
  df$DB <- dbsource

  canonical_order <- c(std_tags, "SR", "SR_FULL", "JI", "J9", aff_cols)
  extra_cols <- setdiff(names(df), canonical_order)
  df <- df[, c(canonical_order, extra_cols), drop = FALSE]

  class(df) <- unique(c("bibliometrixDB", class(df)))
  attr(df, "dbsource") <- dbsource

  df
}
