#' Export a Bibliometric Collection to Standard RIS Format
#'
#' Writes a `bibliometrixDB` or compatible data frame to a UTF-8 RIS (`.ris`) file
#' compatible with reference managers and systematic review tools (Zotero, Mendeley,
#' Rayyan, Covidence, VOSviewer).
#'
#' @param data A `bibliometrixDB` object or compatible data frame.
#' @param file Character path to the output `.ris` file.
#' @return Invisibly returns the normalized output file path.
#' @export
#' @examples
#' df <- as_bibliometrix(data.frame(
#'   AU = "SILVA J; GAMA G",
#'   TI = "Open Science in Latin America",
#'   SO = "Revista Teste",
#'   PY = 2024,
#'   DI = "10.1590/test1",
#'   stringsAsFactors = FALSE
#' ), dbsource = "scielo")
#' tmp <- tempfile(fileext = ".ris")
#' export_ris(df, tmp)
#' unlink(tmp)
export_ris <- function(data, file) {
  if (!is.character(file) || length(file) != 1L || !nzchar(trimws(file))) {
    stop("Caminho de arquivo invalido para exportar RIS.", call. = FALSE)
  }
  if (!is.data.frame(data) || nrow(data) == 0L) {
    stop("O dataset esta vazio ou invalido para exportacao RIS.", call. = FALSE)
  }

  get_col <- function(col, i) {
    if (!col %in% names(data)) return(NA_character_)
    val <- as.character(data[[col]][i])
    if (is.na(val) || !nzchar(trimws(val)) || identical(toupper(trimws(val)), "NA")) return(NA_character_)
    trimws(val)
  }

  lines <- character(0L)
  for (i in seq_len(nrow(data))) {
    dt_raw <- toupper(ifelse(is.na(get_col("DT", i)), "ARTICLE", get_col("DT", i)))
    ty <- if (grepl("THES|DISSERT", dt_raw)) {
      "THES"
    } else if (grepl("CONF|PROC", dt_raw)) {
      "CONF"
    } else if (grepl("CHAPTER", dt_raw)) {
      "CHAP"
    } else if (grepl("BOOK", dt_raw)) {
      "BOOK"
    } else {
      "JOUR"
    }

    rec_lines <- c(paste0("TY  - ", ty))

    ti <- get_col("TI", i)
    if (!is.na(ti)) rec_lines <- c(rec_lines, paste0("TI  - ", gsub("[\r\n]+", " ", ti)))

    au <- get_col("AU", i)
    if (!is.na(au)) {
      au_vec <- trimws(unlist(strsplit(au, ";", fixed = TRUE)))
      for (a in au_vec[nzchar(au_vec)]) {
        rec_lines <- c(rec_lines, paste0("AU  - ", a))
      }
    }

    rp <- get_col("RP", i)
    if (!is.na(rp)) rec_lines <- c(rec_lines, paste0("A2  - ", rp))

    so <- get_col("SO", i)
    if (!is.na(so)) rec_lines <- c(rec_lines, paste0("JO  - ", so))

    py <- get_col("PY", i)
    if (!is.na(py)) rec_lines <- c(rec_lines, paste0("PY  - ", py))

    vl <- get_col("VL", i)
    if (!is.na(vl)) rec_lines <- c(rec_lines, paste0("VL  - ", vl))

    is_val <- get_col("IS", i)
    if (!is.na(is_val)) rec_lines <- c(rec_lines, paste0("IS  - ", is_val))

    bp <- get_col("BP", i)
    if (!is.na(bp)) rec_lines <- c(rec_lines, paste0("SP  - ", bp))

    ep <- get_col("EP", i)
    if (!is.na(ep)) rec_lines <- c(rec_lines, paste0("EP  - ", ep))

    ab <- get_col("AB", i)
    if (!is.na(ab)) rec_lines <- c(rec_lines, paste0("AB  - ", gsub("[\r\n]+", " ", ab)))

    de <- get_col("DE", i)
    if (!is.na(de)) {
      kw_vec <- trimws(unlist(strsplit(de, ";", fixed = TRUE)))
      for (k in kw_vec[nzchar(kw_vec)]) {
        rec_lines <- c(rec_lines, paste0("KW  - ", k))
      }
    }

    di <- get_col("DI", i)
    if (!is.na(di)) rec_lines <- c(rec_lines, paste0("DO  - ", di))

    sn <- get_col("SN", i)
    if (!is.na(sn)) rec_lines <- c(rec_lines, paste0("SN  - ", sn))

    la <- get_col("LA", i)
    if (!is.na(la)) rec_lines <- c(rec_lines, paste0("LA  - ", la))

    ut <- get_col("UT", i)
    if (!is.na(ut)) rec_lines <- c(rec_lines, paste0("UR  - ", ut))

    db <- get_col("DB", i)
    if (!is.na(db)) rec_lines <- c(rec_lines, paste0("DB  - ", db))

    rec_lines <- c(rec_lines, "ER  - ", "")
    lines <- c(lines, rec_lines)
  }

  con <- base::file(file, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(charToRaw(enc2utf8(paste(lines, collapse = "\n"))), con)
  invisible(normalizePath(file, mustWork = FALSE))
}

#' Export a Bibliometric Collection to Standard BibTeX Format
#'
#' Writes a `bibliometrixDB` or compatible data frame to a UTF-8 BibTeX (`.bib`) file
#' suitable for LaTeX, Zotero, JabRef, and bibliometrix.
#'
#' @param data A `bibliometrixDB` object or compatible data frame.
#' @param file Character path to the output `.bib` file.
#' @return Invisibly returns the normalized output file path.
#' @export
#' @examples
#' df <- as_bibliometrix(data.frame(
#'   AU = "SILVA J",
#'   TI = "Open Science in Latin America",
#'   SO = "Revista Teste",
#'   PY = 2024,
#'   stringsAsFactors = FALSE
#' ), dbsource = "scielo")
#' tmp <- tempfile(fileext = ".bib")
#' export_bibtex(df, tmp)
#' unlink(tmp)
export_bibtex <- function(data, file) {
  if (!is.character(file) || length(file) != 1L || !nzchar(trimws(file))) {
    stop("Caminho de arquivo invalido para exportar BibTeX.", call. = FALSE)
  }
  if (!is.data.frame(data) || nrow(data) == 0L) {
    stop("O dataset esta vazio ou invalido para exportacao BibTeX.", call. = FALSE)
  }

  get_col <- function(col, i) {
    if (!col %in% names(data)) return(NA_character_)
    val <- as.character(data[[col]][i])
    if (is.na(val) || !nzchar(trimws(val)) || identical(toupper(trimws(val)), "NA")) return(NA_character_)
    trimws(val)
  }

  clean_bib <- function(x) {
    x <- gsub("[{}]", "", x)
    gsub("[\r\n]+", " ", x)
  }

  esc_bib <- function(x) {
    x <- clean_bib(x)
    gsub("([&%_])", "\\\\\\1", x, perl = TRUE)
  }

  entries <- character(0L)
  used_keys <- character(0L)

  for (i in seq_len(nrow(data))) {
    dt_raw <- toupper(ifelse(is.na(get_col("DT", i)), "ARTICLE", get_col("DT", i)))
    bib_type <- if (grepl("THES", dt_raw)) {
      "phdthesis"
    } else if (grepl("DISSERT", dt_raw)) {
      "mastersthesis"
    } else if (grepl("CONF|PROC", dt_raw)) {
      "inproceedings"
    } else if (grepl("CHAPTER", dt_raw)) {
      "incollection"
    } else if (grepl("BOOK", dt_raw)) {
      "book"
    } else {
      "article"
    }

    au <- get_col("AU", i)
    py <- get_col("PY", i)
    first_au <- if (!is.na(au)) sub("[^a-zA-Z0-9].*$", "", sub(";.*$", "", tolower(au))) else "anon"
    if (!nzchar(first_au)) first_au <- "ref"
    yr_key <- if (!is.na(py)) gsub("[^0-9]", "", py) else "nd"
    base_key <- paste0(first_au, yr_key, "_", i)
    cite_key <- make.unique(c(used_keys, base_key), sep = "_")[length(used_keys) + 1L]
    used_keys <- c(used_keys, cite_key)

    fields <- character(0L)
    if (!is.na(au)) {
      au_bib <- paste(trimws(unlist(strsplit(au, ";", fixed = TRUE))), collapse = " and ")
      fields <- c(fields, sprintf("  author = {%s}", esc_bib(au_bib)))
    }
    ti <- get_col("TI", i)
    if (!is.na(ti)) fields <- c(fields, sprintf("  title = {%s}", esc_bib(ti)))

    so <- get_col("SO", i)
    if (!is.na(so)) {
      so_tag <- if (bib_type %in% c("phdthesis", "mastersthesis")) "school" else if (bib_type == "inproceedings") "booktitle" else "journal"
      fields <- c(fields, sprintf("  %s = {%s}", so_tag, esc_bib(so)))
    }
    if (!is.na(py)) fields <- c(fields, sprintf("  year = {%s}", clean_bib(py)))

    vl <- get_col("VL", i)
    if (!is.na(vl)) fields <- c(fields, sprintf("  volume = {%s}", clean_bib(vl)))
    is_val <- get_col("IS", i)
    if (!is.na(is_val)) fields <- c(fields, sprintf("  number = {%s}", clean_bib(is_val)))

    bp <- get_col("BP", i)
    ep <- get_col("EP", i)
    if (!is.na(bp) && !is.na(ep)) {
      fields <- c(fields, sprintf("  pages = {%s--%s}", clean_bib(bp), clean_bib(ep)))
    } else if (!is.na(bp)) {
      fields <- c(fields, sprintf("  pages = {%s}", clean_bib(bp)))
    }

    ab <- get_col("AB", i)
    if (!is.na(ab)) fields <- c(fields, sprintf("  abstract = {%s}", esc_bib(ab)))
    de <- get_col("DE", i)
    if (!is.na(de)) fields <- c(fields, sprintf("  keywords = {%s}", esc_bib(de)))
    di <- get_col("DI", i)
    if (!is.na(di)) fields <- c(fields, sprintf("  doi = {%s}", clean_bib(di)))
    sn <- get_col("SN", i)
    if (!is.na(sn)) fields <- c(fields, sprintf("  issn = {%s}", clean_bib(sn)))
    ut <- get_col("UT", i)
    if (!is.na(ut)) fields <- c(fields, sprintf("  url = {%s}", clean_bib(ut)))

    entry <- paste0("@", bib_type, "{", cite_key, ",\n", paste(fields, collapse = ",\n"), "\n}\n")
    entries <- c(entries, entry)
  }

  con <- base::file(file, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(charToRaw(enc2utf8(paste(entries, collapse = "\n"))), con)
  invisible(normalizePath(file, mustWork = FALSE))
}

#' Export a Reproducible PRISMA Search & Screening Audit Report
#'
#' Generates a structured JSON or CSV audit trail documenting the search query,
#' multilingual expanded terms, excluded topic terms, per-source raw retrieval counts,
#' deduplication count, manual screening exclusions (with optional reasons), and final
#' included corpus count.
#'
#' @param data Final included `bibliometrixDB` data frame.
#' @param excluded_df Optional data frame of records excluded during screening (optionally containing `_exclusion_reason`).
#' @param audit Optional audit metadata list (such as `attr(df, "search_audit")`).
#' @param file Character path to the output `.json` or `.csv` report file.
#' @return Invisibly returns the normalized output file path.
#' @export
#' @examples
#' inc <- as_bibliometrix(data.frame(
#'   AU = "SILVA J", TI = "Included Study", SO = "REV A", PY = 2024,
#'   stringsAsFactors = FALSE
#' ), dbsource = "scielo")
#' tmp <- tempfile(fileext = ".json")
#' export_prisma_report(inc, file = tmp)
#' unlink(tmp)
export_prisma_report <- function(data, excluded_df = NULL, audit = NULL, file) {
  if (!is.character(file) || length(file) != 1L || !nzchar(trimws(file))) {
    stop("Caminho de arquivo invalido para exportar relatorio PRISMA.", call. = FALSE)
  }
  if (!is.data.frame(data)) {
    stop("data precisa ser um data.frame.", call. = FALSE)
  }

  if (is.null(audit)) {
    audit <- attr(data, "search_audit")
  }
  if (is.null(audit)) audit <- list()

  n_included <- nrow(data)
  n_excluded <- if (is.data.frame(excluded_df)) nrow(excluded_df) else 0L
  n_after_dedup <- n_included + n_excluded
  dups_removed <- if (!is.null(audit$duplicates_removed)) as.integer(audit$duplicates_removed) else 0L
  n_identified <- if (!is.null(audit$raw_total)) as.integer(audit$raw_total) else (n_after_dedup + dups_removed)

  excl_summary <- list()
  if (is.data.frame(excluded_df) && nrow(excluded_df) > 0L) {
    reasons <- if ("_exclusion_reason" %in% names(excluded_df)) {
      ifelse(is.na(excluded_df$`_exclusion_reason`) | !nzchar(excluded_df$`_exclusion_reason`),
             "manual_screening", excluded_df$`_exclusion_reason`)
    } else {
      rep("manual_screening", nrow(excluded_df))
    }
    rtab <- table(reasons)
    excl_summary <- as.list(as.integer(rtab))
    names(excl_summary) <- names(rtab)
  }

  report_obj <- list(
    generated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    package = "bibliolatam",
    prisma_flow = list(
      records_identified_raw = n_identified,
      duplicates_removed = dups_removed,
      records_screened = n_after_dedup,
      records_excluded_screening = n_excluded,
      exclusion_reasons = excl_summary,
      studies_included_final = n_included
    ),
    query_audit = list(
      raw_query = if (!is.null(audit$raw_query)) audit$raw_query else NA_character_,
      boolean_string = if (!is.null(audit$boolean_string)) audit$boolean_string else NA_character_,
      field_scope = if (!is.null(audit$field)) audit$field else "all",
      expand_languages = isTRUE(audit$expand_languages),
      expanded_terms = if (!is.null(audit$expanded_terms)) audit$expanded_terms else character(0L),
      exclude_terms = if (!is.null(audit$exclude_terms)) audit$exclude_terms else character(0L),
      sources_queried = if (!is.null(audit$sources_queried)) audit$sources_queried else character(0L),
      source_status = if (!is.null(audit$source_status)) audit$source_status else list()
    )
  )

  if (grepl("\\.csv$", file, ignore.case = TRUE)) {
    rows <- data.frame(
      stage = c(
        "Records identified (raw)",
        "Duplicates removed (merge_bibliolatam)",
        "Records screened",
        "Records excluded (manual screening)",
        "Studies included in final corpus"
      ),
      count = c(n_identified, dups_removed, n_after_dedup, n_excluded, n_included),
      details = c(
        paste(report_obj$query_audit$sources_queried, collapse = "; "),
        "Exact DOI + 90% fuzzy title matching",
        ifelse(is.na(report_obj$query_audit$boolean_string), "", report_obj$query_audit$boolean_string),
        paste(names(excl_summary), unlist(excl_summary), sep = "=", collapse = "; "),
        format(Sys.Date(), "%Y-%m-%d")
      ),
      stringsAsFactors = FALSE
    )
    utils::write.csv(rows, file = file, row.names = FALSE)
  } else {
    if (!requireNamespace("jsonlite", quietly = TRUE)) {
      stop("O pacote 'jsonlite' e necessario para exportar relatorio PRISMA em JSON.", call. = FALSE)
    }
    json_txt <- jsonlite::toJSON(report_obj, auto_unbox = TRUE, pretty = TRUE)
    con <- base::file(file, open = "wb")
    on.exit(close(con), add = TRUE)
    writeBin(charToRaw(enc2utf8(paste0(json_txt, "\n"))), con)
  }

  invisible(normalizePath(file, mustWork = FALSE))
}
