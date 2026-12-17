#' Detect Probable Bibliographic Database from File Path and Content
#'
#' @param file Character scalar path.
#' @return Character scalar detected source code.
#' @noRd
detect_bibliolatam_source <- function(file) {
  if (grepl("\\.xml$|\\.zip$", file, ignore.case = TRUE)) return("scielo_jats")
  if (grepl("\\.rdata$|\\.rda$|\\.rds$", file, ignore.case = TRUE)) return("rdata")
  if (grepl("\\.html?$", file, ignore.case = TRUE)) return("teseo")

  lines <- tryCatch(readLines(file, n = 40L, encoding = "UTF-8", warn = FALSE), error = function(e) character(0L))
  lines <- strip_utf8_bom(lines)
  chunk <- tolower(paste(lines, collapse = "\n"))

  if (grepl("<article", chunk, fixed = TRUE)) return("scielo_jats")

  if (grepl("\\.ris$", file, ignore.case = TRUE) || grepl("^[A-Z0-9]{2}\\s*-", paste(lines[nzchar(trimws(lines))], collapse = "\n"))) {
    if (grepl("dialnet\\.unirioja\\.es|db\\s*-\\s*dialnet", chunk)) return("dialnet")
    if (grepl("teseo|ty\\s*-\\s*thes", chunk)) return("teseo")
    if (grepl("spell\\.org\\.br", chunk)) return("spell")
    return("redalyc")
  }

  if (grepl("\\.bib$", file, ignore.case = TRUE) || grepl("^\\s*@[a-z]+\\{", chunk)) {
    if (grepl("dialnet\\.unirioja\\.es", chunk)) return("dialnet")
    if (grepl("@phdthesis|@mastersthesis|teseo", chunk)) return("teseo")
    if (grepl("spell\\.org\\.br", chunk)) return("spell")
    return("redalyc")
  }

  hdr <- if (length(lines) > 0L) bl_norm_ascii_lower(lines[1L]) else ""
  if (grepl("descriptores|universidad|doctorando|codirector", hdr)) return("teseo")
  if (grepl("orientador|programa de pos|bdtd", hdr)) return("bdtd")
  if (grepl("oasisbr|handle", hdr)) return("oasisbr")
  if (grepl("periodico|palavras-chave|palavraschave", hdr)) return("spell")
  if (grepl("document title|authors|publication year|cited references|scielo", hdr)) return("scielo")
  if (grepl("revista|fuente|materias|dialnet", hdr)) return("dialnet")
  "spell"
}

#' Auto-Detecting Multi-File Bibliographic Importer and Unifier
#'
#' Automatically detects file format and database provenance across one or more
#' bibliographic export files (`.csv`, `.tsv`, `.ris`, `.bib`, `.xml`, `.zip`,
#' `.html`, `.RData`, `.rds`), parses them with the appropriate `bibliolatam` parser,
#' and optionally deduplicates and merges all records via [merge_bibliolatam()].
#'
#' @param files Character vector of one or more local file paths.
#' @param source Character scalar specifying source override or `"auto"` (default)
#'   for automatic format and repository detection per file.
#' @param convert Logical. If `TRUE` (default), enforces canonical `bibliometrixDB` structure.
#' @param normalize_authors Logical. If `TRUE` (default), normalizes author names across inputs.
#' @param deduplicate Logical. If `TRUE` (default), runs intra- and cross-file deduplication via [merge_bibliolatam()].
#' @param similarity_threshold Numeric in `(0, 1]`. Fuzzy title threshold passed to [merge_bibliolatam()]. Default is `0.90`.
#' @return A `bibliometrixDB` data frame (or `data.frame` if `convert = FALSE`) with
#'   an `"import_summary"` attribute listing per-file detected sources and counts.
#' @export
#' @examples
#' f1 <- system.file("extdata", "spell_sample.csv", package = "bibliolatam")
#' f2 <- system.file("extdata", "redalyc_sample.bib", package = "bibliolatam")
#' if (nzchar(f1) && nzchar(f2)) {
#'   df <- read_bibliolatam(c(f1, f2))
#'   attr(df, "import_summary")
#' }
read_bibliolatam <- function(files,
                           source = c("auto", "spell", "scielo", "scielo_jats", "bdtd", "oasisbr", "redalyc", "dialnet", "teseo", "rdata"),
                           convert = TRUE,
                           normalize_authors = TRUE,
                           deduplicate = TRUE,
                           similarity_threshold = 0.90) {
  if (!is.character(files) || length(files) == 0L || any(is.na(files)) || any(!file.exists(files))) {
    stop("Um ou mais arquivos nao foram encontrados.", call. = FALSE)
  }
  source <- match.arg(source)

  parsed_list <- list()
  summary_rows <- list()

  for (idx in seq_along(files)) {
    f <- files[idx]
    det_src <- if (source == "auto") detect_bibliolatam_source(f) else source

    df_i <- switch(
      det_src,
      spell = read_spell(f, convert = TRUE, normalize_authors = normalize_authors),
      scielo = read_scielo(f, convert = TRUE),
      scielo_jats = read_scielo_jats(f, convert = TRUE),
      bdtd = read_bdtd(f, convert = TRUE),
      oasisbr = read_oasisbr(f, convert = TRUE),
      redalyc = read_redalyc(f, convert = TRUE),
      dialnet = read_dialnet(f, convert = TRUE, normalize_authors = normalize_authors),
      teseo = read_teseo(f, convert = TRUE, normalize_authors = normalize_authors),
      rdata = {
        if (grepl("\\.rds$", f, ignore.case = TRUE)) {
          obj <- readRDS(f)
        } else {
          env <- new.env(parent = emptyenv())
          nm <- load(f, envir = env)
          obj <- if ("M" %in% nm) env$M else env[[nm[1L]]]
        }
        if (!is.data.frame(obj)) stop("Arquivo RData/RDS nao contem um data.frame valido.", call. = FALSE)
        if (!inherits(obj, "bibliometrixDB")) obj <- as_bibliometrix(obj, dbsource = "omnisearch")
        obj
      }
    )

    if (is.data.frame(df_i) && nrow(df_i) > 0L) {
      if (isTRUE(normalize_authors) && "AU" %in% names(df_i) && det_src %in% c("scielo", "scielo_jats", "bdtd", "oasisbr", "rdata")) {
        df_i$AU <- normalize_authors(df_i$AU)
      }
      parsed_list[[length(parsed_list) + 1L]] <- df_i
    }

    summary_rows[[idx]] <- data.frame(
      file = basename(f),
      detected_source = det_src,
      records = if (is.data.frame(df_i)) nrow(df_i) else 0L,
      stringsAsFactors = FALSE
    )
  }

  if (length(parsed_list) == 0L) {
    stop("Nenhum registro bibliografico valido foi carregado dos arquivos informados.", call. = FALSE)
  }

  raw_total <- sum(vapply(parsed_list, nrow, integer(1L)))

  if (isTRUE(deduplicate)) {
    parsed_list <- lapply(parsed_list, function(d) {
      if (nrow(d) > 1L) merge_bibliolatam(d, similarity_threshold = similarity_threshold) else d
    })
    if (length(parsed_list) == 1L) {
      out <- parsed_list[[1L]]
    } else {
      out <- Reduce(function(a, b) {
        merge_bibliolatam(a, b, similarity_threshold = similarity_threshold)
      }, parsed_list)
    }
  } else {
    all_cols <- unique(unlist(lapply(parsed_list, names)))
    aligned <- lapply(parsed_list, function(d) {
      for (mc in setdiff(all_cols, names(d))) d[[mc]] <- NA_character_
      d[, all_cols, drop = FALSE]
    })
    out <- do.call(rbind, aligned)
    rownames(out) <- NULL
  }

  if (!isTRUE(convert)) {
    class(out) <- "data.frame"
  } else {
    class(out) <- unique(c("bibliometrixDB", class(out)))
  }

  summary_df <- do.call(rbind, summary_rows)
  attr(out, "import_summary") <- list(
    files = summary_df,
    raw_total = raw_total,
    final_total = nrow(out),
    duplicates_removed = max(0L, raw_total - nrow(out))
  )
  out
}
