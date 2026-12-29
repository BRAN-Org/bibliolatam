# ==============================================================================
# Source-Priority Metadata Fusion & Bibliometrix SR Regeneration
# ==============================================================================

#' Source Metadata Quality Priority Score
#'
#' Ranks curated journal metadata ahead of aggregated repository deposits when
#' fusing conflicting non-empty fields across matched duplicate records.
#'
#' @param db_val Character scalar (may contain `"+"`-separated sources).
#' @return Integer priority score (higher is more authoritative).
#' @noRd
bl_source_priority_score <- function(db_val) {
  ranks <- c(
    scielo = 100L,
    spell = 90L,
    redalyc = 85L,
    dialnet = 80L,
    teseo = 75L,
    bdtd = 70L,
    lareferencia = 60L,
    oasisbr = 55L
  )
  if (is.null(db_val) || length(db_val) == 0L || is.na(db_val[1L])) return(50L)
  toks <- trimws(unlist(strsplit(tolower(as.character(db_val[1L])), "+", fixed = TRUE)))
  toks <- toks[nzchar(toks)]
  if (length(toks) == 0L) return(50L)
  scores <- ifelse(toks %in% names(ranks), ranks[toks], 50L)
  as.integer(max(scores))
}

#' Check Whether a Single Field Value Is Empty or Missing
#'
#' @param v Scalar field value.
#' @return Logical scalar.
#' @noRd
bl_is_empty_val <- function(v) {
  is.null(v) || length(v) == 0L || is.na(v[1L]) || !nzchar(trimws(as.character(v[1L])))
}

#' Detect Low-Information Abstract Placeholder Strings
#'
#' @param s Character scalar abstract.
#' @return Logical scalar.
#' @noRd
bl_is_abstract_stub <- function(s) {
  if (!nzchar(s)) return(TRUE)
  norm <- trimws(bl_strip_accents_ascii(s))
  grepl("^(n/?a|resumo nao disponivel|sem resumo|abstract not available|no abstract|\\.+|-+)$", norm)
}

#' Fuse Two Non-Empty Values of a Bibliographic Field Using Source Priority
#'
#' @param col Character scalar column tag (e.g. `"AB"`, `"CR"`, `"TC"`, `"SO"`).
#' @param val1 Value from record 1.
#' @param val2 Value from record 2.
#' @param prio1 Integer authority score for record 1's source.
#' @param prio2 Integer authority score for record 2's source.
#' @return Selected or merged scalar value.
#' @noRd
fuse_field_value <- function(col, val1, val2, prio1 = 50L, prio2 = 50L) {
  e1 <- bl_is_empty_val(val1)
  e2 <- bl_is_empty_val(val2)
  if (e1 && !e2) return(val2)
  if (e2) return(val1)

  if (col %in% c("CR", "DE", "ID")) {
    toks <- c(
      trimws(unlist(strsplit(as.character(val1), ";\\s*"))),
      trimws(unlist(strsplit(as.character(val2), ";\\s*")))
    )
    toks <- toks[!is.na(toks) & nzchar(toks)]
    if (length(toks) == 0L) return(val1)
    keep <- !duplicated(tolower(bl_strip_accents_ascii(toks)))
    return(paste(toks[keep], collapse = "; "))
  }

  if (identical(col, "TC")) {
    n1 <- suppressWarnings(as.numeric(val1))
    n2 <- suppressWarnings(as.numeric(val2))
    if (!is.na(n1) && !is.na(n2)) {
      return(if (n2 > n1) val2 else val1)
    }
    return(if (is.na(n1) && !is.na(n2)) val2 else val1)
  }

  s1 <- trimws(as.character(val1))
  s2 <- trimws(as.character(val2))

  if (identical(col, "AB")) {
    stub1 <- bl_is_abstract_stub(s1)
    stub2 <- bl_is_abstract_stub(s2)
    if (stub1 && !stub2) return(val2)
    if (stub2) return(val1)
    if (nchar(s1) < 100L && nchar(s2) >= nchar(s1) + 40L) return(val2)
    if (prio2 > prio1 && nchar(s2) >= floor(0.85 * nchar(s1))) return(val2)
    if (prio2 == prio1 && nchar(s2) >= nchar(s1) + 50L) return(val2)
    return(val1)
  }

  if (col %in% c("C1", "RP")) {
    if (nchar(s2) >= nchar(s1) + 15L) return(val2)
    if (prio2 > prio1 && nchar(s2) >= floor(0.85 * nchar(s1))) return(val2)
    return(val1)
  }

  if (identical(col, "TI")) {
    biling1 <- grepl("\\s+(/+|\\||=)\\s+", s1)
    biling2 <- grepl("\\s+(/+|\\||=)\\s+", s2)
    if (biling1 && !biling2 && prio2 > prio1 && nchar(s2) >= 15L) return(val2)
    return(val1)
  }

  if (col %in% c("SO", "PU", "SN", "VL", "IS", "BP", "EP")) {
    if (prio2 > prio1) return(val2)
    return(val1)
  }

  val1
}

#' Combine Provenance DB Labels Without Duplicate Tokens
#'
#' @param db1 Character scalar source tag for record 1.
#' @param db2 Character scalar source tag for record 2.
#' @return `"+"`-separated unique source provenance string.
#' @noRd
fuse_db_provenance <- function(db1, db2) {
  d1 <- if (bl_is_empty_val(db1)) "DB1" else as.character(db1[1L])
  d2 <- if (bl_is_empty_val(db2)) "DB2" else as.character(db2[1L])
  toks <- unique(trimws(c(
    unlist(strsplit(d1, "+", fixed = TRUE)),
    unlist(strsplit(d2, "+", fixed = TRUE))
  )))
  toks <- toks[nzchar(toks)]
  if (length(toks) == 0L) return("DB1")
  paste(toks, collapse = "+")
}

#' Fuse a Matched Pair of Bibliographic Records Using Source Priority
#'
#' @param row1 Single-row data frame (record 1).
#' @param row2 Single-row data frame (record 2).
#' @param all_cols Character vector of column names to harmonize.
#' @return Single-row data frame containing fused metadata.
#' @noRd
fuse_bibliolatam_record_pair <- function(row1, row2, all_cols) {
  db1_raw <- if ("DB" %in% names(row1)) row1$DB[1L] else NA_character_
  db2_raw <- if ("DB" %in% names(row2)) row2$DB[1L] else NA_character_
  prio1 <- bl_source_priority_score(db1_raw)
  prio2 <- bl_source_priority_score(db2_raw)

  fused_row <- row1
  for (col in all_cols) {
    if (identical(col, "DB")) next
    fused_row[[col]][1L] <- fuse_field_value(
      col = col,
      val1 = row1[[col]][1L],
      val2 = row2[[col]][1L],
      prio1 = prio1,
      prio2 = prio2
    )
  }
  fused_row$DB[1L] <- fuse_db_provenance(db1_raw, db2_raw)
  fused_row
}

#' Regenerate Unique Bibliometrix Record Identifiers (`SR` and `SR_FULL`)
#'
#' @param df Bibliographic data frame.
#' @return Data frame with regenerated unique uppercase `SR` and `SR_FULL`.
#' @noRd
regenerate_bibliometrix_sr <- function(df) {
  n <- nrow(df)
  if (n == 0L) {
    df$SR <- character(0L)
    df$SR_FULL <- character(0L)
    return(df)
  }

  first_author <- trimws(gsub(";.*$", "", as.character(df$AU)))
  first_author[is.na(first_author) | !nzchar(first_author)] <- "ANONYMOUS"

  py_val <- if ("PY" %in% names(df)) as.character(df$PY) else rep("", n)
  py_val[is.na(py_val)] <- ""

  so_val <- if ("SO" %in% names(df)) trimws(as.character(df$SO)) else rep("", n)
  so_val[is.na(so_val)] <- ""

  vl_raw <- if ("VL" %in% names(df)) trimws(as.character(df$VL)) else rep("", n)
  vl_val <- ifelse(is.na(vl_raw) | !nzchar(vl_raw), "", paste0("V", vl_raw))

  bp_raw <- if ("BP" %in% names(df)) trimws(as.character(df$BP)) else rep("", n)
  bp_val <- ifelse(is.na(bp_raw) | !nzchar(bp_raw), "", paste0("P", bp_raw))

  sr_vec <- character(n)
  for (i in seq_len(n)) {
    parts_i <- c(first_author[i], py_val[i], so_val[i], vl_val[i], bp_val[i])
    parts_i <- parts_i[nzchar(parts_i)]
    sr_vec[i] <- paste(parts_i, collapse = ", ")
  }
  df$SR <- make.unique(toupper(sr_vec), sep = "-")
  df$SR_FULL <- df$SR
  df
}
