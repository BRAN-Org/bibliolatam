# ==============================================================================
# Public Merge & Intra-Source Deduplication Orchestrator
# ==============================================================================

#' Internal deduplication for a single bibliographic dataset
#'
#' @param df Data frame conforming to bibliometrixDB tags.
#' @param match_by Character vector specifying matching criteria: "doi" and/or "title".
#' @param similarity_threshold Numeric threshold for title matching.
#' @param verbose Logical flag.
#' @return Deduplicated data frame.
#' @noRd
deduplicate_internal <- function(df,
                                 match_by = c("doi", "title"),
                                 similarity_threshold = 0.90,
                                 verbose = FALSE) {
  if (nrow(df) <= 1L) {
    class(df) <- unique(c("bibliometrixDB", class(df)))
    return(df)
  }

  req_cols <- c("AU", "TI", "SO", "PY")
  missing_req <- setdiff(req_cols, names(df))
  if (length(missing_req) > 0L) {
    stop(sprintf("Data frame nao contem as colunas minimas necessarias: %s",
                 paste(missing_req, collapse = ", ")), call. = FALSE)
  }

  all_cols <- names(df)
  n <- nrow(df)
  ctx <- build_merge_context(df)
  res <- resolve_duplicate_pairs(
    df1 = df,
    ctx1 = ctx,
    df2 = NULL,
    ctx2 = NULL,
    match_by = match_by,
    similarity_threshold = similarity_threshold
  )

  out_df <- df
  for (pair in res$matched_pairs) {
    i <- pair[1L]
    j <- pair[2L]
    out_df[i, ] <- fuse_bibliolatam_record_pair(
      row1 = out_df[i, , drop = FALSE],
      row2 = out_df[j, , drop = FALSE],
      all_cols = all_cols
    )
  }

  out <- out_df[!res$consumed, , drop = FALSE]
  out <- regenerate_bibliometrix_sr(out)

  orig_db <- attr(df, "dbsource")
  if (is.null(orig_db)) {
    orig_db <- if ("DB" %in% names(df) && nrow(df) > 0L && !is.na(df$DB[1L])) {
      as.character(df$DB[1L])
    } else {
      "deduplicated"
    }
  }

  class(out) <- unique(c("bibliometrixDB", class(out)))
  attr(out, "dbsource") <- orig_db
  attr(out, "merge_stats") <- list(
    n1 = n,
    n2 = 0L,
    doi_duplicates = res$doi_duplicates,
    title_duplicates = res$title_duplicates,
    structural_duplicates = res$structural_duplicates,
    total_duplicates = res$total_duplicates,
    final_count = nrow(out),
    candidates_before_len = res$candidates_before_len,
    length_bound_pruned = res$length_bound_pruned
  )

  if (isTRUE(verbose)) {
    message(sprintf(
      "[merge_bibliolatam] Intra-source deduplicacao: %d registros iniciais -> %d duplicatas fundidas -> %d finais",
      n, res$total_duplicates, nrow(out)
    ))
  }

  out
}

#' Merge and Deduplicate Regional Bibliographic Collections
#'
#' Merges two bibliographic datasets (e.g. SciELO, Oasisbr, SPELL, BDTD, or Redalyc) or performs
#' intra-source deduplication on a single dataset when `df2` is `NULL`. Identifies duplicates
#' through canonical DOI resolution and normalized title fuzzy matching, fusing complementary
#' metadata fields with source-priority and completeness ranking into a unified corpus.
#'
#' @param df1 A data frame with class `bibliometrixDB` or conforming to standard tags.
#' @param df2 An optional second data frame with class `bibliometrixDB` or conforming to standard tags.
#'   If `NULL` (default), performs intra-source deduplication on `df1`.
#' @param match_by Character vector specifying matching criteria: `"doi"` and/or `"title"`.
#'   Defaults to `c("doi", "title")`.
#' @param similarity_threshold Numeric between 0 and 1. Minimum normalized string similarity
#'   required for title matching. Default is 0.90.
#' @param verbose Logical. If `TRUE`, prints merge diagnostics. Default is FALSE.
#' @return A data frame with class \code{c("bibliometrixDB", "data.frame")} containing the deduplicated
#'   and merged bibliographic records with fused metadata tags.
#' @export
#' @examples
#' df1 <- data.frame(
#'   AU = "SILVA J", TI = "Open access in Brazil",
#'   SO = "Journal A", PY = 2022, DI = "10.1590/test1",
#'   stringsAsFactors = FALSE
#' )
#' df2 <- data.frame(
#'   AU = "SILVA J", TI = "Open access in Brazil",
#'   SO = "Journal A", PY = 2022, DI = "10.1590/test1",
#'   stringsAsFactors = FALSE
#' )
#' merged <- merge_bibliolatam(as_bibliometrix(df1, "scielo"), as_bibliometrix(df2, "bdtd"))
#' nrow(merged)
merge_bibliolatam <- function(df1,
                              df2 = NULL,
                              match_by = c("doi", "title"),
                              similarity_threshold = 0.90,
                              verbose = FALSE) {
  if (!is.null(df2) && (!is.data.frame(df1) || !is.data.frame(df2))) {
    stop("Ambos os objetos df1 e df2 precisam ser data frames.", call. = FALSE)
  }
  if (is.null(df2) && !is.data.frame(df1)) {
    stop("O objeto df1 precisa ser um data frame.", call. = FALSE)
  }

  if (is.null(df2)) {
    return(deduplicate_internal(
      df1,
      match_by = match_by,
      similarity_threshold = similarity_threshold,
      verbose = verbose
    ))
  }

  if (nrow(df1) == 0L && nrow(df2) == 0L) {
    stop("Ambos os data frames estao vazios.", call. = FALSE)
  }
  if (nrow(df1) == 0L) return(df2)
  if (nrow(df2) == 0L) return(df1)

  req_cols <- c("AU", "TI", "SO", "PY")
  for (df_name in c("df1", "df2")) {
    cur_df <- get(df_name)
    missing_req <- setdiff(req_cols, names(cur_df))
    if (length(missing_req) > 0L) {
      stop(
        sprintf("Data frame %s nao contem as colunas minimas necessarias: %s",
                df_name, paste(missing_req, collapse = ", ")),
        call. = FALSE
      )
    }
  }

  all_cols <- unique(c(names(df1), names(df2)))
  for (col in all_cols) {
    if (!col %in% names(df1)) df1[[col]] <- NA
    if (!col %in% names(df2)) df2[[col]] <- NA
  }
  df1 <- df1[, all_cols, drop = FALSE]
  df2 <- df2[, all_cols, drop = FALSE]

  ctx1 <- build_merge_context(df1)
  ctx2 <- build_merge_context(df2)
  res <- resolve_duplicate_pairs(
    df1 = df1,
    ctx1 = ctx1,
    df2 = df2,
    ctx2 = ctx2,
    match_by = match_by,
    similarity_threshold = similarity_threshold
  )

  if (isTRUE(verbose)) {
    message(sprintf("[Merge Bibliolatam] Registros Colecao 1: %d | Colecao 2: %d", ctx1$n, ctx2$n))
    message(sprintf("[Merge Bibliolatam] Pares duplicados encontrados por DOI: %d", res$doi_duplicates))
    message(sprintf("[Merge Bibliolatam] Pares duplicados encontrados por Titulo: %d", res$title_duplicates))
    message(sprintf("[Merge Bibliolatam] Total duplicados: %d", res$total_duplicates))
  }

  merged_rows_df1 <- df1
  for (pair in res$matched_pairs) {
    i <- pair[1L]
    j <- pair[2L]
    merged_rows_df1[i, ] <- fuse_bibliolatam_record_pair(
      row1 = df1[i, , drop = FALSE],
      row2 = df2[j, , drop = FALSE],
      all_cols = all_cols
    )
  }

  unmatched_df2 <- df2[!res$consumed, , drop = FALSE]
  out <- rbind(merged_rows_df1, unmatched_df2)
  out <- regenerate_bibliometrix_sr(out)

  class(out) <- unique(c("bibliometrixDB", class(out)))
  attr(out, "dbsource") <- "merged"
  attr(out, "merge_stats") <- list(
    n1 = ctx1$n,
    n2 = ctx2$n,
    doi_duplicates = res$doi_duplicates,
    title_duplicates = res$title_duplicates,
    structural_duplicates = res$structural_duplicates,
    total_duplicates = res$total_duplicates,
    final_count = nrow(out),
    candidates_before_len = res$candidates_before_len,
    length_bound_pruned = res$length_bound_pruned,
    cartesian_length_bound_pruned = res$cartesian_length_bound_pruned
  )

  out
}
