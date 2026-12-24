#' Resolve Local Directory for Saved Bibliolatam Sessions
#'
#' Checks `getOption("bibliolatam.sessions_dir")` first, isolates under
#' `tempdir()` when running inside `testthat`, and otherwise uses the standard
#' CRAN-compliant `tools::R_user_dir("bibliolatam", which = "data")` location.
#'
#' @return Character scalar directory path (created if missing when writable).
#' @noRd
bl_sessions_dir <- function() {
  opt_dir <- getOption("bibliolatam.sessions_dir")
  if (!is.null(opt_dir) && is.character(opt_dir) && length(opt_dir) == 1L && nzchar(trimws(opt_dir))) {
    target <- opt_dir
  } else if (identical(Sys.getenv("TESTTHAT"), "true") || nzchar(Sys.getenv("_R_CHECK_PACKAGE_NAME_"))) {
    target <- file.path(tempdir(), "bibliolatam_sessions")
  } else {
    base_dir <- tryCatch(
      tools::R_user_dir("bibliolatam", which = "data"),
      error = function(e) file.path(tempdir(), "bibliolatam_data")
    )
    target <- file.path(base_dir, "sessions")
  }

  ok <- tryCatch({
    if (!dir.exists(target)) {
      dir.create(target, recursive = TRUE, showWarnings = FALSE)
    }
    dir.exists(target)
  }, error = function(e) FALSE)

  if (!isTRUE(ok)) {
    fallback <- file.path(tempdir(), "bibliolatam_sessions")
    if (!dir.exists(fallback)) {
      dir.create(fallback, recursive = TRUE, showWarnings = FALSE)
    }
    return(fallback)
  }
  target
}

#' Build a Portable Bibliolatam Project Snapshot
#'
#' Bundles query configuration, collected corpus, PRISMA-S audit metadata,
#' and 3-state screening decisions (included/maybe/excluded, reasons, tags,
#' dismissed near-duplicate pairs, thesaurus text) into a single serializable
#' `bibliolatam_project` object.
#'
#' @param session_id Optional character ID. Generated automatically if `NULL`.
#' @param number Optional integer sequential session number (`#1`, `#2`, ...).
#' @param label Character human-readable label for the session.
#' @param scope_preset Character preset (`"all"`, `"articles"`, `"theses"`, or `"custom"`).
#' @param query_state List capturing sidebar builder and filter inputs.
#' @param corpus_df Data frame of collected records (`omni_data()`).
#' @param stats List of corpus summary metrics (`omni_stats()`).
#' @param audit List of PRISMA-S audit details (`omni_audit()`).
#' @param excluded_ids Character vector of excluded `_bl_id` values.
#' @param maybe_ids Character vector of maybe `_bl_id` values.
#' @param exclusion_reasons Named list mapping `_bl_id` to reason code.
#' @param record_tags Named list mapping `_bl_id` to user tag.
#' @param dismissed_pairs Character vector of dismissed duplicate pair keys.
#' @param thesaurus_text Character scalar with raw VOSviewer thesaurus rules.
#' @param created_at Optional POSIXct creation timestamp.
#' @return A list with class `c("bibliolatam_project", "list")`.
#' @noRd
bl_make_project_snapshot <- function(session_id = NULL,
                                     number = NA_integer_,
                                     label = "",
                                     scope_preset = "all",
                                     query_state = list(),
                                     corpus_df = NULL,
                                     stats = NULL,
                                     audit = NULL,
                                     excluded_ids = character(0L),
                                     maybe_ids = character(0L),
                                     exclusion_reasons = list(),
                                     record_tags = list(),
                                     dismissed_pairs = character(0L),
                                     thesaurus_text = "",
                                     created_at = NULL) {
  now <- Sys.time()
  if (is.null(session_id) || !is.character(session_id) || !nzchar(trimws(session_id))) {
    rand_hex <- paste(sample(c(0:9, letters[1:6]), 6L, replace = TRUE), collapse = "")
    session_id <- sprintf("ses_%s_%s", format(now, "%Y%m%d%H%M%S"), rand_hex)
  }
  if (is.null(created_at) || !inherits(created_at, "POSIXt")) {
    created_at <- now
  }

  clean_label <- trimws(as.character(label))
  if (!length(clean_label) || !nzchar(clean_label[1L])) {
    q_cand <- if (!is.null(query_state$query)) trimws(as.character(query_state$query)) else ""
    clean_label <- if (nzchar(q_cand)) substr(q_cand, 1L, 80L) else "Local corpus"
  } else {
    clean_label <- substr(clean_label[1L], 1L, 80L)
  }

  obj <- list(
    schema_version = 1L,
    session_id = as.character(session_id[1L]),
    number = suppressWarnings(as.integer(number[1L])),
    created_at = created_at,
    updated_at = now,
    label = clean_label,
    scope_preset = as.character(scope_preset[1L]),
    query_state = if (is.list(query_state)) query_state else list(),
    corpus = list(
      data = corpus_df,
      stats = stats,
      audit = audit
    ),
    screening_state = list(
      excluded_ids = unique(as.character(excluded_ids)),
      maybe_ids = unique(as.character(maybe_ids)),
      exclusion_reasons = if (is.list(exclusion_reasons)) exclusion_reasons else list(),
      record_tags = if (is.list(record_tags)) record_tags else list(),
      dismissed_pairs = unique(as.character(dismissed_pairs)),
      thesaurus_text = if (length(thesaurus_text) > 0L && !is.na(thesaurus_text[1L])) as.character(thesaurus_text[1L]) else ""
    )
  )
  class(obj) <- c("bibliolatam_project", "list")
  obj
}

#' Extract Lightweight Index Metadata Entry From a Project Snapshot
#'
#' @param snapshot A `bibliolatam_project` object.
#' @return A list containing session summary fields for the history drawer.
#' @noRd
bl_session_meta_entry <- function(snapshot) {
  df <- snapshot$corpus$data
  n_total <- if (is.data.frame(df)) nrow(df) else 0L
  srcs <- if (is.list(snapshot$query_state) && length(snapshot$query_state$sources) > 0L) {
    as.character(snapshot$query_state$sources)
  } else if (is.data.frame(df) && "DB" %in% names(df) && nrow(df) > 0L) {
    sort(unique(tolower(as.character(df$DB))))
  } else {
    character(0L)
  }
  n_exc <- length(snapshot$screening_state$excluded_ids)
  n_may <- length(snapshot$screening_state$maybe_ids)

  list(
    session_id = snapshot$session_id,
    number = snapshot$number,
    label = snapshot$label,
    scope_preset = snapshot$scope_preset,
    sources = srcs,
    total_records = as.integer(n_total),
    excluded_count = as.integer(n_exc),
    maybe_count = as.integer(n_may),
    created_at = snapshot$created_at,
    updated_at = snapshot$updated_at
  )
}

#' Read Session Index File Safely
#'
#' @param dir_path Character sessions directory.
#' @return Named list of session metadata entries keyed by `session_id`.
#' @noRd
bl_sessions_read_index <- function(dir_path) {
  idx_path <- file.path(dir_path, "index.rds")
  if (!file.exists(idx_path)) return(list())
  idx <- tryCatch(readRDS(idx_path), error = function(e) list())
  if (!is.list(idx)) list() else idx
}

#' Save or Update a Local Session Snapshot With History Pruning
#'
#' Persists `<session_id>.rds` and updates `index.rds` inside
#' `bl_sessions_dir()`. Preserves `number` and `created_at` when updating an
#' existing session ID, and prunes the oldest sessions beyond `max_keep`.
#'
#' @param snapshot A `bibliolatam_project` object.
#' @param max_keep Integer maximum number of local sessions to keep. Default `25L`.
#' @return The saved `bibliolatam_project` snapshot (with assigned `number`), or `NULL` on failure.
#' @noRd
bl_session_save <- function(snapshot, max_keep = 25L) {
  if (!inherits(snapshot, "bibliolatam_project")) return(NULL)
  dir_path <- bl_sessions_dir()
  idx <- bl_sessions_read_index(dir_path)

  sid <- snapshot$session_id
  if (!is.null(idx[[sid]])) {
    prev <- idx[[sid]]
    if (is.na(snapshot$number) && !is.null(prev$number) && !is.na(prev$number)) {
      snapshot$number <- as.integer(prev$number)
    }
    if (!is.null(prev$created_at) && inherits(prev$created_at, "POSIXt")) {
      snapshot$created_at <- prev$created_at
    }
  } else {
    existing_nums <- vapply(idx, function(m) {
      val <- suppressWarnings(as.integer(m$number))
      if (length(val) == 1L && !is.na(val)) val else 0L
    }, integer(1L))
    next_num <- if (length(existing_nums) > 0L) max(existing_nums) + 1L else 1L
    if (is.na(snapshot$number)) {
      snapshot$number <- as.integer(next_num)
    }
  }

  snapshot$updated_at <- Sys.time()
  ses_file <- file.path(dir_path, paste0(sid, ".rds"))
  ok <- tryCatch({
    saveRDS(snapshot, file = ses_file, compress = "gzip")
    TRUE
  }, error = function(e) FALSE)
  if (!isTRUE(ok)) return(NULL)

  idx[[sid]] <- bl_session_meta_entry(snapshot)

  # Prune oldest sessions above max_keep
  max_keep <- max(1L, as.integer(max_keep))
  if (length(idx) > max_keep) {
    upd_vals <- vapply(idx, function(m) {
      if (!is.null(m$updated_at) && inherits(m$updated_at, "POSIXt")) as.numeric(m$updated_at) else 0
    }, numeric(1L))
    ord <- order(upd_vals, decreasing = TRUE)
    keep_ids <- names(idx)[ord[seq_len(max_keep)]]
    drop_ids <- setdiff(names(idx), keep_ids)
    for (did in drop_ids) {
      df_path <- file.path(dir_path, paste0(did, ".rds"))
      if (file.exists(df_path)) unlink(df_path)
    }
    idx <- idx[keep_ids]
  }

  tryCatch(saveRDS(idx, file = file.path(dir_path, "index.rds")), error = function(e) NULL)
  snapshot
}

#' List Saved Local Sessions Sorted Newest First
#'
#' @return List of session metadata entries ordered by `updated_at` descending.
#' @noRd
bl_session_list <- function() {
  dir_path <- bl_sessions_dir()
  idx <- bl_sessions_read_index(dir_path)
  if (length(idx) == 0L) return(list())

  # Keep only entries whose snapshot file still exists
  exists_mask <- vapply(names(idx), function(sid) {
    file.exists(file.path(dir_path, paste0(sid, ".rds")))
  }, logical(1L))
  idx <- idx[exists_mask]
  if (length(idx) == 0L) return(list())

  upd_vals <- vapply(idx, function(m) {
    if (!is.null(m$updated_at) && inherits(m$updated_at, "POSIXt")) as.numeric(m$updated_at) else 0
  }, numeric(1L))
  unname(idx[order(upd_vals, decreasing = TRUE)])
}

#' Load a Saved Session Snapshot by ID
#'
#' @param session_id Character session ID.
#' @return A `bibliolatam_project` object, or `NULL` if missing or unreadable.
#' @noRd
bl_session_load <- function(session_id) {
  if (is.null(session_id) || !is.character(session_id) || !nzchar(trimws(session_id))) {
    return(NULL)
  }
  safe_id <- basename(trimws(session_id[1L]))
  ses_file <- file.path(bl_sessions_dir(), paste0(safe_id, ".rds"))
  if (!file.exists(ses_file)) return(NULL)
  obj <- tryCatch(readRDS(ses_file), error = function(e) NULL)
  bl_project_validate(obj)
}

#' Delete a Saved Local Session by ID
#'
#' @param session_id Character session ID.
#' @return Logical scalar indicating whether the session was removed.
#' @noRd
bl_session_delete <- function(session_id) {
  if (is.null(session_id) || !is.character(session_id) || !nzchar(trimws(session_id))) {
    return(FALSE)
  }
  safe_id <- basename(trimws(session_id[1L]))
  dir_path <- bl_sessions_dir()
  ses_file <- file.path(dir_path, paste0(safe_id, ".rds"))
  removed <- FALSE
  if (file.exists(ses_file)) {
    unlink(ses_file)
    removed <- !file.exists(ses_file)
  }
  idx <- bl_sessions_read_index(dir_path)
  if (!is.null(idx[[safe_id]])) {
    idx[[safe_id]] <- NULL
    tryCatch(saveRDS(idx, file = file.path(dir_path, "index.rds")), error = function(e) NULL)
    removed <- TRUE
  }
  removed
}

#' Validate and Normalize a Loaded Project or Bare Corpus Object
#'
#' Accepts a `bibliolatam_project` snapshot (schema v1) or a bare
#' `bibliometrixDB` / `data.frame` exported with `saveRDS()`, normalizing the
#' latter into a minimal `bibliolatam_project` list so `.rds` import works
#' seamlessly across workflows.
#'
#' @param obj Arbitrary R object read from `.rds`.
#' @return Normalized `bibliolatam_project` object, or `NULL` if invalid.
#' @noRd
bl_project_validate <- function(obj) {
  if (is.null(obj)) return(NULL)

  if (inherits(obj, "bibliolatam_project") || (is.list(obj) && !is.null(obj$schema_version) && is.list(obj$corpus))) {
    if (!is.null(obj$corpus$data) && !is.data.frame(obj$corpus$data)) {
      return(NULL)
    }
    if (!is.list(obj$query_state)) obj$query_state <- list()
    if (!is.list(obj$screening_state)) {
      obj$screening_state <- list(
        excluded_ids = character(0L),
        maybe_ids = character(0L),
        exclusion_reasons = list(),
        record_tags = list(),
        dismissed_pairs = character(0L),
        thesaurus_text = ""
      )
    } else {
      if (is.null(obj$screening_state$excluded_ids)) obj$screening_state$excluded_ids <- character(0L)
      if (is.null(obj$screening_state$maybe_ids)) obj$screening_state$maybe_ids <- character(0L)
      if (!is.list(obj$screening_state$exclusion_reasons)) obj$screening_state$exclusion_reasons <- list()
      if (!is.list(obj$screening_state$record_tags)) obj$screening_state$record_tags <- list()
      if (is.null(obj$screening_state$dismissed_pairs)) obj$screening_state$dismissed_pairs <- character(0L)
      if (is.null(obj$screening_state$thesaurus_text)) obj$screening_state$thesaurus_text <- ""
    }
    if (!inherits(obj, "bibliolatam_project")) {
      class(obj) <- c("bibliolatam_project", "list")
    }
    return(obj)
  }

  if (is.data.frame(obj) && nrow(obj) > 0L) {
    src_tab <- if ("DB" %in% names(obj)) table(obj$DB) else table("LOCAL" = nrow(obj))
    stats <- list(
      total = nrow(obj),
      sources = paste(names(src_tab), as.integer(src_tab), sep = ": ", collapse = " | "),
      timespan = if ("PY" %in% names(obj) && any(!is.na(obj$PY))) {
        paste0(min(obj$PY, na.rm = TRUE), " - ", max(obj$PY, na.rm = TRUE))
      } else {
        "N/A"
      },
      unique_authors = if ("AU" %in% names(obj)) {
        length(unique(unlist(strsplit(paste(obj$AU[!is.na(obj$AU)], collapse = "; "), "; "))))
      } else {
        0L
      }
    )
    return(bl_make_project_snapshot(
      label = "Imported RDS corpus",
      corpus_df = obj,
      stats = stats
    ))
  }

  NULL
}
