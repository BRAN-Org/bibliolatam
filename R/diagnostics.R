# Internal runtime environment for last execution telemetry
.bl_diag_env <- new.env(parent = emptyenv())
.bl_diag_env$last_run <- NULL

#' Resolve Persistent Diagnostic Cache Directory
#'
#' @return Character scalar path to cache directory.
#' @noRd
bl_diag_dir <- function() {
  opt_dir <- getOption("bibliolatam.diag_dir")
  if (!is.null(opt_dir) && is.character(opt_dir) && length(opt_dir) == 1L && nzchar(trimws(opt_dir))) {
    d <- opt_dir
  } else if (!interactive()) {
    d <- file.path(tempdir(), "bibliolatam_diag")
  } else {
    d <- tryCatch(
      tools::R_user_dir("bibliolatam", which = "cache"),
      error = function(e) file.path(tempdir(), "bibliolatam_diag")
    )
  }
  if (!dir.exists(d)) {
    ok <- tryCatch(dir.create(d, recursive = TRUE, showWarnings = FALSE), error = function(e) FALSE)
    if (!isTRUE(ok) && !dir.exists(d)) {
      d <- file.path(tempdir(), "bibliolatam_diag")
      dir.create(d, recursive = TRUE, showWarnings = FALSE)
    }
  }
  d
}

#' Redact Sensitive Keys Before Persisting or Formatting Diagnostics
#'
#' @param params Named list of execution parameters.
#' @return Sanitized list.
#' @noRd
bl_diag_sanitize_params <- function(params) {
  if (!is.list(params)) return(list())
  out <- params
  for (nm in names(out)) {
    if (grepl("key|token|secret|pass", nm, ignore.case = TRUE)) {
      val <- out[[nm]]
      if (!is.null(val) && nzchar(trimws(paste(as.character(val), collapse = "")))) {
        out[[nm]] <- "***REDACTED***"
      }
    }
  }
  out
}

#' Persist Current Diagnostic State Incrementally to Disk
#'
#' Writes both structured `.rds` and human-readable `.log` after every step so
#' crashes, timeouts, or user interrupts preserve the exact hang point.
#'
#' @param run Diagnostic run list.
#' @noRd
bl_diag_persist <- function(run) {
  .bl_diag_env$last_run <- run
  d <- bl_diag_dir()
  rds_path <- file.path(d, "last_run.rds")
  log_path <- file.path(d, "last_run.log")
  tryCatch(saveRDS(run, rds_path), error = function(e) NULL)

  lines <- vapply(run$events, function(ev) {
    src_tag <- if (!is.null(ev$source) && nzchar(ev$source)) sprintf("[%s] ", toupper(ev$source)) else ""
    sprintf("[%s] (%s) %s%s", ev$time, ev$stage, src_tag, ev$message)
  }, character(1L))
  header <- c(
    sprintf("run_id: %s", run$run_id),
    sprintf("status: %s", run$status),
    sprintf("started_at: %s", run$started_at),
    sprintf("current_stage: %s", run$current_stage),
    sprintf("current_source: %s", if (is.null(run$current_source)) "none" else run$current_source),
    if (!is.null(run$error_message) && nzchar(run$error_message)) sprintf("error: %s", run$error_message) else NULL,
    "--- events ---"
  )
  tryCatch(writeLines(c(header, lines), log_path, useBytes = TRUE), error = function(e) NULL)
  invisible(run)
}

#' Start a New Diagnostic Execution Trace
#'
#' @param query Character scalar query string.
#' @param sources Character vector of sources.
#' @param params Named list of run parameters.
#' @return Initialized run list.
#' @noRd
bl_diag_start <- function(query, sources, params = list()) {
  pkg_ver <- tryCatch(as.character(utils::packageVersion("bibliolatam")), error = function(e) "1.1.0")
  si <- Sys.info()
  run <- list(
    run_id = format(Sys.time(), "%Y%m%d-%H%M%S"),
    status = "running",
    started_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
    finished_at = NULL,
    t0 = proc.time()[["elapsed"]],
    total_elapsed_sec = NA_real_,
    query = as.character(query)[1L],
    sources = as.character(sources),
    params = bl_diag_sanitize_params(params),
    current_stage = "init",
    current_source = NULL,
    total_records = 0L,
    error_message = NULL,
    errors = list(),
    events = list(),
    env = list(
      bibliolatam_version = pkg_ver,
      r_version = R.version.string,
      os = paste(si[["sysname"]], si[["release"]], si[["machine"]]),
      locale = tryCatch(Sys.getlocale("LC_CTYPE"), error = function(e) "unknown")
    )
  )
  bl_diag_persist(run)
}

#' Append a Timestamped Execution Event to the Active Run Trace
#'
#' @param stage Stage identifier (e.g. `"query"`, `"fetch"`, `"dedup"`, `"filter"`).
#' @param message Human-readable progress message.
#' @param source Optional source name (`"scielo"`, `"bdtd"`, etc.).
#' @param count Optional integer record count.
#' @param elapsed_sec Optional numeric elapsed seconds.
#' @param status Event severity (`"info"`, `"ok"`, `"warn"`, `"error"`).
#' @noRd
bl_diag_event <- function(stage,
                          message,
                          source = NULL,
                          count = NULL,
                          elapsed_sec = NULL,
                          status = "info") {
  run <- .bl_diag_env$last_run
  if (is.null(run)) return(invisible(NULL))

  ev <- list(
    time = format(Sys.time(), "%H:%M:%S"),
    stage = as.character(stage)[1L],
    source = if (is.null(source)) NULL else as.character(source)[1L],
    message = trimws(as.character(message)[1L]),
    count = count,
    elapsed_sec = elapsed_sec,
    status = status
  )
  run$events[[length(run$events) + 1L]] <- ev
  run$current_stage <- ev$stage
  if (!is.null(ev$source)) run$current_source <- ev$source
  if (identical(status, "error")) {
    run$errors[[length(run$errors) + 1L]] <- ev
  }
  bl_diag_persist(run)
}

#' Mark the Active Diagnostic Execution Trace as Finished
#'
#' @param status Final status (`"ok"`, `"partial"`, `"empty"`, `"error"`).
#' @param total_records Integer count of resulting records.
#' @param error_message Optional fatal error message.
#' @noRd
bl_diag_finish <- function(status = "ok", total_records = 0L, error_message = NULL) {
  run <- .bl_diag_env$last_run
  if (is.null(run)) return(invisible(NULL))

  run$status <- status
  run$finished_at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
  run$total_elapsed_sec <- round(proc.time()[["elapsed"]] - run$t0, 2)
  run$total_records <- as.integer(total_records)
  if (!is.null(error_message) && nzchar(trimws(error_message))) {
    run$error_message <- trimws(as.character(error_message)[1L])
  }
  bl_diag_persist(run)
}

#' Load Most Recent Execution Trace from Memory or Disk
#'
#' @return Diagnostic run list or `NULL` if no execution has been recorded yet.
#' @noRd
bl_diag_load_last <- function() {
  if (!is.null(.bl_diag_env$last_run)) {
    return(.bl_diag_env$last_run)
  }
  rds_path <- file.path(bl_diag_dir(), "last_run.rds")
  if (file.exists(rds_path)) {
    return(tryCatch(readRDS(rds_path), error = function(e) NULL))
  }
  NULL
}

#' Copy Text to System Clipboard Best-Effort (Linux, macOS, Windows)
#'
#' @param text Character scalar to copy.
#' @return Logical `TRUE` if copied to system clipboard, `FALSE` otherwise.
#' @noRd
bl_copy_to_clipboard <- function(text) {
  if (!interactive()) return(FALSE)
  if (!is.character(text) || length(text) == 0L) return(FALSE)
  payload <- paste(text, collapse = "\n")

  if (requireNamespace("clipr", quietly = TRUE)) {
    ok <- tryCatch({
      if (isTRUE(clipr::clipr_available())) {
        clipr::write_clip(payload)
        TRUE
      } else {
        FALSE
      }
    }, error = function(e) FALSE)
    if (isTRUE(ok)) return(TRUE)
  }

  sys <- Sys.info()[["sysname"]]
  if (identical(sys, "Windows") && exists("writeClipboard", mode = "function")) {
    ok <- tryCatch({
      utils::writeClipboard(payload)
      TRUE
    }, error = function(e) FALSE)
    if (isTRUE(ok)) return(TRUE)
  }

  cmd_candidates <- if (identical(sys, "Darwin")) {
    list(c("pbcopy"))
  } else {
    list(
      c("wl-copy"),
      c("xclip", "-selection", "clipboard"),
      c("xsel", "--clipboard", "--input")
    )
  }

  for (cmd in cmd_candidates) {
    bin <- Sys.which(cmd[1L])
    if (nzchar(bin)) {
      ok <- tryCatch({
        res <- suppressWarnings(system2(bin, args = cmd[-1L], input = payload, stdout = FALSE, stderr = FALSE))
        identical(res, 0L)
      }, error = function(e) FALSE)
      if (isTRUE(ok)) return(TRUE)
    }
  }
  FALSE
}

#' Format a Diagnostic Run as Ready-to-Paste GitHub Issue Markdown
#'
#' @param run Diagnostic run list from `bl_diag_load_last()`.
#' @return Character scalar containing GitHub Issue Markdown.
#' @noRd
bl_format_github_issue <- function(run) {
  if (is.null(run)) {
    return("Nenhuma execucao do bibliolatam foi registrada nesta maquina ainda.")
  }

  st_label <- if (identical(run$status, "running")) {
    sprintf("INTERROMPIDO / TRAVADO em `%s` (fonte: `%s`)",
            run$current_stage,
            if (is.null(run$current_source)) "nenhuma" else toupper(run$current_source))
  } else {
    toupper(run$status)
  }

  ev_lines <- if (length(run$events) > 0L) {
    vapply(run$events, function(ev) {
      src_tag <- if (!is.null(ev$source) && nzchar(ev$source)) sprintf("[%s] ", toupper(ev$source)) else ""
      sprintf("[%s] (%s) %s%s", ev$time, ev$stage, src_tag, ev$message)
    }, character(1L))
  } else {
    "(sem eventos registrados)"
  }

  err_block <- if (length(run$errors) > 0L || (!is.null(run$error_message) && nzchar(run$error_message))) {
    e_lines <- c(
      if (!is.null(run$error_message) && nzchar(run$error_message)) paste0("- Fatal: ", run$error_message) else NULL,
      vapply(run$errors, function(e) {
        sprintf("- [%s] %s: %s", e$time, if (is.null(e$source)) e$stage else toupper(e$source), e$message)
      }, character(1L))
    )
    paste(c("### Erros / Travamentos Detectados", e_lines, ""), collapse = "\n")
  } else {
    ""
  }

  param_lines <- if (length(run$params) > 0L) {
    vapply(names(run$params), function(nm) {
      val <- run$params[[nm]]
      v_str <- if (is.null(val)) "NULL" else paste(as.character(val), collapse = ", ")
      sprintf("- `%s`: `%s`", nm, v_str)
    }, character(1L))
  } else {
    "- (padrao)"
  }

  paste(
    c(
      "### Resumo da Ultima Execucao (`bibliolatam`)",
      sprintf("- **Status**: %s", st_label),
      sprintf("- **Run ID**: `%s` | **Inicio**: `%s` | **Duracao**: `%ss`",
              run$run_id, run$started_at,
              if (is.na(run$total_elapsed_sec)) "em andamento/interrompida" else run$total_elapsed_sec),
      sprintf("- **Consulta**: `%s`", run$query),
      sprintf("- **Fontes**: `%s`", paste(toupper(run$sources), collapse = ", ")),
      sprintf("- **Ultimo estagio**: `%s` | **Ultima fonte**: `%s`",
              run$current_stage,
              if (is.null(run$current_source)) "nenhuma" else toupper(run$current_source)),
      sprintf("- **Registros finais**: `%d`", run$total_records),
      "",
      err_block,
      "### Parametros",
      param_lines,
      "",
      "### Ambiente",
      sprintf("- `bibliolatam`: `%s`", run$env$bibliolatam_version),
      sprintf("- `R`: `%s`", run$env$r_version),
      sprintf("- `OS`: `%s`", run$env$os),
      "",
      "### Log Cronologico",
      "```text",
      ev_lines,
      "```"
    ),
    collapse = "\n"
  )
}

#' Inspect Last Omnisearch Execution and Format GitHub Issue Diagnostic Report
#'
#' Displays the chronological execution trace of the most recent [omnisearch_bibliolatam()]
#' run (including from a previous interrupted or hung session), showing the exact stage
#' and source where execution completed, failed, or stalled. Formats a sanitized
#' GitHub Issue report (with API keys redacted); copying to the system clipboard is
#' opt-in (`copy = TRUE`) and only attempted in interactive sessions.
#'
#' @param copy Logical. If `TRUE` (in an interactive session), copies the Markdown
#'   diagnostic report to the system clipboard. Defaults to `FALSE`.
#' @param print Logical. If `TRUE` (default), prints a concise terminal report and
#'   the GitHub Issue URL (`https://github.com/BRAN-Org/bibliolatam/issues`).
#' @return Invisibly returns a list with elements `run`, `issue_markdown`, `copied`,
#'   `log_file`, and `issue_url`.
#' @export
#' @examples
#' bibliolatam_last_run()
bibliolatam_last_run <- function(copy = FALSE, print = TRUE) {
  run <- bl_diag_load_last()
  issue_url <- "https://github.com/BRAN-Org/bibliolatam/issues"
  log_file <- file.path(bl_diag_dir(), "last_run.log")

  if (is.null(run)) {
    msg <- "Nenhuma execucao registrada ainda. Rode omnisearch_bibliolatam() ou clique em Buscar no app."
    if (isTRUE(print)) message(msg)
    return(invisible(list(
      run = NULL,
      issue_markdown = msg,
      copied = FALSE,
      log_file = log_file,
      issue_url = issue_url
    )))
  }

  md <- bl_format_github_issue(run)
  copied <- if (isTRUE(copy)) bl_copy_to_clipboard(md) else FALSE

  if (isTRUE(print)) {
    cat("\n============================================================\n")
    cat(" bibliolatam :: Diagnostico da Ultima Execucao\n")
    cat("============================================================\n")
    cat(md, "\n")
    cat("------------------------------------------------------------\n")
    cat("Log salvo em:", log_file, "\n")
    cat("Abrir Issue :", issue_url, "\n")
    if (isTRUE(copy)) {
      if (isTRUE(copied)) {
        cat("[OK] Relatorio copiado automaticamente para a area de transferencia (Ctrl+V no GitHub).\n")
      } else {
        cat("[INFO] Area de transferencia indisponivel neste terminal; copie o bloco acima.\n")
      }
    } else {
      cat("[DICA] Use bibliolatam_last_run(copy = TRUE) em sessao interativa para copiar para a area de transferencia.\n")
    }
    cat("============================================================\n\n")
  }

  invisible(list(
    run = run,
    issue_markdown = md,
    copied = copied,
    log_file = log_file,
    issue_url = issue_url
  ))
}
