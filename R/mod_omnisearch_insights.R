# ==============================================================================
# Omnisearch Server Submodule: Source Telemetry, Metrics Strip & Insights Charts
# ==============================================================================

#' Omnisearch Server Submodule: Source Telemetry, Metrics Strip & Insights Charts
#'
#' @param ctx Named list of shared Shiny inputs, outputs, session, reactive
#'   values, and helper closures created in `omnisearchServer()`.
#' @return Invisibly returns `NULL`.
#' @noRd
mod_omnisearch_insights_server <- function(ctx) {
  input <- ctx$input
  output <- ctx$output
  omni_stats <- ctx$omni_stats
  omni_audit <- ctx$omni_audit
  omni_excluded_ids <- ctx$omni_excluded_ids
  omni_preview_year_filter <- ctx$omni_preview_year_filter
  omni_preview_page <- ctx$omni_preview_page
  get_lang <- ctx$get_lang
  active_included_data <- ctx$active_included_data

  # Per-source telemetry strip (flush hairline monospace bar)
  output$omniSourceStatusBar <- shiny::renderUI({
    aud <- omni_audit()
    if (is.null(aud) || is.null(aud$source_status) || length(aud$source_status) == 0L) return(NULL)
    items <- lapply(names(aud$source_status), function(src) {
      info <- aud$source_status[[src]]
      is_err <- identical(info$status, "error")
      n_cnt <- suppressWarnings(as.integer(info$count))
      if (is.na(n_cnt)) n_cnt <- 0L
      tone <- if (is_err) "danger" else if (n_cnt == 0L) "warn" else "success"
      ico <- if (is_err) "x" else if (n_cnt == 0L) "help-circle" else "check-circle"
      lbl <- if (is_err) sprintf("%s erro", toupper(src)) else sprintf("%s %d (%ss)", toupper(src), n_cnt, info$elapsed_sec)
      shiny::tags$span(
        title = info$message,
        bl_badge(lbl, tone = tone, icon = ico)
      )
    })
    shiny::div(
      class = "dw-source-status-bar",
      items
    )
  })

  # Flush 4-Cell Metrics Strip
  output$omniMetricsCards <- shiny::renderUI({
    st <- omni_stats()
    if (is.null(st)) return(NULL)
    lang <- get_lang()

    inc <- active_included_data()
    excl <- omni_excluded_ids()
    n_inc <- if (!is.null(inc)) nrow(inc) else st$total
    n_excl <- length(excl)

    timespan_txt <- if (!is.null(inc) && nrow(inc) > 0L && "PY" %in% names(inc) && any(!is.na(inc$PY))) {
      paste0(min(inc$PY, na.rm = TRUE), " - ", max(inc$PY, na.rm = TRUE))
    } else if (n_inc == 0L) {
      "N/A"
    } else {
      st$timespan
    }

    uniq_au <- if (!is.null(inc) && nrow(inc) > 0L && "AU" %in% names(inc)) {
      length(unique(unlist(strsplit(paste(inc$AU[!is.na(inc$AU)], collapse = "; "), "; "))))
    } else if (n_inc == 0L) {
      0L
    } else {
      st$unique_authors
    }

    src_summary <- if (!is.null(inc) && nrow(inc) > 0L && "DB" %in% names(inc)) {
      tb <- table(toupper(inc$DB))
      paste(names(tb), as.integer(tb), sep = " ", collapse = " \u00b7 ")
    } else {
      st$sources
    }

    shiny::div(
      class = "metrics-strip",
      shiny::div(
        class = "metric-cell",
        shiny::span(class = "metric-label", bl_i18n("omni_stat_total", lang), `data-i18n` = "omni_stat_total"),
        shiny::span(
          class = "metric-number",
          n_inc,
          if (n_excl > 0L) shiny::tags$small(sprintf(" (-%d)", n_excl), class = "bl-metric-sub") else NULL
        )
      ),
      shiny::div(
        class = "metric-cell",
        shiny::span(class = "metric-label", bl_i18n("omni_stat_authors", lang), `data-i18n` = "omni_stat_authors"),
        shiny::span(class = "metric-number", uniq_au)
      ),
      shiny::div(
        class = "metric-cell",
        shiny::span(class = "metric-label", bl_i18n("omni_stat_timespan", lang), `data-i18n` = "omni_stat_timespan"),
        shiny::span(class = "metric-number", timespan_txt)
      ),
      shiny::div(
        class = "metric-cell",
        shiny::span(class = "metric-label", bl_i18n("omni_stat_sources", lang), `data-i18n` = "omni_stat_sources"),
        shiny::span(class = "bl-metric-src", src_summary)
      )
    )
  })

  # Compact Flush 3-Column Technical Diagnostics Strip (Annual Production, Sources, Metadata Completeness)
  output$omniInsightsPanel <- shiny::renderUI({
    inc <- active_included_data()
    if (is.null(inc) || nrow(inc) == 0L) return(NULL)
    lang <- get_lang()

    py_clean <- suppressWarnings(as.integer(inc$PY))
    py_clean <- py_clean[!is.na(py_clean)]
    year_bars <- if (length(py_clean) > 0L) {
      ytab <- utils::tail(table(py_clean), 15L)
      max_y <- max(as.integer(ytab))
      sel_yr <- omni_preview_year_filter()
      lapply(names(ytab), function(yr) {
        cnt <- as.integer(ytab[[yr]])
        h_px <- max(8L, as.integer(round((cnt / max_y) * 110)))
        is_sel <- !is.null(sel_yr) && identical(as.character(sel_yr), yr)
        bar_col <- if (is_sel) "var(--warn-accent)" else "var(--dw-accent)"
        shiny::tags$button(
          type = "button",
          class = "bl-year-bar-btn",
          onclick = sprintf("Shiny.setInputValue('omniInsightsYearClick', '%s', {priority: 'event'})", yr),
          title = sprintf("%s: %d", yr, cnt),
          class = "bl-year-bar-col",
          shiny::tags$span(cnt, class = "bl-year-bar-lbl bl-year-bar-top"),
          shiny::tags$div(style = sprintf("width:100%%;max-width:28px;height:%dpx;background:%s;border-radius:4px 4px 0 0;", h_px, bar_col)),
          shiny::tags$span(substr(yr, 3, 4), class = "bl-year-bar-lbl bl-year-bar-bot")
        )
      })
    } else shiny::tags$span("N/A", class = "dw-mono-tag")

    src_bars <- if ("DB" %in% names(inc)) {
      stb <- sort(table(toupper(inc$DB)), decreasing = TRUE)
      tot <- nrow(inc)
      lapply(names(stb), function(s) {
        cnt <- as.integer(stb[[s]])
        pct <- round(100 * cnt / tot)
        shiny::div(
          class = "bl-bar-row-src",
          shiny::span(s, class = "bl-bar-label-trunc"),
          shiny::div(class = "bl-bar-track", shiny::div(style = sprintf("width:%d%%;height:100%%;background:var(--dw-accent);border-radius:999px;", pct))),
          shiny::span(sprintf("%d (%d%%)", cnt, pct), class = "bl-bar-stat")
        )
      })
    } else NULL

    pct_non_empty <- function(col) {
      if (!col %in% names(inc)) return(0L)
      vals <- trimws(as.character(inc[[col]]))
      ok <- !is.na(vals) & nzchar(vals) & toupper(vals) != "NA" & toupper(vals) != "N/A"
      round(100 * sum(ok) / nrow(inc))
    }
    comp_items <- list(
      list(label = "T\u00edtulo (TI)", pct = pct_non_empty("TI")),
      list(label = "Autores (AU)", pct = pct_non_empty("AU")),
      list(label = "Publica\u00e7\u00e3o (SO)", pct = pct_non_empty("SO")),
      list(label = "DOI (DI)", pct = pct_non_empty("DI")),
      list(label = "Resumo (AB)", pct = pct_non_empty("AB")),
      list(label = "Palavras-chave (DE)", pct = pct_non_empty("DE")),
      list(label = "Refer\u00eancias (CR)", pct = pct_non_empty("CR"))
    )
    comp_bars <- lapply(comp_items, function(ci) {
      bar_col <- if (ci$pct >= 80L) "var(--bl-success)" else if (ci$pct >= 40L) "var(--warn-accent)" else "var(--danger-accent)"
      shiny::div(
        class = "bl-bar-row-comp",
        shiny::span(ci$label, class = "bl-bar-label-body"),
        shiny::div(class = "bl-bar-track", shiny::div(style = sprintf("width:%d%%;height:100%%;background:%s;border-radius:999px;", ci$pct, bar_col))),
        shiny::span(sprintf("%d%%", ci$pct), class = "bl-bar-stat")
      )
    })

    clear_yr_btn <- if (!is.null(omni_preview_year_filter())) {
      shiny::actionButton(
        "omniClearYearFilterBtn",
        label = sprintf("Limpar (%s)", omni_preview_year_filter()),
        class = "btn-subtle",
        style = "height:1.7rem;font-size:0.74rem;padding:0 0.65rem;"
      )
    } else NULL

    shiny::div(
      class = "bl-insights-grid",
      shiny::div(
        class = "bl-insights-card bl-insights-card-wide",
        shiny::div(
          class = "bl-insights-head",
          shiny::span(bl_i18n("omni_insights_years", lang), `data-i18n` = "omni_insights_years", class = "bl-insights-title"),
          clear_yr_btn
        ),
        shiny::div(class = "bl-insights-chart-row", year_bars)
      ),
      shiny::div(
        class = "bl-insights-card",
        shiny::div(bl_i18n("omni_insights_sources", lang), `data-i18n` = "omni_insights_sources", class = "bl-insights-title bl-insights-title-mb"),
        src_bars
      ),
      shiny::div(
        class = "bl-insights-card",
        shiny::div(bl_i18n("omni_insights_completeness", lang), `data-i18n` = "omni_insights_completeness", class = "bl-insights-title bl-insights-title-mb"),
        comp_bars
      )
    )
  })
  tryCatch(shiny::outputOptions(output, "omniInsightsPanel", suspendWhenHidden = FALSE), error = function(e) NULL)

  shiny::observeEvent(input$omniInsightsYearClick, {
    yr <- as.character(input$omniInsightsYearClick)
    curr <- omni_preview_year_filter()
    omni_preview_year_filter(if (!is.null(curr) && identical(as.character(curr), yr)) NULL else yr)
    omni_preview_page(1L)
  })

  shiny::observeEvent(input$omniClearYearFilterBtn, {
    omni_preview_year_filter(NULL)
    omni_preview_page(1L)
  })

  invisible(NULL)
}
