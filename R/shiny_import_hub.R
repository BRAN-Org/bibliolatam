#' Unified Import & Merge Hub UI Component
#'
#' Consolidates offline file ingestion across all supported Ibero-American sources
#' (SPELL, SciELO CSV/JATS, BDTD, Oasisbr, Redalyc, Dialnet, TESEO, RData) into a
#' single auto-detecting multi-file upload, deduplication, screening, and export panel
#' styled with the BRAN editorial design system.
#'
#' @param lang Character. Interface language: `"en"`, `"pt"`, or `"es"`. Default is `"en"`.
#' @return A Shiny tag list (`shiny.tag.list`).
#' @keywords internal
#' @export
#' @examples
#' if (interactive()) {
#'   library(shiny)
#'   ui <- fluidPage(importHubUI())
#'   server <- function(input, output, session) {
#'     importHubServer(input, output, session)
#'   }
#'   shinyApp(ui, server)
#' }
importHubUI <- function(lang = "en") {
  shiny::tagList(
    shiny::div(
      id = "importHubPanel",
      shiny::span(class = "eyebrow-date", bl_i18n("hub_badge", lang), `data-i18n` = "hub_badge"),
      shiny::tags$h1(
        bl_i18n("hub_title", lang),
        `data-i18n` = "hub_title",
        class = "page-title"
      ),
      shiny::p(
        bl_i18n("hub_banner", lang),
        `data-i18n` = "hub_banner",
        class = "editorial-lead"
      ),

      shiny::div(
        class = "soft-block",
        shiny::fluidRow(
          shiny::column(
            width = 6,
            shiny::fileInput(
              "hubFiles",
              label = shiny::tags$span(bl_i18n("hub_files_label", lang), `data-i18n` = "hub_files_label"),
              multiple = TRUE,
              accept = c(".csv", ".tsv", ".txt", ".ris", ".bib", ".xml", ".zip", ".html", ".htm", ".RData", ".rds"),
              width = "100%"
            )
          ),
          shiny::column(
            width = 3,
            shiny::selectInput(
              "hubSourceType",
              label = shiny::tags$span(bl_i18n("hub_source_label", lang), `data-i18n` = "hub_source_label"),
              choices = c(
                "Auto-Detect (Recommended)" = "auto",
                "SPELL / ANPAD" = "spell",
                "Dialnet (RIS/Bib/CSV)" = "dialnet",
                "TESEO (CSV/HTML/RIS)" = "teseo",
                "Redalyc / AmeliCA" = "redalyc",
                "SciELO (CSV)" = "scielo",
                "SciELO (JATS XML/ZIP)" = "scielo_jats",
                "BDTD (CSV/TSV)" = "bdtd",
                "Oasisbr (CSV/TSV)" = "oasisbr",
                "RData / RDS" = "rdata"
              ),
              selected = "auto",
              width = "100%"
            )
          ),
          shiny::column(
            width = 3,
            shiny::div(
              style = "padding-top: 6px; font-size: 0.893rem;",
              shiny::checkboxInput(
                "hubDedup",
                shiny::tags$span(bl_i18n("hub_dedup", lang), `data-i18n` = "hub_dedup"),
                value = TRUE
              ),
              shiny::checkboxInput(
                "hubNormAuthors",
                shiny::tags$span(bl_i18n("hub_norm_au", lang), `data-i18n` = "hub_norm_au"),
                value = TRUE
              ),
              shiny::checkboxInput(
                "hubMergeActive",
                shiny::tags$span(bl_i18n("hub_merge_active", lang), `data-i18n` = "hub_merge_active"),
                value = FALSE
              )
            )
          )
        ),
        shiny::div(
          style = "display: flex; justify-content: flex-end; margin-top: 8px;",
          shiny::actionButton(
            "hubProcessBtn",
            label = shiny::tags$span(bl_i18n("hub_process_btn", lang), `data-i18n` = "hub_process_btn"),
            class = "btn-primary-clean"
          )
        )
      ),

      shiny::uiOutput("hubSummaryUI"),
      shiny::uiOutput("hubScreeningUI")
    )
  )
}

#' Unified Import & Merge Hub Server Logic
#'
#' Handles multi-file auto-detection, merging, pre-download screening/exclusion,
#' and export to CSV, `.RData`, RIS, and BibTeX.
#'
#' @param input Shiny input object.
#' @param output Shiny output object.
#' @param session Shiny session object.
#' @param values ReactiveValues global state (`M`, `Morig`). Default is `NULL`.
#' @param settings Optional reactiveValues container from `settingsServer()`. Default is `NULL`.
#' @return No return value, called for side effects.
#' @keywords internal
#' @export
#' @examples
#' if (interactive()) {
#'   library(shiny)
#'   ui <- fluidPage(importHubUI())
#'   server <- function(input, output, session) {
#'     importHubServer(input, output, session)
#'   }
#'   shinyApp(ui, server)
#' }
importHubServer <- function(input, output, session, values = NULL, settings = NULL) {
  hub_data <- shiny::reactiveVal(NULL)
  hub_summary <- shiny::reactiveVal(NULL)
  hub_excluded_ids <- shiny::reactiveVal(character(0L))
  hub_search_filter <- shiny::reactiveVal("")

  get_lang <- function() {
    if (!is.null(input$current_lang) && nzchar(input$current_lang)) tolower(input$current_lang) else "en"
  }

  ensure_ids <- function(df) {
    if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) return(df)
    if (!"_bl_id" %in% names(df)) {
      df$`_bl_id` <- paste0("hub_", seq_len(nrow(df)))
    }
    df
  }

  strip_ids <- function(df) {
    if (is.null(df) || !is.data.frame(df)) return(df)
    drop_c <- intersect(c("_bl_id", "_exclusion_reason"), names(df))
    if (length(drop_c) > 0L) df[, setdiff(names(df), drop_c), drop = FALSE] else df
  }

  hub_included <- shiny::reactive({
    df <- ensure_ids(hub_data())
    if (is.null(df) || nrow(df) == 0L) return(NULL)
    excl <- hub_excluded_ids()
    if (length(excl) > 0L) {
      df <- df[!df$`_bl_id` %in% excl, , drop = FALSE]
    }
    df
  })

  shiny::observeEvent(input$hubProcessBtn, {
    lang <- get_lang()
    files_df <- input$hubFiles
    if (is.null(files_df) || nrow(files_df) == 0L) {
      shiny::showNotification("Select one or more export files first.", type = "warning")
      return()
    }

    src_arg <- if (!is.null(input$hubSourceType) && nzchar(input$hubSourceType)) input$hubSourceType else "auto"
    dedup_arg <- isTRUE(input$hubDedup)
    norm_arg <- isTRUE(input$hubNormAuthors)

    res_df <- tryCatch(
      read_bibliolatam(
        files = files_df$datapath,
        source = src_arg,
        convert = TRUE,
        normalize_authors = norm_arg,
        deduplicate = dedup_arg
      ),
      error = function(e) {
        shiny::showNotification(paste("Import error:", e$message), type = "error")
        NULL
      }
    )

    if (is.null(res_df) || nrow(res_df) == 0L) return()

    imp_sum <- attr(res_df, "import_summary")
    if (!is.null(imp_sum) && is.data.frame(imp_sum$files) && nrow(imp_sum$files) == nrow(files_df)) {
      imp_sum$files$file <- files_df$name
    }

    if (isTRUE(input$hubMergeActive) && !is.null(values) && is.data.frame(values$M) && nrow(values$M) > 0L) {
      res_df <- merge_bibliolatam(values$M, res_df)
      if (!is.null(imp_sum)) {
        imp_sum$merged_with_active <- TRUE
        imp_sum$final_total <- nrow(res_df)
      }
    }

    res_df <- ensure_ids(res_df)
    hub_data(res_df)
    hub_summary(imp_sum)
    hub_excluded_ids(character(0L))
    hub_search_filter("")

    if (!is.null(values)) {
      values$M <- strip_ids(res_df)
    }

    shiny::showNotification(
      sprintf(bl_i18n("omni_success_loaded", lang), nrow(res_df)),
      type = "message",
      duration = 4
    )
  })

  shiny::observeEvent(input$hubSearchInput, {
    hub_search_filter(if (is.null(input$hubSearchInput)) "" else trimws(input$hubSearchInput))
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$hubToggleExcludeRow, {
    rid <- as.character(input$hubToggleExcludeRow)
    excl <- hub_excluded_ids()
    if (rid %in% excl) {
      hub_excluded_ids(setdiff(excl, rid))
    } else {
      hub_excluded_ids(c(excl, rid))
    }
    if (!is.null(values)) {
      inc <- hub_included()
      values$M <- if (!is.null(inc) && nrow(inc) > 0L) strip_ids(inc) else NULL
    }
  })

  output$hubSummaryUI <- shiny::renderUI({
    sm <- hub_summary()
    if (is.null(sm)) return(NULL)
    inc <- hub_included()
    n_inc <- if (!is.null(inc)) nrow(inc) else 0L
    n_excl <- length(hub_excluded_ids())

    file_pills <- if (is.data.frame(sm$files)) {
      lapply(seq_len(nrow(sm$files)), function(i) {
        shiny::tags$span(
          sprintf("%s \u00b7 %s (%d)", sm$files$file[i], toupper(sm$files$detected_source[i]), sm$files$records[i]),
          class = "bl-source-pill",
          style = "margin:2px 4px;"
        )
      })
    } else NULL

    shiny::div(
      class = "metrics-strip",
      style = "margin-top: 10px;",
      shiny::div(class = "metric-cell", shiny::span(class = "metric-label", "Raw Records"), shiny::span(class = "metric-number", sm$raw_total)),
      shiny::div(class = "metric-cell", shiny::span(class = "metric-label", "Deduplicated"), shiny::span(class = "metric-number", sm$duplicates_removed)),
      shiny::div(class = "metric-cell", shiny::span(class = "metric-label", "Included"), shiny::span(class = "metric-number", n_inc)),
      shiny::div(class = "metric-cell", shiny::span(class = "metric-label", "Files"), shiny::div(file_pills))
    )
  })

  output$hubScreeningUI <- shiny::renderUI({
    df <- ensure_ids(hub_data())
    if (is.null(df) || nrow(df) == 0L) return(NULL)
    lang <- get_lang()

    term <- hub_search_filter()
    if (nzchar(term)) {
      cols <- intersect(c("TI", "AU", "SO", "DI"), names(df))
      comb <- apply(df[, cols, drop = FALSE], 1, function(r) paste(r[!is.na(r)], collapse = " "))
      df <- df[grepl(term, comb, ignore.case = TRUE), , drop = FALSE]
    }

    excl <- hub_excluded_ids()
    slice_df <- utils::head(df, 40L)

    rows <- vapply(seq_len(nrow(slice_df)), function(i) {
      rid <- slice_df$`_bl_id`[i]
      is_ex <- rid %in% excl
      ti <- if ("TI" %in% names(slice_df) && !is.na(slice_df$TI[i])) bl_html_escape(slice_df$TI[i]) else "Untitled"
      au <- if ("AU" %in% names(slice_df) && !is.na(slice_df$AU[i])) bl_html_escape(slice_df$AU[i]) else ""
      so <- if ("SO" %in% names(slice_df) && !is.na(slice_df$SO[i])) bl_html_escape(slice_df$SO[i]) else ""
      py <- if ("PY" %in% names(slice_df) && !is.na(slice_df$PY[i])) bl_html_escape(slice_df$PY[i]) else ""
      db <- if ("DB" %in% names(slice_df) && !is.na(slice_df$DB[i])) bl_html_escape(toupper(slice_df$DB[i])) else ""
      btn_lbl <- if (is_ex) bl_i18n("omni_btn_restore_row", lang) else bl_i18n("omni_btn_exclude_row", lang)
      row_op <- if (is_ex) "opacity:0.45;" else ""
      sprintf(
        '<tr style="%s"><td style="font-family:var(--font-sans);font-size:0.75rem;font-weight:600;color:var(--text-muted);">%s</td><td style="font-family:var(--font-sans);font-variant-numeric:tabular-nums;text-align:center;">%s</td><td style="font-weight:500;">%s</td><td style="color:var(--text-muted);font-size:0.786rem;">%s</td><td style="color:var(--text-muted);font-size:0.786rem;">%s</td><td style="text-align:right;"><button type="button" class="btn-subtle" style="height:24px;font-size:0.75rem;padding:0 8px;" onclick="Shiny.setInputValue(\'hubToggleExcludeRow\',\'%s\',{priority:\'event\'})">%s</button></td></tr>',
        row_op, db, py, ti, au, so, bl_html_escape(rid), bl_html_escape(btn_lbl)
      )
    }, character(1L))

    inc <- hub_included()
    n_inc <- if (!is.null(inc)) nrow(inc) else 0L

    shiny::div(
      style = "margin-top: 12px; border: 1px solid var(--border); background: var(--card); border-radius: 10px; overflow: hidden;",
      shiny::div(
        style = "padding:8px 12px;border-bottom:1px solid var(--border);background:var(--surface-soft);display:flex;justify-content:space-between;align-items:center;flex-wrap:wrap;gap:10px;",
        shiny::tags$input(
          id = "hubSearchInput",
          type = "text",
          class = "form-control",
          placeholder = bl_i18n("preview_search_ph", lang),
          value = hub_search_filter(),
          onkeyup = "Shiny.setInputValue('hubSearchInput', this.value);",
          style = "width: 260px;"
        ),
        shiny::div(
          style = "display:flex;gap:6px;flex-wrap:wrap;",
          shiny::downloadButton("hubDownloadCSV", label = sprintf("%s (%d)", bl_i18n("download_csv", lang), n_inc), class = "btn-subtle"),
          shiny::downloadButton("hubDownloadRData", label = sprintf("%s (%d)", bl_i18n("export_rdata", lang), n_inc), class = "btn-primary-clean"),
          shiny::downloadButton("hubDownloadRIS", label = bl_i18n("export_ris_btn", lang), class = "btn-subtle"),
          shiny::downloadButton("hubDownloadBib", label = bl_i18n("export_bib_btn", lang), class = "btn-subtle")
        )
      ),
      shiny::HTML(paste0(
        '<table class="dw-grid-table"><thead><tr><th>Fonte</th><th style="text-align:center;">Ano</th><th>T\u00edtulo</th><th>Autores</th><th>Ve\u00edculo</th><th style="text-align:right;">A\u00e7\u00e3o</th></tr></thead><tbody>',
        paste(rows, collapse = ""),
        '</tbody></table>'
      ))
    )
  })

  output$hubDownloadCSV <- shiny::downloadHandler(
    filename = function() paste0("bibliolatam_import_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) {
      df <- strip_ids(hub_included())
      if (!is.null(df)) {
        sep_val <- if (!is.null(settings) && identical(settings$csv_sep, ";")) ";" else ","
        utils::write.table(df, file = file, sep = sep_val, row.names = FALSE, col.names = TRUE, qmethod = "double", na = "")
      }
    }
  )

  output$hubDownloadRData <- shiny::downloadHandler(
    filename = function() paste0("bibliolatam_import_", format(Sys.Date(), "%Y%m%d"), ".RData"),
    content = function(file) {
      df <- strip_ids(hub_included())
      if (!is.null(df) && nrow(df) > 0L) export_biblioshiny(df, file)
    }
  )

  output$hubDownloadRIS <- shiny::downloadHandler(
    filename = function() paste0("bibliolatam_import_", format(Sys.Date(), "%Y%m%d"), ".ris"),
    content = function(file) {
      df <- strip_ids(hub_included())
      if (!is.null(df) && nrow(df) > 0L) export_ris(df, file)
    }
  )

  output$hubDownloadBib <- shiny::downloadHandler(
    filename = function() paste0("bibliolatam_import_", format(Sys.Date(), "%Y%m%d"), ".bib"),
    content = function(file) {
      df <- strip_ids(hub_included())
      if (!is.null(df) && nrow(df) > 0L) export_bibtex(df, file)
    }
  )
}
