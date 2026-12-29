# ==============================================================================
# Omnisearch Server Submodule: Master Data Grid, Toolbar Filters & Pagination
# ==============================================================================

#' Omnisearch Server Submodule: Master Data Grid, Toolbar Filters & Pagination
#'
#' @param ctx Named list of shared Shiny inputs, outputs, session, reactive
#'   values, and helper closures created in `omnisearchServer()`.
#' @return Invisibly returns `NULL`.
#' @noRd
mod_omnisearch_table_server <- function(ctx) {
  input <- ctx$input
  output <- ctx$output
  omni_data <- ctx$omni_data
  omni_excluded_ids <- ctx$omni_excluded_ids
  omni_maybe_ids <- ctx$omni_maybe_ids
  omni_record_tags <- ctx$omni_record_tags
  omni_undo_stack <- ctx$omni_undo_stack
  omni_screening_view <- ctx$omni_screening_view
  omni_preview_page <- ctx$omni_preview_page
  omni_preview_source_filter <- ctx$omni_preview_source_filter
  omni_preview_page_size <- ctx$omni_preview_page_size
  omni_preview_search <- ctx$omni_preview_search
  omni_preview_sort <- ctx$omni_preview_sort
  omni_selected_row_id <- ctx$omni_selected_row_id
  get_lang <- ctx$get_lang
  active_included_data <- ctx$active_included_data
  active_maybe_data <- ctx$active_maybe_data
  active_excluded_data <- ctx$active_excluded_data
  preview_filtered_data <- ctx$preview_filtered_data

  shiny::observeEvent(input$omniScreeningView, {
    if (!is.null(input$omniScreeningView) && input$omniScreeningView %in% c("all", "included", "maybe", "excluded")) {
      omni_screening_view(input$omniScreeningView)
      omni_preview_page(1L)
    }
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$omniPreviewSourceFilter, {
    if (!is.null(input$omniPreviewSourceFilter)) {
      omni_preview_source_filter(input$omniPreviewSourceFilter)
      omni_preview_page(1L)
    }
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$omniPreviewSearchInput, {
    val <- input$omniPreviewSearchInput
    omni_preview_search(if (is.null(val)) "" else trimws(val))
    omni_preview_page(1L)
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$omniPreviewSort, {
    if (!is.null(input$omniPreviewSort)) {
      omni_preview_sort(input$omniPreviewSort)
      omni_preview_page(1L)
    }
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$omniPreviewPageSizeSelect, {
    val <- as.integer(input$omniPreviewPageSizeSelect)
    if (!is.na(val) && val > 0L) {
      omni_preview_page_size(val)
      omni_preview_page(1L)
    }
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$omniPreviewPrevBtn, {
    curr <- omni_preview_page()
    if (curr > 1L) omni_preview_page(curr - 1L)
  })

  shiny::observeEvent(input$omniPreviewNextBtn, {
    df_sub <- preview_filtered_data()
    total_items <- if (is.null(df_sub)) 0L else nrow(df_sub)
    page_size <- omni_preview_page_size()
    total_pages <- max(1L, ceiling(total_items / page_size))
    curr <- omni_preview_page()
    if (curr < total_pages) omni_preview_page(curr + 1L)
  })

  output$omniPreviewHeader <- shiny::renderUI({
    df <- omni_data()
    if (is.null(df) || nrow(df) == 0L) return(NULL)
    lang <- get_lang()

    n_inc <- nrow(active_included_data())
    n_may <- nrow(active_maybe_data())
    n_excl <- length(omni_excluded_ids())
    n_all <- n_inc + n_excl
    view_mode <- omni_screening_view()

    shiny::div(
      style = "padding:7px 12px;border-bottom:1px solid var(--border);background:var(--bl-canvas-bg);display:flex;justify-content:space-between;align-items:center;flex-wrap:wrap;gap:8px;",
      shiny::div(
        class = "dw-seg-group",
        shiny::tags$button(
          type = "button",
          class = if (view_mode == "included") "dw-seg-btn active" else "dw-seg-btn",
          onclick = "Shiny.setInputValue('omniScreeningView', 'included', {priority: 'event'})",
          sprintf(bl_i18n("omni_screen_included", lang), n_inc)
        ),
        shiny::tags$button(
          type = "button",
          class = if (view_mode == "maybe") "dw-seg-btn is-may-tab active" else "dw-seg-btn is-may-tab",
          onclick = "Shiny.setInputValue('omniScreeningView', 'maybe', {priority: 'event'})",
          sprintf("D\u00favida (%d)", n_may)
        ),
        shiny::tags$button(
          type = "button",
          class = if (view_mode == "excluded") "dw-seg-btn is-exc-tab active" else "dw-seg-btn is-exc-tab",
          onclick = "Shiny.setInputValue('omniScreeningView', 'excluded', {priority: 'event'})",
          sprintf(bl_i18n("omni_screen_excluded", lang), n_excl)
        ),
        shiny::tags$button(
          type = "button",
          class = if (view_mode == "all") "dw-seg-btn active" else "dw-seg-btn",
          onclick = "Shiny.setInputValue('omniScreeningView', 'all', {priority: 'event'})",
          sprintf("Todos (%d)", n_all)
        )
      )
    )
  })

  output$omniPreviewControls <- shiny::renderUI({
    df <- omni_data()
    if (is.null(df) || nrow(df) == 0L) return(NULL)
    lang <- get_lang()

    base_view <- if (identical(omni_screening_view(), "excluded")) active_excluded_data() else active_included_data()
    src_choices <- c("all")
    names(src_choices) <- paste0(bl_i18n("preview_filter_all_sources", lang), " (", nrow(base_view), ")")

    if (!is.null(base_view) && nrow(base_view) > 0L && "DB" %in% names(base_view)) {
      db_tab <- table(base_view$DB)
      for (s in sort(names(db_tab))) {
        src_choices[[paste0(toupper(s), " (", as.integer(db_tab[[s]]), ")")]] <- s
      }
    }

    sort_choices <- stats::setNames(
      c("default", "year_desc", "year_asc", "tc_desc", "title_asc"),
      c(
        bl_i18n("omni_sort_default", lang),
        bl_i18n("omni_sort_year_desc", lang),
        bl_i18n("omni_sort_year_asc", lang),
        bl_i18n("omni_sort_tc_desc", lang),
        bl_i18n("omni_sort_title_asc", lang)
      )
    )

    can_undo <- length(omni_undo_stack()) > 0L
    in_trash <- identical(omni_screening_view(), "excluded")

    shiny::div(
      class = "omni-toolbar",
      style = "padding:5px 10px;border-bottom:1px solid var(--border);background:var(--card);display:flex;flex-wrap:wrap;justify-content:space-between;align-items:center;gap:6px;",
      shiny::div(
        style = "display:flex;align-items:center;gap:6px;flex-wrap:wrap;",
        shiny::div(style = "margin:0;", shiny::selectInput("omniPreviewSourceFilter", label = NULL, choices = src_choices, selected = omni_preview_source_filter(), selectize = FALSE, width = "12.4rem")),
        shiny::tags$input(
          id = "omniPreviewSearchInput",
          type = "text",
          class = "form-control",
          placeholder = bl_i18n("preview_search_ph", lang),
          value = omni_preview_search(),
          onkeyup = "Shiny.setInputValue('omniPreviewSearchInput', this.value);",
          style = "width:12.8rem;"
        ),
        shiny::div(style = "margin:0;", shiny::selectInput("omniPreviewSort", label = NULL, choices = sort_choices, selected = omni_preview_sort(), selectize = FALSE, width = "12rem")),
        if (!in_trash) {
          shiny::actionButton("omniBulkExcludeBtn", label = bl_i18n("omni_btn_bulk_exclude", lang), class = "btn-subtle")
        } else {
          shiny::actionButton("omniRestoreAllBtn", label = bl_i18n("omni_btn_restore_all", lang), class = "btn-subtle")
        },
        if (can_undo) shiny::actionButton("omniUndoExcludeBtn", label = bl_i18n("omni_btn_undo", lang), class = "btn-subtle") else NULL
      ),
      shiny::div(
        style = "display:flex;align-items:center;gap:5px;",
        shiny::div(style = "margin:0;", shiny::selectInput("omniPreviewPageSizeSelect", label = NULL, choices = c("10" = 10, "20" = 20, "50" = 50, "100" = 100, "200" = 200, "5" = 5), selected = omni_preview_page_size(), selectize = FALSE, width = "4.9rem")),
        shiny::actionButton("omniPreviewPrevBtn", label = bl_icon("chevron-left", 14), class = "btn-subtle bl-icon-btn", title = bl_i18n("preview_btn_prev", lang)),
        shiny::uiOutput("omniPreviewPageInfoText", inline = TRUE),
        shiny::actionButton("omniPreviewNextBtn", label = bl_icon("chevron-right", 14), class = "btn-subtle bl-icon-btn", title = bl_i18n("preview_btn_next", lang))
      )
    )
  })

  output$omniPreviewPageInfoText <- shiny::renderUI({
    df_sub <- preview_filtered_data()
    total_items <- if (is.null(df_sub)) 0L else nrow(df_sub)
    page_size <- omni_preview_page_size()
    total_pages <- max(1L, ceiling(total_items / page_size))
    curr_page <- min(omni_preview_page(), total_pages)
    lang <- get_lang()

    shiny::tags$span(
      sprintf(bl_i18n("preview_page_label", lang), curr_page, total_pages, total_items),
      style = "font-family:var(--font-sans);font-size:0.80rem;font-weight:500;font-variant-numeric:tabular-nums;color:var(--text-muted);margin:0 6px;"
    )
  })

  # Excel / Apple Numbers 1px Cell-Bordered Spreadsheet Grid with Lucide SVG Icons
  output$omniPreviewTable <- shiny::renderUI({
    raw_df <- omni_data()
    if (is.null(raw_df) || nrow(raw_df) == 0L) return(NULL)
    lang <- get_lang()

    df_sub <- preview_filtered_data()
    if (is.null(df_sub) || nrow(df_sub) == 0L) {
      return(
        shiny::div(
          style = "padding:28px 16px;text-align:center;color:var(--text-muted);border-bottom:1px solid var(--border);",
          bl_i18n("preview_no_match", lang)
        )
      )
    }

    page_size <- omni_preview_page_size()
    total_items <- nrow(df_sub)
    total_pages <- max(1L, ceiling(total_items / page_size))
    curr_page <- min(omni_preview_page(), total_pages)

    start_idx <- (curr_page - 1L) * page_size + 1L
    end_idx <- min(curr_page * page_size, total_items)
    slice_df <- df_sub[start_idx:end_idx, , drop = FALSE]

    in_trash <- identical(omni_screening_view(), "excluded")
    sel_id <- omni_selected_row_id()
    excl_set <- omni_excluded_ids()
    may_set <- omni_maybe_ids()
    tags_map <- omni_record_tags()

    ico_ok <- bl_icon_svg("status-inc", 15)
    ico_none <- bl_icon_svg("status-missing", 15)
    ico_trash <- bl_icon_svg("trash", 13)
    ico_restore <- bl_icon_svg("rotate-ccw", 13)

    rows_html <- vapply(seq_len(nrow(slice_df)), function(i) {
      rid <- slice_df$`_bl_id`[i]
      row_num <- start_idx + i - 1L
      ti <- if ("TI" %in% names(slice_df) && !is.na(slice_df$TI[i])) bl_html_escape(slice_df$TI[i]) else "Sem t\u00edtulo"
      au <- if ("AU" %in% names(slice_df) && !is.na(slice_df$AU[i])) bl_html_escape(slice_df$AU[i]) else ""
      so <- if ("SO" %in% names(slice_df) && !is.na(slice_df$SO[i])) bl_html_escape(slice_df$SO[i]) else ""
      py <- if ("PY" %in% names(slice_df) && !is.na(slice_df$PY[i])) bl_html_escape(slice_df$PY[i]) else ""
      db <- if ("DB" %in% names(slice_df) && !is.na(slice_df$DB[i])) toupper(bl_html_escape(slice_df$DB[i])) else ""
      tc_num <- if ("TC" %in% names(slice_df) && !is.na(slice_df$TC[i])) suppressWarnings(as.numeric(slice_df$TC[i])) else 0
      if (is.na(tc_num)) tc_num <- 0

      has_doi <- "DI" %in% names(slice_df) && !is.na(slice_df$DI[i]) && nzchar(trimws(slice_df$DI[i])) && toupper(trimws(slice_df$DI[i])) != "N/A"
      has_cr <- "CR" %in% names(slice_df) && !is.na(slice_df$CR[i]) && nzchar(trimws(slice_df$CR[i]))

      is_row_exc <- rid %in% excl_set
      is_row_may <- !is_row_exc && (rid %in% may_set)
      row_state_cls <- if (is_row_exc) "bl-row-exc" else if (is_row_may) "bl-row-may" else ""
      sel_cls <- if (!is.null(sel_id) && identical(rid, sel_id)) "is-selected" else ""
      tr_cls <- trimws(paste(row_state_cls, sel_cls))

      row_act_ico <- if (is_row_exc || in_trash) ico_restore else ico_trash
      row_act_cls <- if (is_row_exc || in_trash) "bl-grid-act-btn is-restore" else "bl-grid-act-btn"
      row_act_lbl <- if (is_row_exc || in_trash) bl_i18n("omni_btn_restore_row", lang) else bl_i18n("omni_btn_exclude_row", lang)

      tag_val <- if (!is.null(tags_map[[rid]]) && nzchar(tags_map[[rid]])) {
        sprintf(' <span class="dw-mono-tag" style="color:var(--dw-accent);">[%s]</span>', bl_html_escape(tags_map[[rid]]))
      } else ""

      sprintf(
        paste0(
          '<tr class="%s" data-rid="%s" onclick="Shiny.setInputValue(\'omniSelectRow\',\'%s\',{priority:\'event\'})">',
          '<td class="bl-cell-num">%d</td>',
          '<td title="%s"><span class="bl-src-tag">%s</span></td>',
          '<td class="bl-cell-right">%s</td>',
          '<td class="bl-cell-ti" title="%s">%s%s</td>',
          '<td class="bl-cell-muted" title="%s">%s</td>',
          '<td class="bl-cell-muted" title="%s">%s</td>',
          '<td class="bl-cell-center" title="%s">%s</td>',
          '<td class="bl-cell-center" title="%s">%s</td>',
          '<td class="bl-cell-right">%d</td>',
          '<td class="bl-cell-center" onclick="event.stopPropagation();">',
          '<button type="button" class="%s" title="%s" aria-label="%s" onclick="Shiny.setInputValue(\'omniToggleExcludeRow\',\'%s\',{priority:\'event\'})">%s</button>',
          '</td>',
          '</tr>'
        ),
        tr_cls, bl_html_escape(rid), bl_html_escape(rid),
        row_num,
        db, db,
        py,
        ti, ti, tag_val,
        au, au,
        so, so,
        if (has_doi) "DOI presente" else "Sem DOI", if (has_doi) ico_ok else ico_none,
        if (has_cr) "Refer\u00eancias citadas presentes" else "Sem refer\u00eancias citadas", if (has_cr) ico_ok else ico_none,
        as.integer(tc_num),
        row_act_cls, bl_html_escape(row_act_lbl), bl_html_escape(row_act_lbl), bl_html_escape(rid), row_act_ico
      )
    }, character(1L))

    shiny::HTML(paste0(
      '<table class="dw-grid-table dw-corpus-table"><colgroup>',
      '<col style="width:2.6rem;">',
      '<col style="width:5.4rem;">',
      '<col style="width:3.4rem;">',
      '<col style="width:38%;">',
      '<col style="width:22%;">',
      '<col style="width:18%;">',
      '<col style="width:2.6rem;">',
      '<col style="width:2.6rem;">',
      '<col style="width:3.2rem;">',
      '<col style="width:2.7rem;">',
      '</colgroup><thead><tr>',
      '<th class="bl-col-num">#</th>',
      '<th>Fonte</th>',
      '<th style="text-align:right;">Ano</th>',
      '<th>T\u00edtulo</th>',
      '<th>Autores</th>',
      '<th>Publica\u00e7\u00e3o</th>',
      '<th style="text-align:center;" title="DOI">DOI</th>',
      '<th style="text-align:center;" title="Refer\u00eancias">Refs</th>',
      '<th style="text-align:right;" title="Cita\u00e7\u00f5es">Cita\u00e7\u00f5es</th>',
      '<th style="text-align:center;" title="Triagem"> </th>',
      '</tr></thead><tbody>',
      paste(rows_html, collapse = ""),
      '</tbody></table>'
    ))
  })

  invisible(NULL)
}
