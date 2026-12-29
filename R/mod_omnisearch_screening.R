# ==============================================================================
# Omnisearch Server Submodule: PRISMA 3-State Screening & Side Inspector
# ==============================================================================

#' Omnisearch Server Submodule: PRISMA 3-State Screening & Side Inspector
#'
#' @param ctx Named list of shared Shiny inputs, outputs, session, reactive
#'   values, and helper closures created in `omnisearchServer()`.
#' @return Invisibly returns `NULL`.
#' @noRd
mod_omnisearch_screening_server <- function(ctx) {
  input <- ctx$input
  output <- ctx$output
  session <- ctx$session
  omni_data <- ctx$omni_data
  omni_excluded_ids <- ctx$omni_excluded_ids
  omni_maybe_ids <- ctx$omni_maybe_ids
  omni_exclusion_reasons <- ctx$omni_exclusion_reasons
  omni_record_tags <- ctx$omni_record_tags
  omni_undo_stack <- ctx$omni_undo_stack
  omni_screening_view <- ctx$omni_screening_view
  omni_preview_page <- ctx$omni_preview_page
  omni_last_inspected_id <- ctx$omni_last_inspected_id
  omni_selected_row_id <- ctx$omni_selected_row_id
  get_lang <- ctx$get_lang
  ensure_bl_ids <- ctx$ensure_bl_ids
  preview_filtered_data <- ctx$preview_filtered_data
  sync_active_to_values <- ctx$sync_active_to_values
  persist_current_session <- ctx$persist_current_session

  push_undo_snapshot <- function() {
    stk <- omni_undo_stack()
    stk[[length(stk) + 1L]] <- list(
      excl = omni_excluded_ids(),
      maybe = omni_maybe_ids(),
      reasons = omni_exclusion_reasons()
    )
    if (length(stk) > 25L) stk <- stk[-1L]
    omni_undo_stack(stk)
  }

  set_record_status <- function(rec_id, status = c("INC", "MAY", "EXC"), reason = "manual_screening") {
    status <- match.arg(status)
    if (is.null(rec_id) || !nzchar(rec_id)) return()
    push_undo_snapshot()

    excl <- omni_excluded_ids()
    may <- omni_maybe_ids()
    reasons <- omni_exclusion_reasons()

    if (status == "INC") {
      omni_excluded_ids(setdiff(excl, rec_id))
      omni_maybe_ids(setdiff(may, rec_id))
      reasons[[rec_id]] <- NULL
    } else if (status == "MAY") {
      omni_excluded_ids(setdiff(excl, rec_id))
      omni_maybe_ids(unique(c(may, rec_id)))
      reasons[[rec_id]] <- NULL
    } else {
      omni_maybe_ids(setdiff(may, rec_id))
      omni_excluded_ids(unique(c(excl, rec_id)))
      reasons[[rec_id]] <- if (nzchar(reason)) reason else "out_of_scope"
    }
    omni_exclusion_reasons(reasons)
    sync_active_to_values()
    persist_current_session(create_new = FALSE)
  }

  toggle_exclude_record <- function(rec_id, reason = "manual_screening") {
    lang <- get_lang()
    if (is.null(rec_id) || !nzchar(rec_id)) return()
    if (rec_id %in% omni_excluded_ids()) {
      set_record_status(rec_id, "INC")
      shiny::showNotification(bl_i18n("omni_msg_restored_one", lang), type = "message", duration = 2)
    } else {
      set_record_status(rec_id, "EXC", reason = reason)
      shiny::showNotification(bl_i18n("omni_msg_excluded_one", lang), type = "message", duration = 2)
    }
  }

  shiny::observeEvent(input$omniToggleExcludeRow, {
    toggle_exclude_record(as.character(input$omniToggleExcludeRow))
  })

  shiny::observeEvent(input$omniSelectRow, {
    rid <- as.character(input$omniSelectRow)
    omni_selected_row_id(rid)
    tags_map <- omni_record_tags()
    reasons_map <- omni_exclusion_reasons()
    cur_tag <- if (!is.null(tags_map[[rid]])) tags_map[[rid]] else ""
    cur_rsn <- if (!is.null(reasons_map[[rid]])) reasons_map[[rid]] else ""
    shiny::updateSelectInput(session, "omniSideReason", selected = cur_rsn)
    session$sendInputMessage("omniSideTag", list(value = cur_tag))
  })

  shiny::observeEvent(input$omniSideIncludeBtn, {
    rid <- omni_selected_row_id()
    if (!is.null(rid)) set_record_status(rid, "INC")
  })

  shiny::observeEvent(input$omniSideMaybeBtn, {
    rid <- omni_selected_row_id()
    if (!is.null(rid)) set_record_status(rid, "MAY")
  })

  shiny::observeEvent(input$omniSideExcludeBtn, {
    rid <- omni_selected_row_id()
    rsn <- if (!is.null(input$omniSideReason) && nzchar(input$omniSideReason)) input$omniSideReason else "out_of_scope"
    if (!is.null(rid)) set_record_status(rid, "EXC", reason = rsn)
  })

  shiny::observeEvent(input$omniSideReason, {
    rid <- omni_selected_row_id()
    if (!is.null(rid) && rid %in% omni_excluded_ids() && !is.null(input$omniSideReason) && nzchar(input$omniSideReason)) {
      reasons <- omni_exclusion_reasons()
      reasons[[rid]] <- input$omniSideReason
      omni_exclusion_reasons(reasons)
      persist_current_session(create_new = FALSE)
    }
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$omniSideTagCommit, {
    rid <- omni_selected_row_id()
    if (!is.null(rid)) {
      tmap <- omni_record_tags()
      tmap[[rid]] <- trimws(as.character(input$omniSideTagCommit))
      omni_record_tags(tmap)
      persist_current_session(create_new = FALSE)
    }
  })

  shiny::observeEvent(input$omniBulkExcludeBtn, {
    lang <- get_lang()
    if (identical(omni_screening_view(), "excluded")) return()
    df_sub <- preview_filtered_data()
    if (is.null(df_sub) || nrow(df_sub) == 0L) return()

    ids_to_drop <- df_sub$`_bl_id`
    push_undo_snapshot()

    excl <- omni_excluded_ids()
    reasons <- omni_exclusion_reasons()
    new_excl <- unique(c(excl, ids_to_drop))
    for (id in ids_to_drop) reasons[[id]] <- "bulk_filter_exclusion"
    omni_excluded_ids(new_excl)
    omni_maybe_ids(setdiff(omni_maybe_ids(), ids_to_drop))
    omni_exclusion_reasons(reasons)
    omni_preview_page(1L)
    sync_active_to_values()
    persist_current_session(create_new = FALSE)

    shiny::showNotification(
      sprintf(bl_i18n("omni_msg_bulk_excluded", lang), length(ids_to_drop)),
      type = "message",
      duration = 3
    )
  })

  shiny::observeEvent(input$omniUndoExcludeBtn, {
    lang <- get_lang()
    stk <- omni_undo_stack()
    if (length(stk) == 0L) return()
    prev <- stk[[length(stk)]]
    omni_undo_stack(stk[-length(stk)])
    omni_excluded_ids(prev$excl)
    if (!is.null(prev$maybe)) omni_maybe_ids(prev$maybe)
    omni_exclusion_reasons(prev$reasons)
    sync_active_to_values()
    persist_current_session(create_new = FALSE)
    shiny::showNotification(bl_i18n("omni_msg_undone", lang), type = "message", duration = 2)
  })

  shiny::observeEvent(input$omniRestoreAllBtn, {
    lang <- get_lang()
    excl <- omni_excluded_ids()
    if (length(excl) == 0L) return()
    push_undo_snapshot()

    omni_excluded_ids(character(0L))
    omni_exclusion_reasons(list())
    omni_screening_view("included")
    omni_preview_page(1L)
    sync_active_to_values()
    persist_current_session(create_new = FALSE)
    shiny::showNotification(bl_i18n("omni_msg_restored_all", lang), type = "message", duration = 3)
  })

  # Fixed Right-Pane Bibliographic Record Sheet
  output$omniSideInspectorUI <- shiny::renderUI({
    df <- ensure_bl_ids(omni_data())
    if (is.null(df) || nrow(df) == 0L) {
      tryCatch(session$sendCustomMessage("blSyncSideDecision", "none"), error = function(e) NULL)
      return(
        shiny::div(
          style = "color:var(--text-muted);font-size:0.86rem;line-height:1.55;",
          shiny::div(class = "dw-sec-head", shiny::h4("Detalhes", class = "dw-sec-title")),
          "Busque ou importe registros para ler o resumo, ver palavras-chave e fazer a triagem ([I], [M], [E])."
        )
      )
    }

    sel_id <- omni_selected_row_id()
    if (is.null(sel_id) || !sel_id %in% df$`_bl_id`) {
      sel_id <- df$`_bl_id`[1L]
    }
    row_df <- df[df$`_bl_id` == sel_id, , drop = FALSE]
    if (nrow(row_df) == 0L) return(NULL)

    pos_terms <- c(bl_split_term_list(input$omniQuery), bl_split_term_list(input$omniSynonyms), bl_split_term_list(input$omniBlock2And))
    neg_terms <- bl_split_term_list(input$omniExcludeTerms)

    st_key <- if (sel_id %in% omni_excluded_ids()) "exc" else if (sel_id %in% omni_maybe_ids()) "may" else "inc"
    tryCatch(session$sendCustomMessage("blSyncSideDecision", st_key), error = function(e) NULL)

    tmap <- omni_record_tags()
    cur_tag <- if (!is.null(tmap[[sel_id]]) && nzchar(tmap[[sel_id]])) tmap[[sel_id]] else ""

    bl_render_side_inspector(
      row_df = row_df,
      sel_id = sel_id,
      st_key = st_key,
      cur_tag = cur_tag,
      pos_terms = pos_terms,
      neg_terms = neg_terms,
      ascii_kw = isTRUE(input$omniAsciiKeywords)
    )
  })

  # Modal fallback & expanded reading view (preserves omniInspectRow contract in test-shiny_omnisearch.R)
  shiny::observeEvent(input$omniInspectRow, {
    rec_id <- as.character(input$omniInspectRow)
    omni_selected_row_id(rec_id)
    df <- ensure_bl_ids(omni_data())
    if (is.null(df) || nrow(df) == 0L) return()
    row_df <- df[df$`_bl_id` == rec_id, , drop = FALSE]
    if (nrow(row_df) == 0L) return()

    omni_last_inspected_id(rec_id)
    lang <- get_lang()
    is_excl <- rec_id %in% omni_excluded_ids()
    get_val <- function(col) {
      if (!col %in% names(row_df)) return("N/A")
      v <- as.character(row_df[[col]][1L])
      if (is.na(v) || !nzchar(trimws(v))) "N/A" else trimws(v)
    }

    pos_terms <- c(bl_split_term_list(input$omniQuery), bl_split_term_list(input$omniSynonyms), bl_split_term_list(input$omniBlock2And))
    neg_terms <- bl_split_term_list(input$omniExcludeTerms)
    ti_m <- get_val("TI")
    ab_m <- get_val("AB")
    di_m <- get_val("DI")
    ut_m <- get_val("UT")
    de_m <- get_val("DE")

    kw_m <- if (de_m != "N/A") {
      items <- trimws(unlist(strsplit(de_m, "\\s*;\\s*")))
      items[nzchar(items)]
    } else character(0L)

    reason_choices <- stats::setNames(
      c("out_of_scope", "ineligible_type", "residual_duplicate", "other"),
      c(bl_i18n("omni_reason_scope", lang), bl_i18n("omni_reason_type", lang), bl_i18n("omni_reason_dup", lang), bl_i18n("omni_reason_other", lang))
    )

    shiny::showModal(shiny::modalDialog(
      title = bl_i18n("omni_modal_inspect_title", lang),
      size = "l",
      easyClose = TRUE,
      shiny::tags$h4(shiny::HTML(bl_highlight_html(ti_m, pos_terms, neg_terms)), style = "font-size:1.15rem;font-weight:600;line-height:1.4;margin-top:0;color:var(--text-primary);"),
      shiny::p(style = "font-size:0.88rem;color:var(--text-muted);margin-bottom:10px;", paste(get_val("AU"), "|", get_val("SO"), "|", get_val("PY"))),
      shiny::div(
        style = "display:flex;flex-wrap:wrap;gap:10px;margin-bottom:12px;font-family:var(--font-sans);font-size:0.82rem;font-weight:500;",
        if (di_m != "N/A") shiny::tags$a(href = paste0("https://doi.org/", di_m), target = "_blank", style = "color:var(--dw-accent);", paste0("DOI: ", di_m, " \u2197")) else NULL,
        if (grepl("^https?://", ut_m, ignore.case = TRUE)) shiny::tags$a(href = ut_m, target = "_blank", style = "color:var(--dw-accent);", "Texto completo / Reposit\u00f3rio \u2197") else NULL
      ),
      shiny::div(class = "dw-insp-abstract", style = "font-size:1.02rem;line-height:1.72;padding:1rem;margin-bottom:12px;", shiny::HTML(bl_highlight_html(ab_m, pos_terms, neg_terms))),
      if (length(kw_m) > 0L) {
        shiny::div(class = "dw-kw-wrap", style = "margin-bottom:12px;", lapply(kw_m, function(kw) shiny::span(class = "dw-kw-chip", kw)))
      } else NULL,
      shiny::selectInput("omniModalExcludeReason", bl_i18n("omni_reason_label", lang), choices = reason_choices),
      footer = shiny::tagList(
        shiny::actionButton("omniModalToggleExcludeBtn", label = if (is_excl) bl_i18n("omni_btn_restore_row", lang) else bl_i18n("omni_btn_exclude_row", lang), class = "btn-primary-clean"),
        shiny::modalButton("Fechar")
      )
    ))
  })

  shiny::observeEvent(input$omniModalToggleExcludeBtn, {
    rec_id <- omni_last_inspected_id()
    reason <- if (!is.null(input$omniModalExcludeReason)) input$omniModalExcludeReason else "out_of_scope"
    toggle_exclude_record(rec_id, reason = reason)
    shiny::removeModal()
  })

  invisible(NULL)
}
