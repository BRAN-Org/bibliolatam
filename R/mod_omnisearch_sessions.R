# ==============================================================================
# Omnisearch Server Submodule: Scope Presets, Session History & Project I/O
# ==============================================================================

#' Omnisearch Server Submodule: Scope Presets, Session History & Project I/O
#'
#' @param ctx Named list of shared Shiny inputs, outputs, session, reactive
#'   values, and helper closures created in `omnisearchServer()`.
#' @return Invisibly returns `NULL`.
#' @noRd
mod_omnisearch_sessions_server <- function(ctx) {
  input <- ctx$input
  output <- ctx$output
  session <- ctx$session
  omni_data <- ctx$omni_data
  omni_stats <- ctx$omni_stats
  omni_audit <- ctx$omni_audit
  omni_excluded_ids <- ctx$omni_excluded_ids
  omni_maybe_ids <- ctx$omni_maybe_ids
  omni_exclusion_reasons <- ctx$omni_exclusion_reasons
  omni_record_tags <- ctx$omni_record_tags
  omni_dismissed_pairs <- ctx$omni_dismissed_pairs
  omni_undo_stack <- ctx$omni_undo_stack
  omni_selected_row_id <- ctx$omni_selected_row_id
  omni_active_session_id <- ctx$omni_active_session_id
  omni_active_session_num <- ctx$omni_active_session_num
  omni_sessions_version <- ctx$omni_sessions_version
  omni_scope_preset <- ctx$omni_scope_preset
  build_current_snapshot <- ctx$build_current_snapshot
  persist_current_session <- ctx$persist_current_session
  restore_project_snapshot <- ctx$restore_project_snapshot
  sync_active_to_values <- ctx$sync_active_to_values

  # Scope presets (Tudo | So Artigos | Teses & Diss.)
  shiny::observeEvent(input$omniScopePreset, {
    sc <- as.character(input$omniScopePreset)
    if (!sc %in% c("all", "articles", "theses")) return()
    omni_scope_preset(sc)
    if (identical(sc, "all")) {
      shiny::updateCheckboxGroupInput(session, "omniSources", selected = c("scielo", "bdtd", "oasisbr", "lareferencia"))
      shiny::updateCheckboxGroupInput(session, "omniDocTypeFilter", selected = character(0L))
    } else if (identical(sc, "articles")) {
      shiny::updateCheckboxGroupInput(session, "omniSources", selected = c("scielo", "spell", "dialnet"))
      shiny::updateCheckboxGroupInput(session, "omniDocTypeFilter", selected = "ARTICLE")
      shiny::updateSelectInput(session, "omniDialnetType", selected = "article")
    } else if (identical(sc, "theses")) {
      shiny::updateCheckboxGroupInput(session, "omniSources", selected = c("bdtd", "teseo", "oasisbr"))
      shiny::updateCheckboxGroupInput(session, "omniDocTypeFilter", selected = c("THESIS", "DISSERTATION"))
    }
  }, ignoreInit = TRUE)

  # History badge sync + list UI
  shiny::observe({
    omni_sessions_version()
    n_ses <- length(bl_session_list())
    tryCatch(session$sendCustomMessage("blUpdateHistoryBadge", n_ses), error = function(e) NULL)
  })

  output$omniHistoryListUI <- shiny::renderUI({
    omni_sessions_version()
    sessions <- bl_session_list()
    if (length(sessions) == 0L) {
      return(shiny::div(
        style = "font-size:0.76rem;color:var(--text-muted);padding:4px 2px;",
        "Nenhuma sess\u00e3o salva ainda. Cada busca e triagem PRISMA \u00e9 gravada automaticamente."
      ))
    }
    act_id <- omni_active_session_id()
    items <- lapply(sessions, function(m) {
      is_act <- !is.null(act_id) && identical(act_id, m$session_id)
      num_lbl <- if (!is.null(m$number) && !is.na(m$number)) paste0("#", m$number) else "#"
      ts_lbl <- if (!is.null(m$updated_at) && inherits(m$updated_at, "POSIXt")) format(m$updated_at, "%d/%m %H:%M") else ""
      exc_txt <- if (!is.null(m$excluded_count) && m$excluded_count > 0L) sprintf(" \u00b7 -%d exc", m$excluded_count) else ""
      meta_txt <- sprintf("%d reg.%s \u00b7 %s", m$total_records, exc_txt, ts_lbl)
      sid_esc <- gsub("'", "\\\\'", m$session_id, fixed = TRUE)
      shiny::div(
        class = if (is_act) "dw-hist-item is-active" else "dw-hist-item",
        onclick = sprintf("if(window.Shiny) Shiny.setInputValue('omniLoadSessionId','%s',{priority:'event'});", sid_esc),
        shiny::div(
          class = "dw-hist-main",
          shiny::div(class = "dw-hist-title", title = m$label, sprintf("%s %s", num_lbl, m$label)),
          shiny::div(class = "dw-hist-meta", meta_txt)
        ),
        shiny::tags$button(
          type = "button",
          class = "dw-hist-del-btn",
          title = "Remover sess\u00e3o do hist\u00f3rico",
          onclick = sprintf("event.stopPropagation(); if(window.Shiny) Shiny.setInputValue('omniDeleteSessionId','%s',{priority:'event'});", sid_esc),
          "\u00d7"
        )
      )
    })
    shiny::tagList(items)
  })

  shiny::observeEvent(input$omniLoadSessionId, {
    sid <- as.character(input$omniLoadSessionId)
    proj <- bl_session_load(sid)
    if (is.null(proj)) {
      shiny::showNotification("Sess\u00e3o n\u00e3o encontrada ou corrompida.", type = "warning")
      return()
    }
    restore_project_snapshot(proj)
    shiny::showNotification(sprintf("Sess\u00e3o #%s restaurada (%d registros).", ifelse(is.na(proj$number), "?", proj$number), ifelse(is.data.frame(proj$corpus$data), nrow(proj$corpus$data), 0L)), type = "message", duration = 3)
  })

  shiny::observeEvent(input$omniDeleteSessionId, {
    sid <- as.character(input$omniDeleteSessionId)
    ok <- bl_session_delete(sid)
    if (isTRUE(ok)) {
      if (identical(omni_active_session_id(), sid)) {
        omni_active_session_id(NULL)
        omni_active_session_num(NA_integer_)
      }
      omni_sessions_version(omni_sessions_version() + 1L)
    }
  })

  output$omniDownloadProject <- shiny::downloadHandler(
    filename = function() paste0("bibliolatam_project_", format(Sys.Date(), "%Y%m%d"), ".rds"),
    content = function(file) {
      snap <- build_current_snapshot(
        session_id = omni_active_session_id(),
        number = omni_active_session_num()
      )
      saveRDS(snap, file = file, compress = "gzip")
    }
  )

  shiny::observeEvent(input$omniProjectUpload, {
    finfo <- input$omniProjectUpload
    if (is.null(finfo) || nrow(finfo) == 0L) return()
    obj <- tryCatch(readRDS(finfo$datapath[1L]), error = function(e) NULL)
    proj <- bl_project_validate(obj)
    if (is.null(proj)) {
      shiny::showNotification("Arquivo .rds inv\u00e1lido para projeto bibliolatam.", type = "error")
      return()
    }
    restore_project_snapshot(proj)
    saved <- persist_current_session(create_new = TRUE, label = proj$label)
    n_rec <- if (is.data.frame(proj$corpus$data)) nrow(proj$corpus$data) else 0L
    shiny::showNotification(sprintf("Projeto importado (%d registros%s).", n_rec, if (!is.null(saved)) sprintf(", salvo como #%d", saved$number) else ""), type = "message", duration = 3)
  })

  shiny::observeEvent(input$omniQuickSaveSessionBtn, {
    saved <- persist_current_session(create_new = FALSE)
    if (!is.null(saved)) {
      shiny::showNotification(sprintf("Progresso salvo na sess\u00e3o #%s.", ifelse(is.na(saved$number), "?", saved$number)), type = "message", duration = 2)
    }
  })

  shiny::observeEvent(input$omniRequestImportAction, {
    req_info <- input$omniRequestImportAction
    mode <- if (is.list(req_info) && !is.null(req_info$mode)) as.character(req_info$mode) else "files"
    df <- omni_data()
    has_active <- !is.null(df) && is.data.frame(df) && nrow(df) > 0L

    if (!has_active) {
      if (identical(mode, "project")) {
        session$sendCustomMessage("blClickElement", "omniProjectUpload")
      } else {
        session$sendCustomMessage("blOpenImportStep", TRUE)
      }
      return()
    }

    n_rec <- nrow(df)
    n_exc <- length(omni_excluded_ids())
    is_proj <- identical(mode, "project")

    shiny::showModal(shiny::modalDialog(
      title = "Salvar progresso atual antes de importar?",
      size = "m",
      easyClose = TRUE,
      shiny::p(
        style = "font-size:0.9rem;color:var(--text-body);line-height:1.5;margin-top:0;",
        sprintf(
          "Voc\u00ea tem um corpus ativo com %d registros%s. Antes de %s, deseja baixar uma c\u00f3pia do projeto atual (.rds)?",
          n_rec,
          if (n_exc > 0L) sprintf(" (%d exclu\u00eddos na triagem PRISMA)", n_exc) else "",
          if (is_proj) "abrir outro projeto (.rds) por cima" else "importar novos arquivos"
        )
      ),
      shiny::p(
        style = "font-size:0.8rem;color:var(--text-muted);margin-bottom:0;",
        "Seu progresso j\u00e1 fica salvo automaticamente no Hist\u00f3rico local, mas baixar o arquivo .rds cria um backup port\u00e1til."
      ),
      footer = shiny::tagList(
        shiny::tags$button(
          type = "button",
          class = "btn-subtle",
          onclick = "var el=document.getElementById('omniDownloadProject'); if(el) el.click();",
          bl_icon("download", 13),
          "Baixar backup (.rds)"
        ),
        if (!is_proj) {
          shiny::tags$button(
            type = "button",
            class = "btn-subtle",
            `data-dismiss` = "modal",
            onclick = "if(window.setBibliolatamStep) window.setBibliolatamStep('import');",
            "Mesclar sem apagar"
          )
        } else NULL,
        if (is_proj) {
          shiny::tags$label(
            `for` = "omniProjectUpload",
            class = "btn-primary-clean",
            style = "margin:0;cursor:pointer;",
            onclick = "if(window.Shiny) Shiny.setInputValue('omniProceedProjectImportBtn', Date.now(), {priority:'event'});",
            "Continuar e abrir .rds"
          )
        } else {
          shiny::actionButton(
            "omniProceedReplaceFilesBtn",
            label = "Substituir corpus e importar",
            class = "btn-primary-clean"
          )
        },
        shiny::modalButton("Cancelar")
      )
    ))
  })

  shiny::observeEvent(input$omniProceedProjectImportBtn, {
    persist_current_session(create_new = FALSE)
    shiny::removeModal()
  })

  shiny::observeEvent(input$omniProceedReplaceFilesBtn, {
    persist_current_session(create_new = FALSE)
    omni_data(NULL)
    omni_stats(NULL)
    omni_audit(NULL)
    omni_excluded_ids(character(0L))
    omni_maybe_ids(character(0L))
    omni_exclusion_reasons(list())
    omni_record_tags(list())
    omni_dismissed_pairs(character(0L))
    omni_undo_stack(list())
    omni_selected_row_id(NULL)
    sync_active_to_values()
    shiny::removeModal()
    tryCatch(session$sendCustomMessage("blOpenImportStep", TRUE), error = function(e) NULL)
  })

  invisible(NULL)
}
