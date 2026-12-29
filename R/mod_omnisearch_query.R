# ==============================================================================
# Omnisearch Server Submodule: Query Compilation, Search Execution & Diagnostics
# ==============================================================================

#' Omnisearch Server Submodule: Query Compilation, Search Execution & Diagnostics
#'
#' @param ctx Named list of shared Shiny inputs, outputs, session, reactive
#'   values, and helper closures created in `omnisearchServer()`.
#' @return Invisibly returns `NULL`.
#' @noRd
mod_omnisearch_query_server <- function(ctx) {
  input <- ctx$input
  output <- ctx$output
  session <- ctx$session
  values <- ctx$values
  settings <- ctx$settings
  omni_data <- ctx$omni_data
  omni_stats <- ctx$omni_stats
  omni_audit <- ctx$omni_audit
  omni_excluded_ids <- ctx$omni_excluded_ids
  omni_maybe_ids <- ctx$omni_maybe_ids
  omni_exclusion_reasons <- ctx$omni_exclusion_reasons
  omni_record_tags <- ctx$omni_record_tags
  omni_dismissed_pairs <- ctx$omni_dismissed_pairs
  omni_undo_stack <- ctx$omni_undo_stack
  omni_screening_view <- ctx$omni_screening_view
  omni_preview_page <- ctx$omni_preview_page
  omni_preview_source_filter <- ctx$omni_preview_source_filter
  omni_preview_search <- ctx$omni_preview_search
  omni_preview_year_filter <- ctx$omni_preview_year_filter
  omni_selected_row_id <- ctx$omni_selected_row_id
  omni_sessions_version <- ctx$omni_sessions_version
  get_lang <- ctx$get_lang
  ensure_bl_ids <- ctx$ensure_bl_ids
  strip_internal_cols <- ctx$strip_internal_cols
  compile_query_string <- ctx$compile_query_string
  active_included_data <- ctx$active_included_data
  sync_active_to_values <- ctx$sync_active_to_values
  persist_current_session <- ctx$persist_current_session

  # Methodological Conflict Warning Detector
  output$omniConflictWarningUI <- shiny::renderUI({
    srcs <- if (!is.null(input$omniSources)) input$omniSources else character(0L)
    req_doi <- isTRUE(input$omniRequireDoi)
    req_cr <- isTRUE(input$omniRequireCR)
    jats_on <- isTRUE(input$omniEnrichCR)
    dt_flt <- input$omniDocTypeFilter
    has_theses_src <- any(c("bdtd", "teseo") %in% srcs)

    msg <- NULL
    if (req_cr && "scielo" %in% srcs && !jats_on) {
      msg <- "Nota metodol\u00f3gica: 'Apenas com CR' descartar\u00e1 artigos da SciELO enquanto 'Refs. JATS (CR)' estiver desligado em Configurar bases."
    } else if (req_doi && has_theses_src) {
      msg <- "Nota metodol\u00f3gica: Teses da BDTD e TESEO raramente possuem DOI e ser\u00e3o filtradas em mem\u00f3ria por 'Apenas registros com DOI'."
    } else if (!is.null(dt_flt) && identical(dt_flt, "ARTICLE") && length(srcs) > 0L && all(srcs %in% c("bdtd", "teseo"))) {
      msg <- "Conflito: Apenas bases de teses (BDTD/TESEO) est\u00e3o marcadas, mas o filtro exige 'Artigo'."
    }

    if (is.null(msg)) return(NULL)
    shiny::div(
      style = "margin-top:8px;padding:6px 8px;border-left:2px solid var(--warn-accent);background:var(--surface-soft);font-size:0.786rem;color:var(--text-body);line-height:1.4;",
      msg
    )
  })

  # Live Multilingual Expansion preview & editable terms
  output$omniMultilingualPreviewUI <- shiny::renderUI({
    if (!isTRUE(input$omniExpandLang)) return(NULL)
    lang <- get_lang()
    q_txt <- if (!is.null(input$omniQuery)) trimws(input$omniQuery) else ""
    syn_txt <- if (!is.null(input$omniSynonyms)) trimws(input$omniSynonyms) else ""

    auto_terms <- character(0L)
    if (nzchar(q_txt)) {
      exp_res <- tryCatch(
        expand_query_multilingual(c(q_txt, bl_split_term_list(syn_txt)), use_api = FALSE),
        error = function(e) list(expanded_terms = q_txt)
      )
      auto_terms <- exp_res$expanded_terms
    }

    shiny::div(
      style = "margin-top:6px;padding:6px 8px;border:1px solid var(--border);background:var(--surface-soft);",
      shiny::checkboxGroupInput(
        "omniExpandTargets",
        label = shiny::tags$span(bl_i18n("omni_expand_targets_label", lang), `data-i18n` = "omni_expand_targets_label", style = "font-size:0.75rem;color:var(--text-muted);"),
        choices = c("PT" = "pt", "ES" = "es", "EN" = "en"),
        selected = if (!is.null(input$omniExpandTargets)) input$omniExpandTargets else c("pt", "es", "en"),
        inline = TRUE
      ),
      shiny::textInput(
        "omniExpandedTermsInput",
        label = shiny::tags$span(bl_i18n("omni_expand_preview_label", lang), `data-i18n` = "omni_expand_preview_label", style = "font-size:0.75rem;color:var(--text-muted);"),
        value = paste(auto_terms, collapse = ", "),
        width = "100%"
      )
    )
  })

  # Co-occurrence Term Suggestions (litsearchr-inspired; hidden until a corpus is loaded)
  output$omniSuggestedTermsUI <- shiny::renderUI({
    inc <- active_included_data()
    if (is.null(inc) || nrow(inc) == 0L) return(NULL)

    # Mine top descriptors from DE / ID not already in query or synonyms
    existing <- tolower(c(bl_split_term_list(input$omniQuery), bl_split_term_list(input$omniSynonyms)))
    raw_kw <- character(0L)
    if ("DE" %in% names(inc)) {
      raw_kw <- unlist(strsplit(paste(inc$DE[!is.na(inc$DE)], collapse = ";"), "[;,]"))
    }
    raw_kw <- tolower(trimws(raw_kw))
    raw_kw <- raw_kw[nchar(raw_kw) >= 4L & !raw_kw %in% existing & raw_kw != "na"]

    if (length(raw_kw) == 0L) return(NULL)
    kw_tab <- utils::head(sort(table(raw_kw), decreasing = TRUE), 6L)

    chips <- lapply(names(kw_tab), function(kw) {
      cnt <- as.integer(kw_tab[[kw]])
      safe_kw <- gsub("'", "\\\\'", kw, fixed = TRUE)
        shiny::tags$button(
          type = "button",
          class = "dw-chip-mono",
          onclick = sprintf(
            "if(window._dwAppendSynonym){ window._dwAppendSynonym('%s'); } else { var cur = $('#omniSynonyms').val(); $('#omniSynonyms').val(cur ? cur + ', %s' : '%s').trigger('input'); }",
            safe_kw, safe_kw, safe_kw
          ),
          sprintf("+ %s (%d)", kw, cnt)
        )
    })

    shiny::div(
      shiny::div(
        class = "dw-sec-head",
        shiny::h4("Termos Co-ocorrentes (Corpus)", class = "dw-sec-title"),
        shiny::span(class = "dw-mono-tag", "litsearchr")
      ),
      shiny::div(style = "display:flex;flex-wrap:wrap;gap:4px;", chips)
    )
  })

  # Per-backend compiled Boolean syntax bar (PRISMA-S Item 8)
  output$omniBooleanPreviewUI <- shiny::renderUI({
    compiled <- compile_query_string()
    q_txt <- if (nzchar(compiled)) compiled else "termo"

    syn_txt <- if (!is.null(input$omniSynonyms)) trimws(input$omniSynonyms) else ""
    exc_txt <- if (!is.null(input$omniExcludeTerms)) trimws(input$omniExcludeTerms) else ""
    fld <- if (!is.null(input$omniFieldScope)) input$omniFieldScope else "all"
    exp_on <- isTRUE(input$omniExpandLang)
    custom_exp <- if (exp_on && !is.null(input$omniExpandedTermsInput) && nzchar(trimws(input$omniExpandedTermsInput))) {
      input$omniExpandedTermsInput
    } else NULL

    q_obj <- tryCatch(
      build_bibliolatam_query(
        query = q_txt, synonyms = syn_txt, exclude = exc_txt,
        field = fld, expand_languages = exp_on, custom_expansions = custom_exp, use_api = FALSE
      ),
      error = function(e) NULL
    )
    if (is.null(q_obj)) return(NULL)

    cr_q <- compile_query_for_backend(q_obj, "crossref")
    oa_q <- compile_query_for_backend(q_obj, "openalex")
    vf_q <- compile_query_for_backend(q_obj, "vufind")

    shiny::div(
      style = "padding:6px 12px;border-bottom:1px solid var(--border);background:var(--card);font-family:var(--font-mono);font-size:0.786rem;",
      shiny::div(shiny::strong("Crossref: ", style = "color:var(--text-muted);"), cr_q),
      shiny::div(shiny::strong("OpenAlex: ", style = "color:var(--text-muted);"), oa_q),
      shiny::div(shiny::strong("VuFind+R: ", style = "color:var(--text-muted);"), vf_q)
    )
  })

  # Unified Local File Merge directly into active workbench
  shiny::observeEvent(input$omniMergeLocalBtn, {
    files_df <- input$omniLocalFiles
    if (is.null(files_df) || nrow(files_df) == 0L) {
      shiny::showNotification("Selecione um ou mais arquivos locais (.ris, .bib, .csv, .xml, .RData).", type = "warning")
      return()
    }
    imported <- tryCatch(
      read_bibliolatam(
        files = files_df$datapath,
        source = "auto",
        convert = TRUE,
        normalize_authors = isTRUE(input$omniNormalizeAuthors),
        deduplicate = isTRUE(input$omniDeduplicate)
      ),
      error = function(e) {
        shiny::showNotification(paste("Erro na importa\u00e7\u00e3o:", e$message), type = "error")
        NULL
      }
    )
    if (is.null(imported) || nrow(imported) == 0L) return()

    curr <- strip_internal_cols(omni_data())
    merged <- if (!is.null(curr) && nrow(curr) > 0L) {
      if (isTRUE(input$omniDeduplicate)) merge_bibliolatam(curr, imported) else rbind(curr, imported)
    } else {
      imported
    }
    merged <- ensure_bl_ids(merged)
    omni_data(merged)
    omni_selected_row_id(merged$`_bl_id`[1L])

    src_tab <- if ("DB" %in% names(merged)) table(merged$DB) else table("LOCAL" = nrow(merged))
    omni_stats(list(
      total = nrow(merged),
      sources = paste(names(src_tab), as.integer(src_tab), sep = ": ", collapse = " | "),
      timespan = if ("PY" %in% names(merged) && any(!is.na(merged$PY))) paste0(min(merged$PY, na.rm = TRUE), " - ", max(merged$PY, na.rm = TRUE)) else "N/A",
      unique_authors = if ("AU" %in% names(merged)) length(unique(unlist(strsplit(paste(merged$AU[!is.na(merged$AU)], collapse = "; "), "; ")))) else 0L
    ))
    sync_active_to_values()
    persist_current_session(create_new = TRUE, label = sprintf("Arquivos locais (%d)", nrow(merged)))
    shiny::showNotification(sprintf("%d registros integrados \u00e0 planilha.", nrow(merged)), type = "message")
  })

  # Reset Advanced Settings to defaults
  shiny::observeEvent(input$omniResetAdvancedBtn, {
    lang <- get_lang()
    shiny::updateCheckboxGroupInput(session, "omniDocTypeFilter", selected = character(0L))
    shiny::updateCheckboxGroupInput(session, "omniLanguageFilter", selected = character(0L))
    shiny::updateCheckboxInput(session, "omniRequireDoi", value = FALSE)
    shiny::updateCheckboxInput(session, "omniRequireAbstract", value = FALSE)
    shiny::updateCheckboxInput(session, "omniRequireCR", value = FALSE)
    shiny::updateCheckboxInput(session, "omniNormalizeAuthors", value = TRUE)
    shiny::updateCheckboxInput(session, "omniAsciiKeywords", value = FALSE)
    shiny::updateCheckboxGroupInput(session, "omniScieloCollections", selected = c("br", "cl", "es", "cr", "pe", "uy"))
    shiny::updateCheckboxGroupInput(session, "omniSpellAreas", selected = c("admin", "contab", "turismo"))
    shiny::updateTextInput(session, "omniSpellIssns", value = "")
    shiny::updateSelectInput(session, "omniBdtdDegree", selected = "all")
    shiny::updateCheckboxInput(session, "omniOpenAlexOA", value = FALSE)
    shiny::updateSelectInput(session, "omniDialnetType", selected = "all")
    shiny::updateNumericInput(session, "omniTimeout", value = 30)
    shiny::updateRadioButtons(session, "omniCsvSep", selected = ",")
    shiny::updateCheckboxInput(session, "omniCsvBom", value = FALSE)
    shiny::showNotification(bl_i18n("omni_adv_reset_ok", lang), type = "message", duration = 3)
  })

  # Search execution
  shiny::observeEvent(input$omniSearchBtn, {
    lang <- get_lang()
    q <- compile_query_string()
    if (!nzchar(q)) {
      shiny::showNotification(bl_i18n("omni_warn_empty_query", lang), type = "warning")
      return()
    }
    and_blocks_arg <- character(0L)
    if (!isTRUE(input$omniRawModeActive)) {
      raw_q_only <- if (!is.null(input$omniQuery)) trimws(as.character(input$omniQuery)) else ""
      if (nzchar(raw_q_only)) {
        q <- raw_q_only
        b2_val <- if (!is.null(input$omniBlock2And)) trimws(as.character(input$omniBlock2And)) else ""
        if (nzchar(b2_val)) and_blocks_arg <- c(and_blocks_arg, b2_val)
        eb_val <- input$omniExtraAndBlocks
        if (!is.null(eb_val) && length(eb_val) > 0L) {
          eb_val <- trimws(as.character(eb_val))
          and_blocks_arg <- c(and_blocks_arg, eb_val[nzchar(eb_val)])
        }
      }
    }

    srcs <- input$omniSources
    if (length(srcs) == 0L) {
      shiny::showNotification(bl_i18n("omni_err_select_base", lang), type = "warning")
      return()
    }

    lim <- as.integer(input$omniLimit)
    if (is.na(lim) || lim <= 0L) lim <- 50L
    dedup <- isTRUE(input$omniDeduplicate)
    enrich_cr <- isTRUE(input$omniEnrichCR)

    y_start <- input$omniYearStart
    y_end <- input$omniYearEnd
    has_ys <- !is.null(y_start) && length(y_start) == 1L && !is.na(y_start)
    has_ye <- !is.null(y_end) && length(y_end) == 1L && !is.na(y_end)
    years_arg <- NULL
    if (has_ys || has_ye) {
      ys <- if (has_ys) as.integer(y_start) else 1900L
      ye <- if (has_ye) as.integer(y_end) else as.integer(format(Sys.Date(), "%Y"))
      years_arg <- c(ys, ye)
    }

    norm_au_arg <- if (is.null(input$omniNormalizeAuthors)) TRUE else isTRUE(input$omniNormalizeAuthors)
    scielo_col_arg <- input$omniScieloCollections
    if (is.null(scielo_col_arg) || length(scielo_col_arg) == 0L) {
      scielo_col_arg <- c("br", "cl", "es", "cr", "pe", "uy")
    }

    timeout_arg <- suppressWarnings(as.numeric(input$omniTimeout))
    if (length(timeout_arg) != 1L || is.na(timeout_arg) || timeout_arg < 10) {
      timeout_arg <- 30
    }

    doc_types_arg <- input$omniDocTypeFilter
    if (length(doc_types_arg) == 0L) doc_types_arg <- NULL

    langs_arg <- input$omniLanguageFilter
    if (length(langs_arg) == 0L) langs_arg <- NULL

    req_doi_arg <- isTRUE(input$omniRequireDoi)
    req_ab_arg <- isTRUE(input$omniRequireAbstract)

    syn_arg <- if (!is.null(input$omniSynonyms) && nzchar(trimws(input$omniSynonyms))) trimws(input$omniSynonyms) else NULL
    exc_arg <- if (!is.null(input$omniExcludeTerms) && nzchar(trimws(input$omniExcludeTerms))) trimws(input$omniExcludeTerms) else NULL
    fld_arg <- if (!is.null(input$omniFieldScope) && nzchar(input$omniFieldScope)) input$omniFieldScope else "all"
    exp_arg <- isTRUE(input$omniExpandLang)
    exp_targets_arg <- if (!is.null(input$omniExpandTargets) && length(input$omniExpandTargets) > 0L) input$omniExpandTargets else c("pt", "es", "en")
    custom_exp_arg <- if (exp_arg && !is.null(input$omniExpandedTermsInput) && nzchar(trimws(input$omniExpandedTermsInput))) {
      trimws(input$omniExpandedTermsInput)
    } else {
      NULL
    }

    oa_key <- if (!is.null(settings) && !is.null(settings$openalex_api_key) && nzchar(trimws(settings$openalex_api_key))) {
      trimws(settings$openalex_api_key)
    } else {
      getOption("bibliolatam.openalex_api_key", NULL)
    }
    cr_mailto <- if (!is.null(settings) && !is.null(settings$crossref_mailto) && nzchar(trimws(settings$crossref_mailto))) {
      trimws(settings$crossref_mailto)
    } else {
      getOption("bibliolatam.crossref_mailto", "gabrielngama@gmail.com")
    }

    shiny::withProgress(message = bl_i18n("omni_prog_title", lang), detail = "BLSTEP::query::running::Preparando consulta..::Compilando operadores", value = 0.02, {
      call_args <- list(
        query = q,
        sources = srcs,
        limit_per_source = lim,
        years = years_arg,
        enrich_references = enrich_cr,
        deduplicate = dedup,
        progress = FALSE,
        timeout = timeout_arg,
        normalize_authors = norm_au_arg,
        scielo_collections = scielo_col_arg,
        doc_types = doc_types_arg,
        languages = langs_arg,
        require_doi = req_doi_arg,
        require_abstract = req_ab_arg,
        progress_callback = function(val, msg, detail, meta = NULL) {
          stage <- if (is.list(meta) && !is.null(meta$stage)) as.character(meta$stage) else "run"
          src <- if (is.list(meta) && !is.null(meta$source) && nzchar(meta$source)) tolower(as.character(meta$source)) else ""
          st_raw <- if (is.list(meta) && !is.null(meta$status)) as.character(meta$status) else "info"
          st <- if (st_raw %in% c("ok", "warn", "error")) st_raw else "running"

          step_key <- if (nzchar(src)) {
            src
          } else if (stage %in% c("dedup", "filter")) {
            "dedup"
          } else if (identical(stage, "query")) {
            "query"
          } else {
            stage
          }

          lbl <- if (nzchar(src)) {
            if (identical(st, "running")) sprintf("Consultando %s..", toupper(src))
            else if (identical(st, "ok")) sprintf("%s conclu\u00eddo", toupper(src))
            else if (identical(st, "warn")) sprintf("%s (sem resultados)", toupper(src))
            else sprintf("%s (erro)", toupper(src))
          } else if (identical(step_key, "dedup")) {
            if (identical(st, "running")) "Deduplicando registros.." else "Deduplica\u00e7\u00e3o conclu\u00edda"
          } else {
            msg
          }

          clean_detail <- gsub("::", " - ", as.character(detail), fixed = TRUE)
          encoded <- sprintf("BLSTEP::%s::%s::%s::%s", step_key, st, gsub("::", " ", lbl, fixed = TRUE), clean_detail)
          shiny::setProgress(value = val, message = msg, detail = encoded)
        }
      )
      if (!is.null(syn_arg)) call_args$synonyms <- syn_arg
      if (length(and_blocks_arg) > 0L) call_args$and_blocks <- and_blocks_arg
      if (!is.null(exc_arg)) call_args$exclude_terms <- exc_arg
      if (!identical(fld_arg, "all")) call_args$field <- fld_arg
      if (isTRUE(exp_arg)) {
        call_args$expand_languages <- TRUE
        call_args$expand_targets <- exp_targets_arg
        if (!is.null(custom_exp_arg)) call_args$custom_expansions <- custom_exp_arg
      }
      if (!is.null(oa_key)) call_args$openalex_api_key <- oa_key
      if (!identical(cr_mailto, "gabrielngama@gmail.com")) call_args$crossref_mailto <- cr_mailto
      if ("spell" %in% srcs) {
        sp_issns <- resolve_spell_issns(areas = input$omniSpellAreas, custom_issns = input$omniSpellIssns)
        if (!is.null(sp_issns)) call_args$spell_issns <- sp_issns
      }
      if ("bdtd" %in% srcs && !is.null(input$omniBdtdDegree) && !identical(input$omniBdtdDegree, "all")) {
        call_args$bdtd_degree <- input$omniBdtdDegree
      }
      if ("dialnet" %in% srcs && !is.null(input$omniDialnetType) && !identical(input$omniDialnetType, "all")) {
        call_args$dialnet_type <- input$omniDialnetType
      }
      if (any(c("dialnet", "teseo") %in% srcs) && isTRUE(input$omniOpenAlexOA)) {
        call_args$openalex_oa_only <- TRUE
      }

      df_result <- tryCatch(
        do.call(omnisearch_bibliolatam, call_args),
        error = function(e) {
          bl_diag_finish(status = "error", total_records = 0L, error_message = e$message)
          tryCatch(
            session$sendCustomMessage("blSearchDone", list(status = "error", count = 0L, message = e$message)),
            error = function(err) NULL
          )
          NULL
        }
      )

      if (is.null(df_result) || nrow(df_result) == 0L) {
        tryCatch(
          session$sendCustomMessage("blSearchDone", list(status = "empty", count = 0L, message = bl_i18n("omni_warn_no_results", lang))),
          error = function(err) NULL
        )
        omni_data(NULL)
        omni_stats(NULL)
        omni_audit(attr(df_result, "search_audit"))
        omni_excluded_ids(character(0L))
        omni_maybe_ids(character(0L))
        omni_exclusion_reasons(list())
        omni_undo_stack(list())
        return()
      }

      shiny::setProgress(value = 0.98, message = "Finalizando", detail = sprintf("BLSTEP::finalize::ok::Planilha pronta::%d registros carregados", nrow(df_result)))

      omni_audit(attr(df_result, "search_audit"))
      df_result <- ensure_bl_ids(df_result)

      omni_data(df_result)
      omni_excluded_ids(character(0L))
      omni_maybe_ids(character(0L))
      omni_exclusion_reasons(list())
      omni_record_tags(list())
      omni_dismissed_pairs(character(0L))
      omni_undo_stack(list())
      omni_screening_view("included")
      omni_preview_page(1L)
      omni_preview_source_filter("all")
      omni_preview_search("")
      omni_preview_year_filter(NULL)
      omni_selected_row_id(df_result$`_bl_id`[1L])

      src_tab <- if ("DB" %in% names(df_result)) table(df_result$DB) else table("ALL" = nrow(df_result))
      src_str <- paste(names(src_tab), as.integer(src_tab), sep = ": ", collapse = " | ")

      stat_obj <- list(
        total = nrow(df_result),
        sources = src_str,
        timespan = if ("PY" %in% names(df_result) && any(!is.na(df_result$PY))) {
          paste0(min(df_result$PY, na.rm = TRUE), " - ", max(df_result$PY, na.rm = TRUE))
        } else {
          "N/A"
        },
        unique_authors = if ("AU" %in% names(df_result)) {
          length(unique(unlist(strsplit(paste(df_result$AU[!is.na(df_result$AU)], collapse = "; "), "; "))))
        } else {
          0
        }
      )
      omni_stats(stat_obj)

      if (!is.null(values)) {
        values$M <- strip_internal_cols(active_included_data())
      }
      persist_current_session(create_new = TRUE, label = q)
      tryCatch(session$sendCustomMessage("blAutoFocusGrid", TRUE), error = function(e) NULL)
      tryCatch(
        session$sendCustomMessage("blSearchDone", list(status = "ok", count = nrow(df_result), message = "")),
        error = function(err) NULL
      )
    })
  })

  shiny::observe({
    df <- omni_data()
    has_c <- !is.null(df) && nrow(df) > 0L
    tryCatch(session$sendCustomMessage("blCorpusPresence", has_c), error = function(e) NULL)
  })

  # Clean minimal empty state (shown only before any search or file import)
  output$omniEmptyState <- shiny::renderUI({
    df <- omni_data()
    if (!is.null(df) && nrow(df) > 0L) return(NULL)
    omni_sessions_version()
    saved_list <- bl_session_list()
    resume_btn <- if (length(saved_list) > 0L) {
      last_m <- saved_list[[1L]]
      last_sid <- gsub("'", "\\\\'", last_m$session_id, fixed = TRUE)
      num_tag <- if (!is.null(last_m$number) && !is.na(last_m$number)) paste0("#", last_m$number) else "#"
      shiny::tags$button(
        type = "button",
        class = "btn-subtle",
        style = "border-color:var(--dw-accent);color:var(--dw-accent);",
        onclick = sprintf("if(window.Shiny) Shiny.setInputValue('omniLoadSessionId','%s',{priority:'event'});", last_sid),
        sprintf("Retomar \u00faltima sess\u00e3o (%s)", num_tag)
      )
    } else NULL

    shiny::div(
      id = "dwEmptyCanvasState",
      style = "display:flex;align-items:center;justify-content:center;padding:4.5rem 1.5rem 2.5rem;",
      shiny::div(
        style = "max-width:34rem;width:100%;text-align:center;",
        shiny::div(
          style = "font-size:1.15rem;font-weight:600;color:var(--text-primary);margin-bottom:0.45rem;letter-spacing:-0.01em;",
          "Pesquise artigos, teses e anais"
        ),
        shiny::p(
          style = "font-size:0.9rem;color:var(--text-muted);line-height:1.55;margin:0 0 1.25rem;",
          "Escolha os termos e as fontes \u00e0 esquerda ou importe arquivos locais (.ris, .bib, .csv, .xml)."
        ),
        shiny::div(
          style = "display:flex;flex-wrap:wrap;justify-content:center;gap:0.45rem;margin-bottom:1rem;",
          resume_btn,
          shiny::tags$button(
            type = "button",
            class = "btn-subtle",
            onclick = "$('#omniQuery').val('saude publica').trigger('input').trigger('change'); if(window.Shiny) Shiny.setInputValue('omniQuery','saude publica'); $('#omniSearchBtn').click();",
            "sa\u00fade p\u00fablica"
          ),
          shiny::tags$button(
            type = "button",
            class = "btn-subtle",
            onclick = "$('#omniQuery').val('\"inteligencia artificial\"').trigger('input').trigger('change'); if(window.Shiny) Shiny.setInputValue('omniQuery','\"inteligencia artificial\"'); $('#omniSearchBtn').click();",
            "\"intelig\u00eancia artificial\""
          ),
          shiny::tags$button(
            type = "button",
            class = "btn-subtle",
            onclick = "$('#omniQuery').val('sustentabilidade').trigger('input').trigger('change'); if(window.Shiny) Shiny.setInputValue('omniQuery','sustentabilidade'); $('#omniSearchBtn').click();",
            "sustentabilidade"
          ),
          shiny::tags$button(
            type = "button",
            class = "btn-subtle",
            style = "border-color:var(--dw-accent);color:var(--dw-accent);",
            onclick = "if(window.setBibliolatamStep) window.setBibliolatamStep('import');",
            "Importar arquivos locais \u2192"
          )
        ),
        shiny::div(
          style = "font-family:var(--font-sans);font-size:0.80rem;color:var(--text-muted);",
          "Clique em um artigo para ver detalhes e fazer a triagem ([I], [M], [E])."
        )
      )
    )
  })

  shiny::observeEvent(input$omniShowDiagBtn, {
    run <- bl_diag_load_last()
    md <- bl_format_github_issue(run)
    copy_js <- paste0(
      "var txt = document.getElementById('dwDiagIssuePre').innerText;",
      "var btn = this;",
      "function done(){ btn.innerText = 'Copiado \\u2713'; setTimeout(function(){ btn.innerText = 'Copiar p/ GitHub Issue'; }, 2000); }",
      "if (navigator.clipboard && navigator.clipboard.writeText) {",
      "  navigator.clipboard.writeText(txt).then(done).catch(function(){",
      "    var ta = document.createElement('textarea'); ta.value = txt; document.body.appendChild(ta); ta.select(); document.execCommand('copy'); document.body.removeChild(ta); done();",
      "  });",
      "} else {",
      "  var ta = document.createElement('textarea'); ta.value = txt; document.body.appendChild(ta); ta.select(); document.execCommand('copy'); document.body.removeChild(ta); done();",
      "}"
    )

    shiny::showModal(shiny::modalDialog(
      title = "Log de Execu\u00e7\u00e3o & Diagn\u00f3stico para Issue",
      size = "l",
      easyClose = TRUE,
      shiny::div(
        style = "margin-bottom:10px;padding:8px 10px;border:1px solid var(--border);background:var(--surface-soft);border-radius:8px;font-size:0.84rem;color:var(--text-body);",
        "No terminal R (mesmo se travar ou interromper), execute ",
        shiny::tags$code("bibliolatam::bibliolatam_last_run(copy = TRUE)", style = "font-family:var(--font-mono);color:var(--dw-accent);background:transparent;"),
        " para ver exatamente onde parou e copiar o relat\u00f3rio automaticamente."
      ),
      shiny::tags$pre(
        id = "dwDiagIssuePre",
        style = "background:var(--surface-soft);color:var(--text-primary);border:1px solid var(--border);padding:12px;border-radius:8px;font-family:var(--font-mono);font-size:0.8rem;max-height:360px;overflow:auto;white-space:pre-wrap;",
        md
      ),
      footer = shiny::tagList(
        shiny::tags$button(
          type = "button",
          id = "dwCopyIssueReportBtn",
          class = "btn-primary-clean",
          onclick = copy_js,
          "Copiar p/ GitHub Issue"
        ),
        shiny::tags$a(
          href = "https://github.com/BRAN-Org/bibliolatam/issues/new",
          target = "_blank",
          class = "btn-subtle",
          "Abrir Issue no GitHub \u2197"
        ),
        shiny::modalButton("Fechar")
      )
    ))
  })

  invisible(NULL)
}
