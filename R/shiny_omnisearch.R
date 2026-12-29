#' Internal helper to render a square '?' hover help badge with instant i18n tooltip card
#'
#' @param i18n_key Character. Translation key in `BL_I18N_DICT`.
#' @param lang Character. Initial language code ("en", "pt", or "es").
#' @return A `shiny.tag` span displaying a square '?' icon with an instant hover tooltip card.
#' @noRd
bl_help_badge <- function(i18n_key, lang = "en") {
  shiny::tags$span(
    class = "bl-help-badge",
    tabindex = "0",
    role = "note",
    `aria-label` = bl_i18n(i18n_key, lang),
    "?",
    shiny::tags$span(
      class = "bl-help-tooltip",
      `data-i18n` = i18n_key,
      bl_i18n(i18n_key, lang)
    )
  )
}

#' Escape HTML Special Characters Safely
#'
#' @param x Character vector.
#' @return Escaped character vector.
#' @noRd
bl_html_escape <- function(x) {
  if (is.null(x) || length(x) == 0L) return(character(0L))
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x
}

#' Highlight Positive and Exclusion Terms Inside Escaped Abstract Text
#'
#' @param text Character scalar text.
#' @param terms Character vector of positive search terms to underline in cerulean.
#' @param warn_terms Character vector of exclusion/warning terms to underline in amber.
#' @return Safe HTML string with sober scientific `<mark>` underline tags.
#' @noRd
bl_highlight_html <- function(text, terms, warn_terms = character(0L)) {
  safe <- bl_html_escape(text)
  if (!nzchar(safe)) return(safe)

  terms <- unique(trimws(gsub('"', "", as.character(terms), fixed = TRUE)))
  terms <- terms[nchar(terms) >= 3L]
  for (t in utils::head(terms, 12L)) {
    esc_t <- gsub("([.|()\\^{}+$*?\\[\\]\\\\])", "\\\\\\1", bl_html_escape(t), perl = TRUE)
    safe <- gsub(paste0("(", esc_t, ")"), "<mark class=\"hl\">\\1</mark>", safe, ignore.case = TRUE, perl = TRUE)
  }

  warn_terms <- unique(trimws(gsub('"', "", as.character(warn_terms), fixed = TRUE)))
  warn_terms <- warn_terms[nchar(warn_terms) >= 3L]
  for (wt in utils::head(warn_terms, 8L)) {
    esc_w <- gsub("([.|()\\^{}+$*?\\[\\]\\\\])", "\\\\\\1", bl_html_escape(wt), perl = TRUE)
    safe <- gsub(paste0("(", esc_w, ")"), "<span class=\"hl-exc\">\\1</span>", safe, ignore.case = TRUE, perl = TRUE)
  }
  safe
}

#' Omnisearch UI Component for Biblioshiny and Scientometric Workbench
#'
#' Renders the unified Ibero-American scientometric workbench styled after
#' Datawrapper and Zotero: flush 3-pane master-detail architecture, 28px
#' horizontal property controls, 1px cell-bordered `Check & Describe` data grid,
#' keyboard-driven 3-state PRISMA screening (`Included` / `Maybe` / `Excluded`),
#' ambiguous duplicate pair auditing, VOSviewer thesaurus editor, and PRISMA-S
#' methodological reporting.
#'
#' @param lang Character. Interface language: "en", "pt", or "es". Default is "en".
#' @return A Shiny tag list (`shiny.tag.list`) containing UI elements and controls for the Omnisearch panel.
#' @keywords internal
#' @export
#' @examples
#' if (interactive()) {
#'   library(shiny)
#'   ui <- fluidPage(omnisearchUI())
#'   server <- function(input, output, session) {
#'     omnisearchServer(input, output, session)
#'   }
#'   shinyApp(ui, server)
#' }
omnisearchUI <- function(lang = "en") {
  shiny::tagList(
    bran_design_css(),

    shiny::div(
      id = "omnisearchPanel",
      # Accessible metadata & hidden action anchors preserved for tests & screen readers
      shiny::div(
        class = "sr-only-shiny",
        shiny::tags$h1(bl_i18n("omni_title", lang), `data-i18n` = "omni_title"),
        shiny::p(bl_i18n("omni_banner", lang), `data-i18n` = "omni_banner"),
        shiny::actionButton("omniShowRCodeBtn", label = bl_i18n("omni_btn_rcode", lang))
      ),

      shiny::div(
        id = "omnisearchContent",

        # =====================================================================
        # STEPS 1 & 2: VIEWPORT-LOCKED RESIZABLE & MINIMIZABLE 3-PANE WORKBENCH
        # =====================================================================
        shiny::div(
          id = "dwStepWorkbench",
          class = "dw-step-view active",
          shiny::div(
            id = "dwWorkbenchGrid",
            class = "dw-workbench-grid right-collapsed",

            # -----------------------------------------------------------------
            # LEFT PANE: Simple vs. Advanced Search Builder & Local Sessions
            # -----------------------------------------------------------------
            bl_omnisearch_sidebar_ui(lang = lang),

            # Draggable Resizer Left
            shiny::div(
              id = "dwResizerLeft",
              class = "dw-resizer",
              title = "Arraste para redimensionar ou clique duas vezes para minimizar"
            ),

            # -----------------------------------------------------------------
            # CENTER PANE: Control Strip + Scrollable Datawrapper Spreadsheet Grid
            # -----------------------------------------------------------------
            shiny::div(
              class = "dw-center-pane",
              shiny::div(
                class = "dw-omni-subbar",
                style = "height:38px;flex-shrink:0;",
                shiny::div(
                  style = "display:flex;align-items:center;gap:10px;height:100%;",
                  shiny::tags$button(
                    type = "button",
                    id = "dwToggleLeftPaneBtn",
                    class = "bl-ghost-btn is-icon-only is-active",
                    title = "Mostrar ou ocultar painel de busca",
                    bl_icon("panel-left", 15),
                    shiny::span(id = "dwToggleLeftLbl", class = "sr-only-shiny", "Busca")
                  ),
                  shiny::div(
                    class = "bl-subview-tabs dw-corpus-only-ctrl",
                    style = "display:none;",
                    role = "tablist",
                    shiny::tags$button(
                      type = "button",
                      id = "dwTabRecordsBtn",
                      class = "bl-subview-tab is-active",
                      role = "tab",
                      "Registros"
                    ),
                    shiny::tags$button(
                      type = "button",
                      id = "dwToggleInsightsBtn",
                      class = "bl-subview-tab",
                      role = "tab",
                      title = "Mostrar/ocultar gr\u00e1ficos e completude dos dados",
                      shiny::span(id = "dwInsightsLbl", "Gr\u00e1ficos")
                    )
                  )
                ),
                shiny::div(
                  style = "display:flex;align-items:center;gap:6px;",
                  shiny::tags$button(
                    type = "button",
                    id = "dwToggleRightPaneBtn",
                    class = "bl-ghost-btn is-icon-only dw-corpus-only-ctrl",
                    style = "display:none;",
                    title = "Mostrar ou ocultar detalhes",
                    bl_icon("panel-right", 15),
                    shiny::span(id = "dwToggleRightLbl", class = "sr-only-shiny", "Detalhes")
                  )
                )
              ),
              shiny::div(
                id = "dwApiSyntaxBar",
                style = "display:none;flex-shrink:0;",
                shiny::uiOutput("omniBooleanPreviewUI")
              ),
              shiny::div(style = "flex-shrink:0;", shiny::uiOutput("omniSourceStatusBar")),
              shiny::div(style = "flex-shrink:0;", shiny::uiOutput("omniMetricsCards")),
              shiny::div(class = "bl-records-view-part", style = "flex-shrink:0;", shiny::uiOutput("omniPreviewHeader")),
              shiny::div(class = "bl-records-view-part", style = "flex-shrink:0;", shiny::uiOutput("omniPreviewControls")),
              shiny::div(
                class = "dw-table-viewport bl-records-view-part",
                shiny::uiOutput("omniEmptyState"),
                shiny::uiOutput("omniPreviewTable"),
                bl_skeleton_rows(10L)
              ),
              shiny::div(
                id = "dwInsightsDrawer",
                style = "flex-shrink:0;display:none;",
                shiny::uiOutput("omniInsightsPanel")
              ),
              shiny::div(id = "blProgressStack", class = "bl-prog-stack", `aria-live` = "polite"),
              shiny::div(style = "flex-shrink:0;", shiny::uiOutput("omniLoadSection"))
            ),

            # Draggable Resizer Right
            shiny::div(
              id = "dwResizerRight",
              class = "dw-resizer",
              title = "Arraste para redimensionar ou clique duas vezes para minimizar"
            ),

            # -----------------------------------------------------------------
            # RIGHT PANE: Fixed Bibliographic Record Sheet & PRISMA Decision
            # -----------------------------------------------------------------
            bl_omnisearch_inspector_ui(lang = lang)
          )
        ),

        # =====================================================================
        # STEP 4: ANALYTICAL READINESS MATRIX, EXPORTS & PRISMA-S METHODS REPORT
        # =====================================================================
        shiny::div(
          id = "dwStepExport",
          class = "dw-step-view",
          shiny::div(
            class = "dw-stage-wrap",
            shiny::div(
              style = "display:flex;justify-content:space-between;align-items:center;border-bottom:1px solid var(--border);padding-bottom:10px;margin-bottom:14px;",
              shiny::div(
                shiny::h2("Qualidade dos dados & Relato PRISMA-S", class = "page-title"),
                shiny::p("Veja quais an\u00e1lises os metadados suportam e exporte o corpus com o texto PRISMA-S.", class = "editorial-lead", style = "margin:0;")
              ),
              shiny::tags$button(
                type = "button",
                class = "btn-subtle",
                onclick = "if(window.setBibliolatamStep) window.setBibliolatamStep('2'); else window.activateOmniInternalStep('2');",
                "\u2190 Voltar \u00e0 Planilha"
              )
            ),
            shiny::uiOutput("omniStep4WorkbenchUI")
          )
        )
      )
    )
  )
}

#' Omnisearch Server Logic for Biblioshiny and Scientometric Workbench
#'
#' Handles the reactive flow of the 4-step scientometric workbench: multi-source
#' structured/multilingual querying, unified local file merging, instant in-memory
#' eligibility & NOT post-filtering, 3-state PRISMA screening (`Included` / `Maybe` /
#' `Excluded`), ambiguous duplicate pair detection, VOSviewer thesaurus standardization,
#' analytical readiness diagnostics, and PRISMA-S reporting.
#'
#' @param input Shiny input object.
#' @param output Shiny output object.
#' @param session Shiny session object.
#' @param values Biblioshiny reactive values container.
#' @param settings Optional reactiveValues container from `settingsServer()`. Default is `NULL`.
#' @return No return value, called for side effects.
#' @keywords internal
#' @export
#' @examples
#' if (interactive()) {
#'   library(shiny)
#'   ui <- fluidPage(omnisearchUI())
#'   server <- function(input, output, session) {
#'     omnisearchServer(input, output, session)
#'   }
#'   shinyApp(ui, server)
#' }
omnisearchServer <- function(input, output, session, values = NULL, settings = NULL) {
  omni_data <- shiny::reactiveVal(NULL)
  omni_stats <- shiny::reactiveVal(NULL)
  omni_audit <- shiny::reactiveVal(NULL)

  omni_preview_page <- shiny::reactiveVal(1L)
  omni_preview_source_filter <- shiny::reactiveVal("all")
  omni_preview_page_size <- shiny::reactiveVal(10L)
  omni_preview_search <- shiny::reactiveVal("")
  omni_preview_sort <- shiny::reactiveVal("default")
  omni_preview_year_filter <- shiny::reactiveVal(NULL)

  # PRISMA 3-state screening (Included / Maybe / Excluded) + reasons + tags + undo stack
  omni_excluded_ids <- shiny::reactiveVal(character(0L))
  omni_maybe_ids <- shiny::reactiveVal(character(0L))
  omni_exclusion_reasons <- shiny::reactiveVal(list())
  omni_record_tags <- shiny::reactiveVal(list())
  omni_undo_stack <- shiny::reactiveVal(list())
  omni_screening_view <- shiny::reactiveVal("included")
  omni_last_inspected_id <- shiny::reactiveVal(NULL)
  omni_selected_row_id <- shiny::reactiveVal(NULL)
  omni_dismissed_pairs <- shiny::reactiveVal(character(0L))
  omni_thesaurus_text <- shiny::reactiveVal(
    "atencao basica; atencao primaria a saude\nsistema unico de saude (sus); sus\ncad. saude publica; cadernos de saude publica"
  )
  omni_step4_doc_tab <- shiny::reactiveVal("prisma")
  omni_active_session_id <- shiny::reactiveVal(NULL)
  omni_active_session_num <- shiny::reactiveVal(NA_integer_)
  omni_sessions_version <- shiny::reactiveVal(0L)
  omni_scope_preset <- shiny::reactiveVal("all")

  compile_query_string <- function() {
    if (isTRUE(input$omniRawModeActive) && !is.null(input$omniRawQueryText) && nzchar(trimws(as.character(input$omniRawQueryText)))) {
      return(trimws(as.character(input$omniRawQueryText)))
    }
    q <- if (!is.null(input$omniQuery)) trimws(as.character(input$omniQuery)) else ""
    if (!nzchar(q)) return("")

    and_blocks <- character(0L)
    b2 <- if (!is.null(input$omniBlock2And)) trimws(as.character(input$omniBlock2And)) else ""
    if (nzchar(b2)) and_blocks <- c(and_blocks, b2)
    extra_b <- input$omniExtraAndBlocks
    if (!is.null(extra_b) && length(extra_b) > 0L) {
      extra_b <- trimws(as.character(extra_b))
      and_blocks <- c(and_blocks, extra_b[nzchar(extra_b)])
    }
    if (length(and_blocks) > 0L) {
      for (blk in and_blocks) {
        parts <- bl_split_term_list(blk)
        if (length(parts) > 0L) {
          q <- sprintf("(%s) AND (%s)", q, paste(parts, collapse = " OR "))
        }
      }
    }
    q
  }

  capture_query_state <- function() {
    extra_b <- if (!is.null(input$omniExtraAndBlocks)) {
      v <- trimws(as.character(input$omniExtraAndBlocks))
      v[nzchar(v)]
    } else {
      character(0L)
    }
    list(
      query = if (!is.null(input$omniQuery)) as.character(input$omniQuery) else "",
      block2_and = if (!is.null(input$omniBlock2And)) as.character(input$omniBlock2And) else "",
      extra_and_blocks = extra_b,
      synonyms = if (!is.null(input$omniSynonyms)) as.character(input$omniSynonyms) else "",
      exclude_terms = if (!is.null(input$omniExcludeTerms)) as.character(input$omniExcludeTerms) else "",
      raw_mode = isTRUE(input$omniRawModeActive),
      raw_query = if (!is.null(input$omniRawQueryText)) as.character(input$omniRawQueryText) else "",
      field_scope = if (!is.null(input$omniFieldScope)) as.character(input$omniFieldScope) else "all",
      year_start = input$omniYearStart,
      year_end = input$omniYearEnd,
      limit = if (!is.null(input$omniLimit)) as.numeric(input$omniLimit) else 50,
      sources = if (!is.null(input$omniSources)) as.character(input$omniSources) else character(0L),
      scope_preset = omni_scope_preset(),
      expand_lang = isTRUE(input$omniExpandLang),
      deduplicate = if (is.null(input$omniDeduplicate)) TRUE else isTRUE(input$omniDeduplicate),
      normalize_authors = if (is.null(input$omniNormalizeAuthors)) TRUE else isTRUE(input$omniNormalizeAuthors),
      ascii_keywords = isTRUE(input$omniAsciiKeywords),
      doc_type_filter = if (!is.null(input$omniDocTypeFilter)) as.character(input$omniDocTypeFilter) else character(0L),
      language_filter = if (!is.null(input$omniLanguageFilter)) as.character(input$omniLanguageFilter) else character(0L),
      require_doi = isTRUE(input$omniRequireDoi),
      require_abstract = isTRUE(input$omniRequireAbstract),
      require_cr = isTRUE(input$omniRequireCR),
      enrich_cr = isTRUE(input$omniEnrichCR),
      scielo_collections = if (!is.null(input$omniScieloCollections)) as.character(input$omniScieloCollections) else c("br", "cl", "es", "cr", "pe", "uy"),
      spell_areas = if (!is.null(input$omniSpellAreas)) as.character(input$omniSpellAreas) else c("admin", "contab", "turismo"),
      spell_issns = if (!is.null(input$omniSpellIssns)) as.character(input$omniSpellIssns) else "",
      bdtd_degree = if (!is.null(input$omniBdtdDegree)) as.character(input$omniBdtdDegree) else "all",
      openalex_oa = isTRUE(input$omniOpenAlexOA),
      dialnet_type = if (!is.null(input$omniDialnetType)) as.character(input$omniDialnetType) else "all"
    )
  }

  build_current_snapshot <- function(session_id = NULL, number = NA_integer_, label = "") {
    df <- omni_data()
    q_state <- capture_query_state()
    if (!nzchar(trimws(label))) {
      compiled <- compile_query_string()
      label <- if (nzchar(compiled)) compiled else "Corpus local"
    }
    bl_make_project_snapshot(
      session_id = session_id,
      number = number,
      label = label,
      scope_preset = omni_scope_preset(),
      query_state = q_state,
      corpus_df = df,
      stats = omni_stats(),
      audit = omni_audit(),
      excluded_ids = omni_excluded_ids(),
      maybe_ids = omni_maybe_ids(),
      exclusion_reasons = omni_exclusion_reasons(),
      record_tags = omni_record_tags(),
      dismissed_pairs = omni_dismissed_pairs(),
      thesaurus_text = omni_thesaurus_text()
    )
  }

  persist_current_session <- function(create_new = FALSE, label = "") {
    df <- omni_data()
    if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) return(invisible(NULL))
    sid <- if (isTRUE(create_new)) NULL else omni_active_session_id()
    snum <- if (isTRUE(create_new)) NA_integer_ else omni_active_session_num()
    snap <- build_current_snapshot(session_id = sid, number = snum, label = label)
    saved <- tryCatch(bl_session_save(snap), error = function(e) NULL)
    if (!is.null(saved)) {
      omni_active_session_id(saved$session_id)
      omni_active_session_num(saved$number)
      omni_sessions_version(shiny::isolate(omni_sessions_version()) + 1L)
    }
    invisible(saved)
  }

  restore_project_snapshot <- function(proj) {
    proj <- bl_project_validate(proj)
    if (is.null(proj)) return(FALSE)

    qs <- proj$query_state
    ss <- proj$screening_state
    df <- ensure_bl_ids(proj$corpus$data)

    omni_data(df)
    omni_stats(proj$corpus$stats)
    omni_audit(proj$corpus$audit)
    omni_excluded_ids(ss$excluded_ids)
    omni_maybe_ids(ss$maybe_ids)
    omni_exclusion_reasons(ss$exclusion_reasons)
    omni_record_tags(ss$record_tags)
    omni_dismissed_pairs(ss$dismissed_pairs)
    if (!is.null(ss$thesaurus_text) && nzchar(ss$thesaurus_text)) {
      omni_thesaurus_text(as.character(ss$thesaurus_text))
    }
    omni_undo_stack(list())
    omni_screening_view("included")
    omni_preview_page(1L)
    omni_preview_source_filter("all")
    omni_preview_search("")
    omni_preview_year_filter(NULL)
    omni_selected_row_id(if (!is.null(df) && nrow(df) > 0L) df$`_bl_id`[1L] else NULL)
    omni_active_session_id(proj$session_id)
    omni_active_session_num(if (!is.null(proj$number)) as.integer(proj$number) else NA_integer_)
    if (!is.null(proj$scope_preset) && nzchar(proj$scope_preset)) {
      omni_scope_preset(proj$scope_preset)
    }

    if (is.list(qs) && length(qs) > 0L) {
      if (!is.null(qs$field_scope)) shiny::updateSelectInput(session, "omniFieldScope", selected = qs$field_scope)
      shiny::updateNumericInput(session, "omniYearStart", value = if (!is.null(qs$year_start)) qs$year_start else NA)
      shiny::updateNumericInput(session, "omniYearEnd", value = if (!is.null(qs$year_end)) qs$year_end else NA)
      if (!is.null(qs$limit)) shiny::updateNumericInput(session, "omniLimit", value = qs$limit)
      if (!is.null(qs$sources)) shiny::updateCheckboxGroupInput(session, "omniSources", selected = qs$sources)
      if (!is.null(qs$expand_lang)) shiny::updateCheckboxInput(session, "omniExpandLang", value = isTRUE(qs$expand_lang))
      if (!is.null(qs$deduplicate)) shiny::updateCheckboxInput(session, "omniDeduplicate", value = isTRUE(qs$deduplicate))
      if (!is.null(qs$normalize_authors)) shiny::updateCheckboxInput(session, "omniNormalizeAuthors", value = isTRUE(qs$normalize_authors))
      if (!is.null(qs$ascii_keywords)) shiny::updateCheckboxInput(session, "omniAsciiKeywords", value = isTRUE(qs$ascii_keywords))
      if (!is.null(qs$doc_type_filter)) shiny::updateCheckboxGroupInput(session, "omniDocTypeFilter", selected = qs$doc_type_filter)
      if (!is.null(qs$language_filter)) shiny::updateCheckboxGroupInput(session, "omniLanguageFilter", selected = qs$language_filter)
      if (!is.null(qs$require_doi)) shiny::updateCheckboxInput(session, "omniRequireDoi", value = isTRUE(qs$require_doi))
      if (!is.null(qs$require_abstract)) shiny::updateCheckboxInput(session, "omniRequireAbstract", value = isTRUE(qs$require_abstract))
      if (!is.null(qs$require_cr)) shiny::updateCheckboxInput(session, "omniRequireCR", value = isTRUE(qs$require_cr))
      if (!is.null(qs$enrich_cr)) shiny::updateCheckboxInput(session, "omniEnrichCR", value = isTRUE(qs$enrich_cr))
      if (!is.null(qs$scielo_collections)) shiny::updateCheckboxGroupInput(session, "omniScieloCollections", selected = qs$scielo_collections)
      if (!is.null(qs$spell_areas)) shiny::updateCheckboxGroupInput(session, "omniSpellAreas", selected = qs$spell_areas)
      if (!is.null(qs$spell_issns)) shiny::updateTextInput(session, "omniSpellIssns", value = qs$spell_issns)
      if (!is.null(qs$bdtd_degree)) shiny::updateSelectInput(session, "omniBdtdDegree", selected = qs$bdtd_degree)
      if (!is.null(qs$openalex_oa)) shiny::updateCheckboxInput(session, "omniOpenAlexOA", value = isTRUE(qs$openalex_oa))
      if (!is.null(qs$dialnet_type)) shiny::updateSelectInput(session, "omniDialnetType", selected = qs$dialnet_type)
    }

    sync_active_to_values()
    tryCatch(
      session$sendCustomMessage("blRestoreSidebarState", list(
        sources = if (is.list(qs) && !is.null(qs$sources)) as.list(qs$sources) else list(),
        scope_preset = if (!is.null(proj$scope_preset)) proj$scope_preset else "all",
        query = if (is.list(qs) && !is.null(qs$query)) qs$query else "",
        block2_and = if (is.list(qs) && !is.null(qs$block2_and)) qs$block2_and else "",
        extra_and_blocks = if (is.list(qs) && !is.null(qs$extra_and_blocks)) as.list(qs$extra_and_blocks) else list(),
        synonyms = if (is.list(qs) && !is.null(qs$synonyms)) qs$synonyms else "",
        exclude_terms = if (is.list(qs) && !is.null(qs$exclude_terms)) qs$exclude_terms else "",
        raw_mode = is.list(qs) && isTRUE(qs$raw_mode),
        raw_query = if (is.list(qs) && !is.null(qs$raw_query)) qs$raw_query else "",
        thesaurus_text = if (!is.null(ss$thesaurus_text)) ss$thesaurus_text else ""
      )),
      error = function(e) NULL
    )
    TRUE
  }

  get_lang <- function() {
    if (!is.null(input$current_lang) && nzchar(input$current_lang)) {
      tolower(input$current_lang)
    } else {
      "en"
    }
  }

  if (!is.null(settings)) {
    shiny::observe({
      if (!is.null(settings$timeout)) shiny::updateNumericInput(session, "omniTimeout", value = settings$timeout)
      if (!is.null(settings$limit)) shiny::updateNumericInput(session, "omniLimit", value = settings$limit)
      if (!is.null(settings$csv_sep)) shiny::updateRadioButtons(session, "omniCsvSep", selected = settings$csv_sep)
      if (!is.null(settings$csv_bom)) shiny::updateCheckboxInput(session, "omniCsvBom", value = isTRUE(settings$csv_bom))
    })
  }

  ensure_bl_ids <- function(df) {
    if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) return(df)
    if (!"_bl_id" %in% names(df)) {
      df$`_bl_id` <- paste0("rec_", seq_len(nrow(df)))
    }
    df
  }

  strip_internal_cols <- function(df) {
    if (is.null(df) || !is.data.frame(df)) return(df)
    drop_cols <- intersect(c("_bl_id", "_exclusion_reason", "_bl_tag", "_bl_status"), names(df))
    if (length(drop_cols) > 0L) df[, setdiff(names(df), drop_cols), drop = FALSE] else df
  }

  # In-memory eligibility & deterministic NOT filtering over already-collected omni_data()
  memory_eligible_data <- shiny::reactive({
    df <- ensure_bl_ids(omni_data())
    if (is.null(df) || nrow(df) == 0L) return(df)

    # 1. Deterministic NOT terms typed in memory
    exc_txt <- if (!is.null(input$omniExcludeTerms)) trimws(as.character(input$omniExcludeTerms)) else ""
    if (nzchar(exc_txt)) {
      df <- apply_query_post_filters(df, exclude_terms = exc_txt)
    }

    # 2. Document type filter (in memory)
    dt_flt <- input$omniDocTypeFilter
    if (!is.null(dt_flt) && length(dt_flt) > 0L && "DT" %in% names(df) && nrow(df) > 0L) {
      df <- df[!is.na(df$DT) & toupper(trimws(df$DT)) %in% toupper(dt_flt), , drop = FALSE]
    }

    # 3. Language filter (in memory)
    la_flt <- input$omniLanguageFilter
    if (!is.null(la_flt) && length(la_flt) > 0L && "LA" %in% names(df) && nrow(df) > 0L) {
      df <- df[!is.na(df$LA) & toupper(trimws(df$LA)) %in% toupper(la_flt), , drop = FALSE]
    }

    # 4. Minimum metadata requirements (DOI, Abstract, Cited References)
    if (isTRUE(input$omniRequireDoi) && "DI" %in% names(df) && nrow(df) > 0L) {
      vals <- trimws(as.character(df$DI))
      df <- df[!is.na(vals) & nzchar(vals) & toupper(vals) != "NA" & toupper(vals) != "N/A", , drop = FALSE]
    }
    if (isTRUE(input$omniRequireAbstract) && "AB" %in% names(df) && nrow(df) > 0L) {
      vals <- trimws(as.character(df$AB))
      df <- df[!is.na(vals) & nzchar(vals) & toupper(vals) != "NA", , drop = FALSE]
    }
    if (isTRUE(input$omniRequireCR) && "CR" %in% names(df) && nrow(df) > 0L) {
      vals <- trimws(as.character(df$CR))
      df <- df[!is.na(vals) & nzchar(vals) & toupper(vals) != "NA", , drop = FALSE]
    }

    # 5. Optional ASCII keyword normalization for VOSviewer
    if (isTRUE(input$omniAsciiKeywords) && nrow(df) > 0L) {
      for (kc in intersect(c("DE", "ID"), names(df))) {
        df[[kc]] <- trimws(gsub("\\s+", " ", bl_strip_accents_ascii(as.character(df[[kc]]), preserve_case = TRUE)))
      }
    }

    df
  })

  active_included_data <- shiny::reactive({
    df <- memory_eligible_data()
    if (is.null(df) || nrow(df) == 0L) return(df)
    excl <- omni_excluded_ids()
    if (length(excl) > 0L) {
      df <- df[!df$`_bl_id` %in% excl, , drop = FALSE]
    }
    df
  })

  active_maybe_data <- shiny::reactive({
    df <- active_included_data()
    if (is.null(df) || nrow(df) == 0L) return(df)
    may <- omni_maybe_ids()
    df[df$`_bl_id` %in% may, , drop = FALSE]
  })

  active_excluded_data <- shiny::reactive({
    df <- ensure_bl_ids(omni_data())
    if (is.null(df) || nrow(df) == 0L) return(NULL)
    excl <- omni_excluded_ids()
    if (length(excl) == 0L) return(df[0L, , drop = FALSE])
    sub <- df[df$`_bl_id` %in% excl, , drop = FALSE]
    reasons <- omni_exclusion_reasons()
    sub$`_exclusion_reason` <- vapply(sub$`_bl_id`, function(id) {
      r <- reasons[[id]]
      if (is.null(r) || !nzchar(r)) "manual_screening" else as.character(r)
    }, character(1L))
    sub
  })

  sync_active_to_values <- function() {
    if (!is.null(values)) {
      inc <- active_included_data()
      values$M <- if (!is.null(inc) && nrow(inc) > 0L) strip_internal_cols(inc) else NULL
    }
  }

  preview_filtered_data <- shiny::reactive({
    raw <- ensure_bl_ids(omni_data())
    if (is.null(raw) || nrow(raw) == 0L) return(NULL)

    view_mode <- omni_screening_view()
    df <- if (identical(view_mode, "all")) {
      memory_eligible_data()
    } else if (identical(view_mode, "excluded")) {
      active_excluded_data()
    } else if (identical(view_mode, "maybe")) {
      active_maybe_data()
    } else {
      active_included_data()
    }
    if (is.null(df) || nrow(df) == 0L) return(df)

    src_filter <- omni_preview_source_filter()
    if (!is.null(src_filter) && nzchar(src_filter) && src_filter != "all" && "DB" %in% names(df)) {
      df <- df[!is.na(df$DB) & tolower(df$DB) == tolower(src_filter), , drop = FALSE]
    }

    yr_filter <- omni_preview_year_filter()
    if (!is.null(yr_filter) && nzchar(yr_filter) && "PY" %in% names(df) && nrow(df) > 0L) {
      df <- df[!is.na(df$PY) & as.character(df$PY) == as.character(yr_filter), , drop = FALSE]
    }

    search_term <- omni_preview_search()
    if (!is.null(search_term) && nzchar(search_term) && nrow(df) > 0L) {
      cols_to_search <- intersect(c("TI", "AU", "SO", "DI", "AB", "DE"), names(df))
      if (length(cols_to_search) > 0L) {
        combined_text <- apply(df[, cols_to_search, drop = FALSE], 1, function(r) paste(r[!is.na(r)], collapse = " "))
        df <- df[grepl(search_term, combined_text, ignore.case = TRUE), , drop = FALSE]
      }
    }

    sort_mode <- omni_preview_sort()
    if (nrow(df) > 1L && !is.null(sort_mode) && sort_mode != "default") {
      if (sort_mode == "year_desc" && "PY" %in% names(df)) {
        df <- df[order(suppressWarnings(as.numeric(df$PY)), decreasing = TRUE, na.last = TRUE), , drop = FALSE]
      } else if (sort_mode == "year_asc" && "PY" %in% names(df)) {
        df <- df[order(suppressWarnings(as.numeric(df$PY)), decreasing = FALSE, na.last = TRUE), , drop = FALSE]
      } else if (sort_mode == "tc_desc" && "TC" %in% names(df)) {
        df <- df[order(suppressWarnings(as.numeric(df$TC)), decreasing = TRUE, na.last = TRUE), , drop = FALSE]
      } else if (sort_mode == "title_asc" && "TI" %in% names(df)) {
        df <- df[order(tolower(ifelse(is.na(df$TI), "", df$TI))), , drop = FALSE]
      }
    }

    df
  })

  build_reproducible_r_code <- function() {
    compiled <- compile_query_string()
    q_txt <- if (nzchar(compiled)) compiled else "saude publica"

    srcs <- if (!is.null(input$omniSources) && length(input$omniSources) > 0L) input$omniSources else c("scielo", "bdtd", "oasisbr", "lareferencia")
    lim <- if (!is.null(input$omniLimit) && !is.na(input$omniLimit)) as.integer(input$omniLimit) else 50L

    parts <- c(
      sprintf('  query = "%s"', gsub('"', '\\"', q_txt, fixed = TRUE)),
      sprintf('  sources = c(%s)', paste0('"', srcs, '"', collapse = ", ")),
      sprintf('  limit_per_source = %dL', lim)
    )
    has_ys <- !is.null(input$omniYearStart) && length(input$omniYearStart) == 1L && !is.na(input$omniYearStart)
    has_ye <- !is.null(input$omniYearEnd) && length(input$omniYearEnd) == 1L && !is.na(input$omniYearEnd)
    if (has_ys || has_ye) {
      ys <- if (has_ys) as.integer(input$omniYearStart) else 1900L
      ye <- if (has_ye) as.integer(input$omniYearEnd) else as.integer(format(Sys.Date(), "%Y"))
      parts <- c(parts, sprintf("  years = c(%dL, %dL)", ys, ye))
    }
    if (!is.null(input$omniSynonyms) && nzchar(trimws(input$omniSynonyms))) {
      parts <- c(parts, sprintf('  synonyms = "%s"', trimws(input$omniSynonyms)))
    }
    if (!is.null(input$omniExcludeTerms) && nzchar(trimws(input$omniExcludeTerms))) {
      parts <- c(parts, sprintf('  exclude_terms = "%s"', trimws(input$omniExcludeTerms)))
    }
    if (!is.null(input$omniFieldScope) && input$omniFieldScope != "all") {
      parts <- c(parts, sprintf('  field = "%s"', input$omniFieldScope))
    }
    if (isTRUE(input$omniExpandLang)) parts <- c(parts, "  expand_languages = TRUE")
    if (isTRUE(input$omniEnrichCR)) parts <- c(parts, "  enrich_references = TRUE")
    if ("bdtd" %in% srcs && !is.null(input$omniBdtdDegree) && !identical(input$omniBdtdDegree, "all")) {
      parts <- c(parts, sprintf('  bdtd_degree = "%s"', input$omniBdtdDegree))
    }
    if ("dialnet" %in% srcs && !is.null(input$omniDialnetType) && !identical(input$omniDialnetType, "all")) {
      parts <- c(parts, sprintf('  dialnet_type = "%s"', input$omniDialnetType))
    }
    if (any(c("dialnet", "teseo") %in% srcs) && isTRUE(input$omniOpenAlexOA)) {
      parts <- c(parts, "  openalex_oa_only = TRUE")
    }
    if ("spell" %in% srcs) {
      sp_issns <- resolve_spell_issns(areas = input$omniSpellAreas, custom_issns = input$omniSpellIssns)
      if (!is.null(sp_issns)) {
        parts <- c(parts, sprintf("  spell_issns = c(%s)", paste0('"', sp_issns, '"', collapse = ", ")))
      }
    }
    parts <- c(parts, sprintf("  deduplicate = %s", if (isTRUE(input$omniDeduplicate)) "TRUE" else "FALSE"))

    csv_sep <- if (!is.null(input$omniCsvSep) && identical(input$omniCsvSep, ";")) ";" else ","
    paste0(
      "library(bibliolatam)\n\n",
      "M <- omnisearch_bibliolatam(\n",
      paste(parts, collapse = ",\n"),
      "\n)\n\n",
      "export_biblioshiny(M, \"bibliolatam_corpus.RData\")\n",
      "export_ris(M, \"bibliolatam_corpus.ris\")\n",
      sprintf("write.table(M, \"bibliolatam_corpus.csv\", sep = \"%s\", row.names = FALSE)\n", csv_sep)
    )
  }


  ctx <- list(
    input = input,
    output = output,
    session = session,
    values = values,
    settings = settings,
    omni_data = omni_data,
    omni_stats = omni_stats,
    omni_audit = omni_audit,
    omni_preview_page = omni_preview_page,
    omni_preview_source_filter = omni_preview_source_filter,
    omni_preview_page_size = omni_preview_page_size,
    omni_preview_search = omni_preview_search,
    omni_preview_sort = omni_preview_sort,
    omni_preview_year_filter = omni_preview_year_filter,
    omni_excluded_ids = omni_excluded_ids,
    omni_maybe_ids = omni_maybe_ids,
    omni_exclusion_reasons = omni_exclusion_reasons,
    omni_record_tags = omni_record_tags,
    omni_undo_stack = omni_undo_stack,
    omni_screening_view = omni_screening_view,
    omni_last_inspected_id = omni_last_inspected_id,
    omni_selected_row_id = omni_selected_row_id,
    omni_dismissed_pairs = omni_dismissed_pairs,
    omni_thesaurus_text = omni_thesaurus_text,
    omni_step4_doc_tab = omni_step4_doc_tab,
    omni_active_session_id = omni_active_session_id,
    omni_active_session_num = omni_active_session_num,
    omni_sessions_version = omni_sessions_version,
    omni_scope_preset = omni_scope_preset,
    get_lang = get_lang,
    ensure_bl_ids = ensure_bl_ids,
    strip_internal_cols = strip_internal_cols,
    compile_query_string = compile_query_string,
    capture_query_state = capture_query_state,
    build_current_snapshot = build_current_snapshot,
    persist_current_session = persist_current_session,
    restore_project_snapshot = restore_project_snapshot,
    memory_eligible_data = memory_eligible_data,
    active_included_data = active_included_data,
    active_maybe_data = active_maybe_data,
    active_excluded_data = active_excluded_data,
    sync_active_to_values = sync_active_to_values,
    preview_filtered_data = preview_filtered_data,
    build_reproducible_r_code = build_reproducible_r_code
  )

  mod_omnisearch_sessions_server(ctx)
  mod_omnisearch_query_server(ctx)
  mod_omnisearch_insights_server(ctx)
  mod_omnisearch_screening_server(ctx)
  mod_omnisearch_table_server(ctx)
  mod_omnisearch_exports_server(ctx)
}
