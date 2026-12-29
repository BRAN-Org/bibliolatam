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
          if (n_excl > 0L) shiny::tags$small(sprintf(" (-%d)", n_excl), style = "color:var(--warn-accent);font-size:0.75rem;") else NULL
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
        shiny::span(style = "font-family:var(--font-sans);font-size:0.80rem;font-weight:500;font-variant-numeric:tabular-nums;color:var(--text-primary);overflow:hidden;text-overflow:ellipsis;white-space:nowrap;", src_summary)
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
          style = "display:inline-flex;flex-direction:column;align-items:center;flex:1;min-width:26px;",
          shiny::tags$span(cnt, style = "font-family:var(--font-sans);font-size:0.73rem;font-weight:500;color:var(--text-muted);margin-bottom:3px;font-variant-numeric:tabular-nums;"),
          shiny::tags$div(style = sprintf("width:100%%;max-width:28px;height:%dpx;background:%s;border-radius:4px 4px 0 0;", h_px, bar_col)),
          shiny::tags$span(substr(yr, 3, 4), style = "font-family:var(--font-sans);font-size:0.73rem;font-weight:500;color:var(--text-muted);margin-top:4px;")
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
          style = "display:grid;grid-template-columns:108px 1fr 78px;align-items:center;gap:10px;font-size:0.84rem;margin-bottom:10px;",
          shiny::span(s, style = "font-weight:500;color:var(--text-primary);overflow:hidden;text-overflow:ellipsis;white-space:nowrap;"),
          shiny::div(style = "height:8px;background:var(--surface-soft);border-radius:999px;overflow:hidden;", shiny::div(style = sprintf("width:%d%%;height:100%%;background:var(--dw-accent);border-radius:999px;", pct))),
          shiny::span(sprintf("%d (%d%%)", cnt, pct), style = "font-family:var(--font-sans);font-size:0.77rem;font-weight:500;text-align:right;color:var(--text-muted);font-variant-numeric:tabular-nums;")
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
        style = "display:grid;grid-template-columns:138px 1fr 44px;align-items:center;gap:10px;font-size:0.84rem;margin-bottom:10px;",
        shiny::span(ci$label, style = "color:var(--text-body);"),
        shiny::div(style = "height:8px;background:var(--surface-soft);border-radius:999px;overflow:hidden;", shiny::div(style = sprintf("width:%d%%;height:100%%;background:%s;border-radius:999px;", ci$pct, bar_col))),
        shiny::span(sprintf("%d%%", ci$pct), style = "font-family:var(--font-sans);font-size:0.77rem;font-weight:500;text-align:right;color:var(--text-muted);font-variant-numeric:tabular-nums;")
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
      style = "padding:18px 20px;max-width:1100px;margin:0 auto;display:grid;grid-template-columns:repeat(2,minmax(0,1fr));gap:14px;",
      shiny::div(
        style = "grid-column:1 / -1;border:1px solid var(--border);border-radius:var(--bl-r-lg);background:var(--card);padding:16px 18px;",
        shiny::div(
          style = "display:flex;align-items:center;justify-content:space-between;gap:8px;margin-bottom:14px;",
          shiny::span(bl_i18n("omni_insights_years", lang), `data-i18n` = "omni_insights_years", style = "font-size:0.88rem;font-weight:600;color:var(--text-primary);"),
          clear_yr_btn
        ),
        shiny::div(style = "display:flex;align-items:flex-end;gap:6px;overflow-x:auto;padding-top:4px;min-height:142px;", year_bars)
      ),
      shiny::div(
        style = "border:1px solid var(--border);border-radius:var(--bl-r-lg);background:var(--card);padding:16px 18px;",
        shiny::div(bl_i18n("omni_insights_sources", lang), `data-i18n` = "omni_insights_sources", style = "font-size:0.88rem;font-weight:600;color:var(--text-primary);margin-bottom:14px;"),
        src_bars
      ),
      shiny::div(
        style = "border:1px solid var(--border);border-radius:var(--bl-r-lg);background:var(--card);padding:16px 18px;",
        shiny::div(bl_i18n("omni_insights_completeness", lang), `data-i18n` = "omni_insights_completeness", style = "font-size:0.88rem;font-weight:600;color:var(--text-primary);margin-bottom:14px;"),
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

  shiny::observeEvent(input$omniShowRCodeBtn, {
    lang <- get_lang()
    shiny::showModal(shiny::modalDialog(
      title = bl_i18n("omni_modal_rcode_title", lang),
      size = "l",
      easyClose = TRUE,
      shiny::tags$pre(
        style = "background:var(--surface-soft);color:var(--text-primary);border:1px solid var(--border);padding:12px;border-radius:8px;font-family:var(--font-mono);font-size:0.821rem;overflow-x:auto;",
        build_reproducible_r_code()
      ),
      footer = shiny::modalButton("Fechar")
    ))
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

  shiny::observeEvent(input$omniThesaurusInput, {
    omni_thesaurus_text(as.character(input$omniThesaurusInput))
  })

  shiny::observeEvent(input$omniOpenThesaurusModal, {
    shiny::showModal(shiny::modalDialog(
      title = "Tesauro VOSviewer (thesaurus.txt)",
      size = "m",
      easyClose = TRUE,
      shiny::p(
        style = "font-size:0.86rem;color:var(--text-muted);margin:0 0 8px;",
        "Padronize variantes de palavras-chave (DE/ID) ou peri\u00f3dicos (SO) no formato: termo original ; termo padronizado"
      ),
      shiny::tags$textarea(
        id = "omniThesaurusInput",
        rows = "6",
        class = "form-control",
        style = "width:100%;font-family:var(--font-mono);font-size:0.80rem;",
        omni_thesaurus_text()
      ),
      footer = shiny::tagList(
        shiny::tags$button(
          type = "button",
          class = "btn-subtle",
          onclick = "var el=document.getElementById('omniDownloadThesaurus'); if(el) el.click();",
          bl_icon("download", 13),
          "Baixar thesaurus.txt"
        ),
        shiny::actionButton("omniApplyThesaurusBtn", "Aplicar ao corpus", class = "btn-primary-clean"),
        shiny::modalButton("Fechar")
      )
    ))
  })

  shiny::observeEvent(input$omniApplyThesaurusBtn, {
    df <- ensure_bl_ids(omni_data())
    if (is.null(df) || nrow(df) == 0L) {
      shiny::showNotification("Carregue um corpus antes de aplicar o tesauro.", type = "warning")
      return()
    }
    txt_src <- if (!is.null(input$omniThesaurusInput)) as.character(input$omniThesaurusInput) else omni_thesaurus_text()
    omni_thesaurus_text(txt_src)
    raw_lines <- unlist(strsplit(txt_src, "\r?\n"))
    raw_lines <- trimws(raw_lines[nzchar(trimws(raw_lines))])
    n_rep <- 0L
    for (ln in raw_lines) {
      kv <- trimws(unlist(strsplit(ln, "[\t;]")))
      if (length(kv) >= 2L && nzchar(kv[1L]) && nzchar(kv[2L])) {
        pat <- gsub("([.|()\\^{}+$*?\\[\\]\\\\])", "\\\\\\1", kv[1L], perl = TRUE)
        for (col in intersect(c("DE", "ID", "SO"), names(df))) {
          hits <- grepl(pat, df[[col]], ignore.case = TRUE)
          if (any(hits)) {
            df[[col]] <- gsub(pat, toupper(kv[2L]), df[[col]], ignore.case = TRUE)
            n_rep <- n_rep + sum(hits)
          }
        }
      }
    }
    omni_data(df)
    sync_active_to_values()
    persist_current_session(create_new = FALSE)
    shiny::removeModal()
    shiny::showNotification(sprintf("Tesauro aplicado (%d campos padronizados).", n_rep), type = "message")
  })

  output$omniDownloadThesaurus <- shiny::downloadHandler(
    filename = function() paste0("vosviewer_thesaurus_", format(Sys.Date(), "%Y%m%d"), ".txt"),
    content = function(file) {
      txt_src <- if (!is.null(input$omniThesaurusInput)) as.character(input$omniThesaurusInput) else omni_thesaurus_text()
      raw_lines <- unlist(strsplit(txt_src, "\r?\n"))
      raw_lines <- trimws(raw_lines[nzchar(trimws(raw_lines))])
      out <- c("label\treplace by")
      for (ln in raw_lines) {
        kv <- trimws(unlist(strsplit(ln, "[\t;]")))
        if (length(kv) >= 2L) out <- c(out, paste(kv[1L], kv[2L], sep = "\t"))
      }
      writeLines(out, con = file, useBytes = TRUE)
    }
  )

  # Step 4: Analytical Readiness Matrix + PRISMA-S Narrative + Export Workbench
  shiny::observeEvent(input$omniStep4DocSwitch, {
    omni_step4_doc_tab(as.character(input$omniStep4DocSwitch))
  })

  output$omniStep4WorkbenchUI <- shiny::renderUI({
    inc <- active_included_data()
    n_inc <- if (!is.null(inc)) nrow(inc) else 0L
    n_exc <- length(omni_excluded_ids())
    n_may <- length(omni_maybe_ids())
    aud <- omni_audit()

    pct_col <- function(col) {
      if (is.null(inc) || nrow(inc) == 0L || !col %in% names(inc)) return(0L)
      vals <- trimws(as.character(inc[[col]]))
      round(100 * sum(!is.na(vals) & nzchar(vals) & toupper(vals) != "NA" & toupper(vals) != "N/A") / nrow(inc))
    }

    p_au <- pct_col("AU")
    p_de <- max(pct_col("DE"), pct_col("AB"))
    p_cr <- pct_col("CR")

    srcs <- if (!is.null(input$omniSources) && length(input$omniSources) > 0L) toupper(input$omniSources) else "N/A"
    raw_n <- if (!is.null(aud) && !is.null(aud$raw_total)) aud$raw_total else (n_inc + n_exc)
    dup_n <- if (!is.null(aud) && !is.null(aud$duplicates_removed)) aud$duplicates_removed else 0L
    bool_str <- if (!is.null(aud) && !is.null(aud$boolean_string)) aud$boolean_string else (if (!is.null(input$omniQuery)) input$omniQuery else "")

    prisma_narrative <- paste0(
      "RELATO METODOLOGICO (PRISMA-S & PRISMA 2020)\n",
      sprintf("Data da execucao: %s | Motor: bibliolatam v1.1.0\n\n", format(Sys.Date(), "%Y-%m-%d")),
      sprintf("1. Fontes de informacao consultadas (PRISMA-S Itens 1-5):\n   %s.\n\n", paste(srcs, collapse = ", ")),
      sprintf("2. Estrategia booleana compilada (PRISMA-S Item 8):\n   %s\n\n", bool_str),
      "3. Contabilidade do fluxo de selecao (PRISMA 2020):\n",
      sprintf("   - Registros brutos recuperados: n = %d\n", raw_n),
      sprintf("   - Duplicatas removidas (DOI exato + similaridade de titulo): n = %d\n", dup_n),
      sprintf("   - Excluidos manualmente na triagem: n = %d\n", n_exc),
      sprintf("   - Marcados para revisao adicional (Duvida): n = %d\n", n_may),
      sprintf("   - Estudos incluidos no corpus cientometrico final: n = %d\n", n_inc)
    )

    doc_tab <- omni_step4_doc_tab()
    doc_text <- if (identical(doc_tab, "r")) build_reproducible_r_code() else prisma_narrative

    shiny::div(
      # Readiness Matrix
      shiny::div(
        style = "border:1px solid var(--border);background:var(--card);border-radius:10px;overflow:hidden;margin-bottom:16px;",
        shiny::div(
          style = "padding:8px 12px;border-bottom:1px solid var(--border);background:var(--surface-soft);display:flex;justify-content:space-between;",
          shiny::strong("Matriz de Prontid\u00e3o Anal\u00edtica (Bibliometrix & VOSviewer)", style = "font-size:0.857rem;"),
          shiny::span(sprintf("%d estudos inclu\u00eddos", n_inc), style = "font-family:var(--font-sans);font-variant-numeric:tabular-nums;font-size:0.786rem;font-weight:500;color:var(--dw-accent);")
        ),
        shiny::tags$table(
          class = "dw-grid-table",
          shiny::tags$thead(
            shiny::tags$tr(
              shiny::tags$th("Fam\u00edlia de An\u00e1lise"),
              shiny::tags$th("Campos Cr\u00edticos"),
              shiny::tags$th("Cobertura"),
              shiny::tags$th("Status Metodol\u00f3gico")
            )
          ),
          shiny::tags$tbody(
            shiny::tags$tr(
              shiny::tags$td("Produ\u00e7\u00e3o anual, Autoria, Lotka & Bradford"),
              shiny::tags$td(style = "font-family:var(--font-sans);font-size:0.786rem;color:var(--text-muted);", "AU, PY, SO"),
              shiny::tags$td(style = "font-family:var(--font-sans);font-variant-numeric:tabular-nums;font-weight:500;", sprintf("%d%%", p_au)),
              shiny::tags$td(if (n_inc > 0L) "Pronto para execu\u00e7\u00e3o" else "Aguardando coleta")
            ),
            shiny::tags$tr(
              shiny::tags$td("Co-ocorr\u00eancia lexical & Mapa Tem\u00e1tico"),
              shiny::tags$td(style = "font-family:var(--font-sans);font-size:0.786rem;color:var(--text-muted);", "DE, ID, AB"),
              shiny::tags$td(style = "font-family:var(--font-sans);font-variant-numeric:tabular-nums;font-weight:500;", sprintf("%d%%", p_de)),
              shiny::tags$td(if (p_de >= 60L) "Cobertura adequada" else "Cobertura baixa de descritores/resumos")
            ),
            shiny::tags$tr(
              shiny::tags$td("Co-cita\u00e7\u00e3o & Acoplamento Bibliogr\u00e1fico"),
              shiny::tags$td(style = "font-family:var(--font-sans);font-size:0.786rem;color:var(--text-muted);", "CR (Cited Refs)"),
              shiny::tags$td(style = "font-family:var(--font-sans);font-variant-numeric:tabular-nums;font-weight:500;", sprintf("%d%%", p_cr)),
              shiny::tags$td(if (p_cr >= 50L) "Pronto para redes de cita\u00e7\u00e3o" else "Ative 'Refs. JATS (CR)' em Configurar bases para enriquecer artigos SciELO")
            )
          )
        )
      ),

      shiny::fluidRow(
        shiny::column(
          width = 5,
          shiny::div(
            class = "dw-box",
            shiny::div(class = "dw-sec-head", shiny::h4("Pacotes de Sa\u00edda", class = "dw-sec-title")),
            shiny::actionButton("omniStep4LoadBtn", sprintf("Carregar no Biblioshiny (%d obras)", n_inc), class = "btn-primary-clean", style = "width:100%;margin-bottom:8px;", onclick = "$('#omniReloadBiblioshinyBtn').click();"),
            shiny::div(
              style = "display:grid;grid-template-columns:1fr 1fr;gap:6px;",
              shiny::tags$button(type = "button", class = "btn-subtle", onclick = "document.getElementById('omniDownloadRData').click();", "Bibliometrix (.RData)"),
              shiny::tags$button(type = "button", class = "btn-subtle", onclick = "document.getElementById('omniDownloadCSV').click();", "Planilha (.CSV)"),
              shiny::tags$button(type = "button", class = "btn-subtle", onclick = "document.getElementById('omniDownloadRIS').click();", "Zotero / Rayyan (.RIS)"),
              shiny::tags$button(type = "button", class = "btn-subtle", onclick = "document.getElementById('omniDownloadBib').click();", "LaTeX / JabRef (.BIB)"),
              shiny::tags$button(type = "button", class = "btn-subtle", onclick = "document.getElementById('omniDownloadPrisma').click();", "Auditoria PRISMA (.JSON)"),
              shiny::tags$button(type = "button", class = "btn-subtle", onclick = "document.getElementById('omniDownloadThesaurus').click();", "VOSviewer (thesaurus)")
            )
          )
        ),
        shiny::column(
          width = 7,
          shiny::div(
            style = "border:1px solid var(--border);background:var(--card);border-radius:10px;overflow:hidden;",
            shiny::div(
              style = "display:grid;grid-template-columns:1fr 1fr;height:30px;border-bottom:1px solid var(--border);background:var(--surface-soft);",
              shiny::tags$button(
                type = "button",
                class = if (identical(doc_tab, "prisma")) "dw-subtab-btn active" else "dw-subtab-btn",
                onclick = "Shiny.setInputValue('omniStep4DocSwitch', 'prisma', {priority:'event'})",
                "Texto PRISMA-S (Artigo)"
              ),
              shiny::tags$button(
                type = "button",
                class = if (identical(doc_tab, "r")) "dw-subtab-btn active" else "dw-subtab-btn",
                onclick = "Shiny.setInputValue('omniStep4DocSwitch', 'r', {priority:'event'})",
                "Script R Reprodut\u00edvel"
              )
            ),
            shiny::tags$pre(
              style = "margin:0;padding:12px;font-family:var(--font-mono);font-size:0.786rem;line-height:1.5;overflow-x:auto;white-space:pre-wrap;background:var(--card);color:var(--text-primary);border:none;",
              doc_text
            )
          )
        )
      )
    )
  })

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

  output$omniLoadSection <- shiny::renderUI({
    df <- omni_data()
    if (is.null(df) || nrow(df) == 0L) return(NULL)
    lang <- get_lang()
    inc <- active_included_data()
    n_inc <- if (!is.null(inc)) nrow(inc) else 0L
    n_exc <- length(omni_excluded_ids())
    ses_num <- omni_active_session_num()
    ses_tag <- if (!is.na(ses_num)) sprintf("Sess\u00e3o #%d salva", ses_num) else "Salvo localmente"

    menu_item <- function(ico_name, label, tag_txt, onclick_js) {
      shiny::tags$button(
        type = "button",
        class = "bl-menu-item",
        onclick = onclick_js,
        shiny::span(class = "bl-menu-item-left", bl_icon(ico_name, 14), shiny::span(label)),
        if (nzchar(tag_txt)) shiny::span(class = "bl-menu-item-tag", tag_txt) else NULL
      )
    }

    shiny::div(
      class = "bl-footer-bar",
      shiny::div(
        style = "display:flex;align-items:center;gap:10px;min-width:0;",
        shiny::span(
          class = "dw-mono-tag",
          style = "white-space:nowrap;overflow:hidden;text-overflow:ellipsis;",
          sprintf("%d inclu\u00eddos%s \u00b7 %s", n_inc, if (n_exc > 0L) sprintf(" \u00b7 %d exclu\u00eddos", n_exc) else "", ses_tag)
        )
      ),
      shiny::div(
        class = "bl-menu-wrap",
        # Hidden canonical Shiny download/action controls (preserves handlers & test contracts)
        shiny::div(
          class = "sr-only-shiny",
          shiny::downloadButton("omniDownloadCSV", label = bl_i18n("download_csv", lang)),
          shiny::downloadButton("omniDownloadRData", label = bl_i18n("export_rdata", lang)),
          shiny::downloadButton("omniDownloadRIS", label = bl_i18n("export_ris_btn", lang)),
          shiny::downloadButton("omniDownloadBib", label = bl_i18n("export_bib_btn", lang)),
          shiny::downloadButton("omniDownloadPrisma", label = bl_i18n("export_prisma_btn", lang)),
          shiny::downloadButton("omniDownloadThesaurus", label = "Baixar thesaurus.txt"),
          shiny::actionButton("omniReloadBiblioshinyBtn", label = bl_i18n("reload_biblioshiny", lang))
        ),
        shiny::div(
          id = "dwDataMenuPopover",
          class = "bl-menu-popover",
          role = "menu",
          shiny::div(
            class = "bl-menu-group",
            shiny::div(class = "bl-menu-group-lbl", "Salvar"),
            menu_item("history", "Salvar sess\u00e3o", "local", "if(window.Shiny) Shiny.setInputValue('omniQuickSaveSessionBtn', Date.now(), {priority:'event'});"),
            menu_item("download", "Baixar projeto", ".rds", "var el=document.getElementById('omniDownloadProject'); if(el) el.click();")
          ),
          shiny::div(
            class = "bl-menu-group",
            shiny::div(class = "bl-menu-group-lbl", sprintf("Exportar (%d)", n_inc)),
            menu_item("file-text", "Planilha CSV", ".csv", "var el=document.getElementById('omniDownloadCSV'); if(el) el.click();"),
            menu_item("layers", "Bibliometrix", ".RData", "var el=document.getElementById('omniDownloadRData'); if(el) el.click();"),
            menu_item("download", "Zotero / Rayyan", ".ris", "var el=document.getElementById('omniDownloadRIS'); if(el) el.click();"),
            menu_item("code", "BibTeX", ".bib", "var el=document.getElementById('omniDownloadBib'); if(el) el.click();"),
            menu_item("check-circle", "Relato PRISMA", ".json", "var el=document.getElementById('omniDownloadPrisma'); if(el) el.click();"),
            menu_item("sliders", "Tesauro VOSviewer", ".txt", "if(window.Shiny) Shiny.setInputValue('omniOpenThesaurusModal', Date.now(), {priority:'event'});"),
            menu_item("external-link", "Abrir no Biblioshiny", "R", "var el=document.getElementById('omniReloadBiblioshinyBtn'); if(el) el.click();"),
            menu_item("code", "C\u00f3digo R", ".R", "var el=document.getElementById('omniShowRCodeBtn'); if(el) el.click();"),
            menu_item("bar-chart", "Qualidade & PRISMA-S", "painel", "if(window.setBibliolatamStep) window.setBibliolatamStep('4'); else window.activateOmniInternalStep('4');")
          ),
          shiny::div(
            class = "bl-menu-group",
            shiny::div(class = "bl-menu-group-lbl", "Importar"),
            menu_item("upload", "Abrir projeto", ".rds", "if(window.Shiny) Shiny.setInputValue('omniRequestImportAction', {mode:'project', ts:Date.now()}, {priority:'event'});"),
            menu_item("upload", "Importar arquivos", ".ris/.bib", "if(window.Shiny) Shiny.setInputValue('omniRequestImportAction', {mode:'files', ts:Date.now()}, {priority:'event'});")
          )
        ),
        shiny::tags$button(
          type = "button",
          id = "dwDataMenuBtn",
          class = "bl-cta-pill",
          bl_icon("download", 14),
          shiny::span("Exportar & Dados"),
          bl_icon("chevron-down", 13, "bl-cta-chev")
        )
      )
    )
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

  output$omniDownloadCSV <- shiny::downloadHandler(
    filename = function() paste0("omnisearch_results_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) {
      df <- strip_internal_cols(active_included_data())
      if (!is.null(df)) {
        csv_sep <- if (!is.null(input$omniCsvSep) && identical(input$omniCsvSep, ";")) ";" else ","
        use_bom <- isTRUE(input$omniCsvBom)
        if (use_bom) {
          tmp_csv <- tempfile(fileext = ".csv")
          on.exit(unlink(tmp_csv), add = TRUE)
          utils::write.table(df, file = tmp_csv, sep = csv_sep, row.names = FALSE, col.names = TRUE, qmethod = "double", na = "")
          raw_csv <- readBin(tmp_csv, what = "raw", n = file.info(tmp_csv)$size)
          bom_bytes <- as.raw(c(0xef, 0xbb, 0xbf))
          con <- file(file, open = "wb")
          on.exit(close(con), add = TRUE)
          writeBin(c(bom_bytes, raw_csv), con)
        } else {
          utils::write.table(df, file = file, sep = csv_sep, row.names = FALSE, col.names = TRUE, qmethod = "double", na = "")
        }
      }
    }
  )

  output$omniDownloadRData <- shiny::downloadHandler(
    filename = function() paste0("omnisearch_results_", format(Sys.Date(), "%Y%m%d"), ".RData"),
    content = function(file) {
      M <- strip_internal_cols(active_included_data())
      if (!is.null(M)) save(M, file = file)
    }
  )

  output$omniDownloadRIS <- shiny::downloadHandler(
    filename = function() paste0("omnisearch_results_", format(Sys.Date(), "%Y%m%d"), ".ris"),
    content = function(file) {
      df <- strip_internal_cols(active_included_data())
      if (!is.null(df) && nrow(df) > 0L) export_ris(df, file)
    }
  )

  output$omniDownloadBib <- shiny::downloadHandler(
    filename = function() paste0("omnisearch_results_", format(Sys.Date(), "%Y%m%d"), ".bib"),
    content = function(file) {
      df <- strip_internal_cols(active_included_data())
      if (!is.null(df) && nrow(df) > 0L) export_bibtex(df, file)
    }
  )

  output$omniDownloadPrisma <- shiny::downloadHandler(
    filename = function() paste0("omnisearch_prisma_report_", format(Sys.Date(), "%Y%m%d"), ".json"),
    content = function(file) {
      inc <- strip_internal_cols(active_included_data())
      excl <- active_excluded_data()
      if (!is.null(inc)) export_prisma_report(inc, excluded_df = excl, audit = omni_audit(), file = file)
    }
  )

  shiny::observeEvent(input$omniReloadBiblioshinyBtn, {
    df <- strip_internal_cols(active_included_data())
    lang <- get_lang()
    if (!is.null(df) && nrow(df) > 0L) {
      if (!is.null(values)) values$M <- df
      shiny::showNotification(sprintf(bl_i18n("omni_success_loaded", lang), nrow(df)), type = "message")
    }
  })
}
