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
    shiny::tags$style(shiny::HTML(
      ".bl-help-badge {
         position: relative;
         display: inline-flex;
         align-items: center;
         justify-content: center;
         width: 15px;
         height: 15px;
         margin-left: 4px;
         font-family: var(--font-mono, monospace);
         font-size: 0.714rem;
         font-weight: 600;
         line-height: 1;
         color: var(--text-muted, #687078);
         background-color: var(--surface-soft, #f7f8f9);
         border: 1px solid var(--border, #dce1e5);
         border-radius: 2px;
         cursor: help;
         vertical-align: middle;
         user-select: none;
       }
       .bl-help-badge:hover,
       .bl-help-badge:focus {
         background-color: var(--dw-accent, #1d81a2);
         color: #ffffff;
         border-color: var(--dw-accent, #1d81a2);
         outline: none;
       }
       .bl-help-tooltip {
         visibility: hidden;
         opacity: 0;
         pointer-events: none;
         position: absolute;
         bottom: calc(100% + 7px);
         left: 50%;
         transform: translateX(-50%);
         width: 256px;
         max-width: 78vw;
         padding: 8px 10px;
         background-color: #18181b;
         color: #f4f4f5;
         border: 1px solid rgba(255,255,255,0.16);
         border-radius: 2px;
         box-shadow: 0 8px 20px rgba(0, 0, 0, 0.22);
         font-family: var(--font-sans, sans-serif);
         font-size: 0.821rem;
         font-weight: 400;
         line-height: 1.42;
         text-align: left;
         white-space: normal;
         z-index: 99999;
         transition: opacity 0.12s ease, visibility 0.12s ease;
       }
       .bl-help-tooltip::after {
         content: '';
         position: absolute;
         top: 100%;
         left: calc(50% - var(--bl-arrow-dx, 0px));
         margin-left: -5px;
         border-width: 5px;
         border-style: solid;
         border-color: #18181b transparent transparent transparent;
       }
       .bl-help-tooltip.bl-tip-bottom {
         bottom: auto;
         top: calc(100% + 7px);
       }
       .bl-help-tooltip.bl-tip-bottom::after {
         top: auto;
         bottom: 100%;
         border-color: transparent transparent #18181b transparent;
       }
       .bl-help-badge:hover .bl-help-tooltip,
       .bl-help-badge:focus .bl-help-tooltip {
         visibility: visible;
         opacity: 1;
       }
       .dw-omni-subbar {
         height: 34px;
         padding: 0 12px;
         border-bottom: 1px solid var(--border, #dce1e5);
         background: var(--surface-soft, #f7f8f9);
         display: flex;
         align-items: center;
         justify-content: space-between;
         gap: 12px;
       }
       .dw-omni-title-wrap {
         display: flex;
         align-items: baseline;
         gap: 10px;
         min-width: 0;
         overflow: hidden;
       }
       .dw-inline-h1 {
         font-size: 0.893rem;
         font-weight: 600;
         color: var(--text-primary, #18181b);
         margin: 0;
         white-space: nowrap;
       }
       .dw-inline-banner {
         font-size: 0.821rem;
         color: var(--text-muted, #687078);
         white-space: nowrap;
         overflow: hidden;
         text-overflow: ellipsis;
         margin: 0;
       }
       .dw-conn-table {
         width: 100%;
         border-collapse: collapse;
         border: 1px solid var(--border, #dce1e5);
         font-size: 0.821rem;
         background: var(--bg, #ffffff);
       }
       .dw-conn-table th {
         background: var(--surface-soft, #f7f8f9);
         color: var(--text-muted, #687078);
         font-weight: 600;
         font-size: 0.75rem;
         padding: 4px 6px;
         border-bottom: 1px solid var(--border, #dce1e5);
         text-align: left;
       }
       .dw-conn-table td {
         padding: 4px 6px;
         border-bottom: 1px solid var(--border, #dce1e5);
       }
       .dw-conn-table tr:last-child td { border-bottom: none; }
       .dw-chip-mono {
         appearance: none;
         border: 1px solid var(--border, #dce1e5);
         border-radius: 2px;
         background: var(--bg, #ffffff);
         color: var(--text-body, #27272a);
         font-family: var(--font-mono, monospace);
         font-size: 0.75rem;
         padding: 2px 6px;
         cursor: pointer;
       }
       .dw-chip-mono:hover {
         background: var(--surface-soft, #f7f8f9);
         border-color: var(--border-strong, #bfc7cf);
       }
       .bl-year-bar-btn {
         border: none;
         background: transparent;
         padding: 0;
         cursor: pointer;
       }
       .dw-step-view { display: none; }
       .dw-step-view.active { display: block; }"
    )),

    shiny::div(
      id = "omnisearchPanel",

      # Accessible metadata anchor preserved for tests & screen readers (saves vertical space for table)
      shiny::div(
        class = "sr-only-shiny",
        shiny::tags$h1(bl_i18n("omni_title", lang), `data-i18n` = "omni_title"),
        shiny::p(bl_i18n("omni_banner", lang), `data-i18n` = "omni_banner")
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
            # LEFT PANE: Rectangular Sub-Tabs (Consulta | Fontes | Limpeza | <<)
            # -----------------------------------------------------------------
            shiny::tags$aside(
              class = "dw-left-pane",
              shiny::div(
                class = "dw-subtabs",
                shiny::tags$button(
                  type = "button",
                  id = "dwLTabQuery",
                  class = "dw-subtab-btn active",
                  `data-ltab` = "query",
                  shiny::span(bl_i18n("dw_ltab_query", lang), `data-i18n` = "dw_ltab_query")
                ),
                shiny::tags$button(
                  type = "button",
                  id = "dwLTabSources",
                  class = "dw-subtab-btn",
                  `data-ltab` = "sources",
                  shiny::span(bl_i18n("dw_ltab_sources", lang), `data-i18n` = "dw_ltab_sources"),
                  " (",
                  shiny::span(id = "omniSelectedSourcesCount", class = "tabular", "4"),
                  ")"
                ),
                shiny::tags$button(
                  type = "button",
                  id = "dwLTabClean",
                  class = "dw-subtab-btn",
                  `data-ltab` = "clean",
                  shiny::span(bl_i18n("dw_ltab_clean", lang), `data-i18n` = "dw_ltab_clean")
                ),
                shiny::tags$button(
                  type = "button",
                  id = "dwLeftMinBtn",
                  class = "dw-pane-min-btn",
                  title = "Minimizar barra lateral esquerda",
                  "\u00ab"
                )
              ),

              shiny::div(
                class = "dw-left-scroll",

                # SUB-TAB 1: CONSULTA (Boolean Blocks + Scope + Period + Trilingual + Term Mining)
                shiny::div(
                  id = "dwLPanelQuery",
                  shiny::div(
                    class = "dw-pane-section",
                    shiny::div(
                      class = "dw-sec-head",
                      shiny::h4(bl_i18n("dw_sec_boolean", lang), `data-i18n` = "dw_sec_boolean", class = "dw-sec-title"),
                      shiny::tags$button(
                        type = "button",
                        id = "dwToggleRawQuery",
                        class = "btn-reset",
                        style = "font-size:0.786rem;color:var(--dw-accent);",
                        "String livre"
                      )
                    ),

                    shiny::div(
                      id = "dwStructuredQueryWrap",
                      shiny::div(
                        style = "margin-bottom:7px;",
                        shiny::div(
                          style = "display:flex;justify-content:space-between;font-size:0.786rem;color:var(--text-muted);margin-bottom:2px;",
                          shiny::span(bl_i18n("dw_block1_lbl", lang), `data-i18n` = "dw_block1_lbl"),
                          shiny::span(class = "dw-mono-tag", "AND / frase")
                        ),
                        shiny::tags$input(
                          id = "omniQuery",
                          type = "text",
                          class = "form-control",
                          style = "font-family:var(--font-mono);font-size:0.821rem;width:100%;",
                          placeholder = bl_i18n("omni_query_ph", lang),
                          `data-i18n-ph` = "omni_query_ph",
                          autocomplete = "off"
                        )
                      ),

                      shiny::div(
                        style = "margin-bottom:7px;",
                        shiny::div(
                          style = "display:flex;justify-content:space-between;font-size:0.786rem;color:var(--text-muted);margin-bottom:2px;",
                          shiny::span(
                            shiny::strong("AND ", style = "font-family:var(--font-mono);color:var(--text-primary);"),
                            shiny::span(bl_i18n("dw_block2_lbl", lang), `data-i18n` = "dw_block2_lbl")
                          ),
                          shiny::span(class = "dw-mono-tag", "opcional")
                        ),
                        shiny::tags$input(
                          id = "omniBlock2And",
                          type = "text",
                          class = "form-control",
                          style = "font-family:var(--font-mono);font-size:0.821rem;width:100%;",
                          placeholder = "ex: avaliacao, gestao, SUS"
                        )
                      ),

                      shiny::div(
                        style = "margin-bottom:7px;",
                        shiny::div(
                          style = "display:flex;justify-content:space-between;font-size:0.786rem;color:var(--text-muted);margin-bottom:2px;",
                          shiny::span(
                            shiny::strong("OR ", style = "font-family:var(--font-mono);color:var(--text-primary);"),
                            shiny::span(bl_i18n("omni_synonyms_label", lang), `data-i18n` = "omni_synonyms_label"),
                            bl_help_badge("omni_help_synonyms", lang)
                          )
                        ),
                        shiny::tags$input(
                          id = "omniSynonyms",
                          type = "text",
                          class = "form-control",
                          style = "font-family:var(--font-mono);font-size:0.821rem;width:100%;",
                          placeholder = bl_i18n("omni_synonyms_ph", lang),
                          `data-i18n-ph` = "omni_synonyms_ph"
                        )
                      ),

                      shiny::div(
                        shiny::div(
                          style = "display:flex;justify-content:space-between;font-size:0.786rem;color:var(--text-muted);margin-bottom:2px;",
                          shiny::span(
                            shiny::strong("NOT ", style = "font-family:var(--font-mono);color:var(--warn-accent);"),
                            shiny::span(bl_i18n("omni_exclude_label", lang), `data-i18n` = "omni_exclude_label"),
                            bl_help_badge("omni_help_exclude", lang)
                          ),
                          shiny::span(class = "dw-mono-tag", "mem\u00f3ria + API")
                        ),
                        shiny::tags$input(
                          id = "omniExcludeTerms",
                          type = "text",
                          class = "form-control",
                          style = "font-family:var(--font-mono);font-size:0.821rem;width:100%;",
                          placeholder = bl_i18n("omni_exclude_ph", lang),
                          `data-i18n-ph` = "omni_exclude_ph"
                        )
                      )
                    ),

                    shiny::div(
                      id = "dwRawQueryWrap",
                      style = "display:none;",
                      shiny::tags$textarea(
                        id = "omniRawQueryPreview",
                        rows = "4",
                        class = "form-control",
                        style = "width:100%;font-family:var(--font-mono);font-size:0.821rem;",
                        placeholder = "(\"saude publica\" OR \"atencao primaria\") NOT (veterinaria)"
                      )
                    )
                  ),

                  # Datawrapper 2-column horizontal property rows (Scope, Period, Multilingual)
                  shiny::div(
                    class = "dw-pane-section",
                    shiny::div(
                      class = "prop-row",
                      shiny::tags$label(class = "prop-label", bl_i18n("omni_field_label", lang), `data-i18n` = "omni_field_label", `for` = "omniFieldScope"),
                      shiny::selectInput(
                        "omniFieldScope",
                        label = NULL,
                        choices = c(
                          "Todos (TI/AB/DE)" = "all",
                          "Apenas T\u00edtulo (TI)" = "title",
                          "Autor (AU)" = "author",
                          "Peri\u00f3dico / Inst. (SO)" = "source"
                        ),
                        selected = "all",
                        selectize = FALSE,
                        width = "100%"
                      )
                    ),
                    shiny::div(
                      class = "prop-row",
                      shiny::tags$label(class = "prop-label", "Per\u00edodo (PY)"),
                      shiny::div(
                        style = "display:grid;grid-template-columns:1fr auto 1fr;align-items:center;gap:5px;",
                        shiny::numericInput("omniYearStart", label = NULL, value = NA, min = 1900, max = 2030, width = "100%"),
                        shiny::span(style = "color:var(--text-muted);", "\u2013"),
                        shiny::numericInput("omniYearEnd", label = NULL, value = NA, min = 1900, max = 2030, width = "100%")
                      )
                    ),
                    shiny::div(
                      class = "dw-check-row",
                      style = "margin-top:4px;",
                      shiny::span(
                        shiny::span(bl_i18n("omni_expand_short", lang), `data-i18n` = "omni_expand_short"),
                        bl_help_badge("omni_help_expand", lang)
                      ),
                      shiny::checkboxInput("omniExpandLang", label = NULL, value = FALSE, width = "auto")
                    ),
                    shiny::uiOutput("omniMultilingualPreviewUI")
                  ),

                  # Co-occurrence Term Mining (litsearchr-style) / Initial Seed Queries
                  shiny::div(
                    class = "dw-pane-section",
                    style = "border-bottom:none;",
                    shiny::uiOutput("omniSuggestedTermsUI")
                  )
                ),

                # SUB-TAB 2: FONTES (PRISMA-S Connector Matrix + SciELO/OpenAlex Contextual + Local File Merge)
                shiny::div(
                  id = "dwLPanelSources",
                  style = "display:none;",
                  shiny::div(
                    class = "dw-pane-section",
                    shiny::div(
                      class = "dw-sec-head",
                      shiny::h4("Conectores Online (PRISMA-S)", class = "dw-sec-title"),
                      shiny::div(
                        style = "display:flex;gap:8px;font-size:0.786rem;",
                        shiny::tags$button(type = "button", id = "dwSrcAllBtn", class = "btn-reset", style = "color:var(--dw-accent);", "Todos"),
                        shiny::tags$button(type = "button", id = "dwSrcNoneBtn", class = "btn-reset", style = "color:var(--text-muted);", "Nenhum")
                      )
                    ),
                    shiny::tags$table(
                      class = "dw-conn-table",
                      shiny::tags$thead(
                        shiny::tags$tr(
                          shiny::tags$th("Base"),
                          shiny::tags$th("Interface / API"),
                          shiny::tags$th(style = "text-align:center;", title = "Suporte a Refer\u00eancias Citadas (CR)", "CR")
                        )
                      ),
                      shiny::tags$tbody(
                        id = "dwConnectorsTbody",
                        shiny::tags$tr(
                          shiny::tags$td(shiny::tags$label(
                            style = "margin:0;cursor:pointer;display:flex;align-items:center;gap:5px;font-weight:500;width:100%;",
                            shiny::tags$input(type = "checkbox", class = "dw-src-cb", value = "scielo", checked = "checked"),
                            "SciELO",
                            shiny::tags$span(class = "dw-src-cfg-pill is-active", `data-src-pill` = "scielo", `data-target` = "#dwCondScielo", title = "Sub-configura\u00e7\u00f5es abaixo", "config")
                          )),
                          shiny::tags$td(style = "font-family:var(--font-mono);font-size:0.75rem;color:var(--text-muted);", "Crossref + JATS"),
                          shiny::tags$td(style = "text-align:center;font-family:var(--font-mono);font-size:0.75rem;", "JATS")
                        ),
                        shiny::tags$tr(
                          shiny::tags$td(shiny::tags$label(
                            style = "margin:0;cursor:pointer;display:flex;align-items:center;gap:5px;font-weight:500;width:100%;",
                            shiny::tags$input(type = "checkbox", class = "dw-src-cb", value = "spell"),
                            "SPELL",
                            shiny::tags$span(class = "dw-src-cfg-pill", `data-src-pill` = "spell", `data-target` = "#dwCondSpell", title = "Sub-configura\u00e7\u00f5es abaixo", "config")
                          )),
                          shiny::tags$td(style = "font-family:var(--font-mono);font-size:0.75rem;color:var(--text-muted);", "Crossref ISSNs"),
                          shiny::tags$td(style = "text-align:center;font-family:var(--font-mono);font-size:0.75rem;color:var(--text-muted);", "\u2014")
                        ),
                        shiny::tags$tr(
                          shiny::tags$td(shiny::tags$label(
                            style = "margin:0;cursor:pointer;display:flex;align-items:center;gap:5px;font-weight:500;width:100%;",
                            shiny::tags$input(type = "checkbox", class = "dw-src-cb", value = "dialnet"),
                            "Dialnet",
                            shiny::tags$span(class = "dw-src-cfg-pill", `data-src-pill` = "dialnet", `data-target` = "#dwCondOpenAlex", title = "Sub-configura\u00e7\u00f5es abaixo", "config")
                          )),
                          shiny::tags$td(style = "font-family:var(--font-mono);font-size:0.75rem;color:var(--text-muted);", "OpenAlex S4306"),
                          shiny::tags$td(style = "text-align:center;font-family:var(--font-mono);font-size:0.75rem;", "Sim")
                        ),
                        shiny::tags$tr(
                          shiny::tags$td(shiny::tags$label(
                            style = "margin:0;cursor:pointer;display:flex;align-items:center;gap:5px;font-weight:500;width:100%;",
                            shiny::tags$input(type = "checkbox", class = "dw-src-cb", value = "bdtd", checked = "checked"),
                            "BDTD",
                            shiny::tags$span(class = "dw-src-cfg-pill is-active", `data-src-pill` = "bdtd", `data-target` = "#dwCondBdtd", title = "Sub-configura\u00e7\u00f5es abaixo", "config")
                          )),
                          shiny::tags$td(style = "font-family:var(--font-mono);font-size:0.75rem;color:var(--text-muted);", "IBICT VuFind"),
                          shiny::tags$td(style = "text-align:center;font-family:var(--font-mono);font-size:0.75rem;color:var(--text-muted);", "\u2014")
                        ),
                        shiny::tags$tr(
                          shiny::tags$td(shiny::tags$label(
                            style = "margin:0;cursor:pointer;display:flex;align-items:center;gap:5px;font-weight:500;width:100%;",
                            shiny::tags$input(type = "checkbox", class = "dw-src-cb", value = "teseo"),
                            "TESEO",
                            shiny::tags$span(class = "dw-src-cfg-pill", `data-src-pill` = "teseo", `data-target` = "#dwCondOpenAlex", title = "Sub-configura\u00e7\u00f5es abaixo", "config")
                          )),
                          shiny::tags$td(style = "font-family:var(--font-mono);font-size:0.75rem;color:var(--text-muted);", "OpenAlex ES"),
                          shiny::tags$td(style = "text-align:center;font-family:var(--font-mono);font-size:0.75rem;color:var(--text-muted);", "\u2014")
                        ),
                        shiny::tags$tr(
                          shiny::tags$td(shiny::tags$label(style = "margin:0;cursor:pointer;display:flex;align-items:center;gap:5px;font-weight:500;", shiny::tags$input(type = "checkbox", class = "dw-src-cb", value = "oasisbr", checked = "checked"), "Oasisbr")),
                          shiny::tags$td(style = "font-family:var(--font-mono);font-size:0.75rem;color:var(--text-muted);", "IBICT VuFind"),
                          shiny::tags$td(style = "text-align:center;font-family:var(--font-mono);font-size:0.75rem;color:var(--text-muted);", "\u2014")
                        ),
                        shiny::tags$tr(
                          shiny::tags$td(shiny::tags$label(style = "margin:0;cursor:pointer;display:flex;align-items:center;gap:5px;font-weight:500;", shiny::tags$input(type = "checkbox", class = "dw-src-cb", value = "lareferencia", checked = "checked"), "LA Referencia")),
                          shiny::tags$td(style = "font-family:var(--font-mono);font-size:0.75rem;color:var(--text-muted);", "VuFind Regional"),
                          shiny::tags$td(style = "text-align:center;font-family:var(--font-mono);font-size:0.75rem;color:var(--text-muted);", "\u2014")
                        )
                      )
                    ),

                    # Canonical checkboxGroupInput synced 2-way
                    shiny::div(
                      class = "sr-only-shiny",
                      shiny::checkboxGroupInput(
                        "omniSources",
                        label = NULL,
                        choices = c(
                          "SciELO (Journal Articles)" = "scielo",
                          "SPELL (BR Management & Accounting)" = "spell",
                          "Dialnet (Ibero-American Journals)" = "dialnet",
                          "BDTD (Theses & Dissertations)" = "bdtd",
                          "TESEO (Spanish Doctoral Theses)" = "teseo",
                          "Oasisbr (Brazilian Repositories)" = "oasisbr",
                          "LA Referencia (12 Latin American Countries)" = "lareferencia"
                        ),
                        selected = c("scielo", "bdtd", "oasisbr", "lareferencia"),
                        inline = TRUE
                      )
                    ),

                    shiny::div(
                      class = "prop-row",
                      style = "margin-top:8px;",
                      shiny::tags$label(class = "prop-label", bl_i18n("omni_limit", lang), `data-i18n` = "omni_limit", `for` = "omniLimit"),
                      shiny::numericInput("omniLimit", label = NULL, value = 50, min = 5, max = 500, step = 10, width = "100%")
                    )
                  ),

                  # Dynamic Per-Source Sub-Configurations (rendered only for checked sources with sub-settings)
                  shiny::div(
                    id = "dwSourceSubconfigsWrap",
                    class = "dw-pane-section",
                    shiny::div(
                      class = "dw-sec-head",
                      shiny::h4("Sub-configura\u00e7\u00f5es das Bases", class = "dw-sec-title"),
                      shiny::span(id = "dwActiveSubcfgCount", class = "dw-mono-tag", "2 ativas")
                    ),
                    shiny::div(
                      class = "dw-subcfg-stack",
                      # 1. SciELO Sub-Config
                      shiny::div(
                        id = "dwCondScielo",
                        class = "dw-subcfg-card",
                        shiny::div(
                          class = "dw-subcfg-head",
                          shiny::span(class = "dw-subcfg-title", shiny::span(class = "dw-subcfg-chev", "\u25be"), "SciELO"),
                          shiny::div(
                            style = "display:inline-flex;align-items:center;gap:6px;",
                            shiny::span(id = "dwScieloSummaryTag", class = "dw-mono-tag", "6 cole\u00e7\u00f5es"),
                            shiny::div(onclick = "event.stopPropagation();", bl_help_badge("omni_help_scielo_col", lang))
                          )
                        ),
                        shiny::div(
                          class = "dw-subcfg-body",
                          shiny::div(
                            class = "dw-check-row",
                            shiny::span(
                              shiny::span(bl_i18n("omni_enrich_short", lang), `data-i18n` = "omni_enrich_short"),
                              bl_help_badge("omni_help_enrich_cr", lang)
                            ),
                            shiny::checkboxInput("omniEnrichCR", label = NULL, value = FALSE, width = "auto")
                          ),
                          shiny::div(
                            style = "font-size:0.786rem;margin-top:4px;",
                            shiny::checkboxGroupInput(
                              "omniScieloCollections",
                              label = NULL,
                              choices = c(
                                "BR (10.1590)" = "br",
                                "CL (10.4067)" = "cl",
                                "ES (10.4321)" = "es",
                                "CR (10.15517)" = "cr",
                                "PE (10.17843)" = "pe",
                                "UY (10.26461)" = "uy"
                              ),
                              selected = c("br", "cl", "es", "cr", "pe", "uy"),
                              inline = TRUE
                            )
                          )
                        )
                      ),

                      # 2. SPELL Sub-Config (shown only when SPELL is checked)
                      shiny::div(
                        id = "dwCondSpell",
                        class = "dw-subcfg-card",
                        style = "display:none;",
                        shiny::div(
                          class = "dw-subcfg-head",
                          shiny::span(class = "dw-subcfg-title", shiny::span(class = "dw-subcfg-chev", "\u25be"), "SPELL / ANPAD"),
                          shiny::span(id = "dwSpellSummaryTag", class = "dw-mono-tag", "3 \u00e1reas (60)")
                        ),
                        shiny::div(
                          class = "dw-subcfg-body",
                          shiny::div(
                            style = "font-size:0.786rem;",
                            shiny::checkboxGroupInput(
                              "omniSpellAreas",
                              label = NULL,
                              choices = c(
                                "Administra\u00e7\u00e3o (44)" = "admin",
                                "Contabilidade (9)" = "contab",
                                "Turismo (7)" = "turismo"
                              ),
                              selected = c("admin", "contab", "turismo"),
                              inline = TRUE
                            )
                          ),
                          shiny::div(
                            style = "margin-top:5px;",
                            shiny::textInput(
                              "omniSpellIssns",
                              label = NULL,
                              value = "",
                              placeholder = "ISSNs espec\u00edficos (opcional, ex: 0034-7590)",
                              width = "100%"
                            )
                          )
                        )
                      ),

                      # 3. BDTD Sub-Config (shown when BDTD is checked)
                      shiny::div(
                        id = "dwCondBdtd",
                        class = "dw-subcfg-card",
                        shiny::div(
                          class = "dw-subcfg-head",
                          shiny::span(class = "dw-subcfg-title", shiny::span(class = "dw-subcfg-chev", "\u25be"), "BDTD (IBICT)"),
                          shiny::span(id = "dwBdtdSummaryTag", class = "dw-mono-tag", "Teses + Diss.")
                        ),
                        shiny::div(
                          class = "dw-subcfg-body",
                          shiny::div(
                            class = "prop-row",
                            style = "grid-template-columns:56px minmax(0,1fr);",
                            shiny::tags$label(class = "prop-label", "Grau:", `for` = "omniBdtdDegree"),
                            shiny::selectInput(
                              "omniBdtdDegree",
                              label = NULL,
                              choices = c(
                                "Mestrado + Doutorado" = "all",
                                "Apenas Doutorado (Teses)" = "doctoralThesis",
                                "Apenas Mestrado (Disserta\u00e7\u00f5es)" = "masterThesis"
                              ),
                              selected = "all",
                              selectize = FALSE,
                              width = "100%"
                            )
                          )
                        )
                      ),

                      # 4. Dialnet / TESEO via OpenAlex Sub-Config (shown when Dialnet or TESEO is checked)
                      shiny::div(
                        id = "dwCondOpenAlex",
                        class = "dw-subcfg-card",
                        style = "display:none;",
                        shiny::div(
                          class = "dw-subcfg-head",
                          shiny::span(class = "dw-subcfg-title", shiny::span(class = "dw-subcfg-chev", "\u25be"), shiny::span(id = "dwOpenAlexCardTitle", "Dialnet / TESEO")),
                          shiny::div(
                            style = "display:inline-flex;align-items:center;gap:6px;",
                            shiny::span(class = "dw-mono-tag", "OpenAlex"),
                            shiny::tags$button(
                              type = "button",
                              class = "btn-reset",
                              style = "color:var(--dw-accent);font-weight:500;font-size:0.786rem;",
                              onclick = "event.stopPropagation(); if(window.setBibliolatamStep) window.setBibliolatamStep('settings');",
                              "Chave API"
                            )
                          )
                        ),
                        shiny::div(
                          class = "dw-subcfg-body",
                          shiny::div(
                            class = "dw-check-row",
                            shiny::span("Apenas Acesso Aberto (OA)"),
                            shiny::checkboxInput("omniOpenAlexOA", label = NULL, value = FALSE, width = "auto")
                          ),
                          shiny::div(
                            id = "dwCondDialnetTypeRow",
                            class = "prop-row",
                            style = "margin-top:4px;grid-template-columns:64px minmax(0,1fr);",
                            shiny::tags$label(class = "prop-label", "Dialnet:", `for` = "omniDialnetType"),
                            shiny::selectInput(
                              "omniDialnetType",
                              label = NULL,
                              choices = c(
                                "Todos os tipos" = "all",
                                "Apenas Artigos" = "article",
                                "Artigos + Revis\u00f5es" = "article|review"
                              ),
                              selected = "all",
                              selectize = FALSE,
                              width = "100%"
                            )
                          ),
                          shiny::div(
                            id = "dwCondTeseoNote",
                            style = "display:none;margin-top:4px;font-family:var(--font-mono);font-size:0.75rem;color:var(--text-muted);",
                            "TESEO: filtro doutoral ES ativo (type:dissertation)"
                          )
                        )
                      )
                    )
                  ),

                  # Unified Local Export Merge (.ris, .bib, .csv, .xml, .RData into SAME corpus)
                  shiny::div(
                    class = "dw-pane-section",
                    style = "border-bottom:none;",
                    shiny::div(
                      class = "dw-sec-head",
                      shiny::h4("Anexar Arquivos Locais", class = "dw-sec-title"),
                      shiny::span(class = "dw-mono-tag", "auto-detect")
                    ),
                    shiny::fileInput(
                      "omniLocalFiles",
                      label = NULL,
                      multiple = TRUE,
                      accept = c(".csv", ".tsv", ".txt", ".ris", ".bib", ".xml", ".zip", ".html", ".RData", ".rds"),
                      buttonLabel = "Escolher",
                      placeholder = "Redalyc, SPELL, Scopus (.ris/.bib/.csv)",
                      width = "100%"
                    ),
                    shiny::actionButton(
                      "omniMergeLocalBtn",
                      label = "Mesclar Arquivos na Planilha",
                      class = "btn-subtle",
                      style = "width:100%;"
                    )
                  )
                ),

                # SUB-TAB 3: LIMPEZA & ELEGIBILIDADE (In-memory OpenRefine/Bibliometrix rules + Advanced Settings)
                shiny::div(
                  id = "dwLPanelClean",
                  style = "display:none;",
                  shiny::div(
                    class = "dw-pane-section",
                    shiny::div(
                      class = "dw-sec-head",
                      shiny::h4("Deduplica\u00e7\u00e3o & Padroniza\u00e7\u00e3o", class = "dw-sec-title"),
                      shiny::span(class = "dw-mono-tag", "em mem\u00f3ria")
                    ),
                    shiny::div(
                      class = "dw-check-row",
                      shiny::span(
                        shiny::span(bl_i18n("omni_dedup_short", lang), `data-i18n` = "omni_dedup_short"),
                        bl_help_badge("omni_help_dedup", lang)
                      ),
                      shiny::checkboxInput("omniDeduplicate", label = NULL, value = TRUE, width = "auto")
                    ),
                    shiny::div(
                      class = "dw-check-row",
                      shiny::span(
                        shiny::span(bl_i18n("omni_adv_norm_au", lang), `data-i18n` = "omni_adv_norm_au"),
                        bl_help_badge("omni_help_norm_au", lang)
                      ),
                      shiny::checkboxInput("omniNormalizeAuthors", label = NULL, value = TRUE, width = "auto")
                    ),
                    shiny::div(
                      class = "dw-check-row",
                      shiny::span("Keywords sem acentos (VOSviewer)"),
                      shiny::checkboxInput("omniAsciiKeywords", label = NULL, value = FALSE, width = "auto")
                    )
                  ),

                  shiny::div(
                    class = "dw-pane-section",
                    shiny::div(
                      class = "dw-sec-head",
                      shiny::h4("Crit\u00e9rios de Elegibilidade", class = "dw-sec-title"),
                      shiny::span(class = "dw-mono-tag", "instant\u00e2neo")
                    ),
                    shiny::div(
                      style = "margin-bottom:6px;",
                      shiny::tags$label(
                        style = "font-size:0.786rem;color:var(--text-muted);display:block;margin-bottom:2px;",
                        shiny::span(bl_i18n("omni_adv_doc_types", lang), `data-i18n` = "omni_adv_doc_types"),
                        bl_help_badge("omni_help_doc_types", lang)
                      ),
                      shiny::checkboxGroupInput(
                        "omniDocTypeFilter",
                        label = NULL,
                        choices = c(
                          "Artigo" = "ARTICLE",
                          "Tese" = "THESIS",
                          "Dissert." = "DISSERTATION",
                          "Livro" = "BOOK",
                          "Anais" = "CONFERENCE"
                        ),
                        selected = character(0L),
                        inline = TRUE
                      )
                    ),
                    shiny::div(
                      style = "margin-bottom:6px;",
                      shiny::tags$label(
                        style = "font-size:0.786rem;color:var(--text-muted);display:block;margin-bottom:2px;",
                        shiny::span(bl_i18n("omni_adv_languages", lang), `data-i18n` = "omni_adv_languages"),
                        bl_help_badge("omni_help_languages", lang)
                      ),
                      shiny::checkboxGroupInput(
                        "omniLanguageFilter",
                        label = NULL,
                        choices = c("PT" = "PORTUGUESE", "ES" = "SPANISH", "EN" = "ENGLISH"),
                        selected = character(0L),
                        inline = TRUE
                      )
                    ),
                    shiny::div(
                      class = "dw-check-row",
                      shiny::span(shiny::span(bl_i18n("omni_adv_req_doi", lang), `data-i18n` = "omni_adv_req_doi"), bl_help_badge("omni_help_req_doi", lang)),
                      shiny::checkboxInput("omniRequireDoi", label = NULL, value = FALSE, width = "auto")
                    ),
                    shiny::div(
                      class = "dw-check-row",
                      shiny::span(shiny::span(bl_i18n("omni_adv_req_ab", lang), `data-i18n` = "omni_adv_req_ab"), bl_help_badge("omni_help_req_ab", lang)),
                      shiny::checkboxInput("omniRequireAbstract", label = NULL, value = FALSE, width = "auto")
                    ),
                    shiny::div(
                      class = "dw-check-row",
                      shiny::span("Apenas com Refs. Citadas (CR)"),
                      shiny::checkboxInput("omniRequireCR", label = NULL, value = FALSE, width = "auto")
                    ),
                    shiny::uiOutput("omniConflictWarningUI")
                  ),

                  # Collapsible Advanced Network & CSV Settings (preserves contract)
                  shiny::div(
                    class = "dw-pane-section",
                    style = "border-bottom:none;",
                    shiny::tags$button(
                      id = "omniToggleAdvanced",
                      type = "button",
                      class = "btn-subtle",
                      style = "width:100%;justify-content:space-between;",
                      shiny::tags$span(bl_i18n("omni_adv_toggle", lang), `data-i18n` = "omni_adv_toggle"),
                      shiny::tags$i(id = "omniAdvancedChevron", class = "fa fa-chevron-down", style = "font-size:0.714rem;")
                    ),
                    shiny::div(
                      id = "omniAdvancedPanel",
                      style = "display: none; margin-top: 8px; padding-top: 8px; border-top: 1px solid var(--border);",
                      shiny::div(
                        class = "prop-row",
                        shiny::tags$label(
                          class = "prop-label",
                          `for` = "omniTimeout",
                          shiny::span(bl_i18n("omni_adv_timeout", lang), `data-i18n` = "omni_adv_timeout"),
                          bl_help_badge("omni_help_timeout", lang)
                        ),
                        shiny::numericInput("omniTimeout", label = NULL, value = 30, min = 10, max = 120, step = 5, width = "100%")
                      ),
                      shiny::div(
                        style = "margin-top:6px;",
                        shiny::tags$label(
                          style = "font-size:0.786rem;color:var(--text-muted);display:block;",
                          shiny::span(bl_i18n("omni_adv_csv_sep", lang), `data-i18n` = "omni_adv_csv_sep"),
                          bl_help_badge("omni_help_csv_sep", lang)
                        ),
                        shiny::radioButtons("omniCsvSep", label = NULL, choices = c("Comma (,)" = ",", "Semicolon (;)" = ";"), selected = ",", inline = TRUE)
                      ),
                      shiny::div(
                        class = "dw-check-row",
                        shiny::span(shiny::span(bl_i18n("omni_adv_csv_bom", lang), `data-i18n` = "omni_adv_csv_bom"), bl_help_badge("omni_help_csv_bom", lang)),
                        shiny::checkboxInput("omniCsvBom", label = NULL, value = FALSE, width = "auto")
                      ),
                      shiny::div(
                        style = "margin-top:8px;text-align:right;",
                        shiny::actionButton(
                          "omniResetAdvancedBtn",
                          label = shiny::tags$span(bl_i18n("omni_adv_reset", lang), `data-i18n` = "omni_adv_reset"),
                          class = "btn-subtle"
                        )
                      )
                    )
                  )
                )
              ),

              # Left Pane Sticky Execution Footer
              shiny::div(
                style = "padding:10px 12px;border-top:1px solid var(--border);background:var(--surface-soft);flex-shrink:0;",
                shiny::actionButton(
                  "omniSearchBtn",
                  label = shiny::tags$span(bl_i18n("omni_search_btn", lang), `data-i18n` = "omni_search_btn"),
                  class = "btn-primary-clean",
                  style = "width:100%;"
                ),
                shiny::div(
                  style = "display:flex;justify-content:space-between;align-items:center;margin-top:6px;font-family:var(--font-mono);font-size:0.786rem;color:var(--text-muted);gap:6px;",
                  shiny::span(id = "dwSyncStateText", "Pronto para consulta"),
                  shiny::div(
                    style = "display:inline-flex;align-items:center;gap:8px;flex-shrink:0;",
                    shiny::actionLink(
                      "omniShowDiagBtn",
                      label = "Log / Issue",
                      style = "color:var(--text-muted);text-decoration:none;"
                    ),
                    shiny::tags$button(
                      type = "button",
                      id = "dwToggleApiSyntaxBtn",
                      class = "btn-reset",
                      style = "color:var(--dw-accent);",
                      "Sintaxe APIs"
                    )
                  )
                )
              )
            ),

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
                style = "height:36px;flex-shrink:0;",
                shiny::div(
                  style = "display:flex;align-items:center;gap:6px;",
                  shiny::tags$button(
                    type = "button",
                    id = "dwToggleLeftPaneBtn",
                    class = "btn-subtle",
                    style = "height:1.86rem;font-size:0.857rem;padding:0 0.64rem;",
                    title = "Minimizar ou expandir painel de busca",
                    "\u00ab Filtros"
                  ),
                  shiny::tags$button(
                    type = "button",
                    id = "dwFocusTableBtn",
                    class = "btn-subtle dw-corpus-only-ctrl",
                    style = "display:none;height:1.86rem;font-size:0.857rem;padding:0 0.64rem;",
                    title = "Expandir tabela em 100% da largura (minimiza as duas barras laterais)",
                    "Modo Foco"
                  )
                ),
                shiny::div(
                  style = "display:flex;align-items:center;gap:6px;",
                  shiny::tags$button(
                    type = "button",
                    id = "dwToggleInsightsBtn",
                    class = "btn-subtle dw-corpus-only-ctrl",
                    style = "display:none;height:1.86rem;font-size:0.857rem;padding:0 0.64rem;",
                    title = "Mostrar/ocultar gr\u00e1ficos e completude dos dados",
                    "Gr\u00e1ficos \u25be"
                  ),
                  shiny::tags$button(
                    type = "button",
                    id = "dwCenterDupBtn",
                    class = "btn-subtle dw-corpus-only-ctrl",
                    style = "display:none;height:1.86rem;font-size:0.857rem;padding:0 0.64rem;",
                    title = "Revisar quase-duplicatas (80%\u201394%) e tesauro VOSviewer",
                    onclick = "if(window.activateOmniInternalStep) window.activateOmniInternalStep('3');",
                    "Duplicatas (",
                    shiny::span(id = "dwTopDupBadge", class = "tabular", "0"),
                    ")"
                  ),
                  shiny::actionButton(
                    "omniShowRCodeBtn",
                    label = shiny::tags$span(bl_i18n("omni_btn_rcode", lang), `data-i18n` = "omni_btn_rcode"),
                    class = "btn-subtle",
                    style = "height:1.86rem;font-size:0.857rem;padding:0 0.64rem;"
                  ),
                  shiny::tags$button(
                    type = "button",
                    id = "dwToggleRightPaneBtn",
                    class = "btn-subtle dw-corpus-only-ctrl",
                    style = "display:none;height:1.86rem;font-size:0.857rem;padding:0 0.64rem;",
                    title = "Minimizar ou expandir ficha bibliogr\u00e1fica",
                    "Ficha \u00bb"
                  ),
                  shiny::actionButton(
                    "omnisearchTogglePanel",
                    shiny::icon("chevron-up"),
                    class = "btn-subtle",
                    style = "height:1.86rem;width:2rem;padding:0;",
                    title = bl_i18n("btn_collapse", lang),
                    `data-i18n-title` = "btn_collapse"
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
              shiny::div(style = "flex-shrink:0;", shiny::uiOutput("omniPreviewHeader")),
              shiny::div(style = "flex-shrink:0;", shiny::uiOutput("omniPreviewControls")),
              shiny::div(
                class = "dw-table-viewport",
                shiny::uiOutput("omniEmptyState"),
                shiny::uiOutput("omniPreviewTable")
              ),
              shiny::div(
                id = "dwInsightsDrawer",
                style = "flex-shrink:0;display:none;",
                shiny::uiOutput("omniInsightsPanel")
              ),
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
            shiny::tags$aside(
              class = "dw-right-pane",
              shiny::div(
                style = "height:36px;flex-shrink:0;padding:0 8px 0 12px;border-bottom:1px solid var(--border);background:var(--surface-soft);display:flex;align-items:center;justify-content:space-between;gap:6px;",
                shiny::span(class = "dw-sec-title", "Ficha Bibliogr\u00e1fica"),
                shiny::div(
                  style = "display:inline-flex;align-items:center;gap:4px;",
                  shiny::tags$button(
                    type = "button",
                    id = "dwPrevRecBtn",
                    class = "btn-subtle",
                    style = "height:1.72rem;width:1.72rem;padding:0;font-size:0.857rem;",
                    title = "Registro anterior (\u2191)",
                    "\u2039"
                  ),
                  shiny::tags$button(
                    type = "button",
                    id = "dwNextRecBtn",
                    class = "btn-subtle",
                    style = "height:1.72rem;width:1.72rem;padding:0;font-size:0.857rem;",
                    title = "Pr\u00f3ximo registro (\u2193)",
                    "\u203a"
                  ),
                  shiny::tags$button(
                    type = "button",
                    id = "dwExpandInspectorBtn",
                    class = "btn-subtle",
                    style = "height:1.72rem;padding:0 0.5rem;font-size:0.786rem;",
                    title = "Abrir leitura expandida em janela ampla",
                    "Expandir"
                  ),
                  shiny::tags$button(
                    type = "button",
                    id = "dwRightMinBtn",
                    class = "dw-pane-min-btn",
                    style = "width:26px;",
                    title = "Minimizar ficha bibliogr\u00e1fica",
                    "\u00bb"
                  )
                )
              ),
              shiny::div(
                class = "dw-right-scroll",
                style = "padding:10px 12px;",
                shiny::uiOutput("omniSideInspectorUI")
              ),
              shiny::div(
                style = "padding:10px 12px;border-top:1px solid var(--border);background:var(--surface-soft);flex-shrink:0;",
                shiny::div(
                  class = "dw-sec-head",
                  shiny::h4("Decis\u00e3o PRISMA", class = "dw-sec-title"),
                  shiny::span(class = "dw-mono-tag", "[I] [M] [E]")
                ),
                shiny::div(
                  style = "display:grid;grid-template-columns:repeat(3,1fr);gap:5px;margin-bottom:8px;",
                  shiny::actionButton("omniSideIncludeBtn", "Incluir [I]", class = "btn-subtle", style = "width:100%;"),
                  shiny::actionButton("omniSideMaybeBtn", "D\u00favida [M]", class = "btn-subtle", style = "width:100%;"),
                  shiny::actionButton("omniSideExcludeBtn", "Excluir [E]", class = "btn-subtle", style = "width:100%;")
                ),
                shiny::div(
                  class = "prop-row",
                  shiny::tags$label(class = "prop-label", "Motivo PRISMA"),
                  shiny::selectInput(
                    "omniSideReason",
                    label = NULL,
                    choices = c(
                      "N\u00e3o aplic\u00e1vel" = "",
                      "Fora do escopo" = "out_of_scope",
                      "Tipo documental" = "ineligible_type",
                      "Popula\u00e7\u00e3o/contexto" = "population_mismatch",
                      "Metadados insuf." = "insufficient_metadata",
                      "Duplicata manual" = "residual_duplicate"
                    ),
                    selected = "",
                    selectize = FALSE,
                    width = "100%"
                  )
                ),
                shiny::div(
                  class = "prop-row",
                  shiny::tags$label(class = "prop-label", "R\u00f3tulo / Tag"),
                  shiny::tags$input(
                    id = "omniSideTag",
                    type = "text",
                    class = "form-control",
                    placeholder = "ex: estudo emp\u00edrico",
                    onchange = "if(window.Shiny) Shiny.setInputValue('omniSideTagCommit', this.value, {priority:'event'});"
                  )
                )
              )
            )
          )
        ),

        # =====================================================================
        # STEP 3: AMBIGUOUS DUPLICATE PAIRS AUDITOR (80%-93%) & VOSVIEWER THESAURUS
        # =====================================================================
        shiny::div(
          id = "dwStepDedup",
          class = "dw-step-view",
          shiny::div(
            class = "dw-stage-wrap",
            shiny::div(
              style = "display:flex;justify-content:space-between;align-items:center;border-bottom:1px solid var(--border);padding-bottom:10px;margin-bottom:14px;",
              shiny::div(
                shiny::h2("3. Auditoria de Quase-Duplicatas & Tesauro de Desambigua\u00e7\u00e3o", class = "page-title"),
                shiny::p("Duplicatas exatas por DOI j\u00e1 foram resolvidas. Revise abaixo pares com alta similaridade de t\u00edtulo (80%\u201394%) e padronize termos para o VOSviewer.", class = "editorial-lead", style = "margin:0;")
              ),
              shiny::tags$button(
                type = "button",
                class = "btn-subtle",
                onclick = "if(window.setBibliolatamStep) window.setBibliolatamStep('2'); else window.activateOmniInternalStep('2');",
                "\u2190 Voltar \u00e0 Planilha"
              )
            ),

            shiny::uiOutput("omniAmbiguousPairsUI"),

            shiny::div(
              class = "dw-box",
              shiny::div(
                class = "dw-sec-head",
                shiny::h4("Tesauro de Padroniza\u00e7\u00e3o (Compat\u00edvel com VOSviewer thesaurus.txt)", class = "dw-sec-title"),
                shiny::span(class = "dw-mono-tag", "termo original [TAB ou ;] termo padronizado")
              ),
              shiny::tags$textarea(
                id = "omniThesaurusInput",
                rows = "5",
                class = "form-control",
                style = "width:100%;font-family:var(--font-mono);font-size:0.821rem;margin-bottom:8px;",
                "atencao basica; atencao primaria a saude\nsistema unico de saude (sus); sus\ncad. saude publica; cadernos de saude publica"
              ),
              shiny::div(
                style = "display:flex;justify-content:space-between;align-items:center;flex-wrap:wrap;gap:8px;",
                shiny::span(class = "dw-mono-tag", "Aplica substitui\u00e7\u00f5es em Keywords (DE/ID) e Peri\u00f3dicos (SO) no corpus ativo."),
                shiny::div(
                  style = "display:flex;gap:6px;",
                  shiny::downloadButton("omniDownloadThesaurus", "Baixar thesaurus.txt (VOSviewer)", class = "btn-subtle"),
                  shiny::actionButton("omniApplyThesaurusBtn", "Aplicar Tesauro ao Corpus", class = "btn-primary-clean")
                )
              )
            )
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
                shiny::h2("4. Prontid\u00e3o Cientom\u00e9trica, Exporta\u00e7\u00e3o & Relato PRISMA-S", class = "page-title"),
                shiny::p("Verifique quais t\u00e9cnicas anal\u00edticas os metadados atuais suportam e exporte o corpus acompanhado do texto metodol\u00f3gico PRISMA-S.", class = "editorial-lead", style = "margin:0;")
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
    ),

    # Client-side JS: Sub-tabs, 4-step sync, Connector table <-> omniSources, Keyboard [Up/Down/I/M/E], Tooltips
    shiny::tags$script(shiny::HTML(
      "$(document).ready(function() {
         $('#omniYearStart').attr('placeholder', 'In\\u00edcio');
         $('#omniYearEnd').attr('placeholder', 'Fim');

         // Reversible panel collapse (preserves biblioshiny contract)
         var omniCollapsed = false;
         $(document).off('click.omnisearchToggle', '#omnisearchTogglePanel').on('click.omnisearchToggle', '#omnisearchTogglePanel', function() {
           omniCollapsed = !omniCollapsed;
           $('#omnisearchContent').slideToggle(300);
           if (omniCollapsed) {
             $(this).html('<i class=\"fa fa-chevron-down\"></i>');
           } else {
             $(this).html('<i class=\"fa fa-chevron-up\"></i>');
           }
         });

         // Advanced network/CSV drawer
         var advOpen = false;
         $(document).off('click.omniAdvToggle', '#omniToggleAdvanced').on('click.omniAdvToggle', '#omniToggleAdvanced', function() {
           advOpen = !advOpen;
           $('#omniAdvancedPanel').slideToggle(250);
           var chev = $('#omniAdvancedChevron');
           if (advOpen) {
             chev.removeClass('fa-chevron-down').addClass('fa-chevron-up');
           } else {
             chev.removeClass('fa-chevron-up').addClass('fa-chevron-down');
           }
         });

         // Left pane rectangular sub-tabs (Consulta | Fontes | Limpeza)
         window.setOmniLeftTab = function(tabName) {
           $('.dw-subtab-btn').removeClass('active');
           $('.dw-subtab-btn[data-ltab=\"' + tabName + '\"]').addClass('active');
           $('#dwLPanelQuery').toggle(tabName === 'query');
           $('#dwLPanelSources').toggle(tabName === 'sources');
           $('#dwLPanelClean').toggle(tabName === 'clean');
         };

         $(document).off('click.dwSubTab', '.dw-subtab-btn').on('click.dwSubTab', '.dw-subtab-btn', function() {
           window.setOmniLeftTab($(this).attr('data-ltab'));
         });

         // Internal 4-step router synced with topbar stepper
         window.activateOmniInternalStep = function(sk) {
           $('.dw-step-view').removeClass('active');
           if (sk === '1') {
             $('#dwStepWorkbench').addClass('active');
             window.setOmniLeftTab('query');
           } else if (sk === '2') {
             $('#dwStepWorkbench').addClass('active');
             window.setOmniLeftTab('clean');
           } else if (sk === '3') {
             $('#dwStepDedup').addClass('active');
           } else if (sk === '4') {
             $('#dwStepExport').addClass('active');
           }
         };

         // Structured vs raw boolean string view
         var rawMode = false;
         $(document).off('click.dwRawQ', '#dwToggleRawQuery').on('click.dwRawQ', '#dwToggleRawQuery', function() {
           rawMode = !rawMode;
           $('#dwStructuredQueryWrap').toggle(!rawMode);
           $('#dwRawQueryWrap').toggle(rawMode);
           $(this).text(rawMode ? 'Blocos estruturados' : 'String livre');
           if (rawMode) {
             var q1 = $('#omniQuery').val() || '';
             var q2 = $('#omniBlock2And').val() || '';
             var syn = $('#omniSynonyms').val() || '';
             var exc = $('#omniExcludeTerms').val() || '';
             var built = q1;
             if (syn) built = '(' + built + ' OR ' + syn + ')';
             if (q2) built = built + ' AND (' + q2 + ')';
             if (exc) built = built + ' NOT (' + exc + ')';
             $('#omniRawQueryPreview').val(built);
           } else {
             var rawVal = $.trim($('#omniRawQueryPreview').val() || '');
             if (rawVal && !$.trim($('#omniQuery').val())) {
               $('#omniQuery').val(rawVal).trigger('change');
             }
           }
         });

         $(document).off('click.dwApiSyn', '#dwToggleApiSyntaxBtn').on('click.dwApiSyn', '#dwToggleApiSyntaxBtn', function() {
           $('#dwApiSyntaxBar').slideToggle(150);
         });

         // Resizable & Minimizable Left/Right Sidebars + Focus Mode + Responsive Laptop Guardrail
         var gridEl = document.getElementById('dwWorkbenchGrid');
         if (gridEl) {
           try {
             var lw = localStorage.getItem('bibliolatam_left_w');
             var rw = localStorage.getItem('bibliolatam_right_w');
             if (lw) gridEl.style.setProperty('--left-w', lw + 'px');
             if (rw) gridEl.style.setProperty('--right-w', rw + 'px');
           } catch(e) {}
         }

         function syncPaneButtonsUI() {
           if (!gridEl) return;
           var lc = gridEl.classList.contains('left-collapsed');
           var rc = gridEl.classList.contains('right-collapsed');
           $('#dwToggleLeftPaneBtn')
             .text(lc ? '\\u00bb Filtros' : '\\u00ab Filtros')
             .toggleClass('is-active', lc);
           $('#dwToggleRightPaneBtn')
             .text(rc ? '\\u00ab Ficha' : 'Ficha \\u00bb')
             .toggleClass('is-active', rc);
           $('#dwFocusTableBtn')
             .text((lc && rc) ? 'Sair Foco' : 'Modo Foco')
             .toggleClass('is-active', lc && rc);
         }

         function setLeftCollapsed(val) {
           if (!gridEl) return;
           gridEl.classList.toggle('left-collapsed', !!val);
           syncPaneButtonsUI();
         }
         function setRightCollapsed(val) {
           if (!gridEl) return;
           gridEl.classList.toggle('right-collapsed', !!val);
           syncPaneButtonsUI();
         }

         // Start with right inspector hidden until a corpus is loaded
         var dwHadCorpus = false;
         setRightCollapsed(true);

         $(document).off('click.dwLeftMin', '#dwToggleLeftPaneBtn, #dwLeftMinBtn').on('click.dwLeftMin', '#dwToggleLeftPaneBtn, #dwLeftMinBtn', function() {
           if (!gridEl) return;
           setLeftCollapsed(!gridEl.classList.contains('left-collapsed'));
         });

         $(document).off('click.dwRightMin', '#dwToggleRightPaneBtn, #dwRightMinBtn').on('click.dwRightMin', '#dwToggleRightPaneBtn, #dwRightMinBtn', function() {
           if (!gridEl) return;
           var willOpen = gridEl.classList.contains('right-collapsed');
           if (willOpen && window.innerWidth < 1100) {
             setLeftCollapsed(true);
           }
           setRightCollapsed(!willOpen);
         });

         $(document).off('click.dwFocusMode', '#dwFocusTableBtn').on('click.dwFocusMode', '#dwFocusTableBtn', function() {
           if (!gridEl) return;
           var bothHidden = gridEl.classList.contains('left-collapsed') && gridEl.classList.contains('right-collapsed');
           setLeftCollapsed(!bothHidden);
           setRightCollapsed(!bothHidden);
         });

         var insightsOpen = false;
         $(document).off('click.dwInsightsTgl', '#dwToggleInsightsBtn').on('click.dwInsightsTgl', '#dwToggleInsightsBtn', function() {
           insightsOpen = !insightsOpen;
           $('#dwInsightsDrawer').slideToggle(180);
           $(this)
             .text(insightsOpen ? 'Gr\\u00e1ficos \\u25b4' : 'Gr\\u00e1ficos \\u25be')
             .toggleClass('is-active', insightsOpen);
         });

         // Clicking a row automatically reveals the right inspector if collapsed (protecting min table width on laptops)
         $(document).off('click.dwRowInspectOpen', '.dw-grid-table tbody tr[data-rid]').on('click.dwRowInspectOpen', '.dw-grid-table tbody tr[data-rid]', function() {
           if (!gridEl) return;
           if (gridEl.classList.contains('right-collapsed')) {
             if (window.innerWidth < 1100) setLeftCollapsed(true);
             setRightCollapsed(false);
           }
         });

         // Drag splitters with min-width guardrail (center pane always >= 420px)
         var dragSide = null;
         $(document).off('mousedown.dwResize', '#dwResizerLeft, #dwResizerRight').on('mousedown.dwResize', '#dwResizerLeft, #dwResizerRight', function(e) {
           if (!gridEl || window.innerWidth <= 900) return;
           e.preventDefault();
           dragSide = (this.id === 'dwResizerLeft') ? 'left' : 'right';
           $(this).addClass('is-dragging');
           document.body.style.cursor = 'col-resize';
         });

         $(document).off('dblclick.dwResize', '#dwResizerLeft, #dwResizerRight').on('dblclick.dwResize', '#dwResizerLeft, #dwResizerRight', function() {
           if (this.id === 'dwResizerLeft') setLeftCollapsed(true);
           else setRightCollapsed(true);
         });

         $(document).off('mousemove.dwResize').on('mousemove.dwResize', function(e) {
           if (!dragSide || !gridEl) return;
           var rect = gridEl.getBoundingClientRect();
           var cs = getComputedStyle(gridEl);
           var curLeft = gridEl.classList.contains('left-collapsed') ? 0 : (parseFloat(cs.getPropertyValue('--left-w')) || 310);
           var curRight = gridEl.classList.contains('right-collapsed') ? 0 : (parseFloat(cs.getPropertyValue('--right-w')) || 375);

           if (dragSide === 'left') {
             var maxL = Math.min(520, rect.width - curRight - 420);
             var newL = Math.max(220, Math.min(maxL, Math.round(e.clientX - rect.left)));
             gridEl.style.setProperty('--left-w', newL + 'px');
             try { localStorage.setItem('bibliolatam_left_w', String(newL)); } catch(err) {}
           } else {
             var maxR = Math.min(680, rect.width - curLeft - 420);
             var newR = Math.max(240, Math.min(maxR, Math.round(rect.right - e.clientX)));
             gridEl.style.setProperty('--right-w', newR + 'px');
             try { localStorage.setItem('bibliolatam_right_w', String(newR)); } catch(err) {}
           }
         });

         $(document).off('mouseup.dwResize').on('mouseup.dwResize', function() {
           if (!dragSide) return;
           dragSide = null;
           $('.dw-resizer').removeClass('is-dragging');
           document.body.style.cursor = '';
         });

         // Connector table <-> canonical omniSources checkboxGroupInput + dynamic per-source sub-configs
         function expandSubcfgCard($card) {
           if ($card && $card.length) {
             $card.removeClass('is-collapsed');
             $card.find('> .dw-subcfg-head .dw-subcfg-chev').text('\\u25be');
           }
         }

         function updateSubcfgSummaries() {
           var nSci = $('#omniScieloCollections input[type=\"checkbox\"]:checked').length;
           var sciTxt = nSci + (nSci === 1 ? ' cole\\u00e7\\u00e3o' : ' cole\\u00e7\\u00f5es');
           if ($('#omniEnrichCR').is(':checked')) sciTxt += ' + CR';
           $('#dwScieloSummaryTag').text(sciTxt);

           var customIssn = $.trim($('#omniSpellIssns').val() || '');
           if (customIssn.length > 0) {
             $('#dwSpellSummaryTag').text('ISSNs custom');
           } else {
             var nSp = $('#omniSpellAreas input[type=\"checkbox\"]:checked').length;
             $('#dwSpellSummaryTag').text(nSp === 3 ? '3 \\u00e1reas (60)' : (nSp + (nSp === 1 ? ' \\u00e1rea' : ' \\u00e1reas')));
           }

           var deg = $('#omniBdtdDegree').val() || 'all';
           var degTxt = deg === 'doctoralThesis' ? 'S\\u00f3 Doutorado' : (deg === 'masterThesis' ? 'S\\u00f3 Mestrado' : 'Teses + Diss.');
           $('#dwBdtdSummaryTag').text(degTxt);
         }

         function syncConnectorsToShiny() {
           var selected = [];
           $('#dwConnectorsTbody .dw-src-cb:checked').each(function() {
             selected.push($(this).val());
           });
           $('#omniSources input[type=\"checkbox\"]').each(function() {
             $(this).prop('checked', selected.indexOf($(this).val()) !== -1);
           });
           $('#omniSelectedSourcesCount').text(selected.length);

           var hasScielo = selected.indexOf('scielo') !== -1;
           var hasSpell = selected.indexOf('spell') !== -1;
           var hasBdtd = selected.indexOf('bdtd') !== -1;
           var hasDialnet = selected.indexOf('dialnet') !== -1;
           var hasTeseo = selected.indexOf('teseo') !== -1;
           var hasOpenAlex = hasDialnet || hasTeseo;

           $('#dwCondScielo').toggle(hasScielo);
           $('#dwCondSpell').toggle(hasSpell);
           $('#dwCondBdtd').toggle(hasBdtd);
           $('#dwCondOpenAlex').toggle(hasOpenAlex);
           $('#dwCondDialnetTypeRow').toggle(hasDialnet);
           $('#dwCondTeseoNote').toggle(hasTeseo);
           $('#dwOpenAlexCardTitle').text(hasDialnet && hasTeseo ? 'Dialnet & TESEO' : (hasDialnet ? 'Dialnet' : 'TESEO'));

           $('.dw-src-cfg-pill').each(function() {
             var src = $(this).attr('data-src-pill');
             $(this).toggleClass('is-active', selected.indexOf(src) !== -1);
           });

           var activeCfg = (hasScielo ? 1 : 0) + (hasSpell ? 1 : 0) + (hasBdtd ? 1 : 0) + (hasOpenAlex ? 1 : 0);
           $('#dwSourceSubconfigsWrap').toggle(activeCfg > 0);
           $('#dwActiveSubcfgCount').text(activeCfg + (activeCfg === 1 ? ' ativa' : ' ativas'));

           if (window.Shiny && typeof Shiny.setInputValue === 'function') {
             Shiny.setInputValue('omniSources', selected);
           }
         }

         $(document).off('change.dwSrcCb', '#dwConnectorsTbody .dw-src-cb').on('change.dwSrcCb', '#dwConnectorsTbody .dw-src-cb', function() {
           if ($(this).is(':checked')) {
             var v = $(this).val();
             var tgt = v === 'scielo' ? '#dwCondScielo' : (v === 'spell' ? '#dwCondSpell' : (v === 'bdtd' ? '#dwCondBdtd' : ((v === 'dialnet' || v === 'teseo') ? '#dwCondOpenAlex' : '')));
             if (tgt) expandSubcfgCard($(tgt));
           }
           syncConnectorsToShiny();
           markSearchPending();
         });

         $(document).off('click.dwSubcfgHead', '.dw-subcfg-head').on('click.dwSubcfgHead', '.dw-subcfg-head', function() {
           var $card = $(this).closest('.dw-subcfg-card');
           $card.toggleClass('is-collapsed');
           $(this).find('.dw-subcfg-chev').text($card.hasClass('is-collapsed') ? '\\u25b8' : '\\u25be');
         });

         $(document).off('click.dwCfgPill', '.dw-src-cfg-pill.is-active').on('click.dwCfgPill', '.dw-src-cfg-pill.is-active', function(e) {
           e.preventDefault();
           e.stopPropagation();
           var tgt = $(this).attr('data-target');
           var $card = tgt ? $(tgt) : $();
           if ($card.length) {
             expandSubcfgCard($card);
             if ($card[0] && typeof $card[0].scrollIntoView === 'function') {
               $card[0].scrollIntoView({ behavior: 'smooth', block: 'nearest' });
             }
           }
         });

         $(document).off('click.dwSrcAll', '#dwSrcAllBtn').on('click.dwSrcAll', '#dwSrcAllBtn', function() {
           $('#dwConnectorsTbody .dw-src-cb').prop('checked', true);
           expandSubcfgCard($('.dw-subcfg-card'));
           syncConnectorsToShiny();
           markSearchPending();
         });

         $(document).off('click.dwSrcNone', '#dwSrcNoneBtn').on('click.dwSrcNone', '#dwSrcNoneBtn', function() {
           $('#dwConnectorsTbody .dw-src-cb').prop('checked', false);
           syncConnectorsToShiny();
           markSearchPending();
         });

         // Pending state indicator when API parameters are modified (armed after initial Shiny boot)
         var dirtyArmed = false;
         setTimeout(function() { dirtyArmed = true; }, 700);
         function markSearchPending() {
           if (!dirtyArmed) return;
           $('#omniSearchBtn').addClass('dw-btn-pending');
           $('#dwSyncStateText').text('Par\\u00e2metros alterados');
         }
         $(document).off('input.dwDirty change.dwDirty', '#omniQuery, #omniBlock2And, #omniSynonyms, #omniFieldScope, #omniYearStart, #omniYearEnd, #omniLimit, #omniExpandLang, #omniEnrichCR, #omniScieloCollections input, #omniSpellAreas input, #omniSpellIssns, #omniBdtdDegree, #omniOpenAlexOA, #omniDialnetType')
           .on('input.dwDirty change.dwDirty', '#omniQuery, #omniBlock2And, #omniSynonyms, #omniFieldScope, #omniYearStart, #omniYearEnd, #omniLimit, #omniExpandLang, #omniEnrichCR, #omniScieloCollections input, #omniSpellAreas input, #omniSpellIssns, #omniBdtdDegree, #omniOpenAlexOA, #omniDialnetType', function() {
             updateSubcfgSummaries();
             markSearchPending();
           });

         syncConnectorsToShiny();
         updateSubcfgSummaries();

         $(document).off('click.dwClearDirty', '#omniSearchBtn').on('click.dwClearDirty', '#omniSearchBtn', function() {
           $(this).removeClass('dw-btn-pending');
           $('#dwSyncStateText').text('Consultando...');
         });

         // Enter key triggers search
         $(document).off('keydown.omniEnter', '#omniQuery, #omniBlock2And, #omniSynonyms').on('keydown.omniEnter', '#omniQuery, #omniBlock2And, #omniSynonyms', function(e) {
           if (e.key === 'Enter') {
             e.preventDefault();
             $('#omniSearchBtn').click();
           }
         });

         function selectRowByOffset(delta) {
           var rows = $('.dw-grid-table tbody tr[data-rid]');
           if (rows.length === 0) return;
           var currIdx = rows.index($('.dw-grid-table tbody tr.is-selected'));
           var nextIdx = currIdx < 0 ? 0 : Math.max(0, Math.min(rows.length - 1, currIdx + delta));
           var $tgt = $(rows.get(nextIdx));
           var rid = $tgt.attr('data-rid');
           if (rid && window.Shiny) Shiny.setInputValue('omniSelectRow', rid, {priority: 'event'});
           if ($tgt[0] && typeof $tgt[0].scrollIntoView === 'function') {
             $tgt[0].scrollIntoView({ behavior: 'smooth', block: 'nearest' });
           }
         }

         $(document).off('click.dwRecNav', '#dwPrevRecBtn, #dwNextRecBtn').on('click.dwRecNav', '#dwPrevRecBtn, #dwNextRecBtn', function() {
           selectRowByOffset(this.id === 'dwNextRecBtn' ? 1 : -1);
         });

         $(document).off('click.dwExpandInsp', '#dwExpandInspectorBtn').on('click.dwExpandInsp', '#dwExpandInspectorBtn', function() {
           var rid = $('.dw-grid-table tbody tr.is-selected').attr('data-rid') || $('#dwSideSheetRoot').attr('data-rid');
           if (rid && window.Shiny) Shiny.setInputValue('omniInspectRow', rid, {priority: 'event'});
         });

         // Rayyan / Desktop Keyboard Screening Navigation (ArrowUp, ArrowDown, I, M, E)
         $(document).off('keydown.dwScreenNav').on('keydown.dwScreenNav', function(e) {
           var tag = (document.activeElement && document.activeElement.tagName) || '';
           if (tag === 'INPUT' || tag === 'TEXTAREA' || tag === 'SELECT') return;
           if (!$('#dwStepWorkbench').hasClass('active')) return;

           if (e.key === 'ArrowDown') {
             e.preventDefault();
             selectRowByOffset(1);
           } else if (e.key === 'ArrowUp') {
             e.preventDefault();
             selectRowByOffset(-1);
           } else if (e.key === 'i' || e.key === 'I') {
             $('#omniSideIncludeBtn').click();
           } else if (e.key === 'm' || e.key === 'M') {
             $('#omniSideMaybeBtn').click();
           } else if (e.key === 'e' || e.key === 'E') {
             $('#omniSideExcludeBtn').click();
           }
         });

         // Custom message handlers (duplicate badge & active PRISMA decision sync)
         if (window.Shiny && Shiny.addCustomMessageHandler) {
           Shiny.addCustomMessageHandler('blUpdateDupBadge', function(n) {
             $('#dwTopDupBadge').text(n);
             $('#dwSyncStateText').text('Sincronizado');
           });
           Shiny.addCustomMessageHandler('blSyncSideDecision', function(st) {
             $('#omniSideIncludeBtn, #omniSideMaybeBtn, #omniSideExcludeBtn').removeClass('is-active');
             if (st === 'inc') $('#omniSideIncludeBtn').addClass('is-active');
             else if (st === 'may') $('#omniSideMaybeBtn').addClass('is-active');
             else if (st === 'exc') $('#omniSideExcludeBtn').addClass('is-active');
           });
           Shiny.addCustomMessageHandler('blCorpusPresence', function(hasCorpus) {
             var active = !!hasCorpus;
             $('.dw-corpus-only-ctrl').toggle(active);
             if (!active) {
               setRightCollapsed(true);
               if (insightsOpen) {
                 insightsOpen = false;
                 $('#dwInsightsDrawer').hide();
                 $('#dwToggleInsightsBtn').text('Gr\\u00e1ficos \\u25be').removeClass('is-active');
               }
             } else if (!dwHadCorpus && window.innerWidth >= 1180) {
               setRightCollapsed(false);
             }
             dwHadCorpus = active;
           });
         }

         // Viewport-clamped instant hover tooltips
         $(document).off('mouseenter.blHelpTip focusin.blHelpTip', '.bl-help-badge')
           .on('mouseenter.blHelpTip focusin.blHelpTip', '.bl-help-badge', function() {
             var tip = $(this).find('.bl-help-tooltip').get(0);
             if (!tip) return;
             tip.classList.remove('bl-tip-bottom');
             tip.style.transform = 'translateX(-50%)';
             tip.style.setProperty('--bl-arrow-dx', '0px');
             var rect = tip.getBoundingClientRect();
             if (rect.top < 12) {
               tip.classList.add('bl-tip-bottom');
             }
             var dx = 0;
             var pad = 12;
             if (rect.left < pad) {
               dx = pad - rect.left;
             } else if (rect.right > window.innerWidth - pad) {
               dx = (window.innerWidth - pad) - rect.right;
             }
             if (dx !== 0) {
               var rdx = Math.round(dx);
               tip.style.transform = 'translateX(calc(-50% + ' + rdx + 'px))';
               tip.style.setProperty('--bl-arrow-dx', rdx + 'px');
             }
           });

         $(document).off('click.blHelpTip', '.bl-help-badge')
           .on('click.blHelpTip', '.bl-help-badge', function(e) {
             e.preventDefault();
             e.stopPropagation();
           });
       });"
    ))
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
  omni_step4_doc_tab <- shiny::reactiveVal("prisma")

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
        df[[kc]] <- iconv(as.character(df[[kc]]), from = "", to = "ASCII//TRANSLIT")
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

  # Detect ambiguous near-duplicate pairs (80% - 94% normalized title similarity)
  ambiguous_duplicate_pairs <- shiny::reactive({
    inc <- active_included_data()
    if (is.null(inc) || nrow(inc) < 2L || !"TI" %in% names(inc)) return(list())
    sub_df <- utils::head(inc, 160L)
    norm_ti <- tolower(gsub("[^[:alnum:] ]+", " ", ifelse(is.na(sub_df$TI), "", sub_df$TI)))
    norm_ti <- gsub("\\s+", " ", trimws(norm_ti))
    dismissed <- omni_dismissed_pairs()
    pairs <- list()

    n_rows <- nrow(sub_df)
    for (i in seq_len(n_rows - 1L)) {
      if (nchar(norm_ti[i]) < 18L) next
      for (j in (i + 1L):n_rows) {
        if (nchar(norm_ti[j]) < 18L) next
        len_max <- max(nchar(norm_ti[i]), nchar(norm_ti[j]))
        if (abs(nchar(norm_ti[i]) - nchar(norm_ti[j])) / len_max > 0.25) next
        dist_val <- utils::adist(norm_ti[i], norm_ti[j])[1L, 1L]
        sim <- 1 - (as.numeric(dist_val) / len_max)
        if (sim >= 0.80 && sim < 0.96) {
          pkey <- paste(sort(c(sub_df$`_bl_id`[i], sub_df$`_bl_id`[j])), collapse = "__")
          if (!pkey %in% dismissed) {
            pairs[[length(pairs) + 1L]] <- list(
              key = pkey,
              sim = round(sim * 100, 1),
              id1 = sub_df$`_bl_id`[i],
              id2 = sub_df$`_bl_id`[j],
              ti1 = sub_df$TI[i],
              ti2 = sub_df$TI[j],
              db1 = if ("DB" %in% names(sub_df)) sub_df$DB[i] else "",
              db2 = if ("DB" %in% names(sub_df)) sub_df$DB[j] else "",
              au1 = if ("AU" %in% names(sub_df)) sub_df$AU[i] else "",
              au2 = if ("AU" %in% names(sub_df)) sub_df$AU[j] else "",
              py1 = if ("PY" %in% names(sub_df)) sub_df$PY[i] else "",
              py2 = if ("PY" %in% names(sub_df)) sub_df$PY[j] else ""
            )
            if (length(pairs) >= 15L) break
          }
        }
      }
      if (length(pairs) >= 15L) break
    }
    pairs
  })

  shiny::observe({
    n_pairs <- length(ambiguous_duplicate_pairs())
    tryCatch(session$sendCustomMessage("blUpdateDupBadge", n_pairs), error = function(e) NULL)
  })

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
      msg <- "Nota metodol\u00f3gica: 'Apenas com CR' descartar\u00e1 artigos da SciELO enquanto 'Refs. JATS (CR)' estiver desligado na aba Fontes."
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

  # Co-occurrence Term Suggestions (litsearchr-inspired) or Seed Queries when empty
  output$omniSuggestedTermsUI <- shiny::renderUI({
    inc <- active_included_data()
    if (is.null(inc) || nrow(inc) == 0L) {
      seeds <- list(
        list(lbl = "sa\u00fade p\u00fablica", q = "saude publica"),
        list(lbl = "intelig\u00eancia artificial", q = "\"inteligencia artificial\" educacao"),
        list(lbl = "sustentabilidade", q = "sustentabilidade gestao")
      )
      btns <- lapply(seeds, function(s) {
        sq <- gsub("'", "\\\\'", s$q, fixed = TRUE)
        shiny::tags$button(
          type = "button",
          class = "dw-chip-mono",
          onclick = sprintf("$('#omniQuery').val('%s').trigger('change'); $('#omniSearchBtn').click();", sq),
          s$lbl
        )
      })
      return(
        shiny::div(
          shiny::div(class = "dw-sec-head", shiny::h4("Consultas de Exemplo", class = "dw-sec-title")),
          shiny::div(style = "display:flex;flex-wrap:wrap;gap:4px;", btns)
        )
      )
    }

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
          "var cur = $('#omniSynonyms').val(); $('#omniSynonyms').val(cur ? cur + ', %s' : '%s').trigger('input');",
          safe_kw, safe_kw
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
    q_txt <- if (!is.null(input$omniQuery) && nzchar(trimws(input$omniQuery))) trimws(input$omniQuery) else "termo"
    b2 <- if (!is.null(input$omniBlock2And)) trimws(input$omniBlock2And) else ""
    if (nzchar(b2)) q_txt <- sprintf("(%s) AND (%s)", q_txt, b2)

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

    cr_q <- compile_query_for_backend(q_obj, "crossref")$query_param
    oa_q <- compile_query_for_backend(q_obj, "openalex")$search_param
    vf_q <- compile_query_for_backend(q_obj, "vufind")$lookfor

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
    q <- trimws(input$omniQuery)
    if (!nzchar(q)) {
      shiny::showNotification(bl_i18n("omni_warn_empty_query", lang), type = "warning")
      return()
    }

    b2_and <- if (!is.null(input$omniBlock2And)) trimws(as.character(input$omniBlock2And)) else ""
    if (nzchar(b2_and)) {
      b2_parts <- bl_split_term_list(b2_and)
      q <- sprintf("(%s) AND (%s)", q, paste(b2_parts, collapse = " OR "))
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

    shiny::withProgress(message = bl_i18n("omni_prog_title", lang), detail = "Iniciando coleta...", value = 0.02, {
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
        progress_callback = function(val, msg, detail) {
          shiny::setProgress(value = val, message = msg, detail = detail)
        }
      )
      if (!is.null(syn_arg)) call_args$synonyms <- syn_arg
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
          shiny::showNotification(sprintf(bl_i18n("omni_err_during_query", lang), e$message), type = "error")
          NULL
        }
      )

      if (is.null(df_result) || nrow(df_result) == 0L) {
        shiny::showNotification(bl_i18n("omni_warn_no_results", lang), type = "warning")
        omni_data(NULL)
        omni_stats(NULL)
        omni_audit(attr(df_result, "search_audit"))
        omni_excluded_ids(character(0L))
        omni_maybe_ids(character(0L))
        omni_exclusion_reasons(list())
        omni_undo_stack(list())
        return()
      }

      shiny::setProgress(value = 0.98, message = "Finalizando", detail = bl_i18n("omni_prog_finalizing", lang))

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
      shiny::showNotification(
        sprintf(bl_i18n("omni_success_loaded", lang), nrow(df_result)),
        type = "message",
        duration = 4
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

    shiny::div(
      id = "dwEmptyCanvasState",
      style = "display:flex;align-items:center;justify-content:center;padding:4.5rem 1.5rem 2.5rem;",
      shiny::div(
        style = "max-width:34rem;width:100%;text-align:center;",
        shiny::div(
          style = "font-size:1.15rem;font-weight:600;color:var(--text-primary);margin-bottom:0.45rem;letter-spacing:-0.01em;",
          "Nenhum corpus ativo"
        ),
        shiny::p(
          style = "font-size:0.9rem;color:var(--text-muted);line-height:1.55;margin:0 0 1.25rem;",
          "Configure os termos e fontes no painel \u00e0 esquerda e clique em Buscar, ou importe arquivos locais (.ris, .bib, .csv, .xml)."
        ),
        shiny::div(
          style = "display:flex;flex-wrap:wrap;justify-content:center;gap:0.45rem;margin-bottom:1rem;",
          shiny::tags$button(
            type = "button",
            class = "btn-subtle",
            onclick = "$('#omniQuery').val('saude publica').trigger('change'); if(window.Shiny) Shiny.setInputValue('omniQuery','saude publica'); $('#omniSearchBtn').click();",
            "sa\u00fade p\u00fablica"
          ),
          shiny::tags$button(
            type = "button",
            class = "btn-subtle",
            onclick = "$('#omniQuery').val('\"inteligencia artificial\"').trigger('change'); if(window.Shiny) Shiny.setInputValue('omniQuery','\"inteligencia artificial\"'); $('#omniSearchBtn').click();",
            "\"intelig\u00eancia artificial\""
          ),
          shiny::tags$button(
            type = "button",
            class = "btn-subtle",
            onclick = "$('#omniQuery').val('sustentabilidade').trigger('change'); if(window.Shiny) Shiny.setInputValue('omniQuery','sustentabilidade'); $('#omniSearchBtn').click();",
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
          style = "font-family:var(--font-mono);font-size:0.76rem;color:var(--text-faint);",
          "A Ficha Bibliogr\u00e1fica e os controles PRISMA ([I], [M], [E]) abrem automaticamente ap\u00f3s a coleta."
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
      st_txt <- if (info$status == "error") "ERR" else as.character(info$count)
      shiny::tags$span(
        sprintf("%s: %s (%ss)", toupper(src), st_txt, info$elapsed_sec),
        title = info$message,
        style = sprintf(
          "margin-right:12px;color:%s;",
          if (info$status == "error") "var(--danger-accent)" else "var(--text-body)"
        )
      )
    })
    shiny::div(
      style = "padding:5px 12px;border-bottom:1px solid var(--border);background:var(--surface-soft);font-family:var(--font-mono);font-size:0.786rem;",
      shiny::strong("Coleta: ", style = "color:var(--text-muted);margin-right:6px;"),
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
      paste(names(tb), as.integer(tb), sep = ":", collapse = " ")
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
        shiny::span(style = "font-family:var(--font-mono);font-size:0.786rem;color:var(--text-primary);overflow:hidden;text-overflow:ellipsis;white-space:nowrap;", src_summary)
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
      ytab <- utils::tail(table(py_clean), 10L)
      max_y <- max(as.integer(ytab))
      sel_yr <- omni_preview_year_filter()
      lapply(names(ytab), function(yr) {
        cnt <- as.integer(ytab[[yr]])
        h_px <- max(5L, as.integer(round((cnt / max_y) * 34)))
        is_sel <- !is.null(sel_yr) && identical(as.character(sel_yr), yr)
        bar_col <- if (is_sel) "var(--warn-accent)" else "var(--dw-accent)"
        shiny::tags$button(
          type = "button",
          class = "bl-year-bar-btn",
          onclick = sprintf("Shiny.setInputValue('omniInsightsYearClick', '%s', {priority: 'event'})", yr),
          title = sprintf("%s: %d", yr, cnt),
          style = "display:inline-flex;flex-direction:column;align-items:center;margin:0 3px;",
          shiny::tags$span(cnt, style = "font-family:var(--font-mono);font-size:0.679rem;color:var(--text-muted);"),
          shiny::tags$div(style = sprintf("width:14px;height:%dpx;background:%s;", h_px, bar_col)),
          shiny::tags$span(substr(yr, 3, 4), style = "font-family:var(--font-mono);font-size:0.679rem;color:var(--text-muted);margin-top:1px;")
        )
      })
    } else shiny::tags$span("N/A", class = "dw-mono-tag")

    src_bars <- if ("DB" %in% names(inc)) {
      stb <- utils::head(sort(table(toupper(inc$DB)), decreasing = TRUE), 4L)
      tot <- nrow(inc)
      lapply(names(stb), function(s) {
        cnt <- as.integer(stb[[s]])
        pct <- round(100 * cnt / tot)
        shiny::div(
          style = "display:grid;grid-template-columns:68px 1fr 48px;align-items:center;gap:6px;font-family:var(--font-mono);font-size:0.75rem;margin-bottom:3px;",
          shiny::span(s, style = "overflow:hidden;text-overflow:ellipsis;white-space:nowrap;"),
          shiny::div(style = "height:5px;background:var(--surface-soft);border:1px solid var(--border);", shiny::div(style = sprintf("width:%d%%;height:100%%;background:var(--dw-accent);", pct))),
          shiny::span(sprintf("%d (%d%%)", cnt, pct), style = "text-align:right;color:var(--text-muted);")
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
      list(label = "DOI (DI)", pct = pct_non_empty("DI")),
      list(label = "AB", pct = pct_non_empty("AB")),
      list(label = "DE", pct = pct_non_empty("DE")),
      list(label = "CR", pct = pct_non_empty("CR"))
    )
    comp_bars <- lapply(comp_items, function(ci) {
      shiny::div(
        style = "display:grid;grid-template-columns:52px 1fr 34px;align-items:center;gap:6px;font-family:var(--font-mono);font-size:0.75rem;margin-bottom:3px;",
        shiny::span(ci$label),
        shiny::div(style = "height:5px;background:var(--surface-soft);border:1px solid var(--border);", shiny::div(style = sprintf("width:%d%%;height:100%%;background:var(--dw-accent);", ci$pct))),
        shiny::span(sprintf("%d%%", ci$pct), style = "text-align:right;color:var(--text-muted);")
      )
    })

    clear_yr_btn <- if (!is.null(omni_preview_year_filter())) {
      shiny::actionButton(
        "omniClearYearFilterBtn",
        label = sprintf("Limpar (%s)", omni_preview_year_filter()),
        class = "btn-subtle",
        style = "height:20px;font-size:0.714rem;padding:0 5px;margin-left:6px;"
      )
    } else NULL

    shiny::div(
      style = "display:grid;grid-template-columns:repeat(3,minmax(0,1fr));border-top:1px solid var(--border);border-bottom:1px solid var(--border);background:var(--card);",
      shiny::div(
        style = "padding:8px 12px;border-right:1px solid var(--border);",
        shiny::div(
          style = "font-size:0.75rem;font-weight:600;color:var(--text-muted);margin-bottom:4px;",
          shiny::span(bl_i18n("omni_insights_years", lang), `data-i18n` = "omni_insights_years"),
          clear_yr_btn
        ),
        shiny::div(style = "display:flex;align-items:flex-end;overflow-x:auto;", year_bars)
      ),
      shiny::div(
        style = "padding:8px 12px;border-right:1px solid var(--border);",
        shiny::div(bl_i18n("omni_insights_sources", lang), `data-i18n` = "omni_insights_sources", style = "font-size:0.75rem;font-weight:600;color:var(--text-muted);margin-bottom:4px;"),
        src_bars
      ),
      shiny::div(
        style = "padding:8px 12px;",
        shiny::div(bl_i18n("omni_insights_completeness", lang), `data-i18n` = "omni_insights_completeness", style = "font-size:0.75rem;font-weight:600;color:var(--text-muted);margin-bottom:4px;"),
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
    if (!is.null(input$omniScreeningView) && input$omniScreeningView %in% c("included", "maybe", "excluded")) {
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
    }
  }, ignoreInit = TRUE)

  shiny::observeEvent(input$omniSideTagCommit, {
    rid <- omni_selected_row_id()
    if (!is.null(rid)) {
      tmap <- omni_record_tags()
      tmap[[rid]] <- trimws(as.character(input$omniSideTagCommit))
      omni_record_tags(tmap)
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
          shiny::div(class = "dw-sec-head", shiny::h4("Ficha Bibliogr\u00e1fica", class = "dw-sec-title")),
          "Execute uma busca ou anexe arquivos locais para inspecionar t\u00edtulo, autores, resumo grifado, descritores e registrar decis\u00f5es PRISMA (atalhos [I], [M], [E])."
        )
      )
    }

    sel_id <- omni_selected_row_id()
    if (is.null(sel_id) || !sel_id %in% df$`_bl_id`) {
      sel_id <- df$`_bl_id`[1L]
    }
    row_df <- df[df$`_bl_id` == sel_id, , drop = FALSE]
    if (nrow(row_df) == 0L) return(NULL)

    get_v <- function(col) {
      if (!col %in% names(row_df)) return("")
      v <- trimws(as.character(row_df[[col]][1L]))
      if (is.na(v) || toupper(v) == "NA") "" else v
    }

    pos_terms <- c(bl_split_term_list(input$omniQuery), bl_split_term_list(input$omniSynonyms), bl_split_term_list(input$omniBlock2And))
    neg_terms <- bl_split_term_list(input$omniExcludeTerms)

    ti_v <- get_v("TI")
    au_v <- get_v("AU")
    so_v <- get_v("SO")
    py_v <- get_v("PY")
    db_v <- toupper(get_v("DB"))
    dt_v <- get_v("DT")
    la_v <- get_v("LA")
    di_v <- get_v("DI")
    rp_v <- get_v("RP")
    de_v <- get_v("DE")
    ab_v <- get_v("AB")
    cr_v <- get_v("CR")
    tc_v <- get_v("TC")
    ut_v <- get_v("UT")

    if (isTRUE(input$omniAsciiKeywords) && nzchar(de_v)) {
      de_v <- iconv(de_v, from = "", to = "ASCII//TRANSLIT")
    }

    st_key <- if (sel_id %in% omni_excluded_ids()) "exc" else if (sel_id %in% omni_maybe_ids()) "may" else "inc"
    st_lbl <- if (st_key == "exc") "EXCLU\u00cdDO" else if (st_key == "may") "D\u00daVIDA" else "INCLU\u00cdDO"
    st_badge_cls <- paste0("dw-status-badge dw-status-", st_key)
    tryCatch(session$sendCustomMessage("blSyncSideDecision", st_key), error = function(e) NULL)

    tmap <- omni_record_tags()
    cur_tag <- if (!is.null(tmap[[sel_id]]) && nzchar(tmap[[sel_id]])) tmap[[sel_id]] else ""

    ti_node <- if (nzchar(ti_v)) shiny::HTML(bl_highlight_html(ti_v, pos_terms, neg_terms)) else "Sem t\u00edtulo"
    ab_node <- if (nzchar(ab_v)) {
      shiny::HTML(bl_highlight_html(ab_v, pos_terms, neg_terms))
    } else {
      shiny::tags$span("Resumo ausente no reposit\u00f3rio de origem.", style = "color:var(--text-muted);font-style:italic;")
    }

    di_node <- if (nzchar(di_v) && toupper(di_v) != "N/A") {
      shiny::tags$a(href = paste0("https://doi.org/", di_v), target = "_blank", style = "color:var(--dw-accent);", paste0("DOI: ", di_v, " \u2197"))
    } else NULL
    ut_node <- if (grepl("^https?://", ut_v, ignore.case = TRUE)) {
      shiny::tags$a(href = ut_v, target = "_blank", style = "color:var(--dw-accent);", "Texto / Reposit\u00f3rio \u2197")
    } else NULL
    tc_node <- shiny::span(sprintf("Cita\u00e7\u00f5es: %s", if (nzchar(tc_v)) tc_v else "0"), style = "color:var(--text-muted);")

    kw_items <- if (nzchar(de_v)) {
      items <- trimws(unlist(strsplit(de_v, "\\s*;\\s*")))
      items[nzchar(items)]
    } else character(0L)

    cr_items <- if (nzchar(cr_v)) {
      items <- trimws(unlist(strsplit(cr_v, "\\s*;\\s*")))
      items[nzchar(items)]
    } else character(0L)

    pill_item <- function(lbl, ok) {
      shiny::span(
        paste(lbl, if (ok) "\u2713" else "\u2014"),
        style = if (ok) "color:var(--text-primary);font-weight:500;" else "color:var(--text-faint);"
      )
    }

    shiny::div(
      id = "dwSideSheetRoot",
      class = "dw-insp-sheet",
      `data-rid` = sel_id,
      shiny::div(
        style = "display:flex;justify-content:space-between;align-items:center;border-bottom:1px solid var(--border);padding-bottom:6px;font-family:var(--font-mono);font-size:0.75rem;color:var(--text-muted);",
        shiny::span(paste(c(db_v, dt_v, py_v, la_v)[nzchar(c(db_v, dt_v, py_v, la_v))], collapse = " \u00b7 ")),
        shiny::span(st_lbl, class = st_badge_cls)
      ),
      shiny::div(class = "dw-insp-title", ti_node),
      if (nzchar(cur_tag)) shiny::div(style = "font-family:var(--font-mono);font-size:0.75rem;color:var(--dw-accent);", paste0("[Tag: ", cur_tag, "]")) else NULL,
      shiny::div(
        class = "dw-insp-meta",
        shiny::span("Autores", class = "dw-insp-meta-lbl"),
        shiny::span(if (nzchar(au_v)) au_v else "\u2014", class = "dw-insp-meta-val"),
        shiny::span("Fonte", class = "dw-insp-meta-lbl"),
        shiny::span(if (nzchar(so_v)) so_v else "\u2014", class = "dw-insp-meta-val"),
        if (nzchar(rp_v)) shiny::tagList(shiny::span("Orientador", class = "dw-insp-meta-lbl"), shiny::span(rp_v, class = "dw-insp-meta-val")) else NULL,
        shiny::span("Acesso", class = "dw-insp-meta-lbl"),
        shiny::div(
          class = "dw-insp-meta-val",
          style = "display:flex;flex-wrap:wrap;gap:6px 10px;align-items:center;font-family:var(--font-mono);font-size:0.786rem;",
          di_node, ut_node, tc_node
        )
      ),
      shiny::div(
        shiny::div(
          class = "dw-sec-head",
          style = "margin-bottom:4px;",
          shiny::span("Resumo (AB)", class = "dw-sec-title"),
          if (nzchar(ab_v)) shiny::span(sprintf("%d car.", nchar(ab_v)), class = "dw-mono-tag") else NULL
        ),
        shiny::div(class = "dw-insp-abstract", ab_node)
      ),
      if (length(kw_items) > 0L) {
        shiny::div(
          shiny::div("Descritores (DE)", class = "dw-sec-title", style = "margin-bottom:4px;"),
          shiny::div(
            class = "dw-kw-wrap",
            lapply(kw_items, function(kw) shiny::span(class = "dw-kw-chip", kw))
          )
        )
      } else NULL,
      if (length(cr_items) > 0L) {
        shiny::tags$details(
          style = "border:1px solid var(--border);border-radius:2px;background:var(--surface-soft);padding:5px 8px;",
          shiny::tags$summary(
            style = "cursor:pointer;font-size:0.78rem;font-weight:600;color:var(--text-muted);text-transform:uppercase;letter-spacing:0.03em;",
            sprintf("Refer\u00eancias Citadas (%d)", length(cr_items))
          ),
          shiny::tags$ol(
            style = "margin:6px 0 2px;padding-left:18px;font-family:var(--font-mono);font-size:0.75rem;line-height:1.45;color:var(--text-body);",
            lapply(utils::head(cr_items, 30L), function(ref) shiny::tags$li(ref))
          )
        )
      } else NULL,
      shiny::div(
        style = "padding-top:6px;border-top:1px solid var(--border);display:flex;justify-content:space-between;font-family:var(--font-mono);font-size:0.75rem;",
        pill_item("TI", nzchar(ti_v)),
        pill_item("AU", nzchar(au_v)),
        pill_item("AB", nzchar(ab_v)),
        pill_item("DE", nzchar(de_v)),
        pill_item("DI", nzchar(di_v) && toupper(di_v) != "N/A"),
        pill_item("CR", nzchar(cr_v))
      )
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
        style = "display:flex;flex-wrap:wrap;gap:10px;margin-bottom:12px;font-family:var(--font-mono);font-size:0.8rem;",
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
    q_txt <- if (!is.null(input$omniQuery) && nzchar(trimws(input$omniQuery))) trimws(input$omniQuery) else "saude publica"
    b2 <- if (!is.null(input$omniBlock2And)) trimws(input$omniBlock2And) else ""
    if (nzchar(b2)) q_txt <- sprintf("(%s) AND (%s)", q_txt, b2)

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
        style = "background:var(--surface-soft);color:var(--text-primary);border:1px solid var(--border);padding:12px;border-radius:2px;font-family:var(--font-mono);font-size:0.821rem;overflow-x:auto;",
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
        style = "margin-bottom:10px;padding:8px 10px;border:1px solid var(--border);background:var(--surface-soft);border-radius:2px;font-size:0.84rem;color:var(--text-body);",
        "No terminal R (mesmo se travar ou interromper), execute ",
        shiny::tags$code("bibliolatam::bibliolatam_last_run()", style = "font-family:var(--font-mono);color:var(--dw-accent);background:transparent;"),
        " para ver exatamente onde parou e copiar o relat\u00f3rio automaticamente."
      ),
      shiny::tags$pre(
        id = "dwDiagIssuePre",
        style = "background:var(--surface-soft);color:var(--text-primary);border:1px solid var(--border);padding:12px;border-radius:2px;font-family:var(--font-mono);font-size:0.8rem;max-height:360px;overflow:auto;white-space:pre-wrap;",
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

  # Step 3: Ambiguous Duplicate Pairs UI & Thesaurus Application
  output$omniAmbiguousPairsUI <- shiny::renderUI({
    pairs <- ambiguous_duplicate_pairs()
    if (length(pairs) == 0L) {
      return(
        shiny::div(
          class = "dw-box",
          style = "color:var(--text-muted);",
          "Nenhum par amb\u00edguo pendente entre 80% e 95% de similaridade de t\u00edtulo no corpus atual."
        )
      )
    }

    rows_ui <- lapply(pairs, function(p) {
      shiny::div(
        style = "padding:12px;border-bottom:1px solid var(--border);display:flex;justify-content:space-between;align-items:center;gap:14px;flex-wrap:wrap;",
        shiny::div(
          style = "flex:1;min-width:260px;",
          shiny::div(
            style = "font-family:var(--font-mono);font-size:0.786rem;color:var(--dw-accent);margin-bottom:4px;",
            sprintf("Similaridade: %.1f%% \u00b7 Anos: %s / %s", p$sim, p$py1, p$py2)
          ),
          shiny::div(
            style = "font-size:0.857rem;margin-bottom:3px;",
            shiny::span(toupper(p$db1), style = "font-family:var(--font-mono);font-size:0.75rem;padding:1px 4px;border:1px solid var(--border);margin-right:6px;"),
            shiny::strong(p$ti1), " \u2014 ", shiny::span(p$au1, style = "color:var(--text-muted);")
          ),
          shiny::div(
            style = "font-size:0.857rem;",
            shiny::span(toupper(p$db2), style = "font-family:var(--font-mono);font-size:0.75rem;padding:1px 4px;border:1px solid var(--border);margin-right:6px;"),
            shiny::strong(p$ti2), " \u2014 ", shiny::span(p$au2, style = "color:var(--text-muted);")
          )
        ),
        shiny::div(
          style = "display:flex;gap:6px;",
          shiny::tags$button(
            type = "button",
            class = "btn-primary-clean",
            onclick = sprintf("Shiny.setInputValue('omniResolvePairMerge', '%s', {priority:'event'})", paste(p$key, p$id2, sep = "||")),
            "Fundir (descartar 2\u00ba)"
          ),
          shiny::tags$button(
            type = "button",
            class = "btn-subtle",
            onclick = sprintf("Shiny.setInputValue('omniResolvePairKeep', '%s', {priority:'event'})", p$key),
            "Manter separados"
          )
        )
      )
    })

    shiny::div(style = "border:1px solid var(--border);background:var(--card);margin-bottom:14px;", rows_ui)
  })

  shiny::observeEvent(input$omniResolvePairMerge, {
    parts <- strsplit(as.character(input$omniResolvePairMerge), "\\|\\|")[[1L]]
    if (length(parts) == 2L) {
      omni_dismissed_pairs(unique(c(omni_dismissed_pairs(), parts[1L])))
      set_record_status(parts[2L], "EXC", reason = "residual_duplicate")
      shiny::showNotification("Par fundido; duplicata movida para Exclu\u00eddos.", type = "message", duration = 2)
    }
  })

  shiny::observeEvent(input$omniResolvePairKeep, {
    pkey <- as.character(input$omniResolvePairKeep)
    omni_dismissed_pairs(unique(c(omni_dismissed_pairs(), pkey)))
  })

  shiny::observeEvent(input$omniApplyThesaurusBtn, {
    df <- ensure_bl_ids(omni_data())
    if (is.null(df) || nrow(df) == 0L) {
      shiny::showNotification("Carregue um corpus antes de aplicar o tesauro.", type = "warning")
      return()
    }
    raw_lines <- unlist(strsplit(as.character(input$omniThesaurusInput), "\r?\n"))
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
    shiny::showNotification(sprintf("Tesauro aplicado (%d campos padronizados).", n_rep), type = "message")
  })

  output$omniDownloadThesaurus <- shiny::downloadHandler(
    filename = function() paste0("vosviewer_thesaurus_", format(Sys.Date(), "%Y%m%d"), ".txt"),
    content = function(file) {
      raw_lines <- unlist(strsplit(as.character(input$omniThesaurusInput), "\r?\n"))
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
        style = "border:1px solid var(--border);background:var(--card);margin-bottom:16px;",
        shiny::div(
          style = "padding:8px 12px;border-bottom:1px solid var(--border);background:var(--surface-soft);display:flex;justify-content:space-between;",
          shiny::strong("Matriz de Prontid\u00e3o Anal\u00edtica (Bibliometrix & VOSviewer)", style = "font-size:0.857rem;"),
          shiny::span(sprintf("%d estudos inclu\u00eddos", n_inc), style = "font-family:var(--font-mono);font-size:0.786rem;color:var(--dw-accent);")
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
              shiny::tags$td(style = "font-family:var(--font-mono);font-size:0.786rem;", "AU, PY, SO"),
              shiny::tags$td(style = "font-family:var(--font-mono);", sprintf("%d%%", p_au)),
              shiny::tags$td(if (n_inc > 0L) "Pronto para execu\u00e7\u00e3o" else "Aguardando coleta")
            ),
            shiny::tags$tr(
              shiny::tags$td("Co-ocorr\u00eancia lexical & Mapa Tem\u00e1tico"),
              shiny::tags$td(style = "font-family:var(--font-mono);font-size:0.786rem;", "DE, ID, AB"),
              shiny::tags$td(style = "font-family:var(--font-mono);", sprintf("%d%%", p_de)),
              shiny::tags$td(if (p_de >= 60L) "Cobertura adequada" else "Cobertura baixa de descritores/resumos")
            ),
            shiny::tags$tr(
              shiny::tags$td("Co-cita\u00e7\u00e3o & Acoplamento Bibliogr\u00e1fico"),
              shiny::tags$td(style = "font-family:var(--font-mono);font-size:0.786rem;", "CR (Cited Refs)"),
              shiny::tags$td(style = "font-family:var(--font-mono);", sprintf("%d%%", p_cr)),
              shiny::tags$td(if (p_cr >= 50L) "Pronto para redes de cita\u00e7\u00e3o" else "Ative 'Refs. JATS (CR)' na aba Fontes para enriquecer artigos SciELO")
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
            style = "border:1px solid var(--border);background:var(--card);",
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
    df <- if (identical(view_mode, "excluded")) {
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
    view_mode <- omni_screening_view()

    shiny::div(
      style = "padding:6px 12px;border-bottom:1px solid var(--border);background:var(--surface-soft);display:flex;justify-content:space-between;align-items:center;flex-wrap:wrap;gap:8px;",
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
          class = if (view_mode == "maybe") "dw-seg-btn active" else "dw-seg-btn",
          onclick = "Shiny.setInputValue('omniScreeningView', 'maybe', {priority: 'event'})",
          sprintf("D\u00favida (%d)", n_may)
        ),
        shiny::tags$button(
          type = "button",
          class = if (view_mode == "excluded") "dw-seg-btn active" else "dw-seg-btn",
          onclick = "Shiny.setInputValue('omniScreeningView', 'excluded', {priority: 'event'})",
          sprintf(bl_i18n("omni_screen_excluded", lang), n_excl)
        )
      ),
      shiny::span(
        class = "dw-mono-tag",
        "[\u2191/\u2193] linha \u00b7 [I] inc \u00b7 [M] d\u00fav \u00b7 [E] exc"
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
        shiny::actionButton("omniPreviewPrevBtn", label = "\u2039", class = "btn-subtle", title = bl_i18n("preview_btn_prev", lang)),
        shiny::uiOutput("omniPreviewPageInfoText", inline = TRUE),
        shiny::actionButton("omniPreviewNextBtn", label = "\u203a", class = "btn-subtle", title = bl_i18n("preview_btn_next", lang))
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
      style = "font-family:var(--font-mono);font-size:0.786rem;color:var(--text-muted);margin:0 4px;"
    )
  })

  # Datawrapper Check & Describe 1px Cell-Bordered Spreadsheet Grid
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
    max_tc <- max(1, suppressWarnings(as.numeric(slice_df$TC)), na.rm = TRUE)

    rows_html <- vapply(seq_len(nrow(slice_df)), function(i) {
      rid <- slice_df$`_bl_id`[i]
      row_num <- start_idx + i - 1L
      ti <- if ("TI" %in% names(slice_df) && !is.na(slice_df$TI[i])) bl_html_escape(slice_df$TI[i]) else "Sem t\u00edtulo"
      au <- if ("AU" %in% names(slice_df) && !is.na(slice_df$AU[i])) bl_html_escape(slice_df$AU[i]) else "\u2014"
      so <- if ("SO" %in% names(slice_df) && !is.na(slice_df$SO[i])) bl_html_escape(slice_df$SO[i]) else "\u2014"
      py <- if ("PY" %in% names(slice_df) && !is.na(slice_df$PY[i])) bl_html_escape(slice_df$PY[i]) else "\u2014"
      db <- if ("DB" %in% names(slice_df) && !is.na(slice_df$DB[i])) toupper(bl_html_escape(slice_df$DB[i])) else "\u2014"
      tc_num <- if ("TC" %in% names(slice_df) && !is.na(slice_df$TC[i])) suppressWarnings(as.numeric(slice_df$TC[i])) else 0
      if (is.na(tc_num)) tc_num <- 0
      tc_pct <- min(100L, max(0L, as.integer(round((tc_num / max_tc) * 100))))

      has_doi <- "DI" %in% names(slice_df) && !is.na(slice_df$DI[i]) && nzchar(trimws(slice_df$DI[i])) && toupper(trimws(slice_df$DI[i])) != "N/A"
      has_cr <- "CR" %in% names(slice_df) && !is.na(slice_df$CR[i]) && nzchar(trimws(slice_df$CR[i]))

      st_code <- if (rid %in% excl_set) "EXC" else if (rid %in% may_set) "DUV" else "INC"
      st_cls <- if (rid %in% excl_set) "dw-st-exc" else if (rid %in% may_set) "dw-st-may" else "dw-st-inc"
      tr_cls <- if (!is.null(sel_id) && identical(rid, sel_id)) "is-selected" else ""

      tag_val <- if (!is.null(tags_map[[rid]]) && nzchar(tags_map[[rid]])) {
        sprintf(' <span style="font-family:var(--font-mono);font-size:0.714rem;color:var(--dw-accent);">[%s]</span>', bl_html_escape(tags_map[[rid]]))
      } else ""

      act_lbl <- if (in_trash) bl_i18n("omni_btn_restore_row", lang) else bl_i18n("omni_btn_exclude_row", lang)

      sprintf(
        paste0(
          '<tr class="%s" data-rid="%s" onclick="Shiny.setInputValue(\'omniSelectRow\',\'%s\',{priority:\'event\'})">',
          '<td class="%s" style="text-align:right;font-family:var(--font-mono);font-size:0.821rem;color:var(--text-muted);">%d</td>',
          '<td style="font-family:var(--font-mono);font-size:0.786rem;font-weight:600;">%s</td>',
          '<td style="font-family:var(--font-mono);font-size:0.75rem;white-space:nowrap;overflow:hidden;text-overflow:ellipsis;" title="%s">%s</td>',
          '<td style="text-align:center;font-family:var(--font-mono);font-size:0.821rem;">%s</td>',
          '<td style="min-width:0;overflow:hidden;">',
          '<div style="font-weight:600;font-size:0.94rem;color:var(--text-primary);line-height:1.35;display:-webkit-box;-webkit-line-clamp:2;-webkit-box-orient:vertical;overflow:hidden;" title="%s">%s%s</div>',
          '<div style="font-size:0.83rem;color:var(--text-muted);margin-top:3px;line-height:1.3;display:-webkit-box;-webkit-line-clamp:1;-webkit-box-orient:vertical;overflow:hidden;" title="%s \u00b7 %s">%s \u00b7 %s</div>',
          '</td>',
          '<td style="text-align:center;font-family:var(--font-mono);font-size:0.821rem;">%s</td>',
          '<td style="text-align:center;font-family:var(--font-mono);font-size:0.821rem;">%s</td>',
          '<td style="text-align:right;font-family:var(--font-mono);font-size:0.821rem;white-space:nowrap;">',
          '<span style="display:inline-flex;align-items:center;gap:4px;">',
          '<span style="display:inline-block;width:16px;height:5px;background:var(--surface-soft);"><span style="display:block;height:100%%;width:%d%%;background:var(--dw-accent);"></span></span>',
          '<span>%d</span></span></td>',
          '<td style="text-align:right;white-space:nowrap;" onclick="event.stopPropagation();">',
          '<button type="button" class="btn-subtle" style="height:1.79rem;font-size:0.786rem;padding:0 0.5rem;" onclick="Shiny.setInputValue(\'omniToggleExcludeRow\',\'%s\',{priority:\'event\'})">%s</button>',
          '</td>',
          '</tr>'
        ),
        tr_cls, bl_html_escape(rid), bl_html_escape(rid),
        st_cls, row_num,
        st_code, db, db, py,
        ti, ti, tag_val,
        au, so, au, so,
        if (has_doi) "\u2713" else "\u2014",
        if (has_cr) "\u2713" else "\u2014",
        tc_pct, as.integer(tc_num),
        bl_html_escape(rid), bl_html_escape(act_lbl)
      )
    }, character(1L))

    shiny::HTML(paste0(
      '<table class="dw-grid-table dw-corpus-table"><colgroup>',
      '<col style="width:2.45rem;"><col style="width:3.3rem;"><col style="width:5.6rem;"><col style="width:3.15rem;">',
      '<col><col style="width:2rem;"><col style="width:2rem;"><col style="width:3.7rem;"><col style="width:5.45rem;">',
      '</colgroup><thead><tr>',
      '<th style="text-align:right;">#</th>',
      '<th>Status</th>',
      '<th>Fonte</th>',
      '<th style="text-align:center;">Ano</th>',
      '<th>Documento (T\u00edtulo, Autores &amp; Ve\u00edculo)</th>',
      '<th style="text-align:center;" title="DOI">DI</th>',
      '<th style="text-align:center;" title="Refer\u00eancias Citadas">CR</th>',
      '<th style="text-align:right;" title="Cita\u00e7\u00f5es">TC</th>',
      '<th style="text-align:right;">A\u00e7\u00e3o</th>',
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

    shiny::div(
      style = "padding:8px 12px;background:var(--surface-soft);display:flex;justify-content:space-between;align-items:center;flex-wrap:wrap;gap:6px;",
      shiny::tags$button(
        type = "button",
        class = "btn-subtle",
        onclick = "if(window.setBibliolatamStep) window.setBibliolatamStep('4'); else window.activateOmniInternalStep('4');",
        "Abrir Matriz de Prontid\u00e3o & Texto PRISMA-S \u2192"
      ),
      shiny::div(
        style = "display:flex;flex-wrap:wrap;gap:5px;",
        shiny::downloadButton("omniDownloadCSV", label = shiny::tags$span(sprintf("%s (%d)", bl_i18n("download_csv", lang), n_inc), `data-i18n` = "download_csv"), class = "btn-subtle"),
        shiny::downloadButton("omniDownloadRData", label = shiny::tags$span(sprintf("%s (%d)", bl_i18n("export_rdata", lang), n_inc), `data-i18n` = "export_rdata"), class = "btn-subtle"),
        shiny::downloadButton("omniDownloadRIS", label = shiny::tags$span(bl_i18n("export_ris_btn", lang), `data-i18n` = "export_ris_btn"), class = "btn-subtle"),
        shiny::downloadButton("omniDownloadBib", label = shiny::tags$span(bl_i18n("export_bib_btn", lang), `data-i18n` = "export_bib_btn"), class = "btn-subtle"),
        shiny::downloadButton("omniDownloadPrisma", label = shiny::tags$span(bl_i18n("export_prisma_btn", lang), `data-i18n` = "export_prisma_btn"), class = "btn-subtle"),
        shiny::actionButton("omniReloadBiblioshinyBtn", label = shiny::tags$span(bl_i18n("reload_biblioshiny", lang), `data-i18n` = "reload_biblioshiny"), class = "btn-primary-clean")
      )
    )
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
