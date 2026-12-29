#' Build the Omnisearch Left Sidebar UI (Simple vs. Advanced)
#'
#' Symmetrical two-row header with pure CSS 50/50 mode switcher, crisp SVG
#' disclosure chevrons (no raw Unicode triangles), full-width search box, clean
#' 2-column database grid, calm sentence-case typography, progressive disclosure
#' for Advanced mode, and local session history drawer.
#'
#' @param lang Character. Interface language (`"en"`, `"pt"`, or `"es"`).
#' @return A `shiny.tag` aside element (`#dwLeftPane`).
#' @noRd
bl_omnisearch_sidebar_ui <- function(lang = "en") {
  src_tile <- function(src_id, label, title_txt, checked = FALSE, gear_target = NULL, gear_title = NULL, span_full = FALSE) {
    cls <- trimws(paste("dw-src-pill", if (checked) "is-checked" else "", if (span_full) "is-span-2" else ""))
    gear_node <- if (!is.null(gear_target)) {
      shiny::tags$span(
        class = "dw-src-gear",
        `data-target` = gear_target,
        title = gear_title,
        bl_icon("sliders", 12)
      )
    } else NULL
    shiny::tags$button(
      type = "button",
      class = cls,
      `data-src` = src_id,
      title = title_txt,
      shiny::span(
        class = "dw-src-left",
        shiny::span(class = "dw-src-dot", `aria-hidden` = "true"),
        shiny::span(class = "dw-src-name", label)
      ),
      gear_node
    )
  }

  shiny::tags$aside(
    id = "dwLeftPane",
    class = "dw-left-pane",

    # Symmetrical Two-Row Sidebar Header
    shiny::div(
      class = "bl-sb-top",
      shiny::div(
        class = "bl-sb-titlebar",
        shiny::span(class = "bl-sb-heading", "Busca"),
        shiny::div(
          class = "bl-sb-actions",
          shiny::tags$button(
            type = "button",
            id = "dwToggleHistoryBtn",
            class = "bl-sb-icon-btn",
            title = "Buscas salvas e projetos .rds",
            bl_icon("history", 13),
            shiny::span("Hist\u00f3rico"),
            shiny::span(id = "dwHistoryCountBadge", class = "dw-hist-badge", "0")
          )
        )
      ),
      shiny::div(
        class = "bl-sb-modebar",
        shiny::div(
          id = "dwSearchModeSeg",
          class = "bl-mode-seg",
          role = "tablist",
          `aria-label` = "Modo de busca",
          shiny::tags$span(class = "bl-seg-thumb", `aria-hidden` = "true"),
          shiny::tags$button(
            type = "button",
            id = "dwModeSimpleBtn",
            class = "bl-mode-btn active",
            role = "tab",
            `aria-selected` = "true",
            `data-mode` = "simple",
            "Simples"
          ),
          shiny::tags$button(
            type = "button",
            id = "dwModeAdvBtn",
            class = "bl-mode-btn",
            role = "tab",
            `aria-selected` = "false",
            `data-mode` = "advanced",
            "Avan\u00e7ada",
            shiny::span(id = "dwAdvCountBadge", class = "bl-mode-badge is-zero", "0")
          )
        )
      )
    ),

    # Animated Local Sessions & Portable .rds Project Drawer
    shiny::div(
      id = "dwHistoryDrawerWrap",
      class = "dw-acc-body-wrap",
      shiny::div(
        class = "dw-acc-body-inner",
        shiny::div(
          id = "dwHistoryDrawer",
          class = "dw-hist-drawer",
          shiny::div(
            style = "display:grid;grid-template-columns:1fr 1fr;gap:6px;margin-bottom:8px;",
            shiny::downloadButton(
              "omniDownloadProject",
              label = "Salvar (.rds)",
              class = "btn-subtle",
              style = "height:1.95rem;font-size:0.76rem;padding:0 0.5rem;"
            ),
            shiny::tags$label(
              `for` = "omniProjectUpload",
              class = "btn-subtle",
              style = "height:1.95rem;font-size:0.76rem;padding:0 0.5rem;margin:0;cursor:pointer;",
              "Abrir (.rds)"
            ),
            shiny::div(
              class = "sr-only-shiny",
              shiny::fileInput(
                "omniProjectUpload",
                label = NULL,
                multiple = FALSE,
                accept = c(".rds", ".RDS")
              )
            )
          ),
          shiny::uiOutput("omniHistoryListUI")
        )
      )
    ),

    shiny::div(
      class = "dw-left-scroll",

      # 1. TERMOS DE BUSCA
      shiny::div(
        class = "dw-pane-section",
        shiny::div(
          class = "dw-sec-head",
          shiny::span("Termos de busca", class = "bl-sb-label"),
          shiny::tags$button(
            type = "button",
            id = "dwToggleRawQuery",
            class = "bl-link-btn bl-adv-only-inline",
            "Editar string"
          )
        ),

        shiny::div(
          id = "dwStructuredQueryWrap",
          shiny::div(
            class = "bl-search-box",
            bl_icon("search", 15, "bl-search-box-ico"),
            shiny::tags$input(
              id = "omniQuery",
              type = "text",
              class = "bl-search-input",
              placeholder = bl_i18n("omni_query_ph", lang),
              `data-i18n-ph` = "omni_query_ph",
              autocomplete = "off"
            ),
            shiny::tags$button(
              type = "button",
              id = "dwClearQueryBtn",
              class = "bl-search-clear",
              title = "Limpar busca",
              `aria-label` = "Limpar busca",
              bl_icon("x", 13)
            )
          ),

          shiny::div(
            class = "bl-inline-field",
            shiny::tags$label(class = "bl-inline-lbl", `for` = "omniFieldScope", "Buscar em"),
            shiny::selectInput(
              "omniFieldScope",
              label = NULL,
              choices = c(
                "Todos os campos" = "all",
                "T\u00edtulo" = "title",
                "T\u00edtulo e resumo" = "title_abstract",
                "Assunto / Palavras-chave" = "subject",
                "Autor" = "author",
                "Publica\u00e7\u00e3o" = "source"
              ),
              selected = "all",
              selectize = FALSE,
              width = "100%"
            )
          ),

          # Advanced-only dynamic Boolean Builder
          shiny::div(id = "dwExtraQueryRows", class = "dw-clause-list bl-adv-only-flex"),
          shiny::div(
            class = "dw-clause-add-bar bl-adv-only-flex",
            shiny::tags$button(type = "button", id = "dwAddAndRowBtn", class = "dw-clause-add-btn", title = "Adicionar bloco AND", bl_icon("plus", 12), "Termo AND"),
            shiny::tags$button(type = "button", id = "dwAddOrRowBtn", class = "dw-clause-add-btn", title = "Adicionar sin\u00f4nimo OR", bl_icon("plus", 12), "Sin\u00f4nimo OR"),
            shiny::tags$button(type = "button", id = "dwAddNotRowBtn", class = "dw-clause-add-btn", title = "Excluir termos", bl_icon("minus", 12), "Excluir NOT")
          ),
          shiny::div(
            class = "sr-only-shiny",
            shiny::tags$input(id = "omniBlock2And", type = "text", value = ""),
            shiny::tags$input(id = "omniSynonyms", type = "text", value = ""),
            shiny::tags$input(id = "omniExcludeTerms", type = "text", value = "")
          ),
          shiny::div(
            id = "dwLiveFormulaPreview",
            class = "dw-formula-box is-empty bl-adv-only",
            "Digite um termo para visualizar a express\u00e3o booleana."
          ),
          shiny::div(
            class = "bl-adv-only",
            shiny::uiOutput("omniSuggestedTermsUI")
          )
        ),

        shiny::div(
          id = "dwRawQueryWrap",
          style = "display:none;",
          shiny::tags$textarea(
            id = "omniRawQueryPreview",
            rows = "4",
            class = "form-control",
            style = "width:100%;font-family:var(--font-mono);font-size:0.79rem;",
            placeholder = "(\"saude publica\" OR \"atencao primaria\") NOT (veterinaria)"
          )
        )
      ),

      # 2. BASES DE DADOS
      shiny::div(
        class = "dw-pane-section",
        shiny::div(
          class = "dw-sec-head",
          shiny::span("Bases de dados", class = "bl-sb-label"),
          shiny::div(
            style = "display:inline-flex;align-items:center;gap:8px;",
            shiny::tags$button(type = "button", id = "dwSrcAllBtn", class = "bl-link-btn", "Todas"),
            shiny::tags$button(type = "button", id = "dwSrcNoneBtn", class = "bl-link-btn is-muted", "Limpar"),
            shiny::span(
              class = "bl-count-pill",
              shiny::tags$span(id = "omniSelectedSourcesCount", class = "tabular", "4"),
              "/7"
            )
          )
        ),

        shiny::div(
          id = "dwScopePresetSeg",
          class = "dw-scope-seg",
          shiny::tags$button(
            type = "button",
            class = "dw-scope-btn active",
            `data-scope` = "all",
            title = "SciELO, BDTD, Oasisbr e LA Referencia",
            "Todas"
          ),
          shiny::tags$button(
            type = "button",
            class = "dw-scope-btn",
            `data-scope` = "articles",
            title = "SciELO, SPELL e Dialnet (artigos)",
            "Artigos"
          ),
          shiny::tags$button(
            type = "button",
            class = "dw-scope-btn",
            `data-scope` = "theses",
            title = "BDTD, TESEO e Oasisbr (teses e disserta\u00e7\u00f5es)",
            "Teses"
          )
        ),

        shiny::div(
          id = "dwSourcePillsWrap",
          class = "dw-src-pills-grid",
          src_tile("scielo", "SciELO", "SciELO (Crossref + JATS XML)", checked = TRUE, gear_target = "#dwCondScielo", gear_title = "Configurar SciELO"),
          src_tile("spell", "SPELL", "SPELL / ANPAD (60 peri\u00f3dicos)", checked = FALSE, gear_target = "#dwCondSpell", gear_title = "Configurar SPELL"),
          src_tile("dialnet", "Dialnet", "Dialnet (via OpenAlex)", checked = FALSE, gear_target = "#dwCondOpenAlex", gear_title = "Configurar Dialnet"),
          src_tile("bdtd", "BDTD", "BDTD (IBICT)", checked = TRUE, gear_target = "#dwCondBdtd", gear_title = "Configurar BDTD"),
          src_tile("teseo", "TESEO", "TESEO (teses doutorais ES)", checked = FALSE, gear_target = "#dwCondOpenAlex", gear_title = "Configurar TESEO"),
          src_tile("oasisbr", "Oasisbr", "Oasisbr (IBICT)", checked = TRUE),
          src_tile("lareferencia", "LA Referencia", "LA Referencia (12 pa\u00edses)", checked = TRUE, span_full = TRUE)
        ),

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

        # Advanced-only: Limit per source + high-visibility SVG disclosure bar
        shiny::div(
          class = "bl-adv-only",
          shiny::div(
            class = "prop-row",
            style = "margin-top:10px;",
            shiny::tags$label(class = "prop-label", bl_i18n("omni_limit", lang), `data-i18n` = "omni_limit", `for` = "omniLimit"),
            shiny::numericInput("omniLimit", label = NULL, value = 50, min = 5, max = 500, step = 10, width = "100%")
          ),
          shiny::tags$button(
            type = "button",
            id = "dwToggleSubconfigsBtn",
            class = "bl-disclose-btn",
            shiny::span(
              class = "bl-disclose-left",
              shiny::span("Ajustes espec\u00edficos das bases"),
              shiny::span(id = "dwActiveSubcfgCount", class = "bl-count-pill", "2")
            ),
            bl_icon("chevron-down", 15, "bl-disclose-chev")
          ),
          shiny::div(
            id = "dwSourceSubconfigsWrap",
            class = "dw-acc-body-wrap",
            shiny::div(
              class = "dw-acc-body-inner",
              shiny::div(
                class = "dw-subcfg-stack",
                style = "padding-top:8px;",
                # SciELO
                shiny::div(
                  id = "dwCondScielo",
                  class = "dw-subcfg-card",
                  shiny::div(
                    class = "dw-subcfg-head",
                    shiny::span(class = "dw-subcfg-title", "SciELO"),
                    shiny::div(
                      style = "display:inline-flex;align-items:center;gap:6px;",
                      shiny::span(id = "dwScieloSummaryTag", class = "bl-subcfg-tag", "6 cole\u00e7\u00f5es"),
                      shiny::div(onclick = "event.stopPropagation();", bl_help_badge("omni_help_scielo_col", lang)),
                      bl_icon("chevron-down", 14, "dw-subcfg-chev-ico")
                    )
                  ),
                  shiny::div(
                    class = "dw-subcfg-body",
                    bl_switch(
                      "omniEnrichCR",
                      shiny::tagList(
                        shiny::span(bl_i18n("omni_enrich_short", lang), `data-i18n` = "omni_enrich_short"),
                        bl_help_badge("omni_help_enrich_cr", lang)
                      ),
                      value = FALSE
                    ),
                    shiny::div(
                      class = "bl-chip-group",
                      style = "margin-top:6px;",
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

                # SPELL
                shiny::div(
                  id = "dwCondSpell",
                  class = "dw-subcfg-card",
                  style = "display:none;",
                  shiny::div(
                    class = "dw-subcfg-head",
                    shiny::span(class = "dw-subcfg-title", "SPELL / ANPAD"),
                    shiny::div(
                      style = "display:inline-flex;align-items:center;gap:6px;",
                      shiny::span(id = "dwSpellSummaryTag", class = "bl-subcfg-tag", "3 \u00e1reas (60)"),
                      bl_icon("chevron-down", 14, "dw-subcfg-chev-ico")
                    )
                  ),
                  shiny::div(
                    class = "dw-subcfg-body",
                    shiny::div(
                      class = "bl-chip-group",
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
                      style = "margin-top:6px;",
                      shiny::textInput(
                        "omniSpellIssns",
                        label = NULL,
                        value = "",
                        placeholder = "ISSNs espec\u00edficos (opcional)",
                        width = "100%"
                      )
                    )
                  )
                ),

                # BDTD
                shiny::div(
                  id = "dwCondBdtd",
                  class = "dw-subcfg-card",
                  shiny::div(
                    class = "dw-subcfg-head",
                    shiny::span(class = "dw-subcfg-title", "BDTD"),
                    shiny::div(
                      style = "display:inline-flex;align-items:center;gap:6px;",
                      shiny::span(id = "dwBdtdSummaryTag", class = "bl-subcfg-tag", "Teses + Diss."),
                      bl_icon("chevron-down", 14, "dw-subcfg-chev-ico")
                    )
                  ),
                  shiny::div(
                    class = "dw-subcfg-body",
                    shiny::div(
                      class = "prop-row",
                      style = "grid-template-columns:52px minmax(0,1fr);",
                      shiny::tags$label(class = "prop-label", "Grau", `for` = "omniBdtdDegree"),
                      shiny::selectInput(
                        "omniBdtdDegree",
                        label = NULL,
                        choices = c(
                          "Mestrado + Doutorado" = "all",
                          "Doutorado (Teses)" = "doctoralThesis",
                          "Mestrado (Disserta\u00e7\u00f5es)" = "masterThesis"
                        ),
                        selected = "all",
                        selectize = FALSE,
                        width = "100%"
                      )
                    )
                  )
                ),

                # Dialnet / TESEO
                shiny::div(
                  id = "dwCondOpenAlex",
                  class = "dw-subcfg-card",
                  style = "display:none;",
                  shiny::div(
                    class = "dw-subcfg-head",
                    shiny::span(class = "dw-subcfg-title", shiny::span(id = "dwOpenAlexCardTitle", "Dialnet / TESEO")),
                    shiny::div(
                      style = "display:inline-flex;align-items:center;gap:6px;",
                      shiny::tags$button(
                        type = "button",
                        class = "bl-link-btn",
                        onclick = "event.stopPropagation(); if(window.setBibliolatamStep) window.setBibliolatamStep('settings');",
                        "Chave API"
                      ),
                      bl_icon("chevron-down", 14, "dw-subcfg-chev-ico")
                    )
                  ),
                  shiny::div(
                    class = "dw-subcfg-body",
                    bl_switch("omniOpenAlexOA", "Apenas acesso aberto", value = FALSE),
                    shiny::div(
                      id = "dwCondDialnetTypeRow",
                      class = "prop-row",
                      style = "margin-top:6px;grid-template-columns:60px minmax(0,1fr);",
                      shiny::tags$label(class = "prop-label", "Dialnet", `for` = "omniDialnetType"),
                      shiny::selectInput(
                        "omniDialnetType",
                        label = NULL,
                        choices = c(
                          "Todos" = "all",
                          "Artigos" = "article",
                          "Artigos e revis\u00f5es" = "article|review"
                        ),
                        selected = "all",
                        selectize = FALSE,
                        width = "100%"
                      )
                    ),
                    shiny::div(
                      id = "dwCondTeseoNote",
                      style = "display:none;margin-top:4px;font-size:0.75rem;color:var(--text-muted);",
                      "TESEO: apenas teses doutorais ES"
                    )
                  )
                )
              )
            )
          )
        )
      ),

      # 3. PERIODO & IDIOMA
      shiny::div(
        class = "dw-pane-section",
        shiny::div(
          class = "dw-sec-head",
          shiny::span("Per\u00edodo & idioma", class = "bl-sb-label")
        ),
        shiny::div(
          class = "bl-year-row",
          shiny::numericInput("omniYearStart", label = NULL, value = NA, min = 1900, max = 2030, width = "100%"),
          shiny::span(class = "bl-year-dash", "\u2013"),
          shiny::numericInput("omniYearEnd", label = NULL, value = NA, min = 1900, max = 2030, width = "100%")
        ),
        shiny::div(
          class = "dw-yr-chips",
          shiny::tags$button(type = "button", class = "bl-quick-pill dw-yr-chip", `data-yr-span` = "5", "5 anos"),
          shiny::tags$button(type = "button", class = "bl-quick-pill dw-yr-chip", `data-yr-span` = "10", "10 anos"),
          shiny::tags$button(type = "button", class = "bl-quick-pill dw-yr-chip", `data-yr-span` = "clear", "Todo per\u00edodo")
        ),
        shiny::div(
          style = "margin-top:12px;",
          shiny::tags$div(
            style = "display:flex;align-items:center;gap:4px;font-size:0.786rem;color:var(--text-muted);margin-bottom:6px;",
            shiny::span(bl_i18n("omni_adv_languages", lang), `data-i18n` = "omni_adv_languages"),
            bl_help_badge("omni_help_languages", lang)
          ),
          shiny::div(
            class = "bl-chip-group is-equal-3",
            shiny::checkboxGroupInput(
              "omniLanguageFilter",
              label = NULL,
              choices = c("Portugu\u00eas" = "PORTUGUESE", "Espanhol" = "SPANISH", "Ingl\u00eas" = "ENGLISH"),
              selected = character(0L),
              inline = TRUE
            )
          )
        ),
        shiny::div(
          style = "margin-top:10px;",
          bl_switch(
            "omniExpandLang",
            shiny::tagList(
              shiny::span("Buscar termo em PT, ES e EN", `data-i18n` = "omni_expand_short"),
              bl_help_badge("omni_help_expand", lang)
            ),
            value = FALSE
          )
        ),
        shiny::uiOutput("omniMultilingualPreviewUI")
      ),

      # 4A (ADVANCED): CRITERIOS DE INCLUSAO
      shiny::div(
        id = "dwAccFilters",
        class = "dw-acc-sec bl-adv-only",
        shiny::tags$button(
          type = "button",
          class = "dw-acc-head",
          shiny::span(
            class = "dw-acc-left",
            shiny::span(class = "dw-acc-title", "Crit\u00e9rios de inclus\u00e3o"),
            shiny::span(id = "dwActiveFiltersBadge", class = "dw-acc-badge is-zero", "0")
          ),
          bl_icon("chevron-down", 15, "dw-acc-chev-ico")
        ),
        shiny::div(
          class = "dw-acc-body-wrap",
          shiny::div(
            class = "dw-acc-body-inner",
            shiny::div(
              class = "dw-acc-body",
              shiny::div(
                style = "margin-bottom:10px;",
                shiny::tags$div(
                  style = "display:flex;align-items:center;gap:4px;font-size:0.786rem;color:var(--text-muted);margin-bottom:6px;",
                  shiny::span(bl_i18n("omni_adv_doc_types", lang), `data-i18n` = "omni_adv_doc_types"),
                  bl_help_badge("omni_help_doc_types", lang)
                ),
                shiny::div(
                  class = "bl-chip-group",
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
                )
              ),
              bl_switch("omniRequireDoi", shiny::tagList(shiny::span(bl_i18n("omni_adv_req_doi", lang), `data-i18n` = "omni_adv_req_doi"), bl_help_badge("omni_help_req_doi", lang)), FALSE),
              bl_switch("omniRequireAbstract", shiny::tagList(shiny::span(bl_i18n("omni_adv_req_ab", lang), `data-i18n` = "omni_adv_req_ab"), bl_help_badge("omni_help_req_ab", lang)), FALSE),
              bl_switch("omniRequireCR", "Exigir refer\u00eancias (CR)", FALSE),
              shiny::uiOutput("omniConflictWarningUI")
            )
          )
        )
      ),

      # 4B (ADVANCED): PROCESSAMENTO & EXPORTACAO
      shiny::div(
        id = "dwAccTech",
        class = "dw-acc-sec bl-adv-only",
        shiny::tags$button(
          type = "button",
          class = "dw-acc-head",
          shiny::span(class = "dw-acc-left", shiny::span(class = "dw-acc-title", "Processamento & exporta\u00e7\u00e3o")),
          bl_icon("chevron-down", 15, "dw-acc-chev-ico")
        ),
        shiny::div(
          class = "dw-acc-body-wrap",
          shiny::div(
            class = "dw-acc-body-inner",
            shiny::div(
              class = "dw-acc-body",
              bl_switch("omniDeduplicate", shiny::tagList(shiny::span(bl_i18n("omni_dedup_short", lang), `data-i18n` = "omni_dedup_short"), bl_help_badge("omni_help_dedup", lang)), TRUE),
              bl_switch("omniNormalizeAuthors", shiny::tagList(shiny::span(bl_i18n("omni_adv_norm_au", lang), `data-i18n` = "omni_adv_norm_au"), bl_help_badge("omni_help_norm_au", lang)), TRUE),
              bl_switch("omniAsciiKeywords", "Palavras-chave sem acentos", FALSE),
              shiny::div(
                style = "margin-top:8px;padding-top:8px;border-top:1px solid var(--border);",
                shiny::tags$button(
                  id = "omniToggleAdvanced",
                  type = "button",
                  class = "bl-disclose-btn",
                  shiny::tags$span(bl_i18n("omni_adv_toggle", lang), `data-i18n` = "omni_adv_toggle"),
                  shiny::tags$span(id = "omniAdvancedChevron", class = "bl-chev-wrap", bl_icon("chevron-down", 14))
                ),
                shiny::div(
                  id = "omniAdvancedPanel",
                  class = "dw-acc-body-wrap",
                  style = "display: none;",
                  shiny::div(
                    class = "dw-acc-body-inner",
                    shiny::div(
                      style = "padding-top:10px;",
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
                      bl_switch("omniCsvBom", shiny::tagList(shiny::span(bl_i18n("omni_adv_csv_bom", lang), `data-i18n` = "omni_adv_csv_bom"), bl_help_badge("omni_help_csv_bom", lang)), FALSE),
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
              )
            )
          )
        )
      ),

      # 4C (ADVANCED): ARQUIVOS LOCAIS
      shiny::div(
        id = "dwAccLocalFiles",
        class = "dw-acc-sec bl-adv-only",
        shiny::tags$button(
          type = "button",
          class = "dw-acc-head",
          shiny::span(
            class = "dw-acc-left",
            shiny::span(class = "dw-acc-title", "Arquivos locais"),
            shiny::span(class = "bl-subcfg-tag", ".ris / .bib")
          ),
          bl_icon("chevron-down", 15, "dw-acc-chev-ico")
        ),
        shiny::div(
          class = "dw-acc-body-wrap",
          shiny::div(
            class = "dw-acc-body-inner",
            shiny::div(
              class = "dw-acc-body",
              shiny::fileInput(
                "omniLocalFiles",
                label = NULL,
                multiple = TRUE,
                accept = c(".csv", ".tsv", ".txt", ".ris", ".bib", ".xml", ".zip", ".html", ".RData", ".rds"),
                buttonLabel = "Escolher",
                placeholder = "Redalyc, SPELL, Scopus",
                width = "100%"
              ),
              shiny::actionButton(
                "omniMergeLocalBtn",
                label = "Mesclar na planilha",
                class = "btn-subtle",
                style = "width:100%;"
              )
            )
          )
        )
      )
    ),

    # Clean Sticky Search Footer
    shiny::div(
      class = "bl-sb-footer",
      shiny::actionButton(
        "omniSearchBtn",
        label = shiny::tagList(bl_icon("search", 15), shiny::tags$span(bl_i18n("omni_search_btn", lang), `data-i18n` = "omni_search_btn")),
        class = "btn-primary-clean bl-sb-search-cta"
      ),
      shiny::div(
        class = "bl-sb-footer-meta bl-adv-only-flex",
        shiny::span(id = "dwSyncStateText", "Pronto"),
        shiny::div(
          style = "display:inline-flex;align-items:center;gap:10px;flex-shrink:0;",
          shiny::actionLink("omniShowDiagBtn", label = "Log", class = "bl-link-btn is-muted"),
          shiny::tags$button(type = "button", id = "dwToggleApiSyntaxBtn", class = "bl-link-btn", "Query APIs")
        )
      )
    )
  )
}
