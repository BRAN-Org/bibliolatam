#' Internal Modular CSS Dependency for bibliolatam Workbench
#'
#' Loads the externalized stylesheets from `inst/app/www/css/` via
#' `htmltools::htmlDependency()`, deduplicated automatically by Shiny across
#' standalone `run_app()`, `biblioshiny` modules, and webR/Shinylive.
#'
#' @return An `html_dependency` object.
#' @noRd
bran_design_css <- function() {
  pkg_ver <- tryCatch(
    as.character(utils::packageVersion("bibliolatam")),
    error = function(e) "1.1.0"
  )
  htmltools::htmlDependency(
    name = "bibliolatam-ui",
    version = pkg_ver,
    src = c(file = "app/www"),
    package = "bibliolatam",
    stylesheet = c(
      "css/tokens.css",
      "css/base.css",
      "css/layout.css",
      "css/sidebar.css",
      "css/inspector.css",
      "css/modals.css",
      "css/components.css",
      "css/grid.css"
    ),
    script = c(
      "js/shell.js",
      "js/workbench.js"
    )
  )
}

#' Run the standalone bibliolatam Shiny application
#'
#' Launches the interactive bibliolatam scientometric workbench featuring a
#' 4-step analytical pipeline (1. Strategy & Collection, 2. Cleaning & PRISMA
#' Screening, 3. Duplicate Audit & VOSviewer Thesaurus, 4. Analytical Readiness
#' & Export), a flush 3-pane master-detail data grid, Simple/Advanced search
#' builder, unified API + local file ingestion, local session history, and
#' trilingual support (`en`, `pt`, `es`).
#'
#' @param port Integer. The TCP port that the application should listen on. Default is NULL.
#' @param host Character. The IPv4 address that the application should listen on. Default is "127.0.0.1".
#' @param launch.browser Logical. If TRUE, the system's default web browser will be launched. Default is interactive().
#' @param default_lang Character. Default interface language: "en" (English), "pt" (Portuguese), or "es" (Spanish). Default is "en".
#' @return A Shiny app object representing the interactive bibliolatam application, which runs locally when executed interactively.
#' @export
#' @examples
#' if (interactive()) {
#'   run_app()
#' }
run_app <- function(port = getOption("shiny.port"),
                    host = getOption("shiny.host", "127.0.0.1"),
                    launch.browser = interactive(),
                    default_lang = c("en", "pt", "es")) {
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop("Package 'shiny' is required to run the application. Please install with install.packages('shiny').", call. = FALSE)
  }
  if (!requireNamespace("htmltools", quietly = TRUE)) {
    stop("Package 'htmltools' is required to run the application. Please install with install.packages('htmltools').", call. = FALSE)
  }

  default_lang <- match.arg(default_lang)
  pkg_ver <- tryCatch(as.character(utils::packageVersion("bibliolatam")), error = function(e) "1.1.1")

  ui <- shiny::fluidPage(
    title = "bibliolatam \u2014 Scientometric Workbench",
    theme = NULL,
    shiny::tags$head(
      bran_design_css(),
      bl_i18n_script(default_lang = default_lang)
    ),
    shiny::div(
      class = "dw-shell",
      shiny::tags$header(
        class = "dw-topbar",
        shiny::div(
          class = "dw-brand",
          shiny::span(class = "dw-brand-name", "bibliolatam"),
          shiny::tags$button(
            type = "button",
            id = "dwReleaseNotesBtn",
            class = "dw-brand-ver-btn",
            `data-pkg-ver` = pkg_ver,
            title = bl_i18n("header_patch_notes_tip", default_lang),
            `data-i18n-title` = "header_patch_notes_tip",
            shiny::span(paste0("v", pkg_ver)),
            shiny::span(class = "dw-ver-dot", `aria-hidden` = "true")
          )
        ),

        shiny::tags$nav(
          class = "dw-stepper",
          `aria-label` = "Workspace navigation",
          shiny::tags$button(
            type = "button",
            class = "dw-step-btn active",
            `data-step` = "1",
            bl_icon("search", 13),
            shiny::span("Omnisearch")
          ),
          shiny::tags$button(
            type = "button",
            class = "dw-step-btn",
            `data-step` = "import",
            title = bl_i18n("dw_util_import", default_lang),
            bl_icon("upload", 13),
            shiny::span(bl_i18n("dw_util_import", default_lang), `data-i18n` = "dw_util_import")
          ),
          shiny::span(class = "dw-tab-sep", `aria-hidden` = "true"),
          shiny::tags$button(
            type = "button",
            class = "dw-step-btn",
            `data-step` = "settings",
            id = "dwTopApisBtn",
            title = bl_i18n("dw_util_apis", default_lang),
            bl_icon("settings", 13),
            shiny::span(bl_i18n("dw_util_apis", default_lang), `data-i18n` = "dw_util_apis")
          ),
          shiny::tags$button(
            type = "button",
            class = "dw-step-btn",
            `data-step` = "about",
            title = bl_i18n("tab_about", default_lang),
            bl_icon("info", 13),
            shiny::span(bl_i18n("tab_about", default_lang), `data-i18n` = "tab_about")
          )
        ),

        shiny::div(
          class = "dw-topbar-right",
          shiny::uiOutput("appCorpusStatusPill", inline = TRUE),
          shiny::div(
            class = "dw-lang-seg",
            role = "group",
            title = "Tamanho do texto / Escala",
            shiny::tags$button(type = "button", id = "dwFontDec", class = "dw-lang-btn dw-zoom-btn", `data-zoom` = "0.92", "A-"),
            shiny::tags$button(type = "button", id = "dwFontReset", class = "dw-lang-btn dw-zoom-btn active", `data-zoom` = "1", "A"),
            shiny::tags$button(type = "button", id = "dwFontInc", class = "dw-lang-btn dw-zoom-btn", `data-zoom` = "1.10", "A+")
          ),
          shiny::tags$button(
            type = "button",
            id = "theme-toggle",
            class = "dw-util-btn",
            title = "Alternar tema claro/escuro",
            shiny::HTML('<svg class="icon-sun" width="13" height="13" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8"><circle cx="12" cy="12" r="4"/><path d="M12 2v2M12 20v2M4.93 4.93l1.41 1.41M17.66 17.66l1.41 1.41M2 12h2M20 12h2M4.93 19.07l1.41-1.41M17.66 6.34l1.41-1.41"/></svg><svg class="icon-moon" width="13" height="13" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8"><path d="M20.5 14.5A8.5 8.5 0 0 1 9.5 3.5a8.5 8.5 0 1 0 11 11z"/></svg>')
          ),
          shiny::div(
            class = "dw-lang-seg",
            role = "group",
            shiny::tags$button(type = "button", class = if (default_lang == "pt") "dw-lang-btn active" else "dw-lang-btn", id = "btn_lang_pt", onclick = "setBibliolatamLang('pt')", "PT"),
            shiny::tags$button(type = "button", class = if (default_lang == "es") "dw-lang-btn active" else "dw-lang-btn", id = "btn_lang_es", onclick = "setBibliolatamLang('es')", "ES"),
            shiny::tags$button(type = "button", class = if (default_lang == "en") "dw-lang-btn active" else "dw-lang-btn", id = "btn_lang_en", onclick = "setBibliolatamLang('en')", "EN")
          )
        )
      ),

      shiny::tags$main(
        class = "dw-main-canvas",
        id = "main-canvas",
        shiny::tags$section(id = "search-tab", class = "tab-panel active", omnisearchUI(lang = default_lang)),
        shiny::tags$section(id = "import-tab", class = "tab-panel", shiny::div(class = "dw-stage-wrap", importHubUI(lang = default_lang))),
        shiny::tags$section(id = "settings-tab", class = "tab-panel", shiny::div(class = "dw-stage-wrap", settingsUI(lang = default_lang))),
        shiny::tags$section(id = "about-tab", class = "tab-panel", shiny::div(class = "dw-stage-wrap", bibliolatamInfoUI(lang = default_lang)))
      )
    )
  )

  server <- function(input, output, session) {
    values <- shiny::reactiveValues(M = NULL, Morig = NULL, external_push = NULL)
    settings <- settingsServer(input, output, session, values = values)
    omnisearchServer(input, output, session, values = values, settings = settings)
    importHubServer(input, output, session, values = values, settings = settings)

    shiny::observeEvent(input$blOpenReleaseNotes, {
      lang <- if (!is.null(input$current_lang) && nzchar(input$current_lang)) tolower(input$current_lang) else default_lang
      bl_show_release_notes_modal(lang = lang, pkg_ver = pkg_ver)
    })

    output$appCorpusStatusPill <- shiny::renderUI({
      lang <- if (!is.null(input$current_lang) && nzchar(input$current_lang)) tolower(input$current_lang) else default_lang
      n_rec <- if (is.data.frame(values$M)) nrow(values$M) else 0L
      shiny::tags$span(
        if (n_rec > 0L) sprintf(bl_i18n("header_corpus_pill", lang), n_rec) else bl_i18n("header_corpus_empty", lang),
        style = sprintf(
          "font-family:var(--font-sans);font-size:11.5px;font-weight:500;font-variant-numeric:tabular-nums;color:%s;",
          if (n_rec > 0L) "var(--dw-accent)" else "var(--text-muted)"
        )
      )
    })
  }

  shiny::shinyApp(
    ui = ui,
    server = server,
    options = list(port = port, host = host, launch.browser = launch.browser)
  )
}
