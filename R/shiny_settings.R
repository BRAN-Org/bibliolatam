#' Settings & API Diagnostics UI Component
#'
#' Provides global network, API quota (Crossref Polite Pool / OpenAlex key), export defaults,
#' live endpoint health checks, and R environment diagnostics styled with the BRAN editorial system.
#'
#' @param lang Character. Interface language: `"en"`, `"pt"`, or `"es"`. Default is `"en"`.
#' @return A Shiny tag list (`shiny.tag.list`).
#' @keywords internal
#' @export
#' @examples
#' if (interactive()) {
#'   library(shiny)
#'   ui <- fluidPage(settingsUI())
#'   server <- function(input, output, session) {
#'     settingsServer(input, output, session)
#'   }
#'   shinyApp(ui, server)
#' }
settingsUI <- function(lang = "en") {
  shiny::tagList(
    shiny::div(
      id = "settingsPanel",
      shiny::span(class = "eyebrow-date", bl_i18n("settings_badge", lang), `data-i18n` = "settings_badge"),
      shiny::tags$h1(
        bl_i18n("settings_title", lang),
        `data-i18n` = "settings_title",
        class = "page-title"
      ),
      shiny::fluidRow(
        style = "margin-top: 20px;",
        shiny::column(
          width = 6,
          shiny::div(
            class = "soft-block",
            shiny::h5(bl_i18n("settings_net_sec", lang), `data-i18n` = "settings_net_sec", class = "section-heading", style = "margin-top:0;"),
            shiny::textInput(
              "settingsCrossrefMailto",
              label = shiny::tags$span(bl_i18n("settings_mailto", lang), `data-i18n` = "settings_mailto"),
              value = getOption("bibliolatam.crossref_mailto", "gabrielngama@gmail.com"),
              width = "100%"
            ),
            shiny::passwordInput(
              "settingsOpenAlexKey",
              label = shiny::tags$span(bl_i18n("settings_openalex_key", lang), `data-i18n` = "settings_openalex_key"),
              value = as.character(ifelse(is.null(getOption("bibliolatam.openalex_api_key", NULL)), "", getOption("bibliolatam.openalex_api_key", ""))),
              width = "100%"
            ),
            shiny::fluidRow(
              shiny::column(
                width = 6,
                shiny::numericInput(
                  "settingsTimeout",
                  label = shiny::tags$span(bl_i18n("settings_timeout", lang), `data-i18n` = "settings_timeout"),
                  value = 30,
                  min = 10,
                  max = 120,
                  step = 5,
                  width = "100%"
                )
              ),
              shiny::column(
                width = 6,
                shiny::numericInput(
                  "settingsLimit",
                  label = shiny::tags$span(bl_i18n("settings_limit", lang), `data-i18n` = "settings_limit"),
                  value = 50,
                  min = 5,
                  max = 300,
                  step = 5,
                  width = "100%"
                )
              )
            ),
            shiny::actionButton(
              "settingsCheckApisBtn",
              label = shiny::tagList(bl_icon("check-circle", 14), shiny::tags$span(bl_i18n("settings_check_apis", lang), `data-i18n` = "settings_check_apis")),
              class = "btn-primary-clean"
            ),
            shiny::uiOutput("settingsApiStatusUI")
          )
        ),
        shiny::column(
          width = 6,
          shiny::div(
            class = "soft-block",
            shiny::h5(bl_i18n("settings_export_sec", lang), `data-i18n` = "settings_export_sec", class = "section-heading", style = "margin-top:0;"),
            shiny::radioButtons(
              "settingsCsvSep",
              label = shiny::tags$span(bl_i18n("omni_adv_csv_sep", lang), `data-i18n` = "omni_adv_csv_sep"),
              choices = c("Comma (,)" = ",", "Semicolon (;)" = ";"),
              selected = ",",
              inline = TRUE
            ),
            shiny::checkboxInput(
              "settingsCsvBom",
              label = shiny::tags$span(bl_i18n("omni_adv_csv_bom", lang), `data-i18n` = "omni_adv_csv_bom"),
              value = FALSE
            ),
            shiny::hr(style = "border-color: var(--border);"),
            shiny::div(
              style = "display:flex;gap:8px;flex-wrap:wrap;",
              shiny::actionButton(
                "settingsResetBtn",
                label = shiny::tagList(bl_icon("rotate-ccw", 14), shiny::tags$span(bl_i18n("omni_adv_reset", lang), `data-i18n` = "omni_adv_reset")),
                class = "btn-subtle"
              ),
              shiny::actionButton(
                "settingsClearSessionBtn",
                label = shiny::tagList(bl_icon("trash", 14), shiny::tags$span(bl_i18n("settings_clear_session", lang), `data-i18n` = "settings_clear_session")),
                class = "btn-subtle",
                style = "color: var(--danger-accent, #b91c1c);"
              )
            )
          ),
          shiny::div(
            class = "soft-block",
            shiny::h5(bl_i18n("settings_env_sec", lang), `data-i18n` = "settings_env_sec", class = "section-heading", style = "margin-top:0;"),
            shiny::uiOutput("settingsEnvInfoUI")
          )
        )
      )
    )
  )
}

#' Settings & API Diagnostics Server Logic
#'
#' Manages reactive global settings propagated across workspaces, live API pings,
#' session clearing, and environment diagnostics.
#'
#' @param input Shiny input object.
#' @param output Shiny output object.
#' @param session Shiny session object.
#' @param values Optional global `reactiveValues` container (`M`, `Morig`). Default is `NULL`.
#' @param settings Optional `reactiveValues` container shared across modules. Default is `NULL`.
#' @return Returns the `settings` `reactiveValues` container invisibly.
#' @keywords internal
#' @export
#' @examples
#' if (interactive()) {
#'   library(shiny)
#'   ui <- fluidPage(settingsUI())
#'   server <- function(input, output, session) {
#'     settingsServer(input, output, session)
#'   }
#'   shinyApp(ui, server)
#' }
settingsServer <- function(input, output, session, values = NULL, settings = NULL) {
  if (is.null(settings)) {
    settings <- shiny::reactiveValues(
      timeout = 30,
      limit = 50L,
      crossref_mailto = "gabrielngama@gmail.com",
      openalex_api_key = "",
      csv_sep = ",",
      csv_bom = FALSE
    )
  }

  api_status <- shiny::reactiveVal(NULL)

  shiny::observe({
    if (!is.null(input$settingsTimeout) && !is.na(input$settingsTimeout)) {
      settings$timeout <- as.numeric(input$settingsTimeout)
    }
    if (!is.null(input$settingsLimit) && !is.na(input$settingsLimit)) {
      settings$limit <- as.integer(input$settingsLimit)
    }
    if (!is.null(input$settingsCrossrefMailto)) {
      settings$crossref_mailto <- trimws(as.character(input$settingsCrossrefMailto))
    }
    if (!is.null(input$settingsOpenAlexKey)) {
      settings$openalex_api_key <- trimws(as.character(input$settingsOpenAlexKey))
    }
    if (!is.null(input$settingsCsvSep)) {
      settings$csv_sep <- as.character(input$settingsCsvSep)
    }
    if (!is.null(input$settingsCsvBom)) {
      settings$csv_bom <- isTRUE(input$settingsCsvBom)
    }
  })

  shiny::observeEvent(input$settingsResetBtn, {
    shiny::updateTextInput(session, "settingsCrossrefMailto", value = "gabrielngama@gmail.com")
    shiny::updateTextInput(session, "settingsOpenAlexKey", value = "")
    shiny::updateNumericInput(session, "settingsTimeout", value = 30)
    shiny::updateNumericInput(session, "settingsLimit", value = 50)
    shiny::updateRadioButtons(session, "settingsCsvSep", selected = ",")
    shiny::updateCheckboxInput(session, "settingsCsvBom", value = FALSE)
    shiny::showNotification("Settings restored to defaults.", type = "message", duration = 3)
  })

  shiny::observeEvent(input$settingsClearSessionBtn, {
    if (!is.null(values)) {
      values$M <- NULL
      values$Morig <- NULL
    }
    shiny::showNotification("Active corpus cleared.", type = "message", duration = 3)
  })

  shiny::observeEvent(input$settingsCheckApisBtn, {
    endpoints <- list(
      "Crossref (SciELO/SPELL)" = "https://api.crossref.org/works?rows=1",
      "OpenAlex (Dialnet/TESEO)" = "https://api.openalex.org/works?per-page=1",
      "BDTD (IBICT)" = "https://bdtd.ibict.br/vufind/api/v1/search?lookfor=teste&limit=1",
      "Oasisbr (IBICT)" = "https://oasisbr.ibict.br/vufind/api/v1/search?lookfor=teste&limit=1",
      "LA Referencia" = "https://www.lareferencia.info/vufind/api/v1/search?lookfor=salud&limit=1",
      "Wikidata (PT/ES/EN)" = "https://www.wikidata.org/w/api.php?action=wbsearchentities&search=dengue&language=pt&format=json&limit=1"
    )

    res_rows <- lapply(names(endpoints), function(nm) {
      t0 <- proc.time()[["elapsed"]]
      ok <- tryCatch({
        txt <- bl_http_get_text(endpoints[[nm]], timeout = 6, retries = 0L)
        nzchar(txt) && grepl("^\\{", trimws(txt))
      }, error = function(e) FALSE)
      ms <- round((proc.time()[["elapsed"]] - t0) * 1000)
      list(name = nm, ok = ok, ms = ms)
    })
    api_status(res_rows)
  })

  output$settingsApiStatusUI <- shiny::renderUI({
    st <- api_status()
    if (is.null(st)) return(NULL)
    items <- lapply(st, function(x) {
      dot <- if (x$ok) "#10b981" else "#ef4444"
      lbl <- if (x$ok) sprintf("ONLINE (%d ms)", x$ms) else "OFFLINE"
      shiny::div(
        style = "display:flex;justify-content:space-between;align-items:center;padding:7px 10px;border-bottom:1px solid var(--border);font-size:0.857rem;",
        shiny::span(x$name, style = "font-weight:550;color:var(--text-primary);"),
        shiny::span(
          shiny::tags$span(style = sprintf("display:inline-block;width:6px;height:6px;border-radius:50%%;background:%s;margin-right:6px;", dot)),
          lbl,
          style = "font-family:var(--font-sans);font-variant-numeric:tabular-nums;font-size:0.786rem;font-weight:500;color:var(--text-muted);"
        )
      )
    })
    shiny::div(style = "margin-top:12px;background:var(--bg);border:1px solid var(--border);border-radius:8px;", items)
  })

  output$settingsEnvInfoUI <- shiny::renderUI({
    pkg_ver <- tryCatch(as.character(utils::packageVersion("bibliolatam")), error = function(e) "1.1.0")
    deps <- c("shiny", "bslib", "curl", "jsonlite", "xml2", "bibliometrix")
    avail <- vapply(deps, requireNamespace, logical(1L), quietly = TRUE)
    n_active <- if (!is.null(values) && is.data.frame(values$M)) nrow(values$M) else 0L

    shiny::div(
      style = "font-size:0.893rem;color:var(--text-muted);line-height:1.8;",
      shiny::div(shiny::strong("R Version: ", style = "color:var(--text-primary);"), R.version.string),
      shiny::div(shiny::strong("bibliolatam: ", style = "color:var(--text-primary);"), pkg_ver),
      shiny::div(shiny::strong("Active Corpus Records: ", style = "color:var(--text-primary);"), n_active),
      shiny::div(
        shiny::strong("Optional Packages: ", style = "color:var(--text-primary);"),
        paste(sprintf("%s (%s)", deps, ifelse(avail, "OK", "missing")), collapse = " | ")
      )
    )
  })

  invisible(settings)
}
