#' Bibliolatam Info UI Component for Biblioshiny and BRAN About Page
#'
#' Renders the information and documentation tab styled with the BRAN editorial design system.
#'
#' @param lang Character. Interface language: "en", "pt", or "es". Default is "en".
#' @return A Shiny tag list (`shiny.tag.list`) containing the HTML documentation and governance overview for bibliolatam.
#' @keywords internal
#' @export
#' @examples
#' if (interactive()) {
#'   library(shiny)
#'   ui <- fluidPage(bibliolatamInfoUI())
#'   server <- function(input, output, session) {}
#'   shinyApp(ui, server)
#' }
bibliolatamInfoUI <- function(lang = "en") {
  shiny::tagList(
    shiny::div(
      shiny::span(class = "eyebrow-date", "BRAN Org \u00b7 Ciencia Aberta \u00b7 DOI 10.5281/zenodo.23623700"),
      shiny::tags$h1(
        "bibliolatam",
        class = "page-title"
      ),
      shiny::p(
        bl_i18n("info_tagline", lang),
        `data-i18n` = "info_tagline",
        class = "editorial-lead"
      ),

      shiny::div(
        class = "soft-block",
        shiny::tags$h4(
          bl_i18n("info_why", lang),
          `data-i18n` = "info_why",
          style = "font-weight: 600; color: var(--text-primary); margin-top: 0;"
        ),
        shiny::tags$p(
          shiny::HTML(bl_i18n("info_why_p1", lang)),
          `data-i18n-html` = "info_why_p1",
          style = "font-size: 0.92rem; line-height: 1.65;"
        ),
        shiny::tags$p(
          shiny::HTML(bl_i18n("info_why_p2", lang)),
          `data-i18n-html` = "info_why_p2",
          style = "font-size: 0.92rem; line-height: 1.65; margin-bottom: 0;"
        )
      ),

      shiny::div(
        class = "soft-block",
        shiny::tags$h4(
          bl_i18n("info_sources_transparency_title", lang),
          `data-i18n` = "info_sources_transparency_title",
          style = "font-weight: 600; color: var(--text-primary); margin-top: 0;"
        ),
        shiny::tags$p(
          bl_i18n("info_sources_transparency_lead", lang),
          `data-i18n` = "info_sources_transparency_lead",
          style = "font-size: 0.90rem; margin-bottom: 8px;"
        ),
        shiny::tags$ul(
          style = "color: var(--text-muted); line-height: 1.75; font-size: 0.89rem; padding-left: 18px; margin-bottom: 10px;",
          shiny::tags$li(shiny::HTML(bl_i18n("info_src_scielo_api", lang)), `data-i18n-html` = "info_src_scielo_api"),
          shiny::tags$li(shiny::HTML(bl_i18n("info_src_spell_api", lang)), `data-i18n-html` = "info_src_spell_api"),
          shiny::tags$li(shiny::HTML(bl_i18n("info_src_openalex_api", lang)), `data-i18n-html` = "info_src_openalex_api"),
          shiny::tags$li(shiny::HTML(bl_i18n("info_src_vufind_api", lang)), `data-i18n-html` = "info_src_vufind_api"),
          shiny::tags$li(shiny::HTML(bl_i18n("info_src_redalyc_api", lang)), `data-i18n-html` = "info_src_redalyc_api")
        ),
        shiny::tags$p(
          shiny::HTML(bl_i18n("info_tc_method_note", lang)),
          `data-i18n-html` = "info_tc_method_note",
          style = "font-size: 0.84rem; color: var(--text-muted); line-height: 1.6; margin-bottom: 0; padding-top: 8px; border-top: 1px solid var(--border);"
        )
      ),

      shiny::h4(
        bl_i18n("rn_section_title", lang),
        `data-i18n` = "rn_section_title",
        class = "section-heading"
      ),
      bl_render_feedback_callout(lang = lang, in_modal = FALSE),
      bl_render_release_notes(lang = lang),

      shiny::h4(
        bl_i18n("info_repos_title", lang),
        `data-i18n` = "info_repos_title",
        class = "section-heading"
      ),

      shiny::tags$ul(
        class = "feed-list repo-index-grid",
        shiny::tags$li(
          class = "feed-item",
          shiny::div(class = "feed-title", "SciELO"),
          shiny::p(bl_i18n("info_scielo_desc", lang), `data-i18n` = "info_scielo_desc", class = "feed-summary")
        ),
        shiny::tags$li(
          class = "feed-item",
          shiny::div(class = "feed-title", "BDTD"),
          shiny::p(bl_i18n("info_bdtd_desc", lang), `data-i18n` = "info_bdtd_desc", class = "feed-summary")
        ),
        shiny::tags$li(
          class = "feed-item",
          shiny::div(class = "feed-title", "Oasisbr"),
          shiny::p(bl_i18n("info_oasisbr_desc", lang), `data-i18n` = "info_oasisbr_desc", class = "feed-summary")
        ),
        shiny::tags$li(
          class = "feed-item",
          shiny::div(class = "feed-title", "SPELL / ANPAD"),
          shiny::p(bl_i18n("info_spell_desc", lang), `data-i18n` = "info_spell_desc", class = "feed-summary")
        ),
        shiny::tags$li(
          class = "feed-item",
          shiny::div(class = "feed-title", "Redalyc / AmeliCA"),
          shiny::p(bl_i18n("info_redalyc_desc", lang), `data-i18n` = "info_redalyc_desc", class = "feed-summary")
        ),
        shiny::tags$li(
          class = "feed-item",
          shiny::div(class = "feed-title", "LA Referencia"),
          shiny::p(bl_i18n("info_lareferencia_desc", lang), `data-i18n` = "info_lareferencia_desc", class = "feed-summary")
        ),
        shiny::tags$li(
          class = "feed-item",
          shiny::div(class = "feed-title", "Dialnet (Universidad de La Rioja)"),
          shiny::p(bl_i18n("info_dialnet_desc", lang), `data-i18n` = "info_dialnet_desc", class = "feed-summary")
        ),
        shiny::tags$li(
          class = "feed-item",
          shiny::div(class = "feed-title", "TESEO (Spanish Doctoral Theses)"),
          shiny::p(bl_i18n("info_teseo_desc", lang), `data-i18n` = "info_teseo_desc", class = "feed-summary")
        ),
        shiny::tags$li(
          class = "feed-item",
          shiny::div(class = "feed-title", bl_i18n("info_omnisearch_box_title", lang), `data-i18n` = "info_omnisearch_box_title"),
          shiny::p(bl_i18n("info_omnisearch_desc", lang), `data-i18n` = "info_omnisearch_desc", class = "feed-summary")
        )
      ),

      shiny::h4(
        bl_i18n("info_gov_title", lang),
        `data-i18n` = "info_gov_title",
        class = "section-heading"
      ),
      shiny::tags$ul(
        style = "color: var(--text-muted); line-height: 1.8; font-size: 0.9rem;",
        shiny::tags$li(
          shiny::strong(bl_i18n("info_gov_fair_title", lang), `data-i18n` = "info_gov_fair_title", style = "color:var(--text-primary);"),
          shiny::span(bl_i18n("info_gov_fair_desc", lang), `data-i18n` = "info_gov_fair_desc")
        ),
        shiny::tags$li(
          shiny::strong(bl_i18n("info_gov_boai_title", lang), `data-i18n` = "info_gov_boai_title", style = "color:var(--text-primary);"),
          shiny::span(bl_i18n("info_gov_boai_desc", lang), `data-i18n` = "info_gov_boai_desc")
        ),
        shiny::tags$li(
          shiny::strong(bl_i18n("info_gov_license_title", lang), `data-i18n` = "info_gov_license_title", style = "color:var(--text-primary);"),
          shiny::span(bl_i18n("info_gov_license_desc", lang), `data-i18n` = "info_gov_license_desc")
        ),
        shiny::tags$li(
          shiny::strong(bl_i18n("info_gov_conventions_title", lang), `data-i18n` = "info_gov_conventions_title", style = "color:var(--text-primary);"),
          shiny::span(bl_i18n("info_gov_conventions_desc", lang), `data-i18n` = "info_gov_conventions_desc")
        ),
        shiny::tags$li(
          shiny::strong(bl_i18n("info_gov_dev_title", lang), `data-i18n` = "info_gov_dev_title", style = "color:var(--text-primary);"),
          shiny::tags$a(
            href = "https://github.com/BRAN-Org/bibliolatam",
            target = "_blank",
            bl_i18n("info_gov_dev_repo", lang),
            `data-i18n` = "info_gov_dev_repo"
          )
        ),
        shiny::tags$li(
          shiny::strong("DOI: ", style = "color:var(--text-primary);"),
          shiny::tags$a(
            href = "https://doi.org/10.5281/zenodo.23623700",
            target = "_blank",
            "10.5281/zenodo.23623700"
          )
        )
      )
    )
  )
}
