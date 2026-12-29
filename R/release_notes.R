#' Build Pre-filled GitHub Feedback Issue URL
#'
#' @param pkg_ver Character scalar package version.
#' @return Character scalar GitHub New Issue URL.
#' @noRd
bl_feedback_github_url <- function(pkg_ver = "1.1.1") {
  r_ver <- paste0(R.version$major, ".", R.version$minor)
  os_info <- paste0(Sys.info()[["sysname"]], " (", R.version$platform, ")")
  title <- sprintf("Feedback de usabilidade (v%s)", pkg_ver)
  body <- paste0(
    "**Ambiente**\n",
    "- bibliolatam: ", pkg_ver, "\n",
    "- R: ", r_ver, "\n",
    "- Sistema: ", os_info, "\n\n",
    "**O que voc\u00ea estava buscando ou testando?**\n\n\n",
    "**O que ficou confuso, apertado na tela ou deu resultado inesperado?**\n\n\n",
    "**Alguma sugest\u00e3o?**\n"
  )
  paste0(
    "https://github.com/BRAN-Org/bibliolatam/issues/new?labels=enhancement",
    "&title=", utils::URLencode(title, reserved = TRUE),
    "&body=", utils::URLencode(body, reserved = TRUE)
  )
}

#' Build Pre-filled Feedback Mailto URL
#'
#' Provides a low-friction feedback path for researchers without a GitHub account.
#'
#' @param pkg_ver Character scalar package version.
#' @return Character scalar `mailto:` URL.
#' @noRd
bl_feedback_mailto_url <- function(pkg_ver = "1.1.1") {
  r_ver <- paste0(R.version$major, ".", R.version$minor)
  os_info <- paste0(Sys.info()[["sysname"]], " (", R.version$platform, ")")
  subj <- sprintf("[bibliolatam v%s] Feedback de usabilidade", pkg_ver)
  body <- paste0(
    "Ambiente: bibliolatam ", pkg_ver, " | R ", r_ver, " | ", os_info, "\n\n",
    "O que voc\u00ea estava buscando ou testando?\n\n",
    "O que ficou confuso, apertado na tela ou deu resultado inesperado?\n\n",
    "Alguma sugest\u00e3o?\n"
  )
  paste0(
    "mailto:gabrielngama@gmail.com",
    "?subject=", utils::URLencode(subj, reserved = TRUE),
    "&body=", utils::URLencode(body, reserved = TRUE)
  )
}

#' Render Usability Feedback Callout Card
#'
#' Shared between the Release Notes modal and the About page so copy stays
#' synchronized across all three UI languages (`pt`, `es`, `en`).
#'
#' @param lang Character. Interface language (`"en"`, `"pt"`, `"es"`).
#' @param in_modal Logical. Whether rendered inside the release notes modal.
#' @param pkg_ver Character scalar package version.
#' @return A `shiny.tag` div element.
#' @noRd
bl_render_feedback_callout <- function(lang = "en", in_modal = TRUE, pkg_ver = NULL) {
  if (is.null(pkg_ver) || !nzchar(as.character(pkg_ver)[1L])) {
    pkg_ver <- tryCatch(as.character(utils::packageVersion("bibliolatam")), error = function(e) "1.1.1")
  }
  gh_url <- bl_feedback_github_url(pkg_ver)
  mail_url <- bl_feedback_mailto_url(pkg_ver)

  shiny::div(
    class = if (isTRUE(in_modal)) "bl-feedback-callout is-modal" else "bl-feedback-callout",
    shiny::div(
      class = "bl-feedback-head",
      bl_icon("info", 15, "bl-feedback-ico"),
      shiny::tags$strong(
        bl_i18n("rn_fb_title", lang),
        `data-i18n` = "rn_fb_title"
      )
    ),
    shiny::tags$p(
      bl_i18n("rn_fb_p1", lang),
      `data-i18n` = "rn_fb_p1",
      class = "bl-feedback-copy"
    ),
    shiny::tags$p(
      bl_i18n("rn_fb_p2", lang),
      `data-i18n` = "rn_fb_p2",
      class = "bl-feedback-copy is-last"
    ),
    shiny::div(
      class = "bl-feedback-actions",
      shiny::tags$a(
        href = gh_url,
        target = "_blank",
        rel = "noopener noreferrer",
        class = "btn-secondary-clean bl-fb-btn",
        bl_icon("external-link", 13),
        shiny::span(bl_i18n("rn_btn_github", lang), `data-i18n` = "rn_btn_github")
      ),
      shiny::tags$a(
        href = mail_url,
        class = "btn-secondary-clean bl-fb-btn",
        bl_icon("mail", 13),
        shiny::span(bl_i18n("rn_btn_email", lang), `data-i18n` = "rn_btn_email")
      ),
      shiny::tags$button(
        type = "button",
        class = "btn-secondary-clean bl-fb-btn bl-open-diag-trigger",
        bl_icon("copy", 13),
        shiny::span(bl_i18n("rn_btn_diag", lang), `data-i18n` = "rn_btn_diag")
      )
    )
  )
}

#' Render Structured Trilingual Release Notes (Patch Notes)
#'
#' @param lang Character. Interface language (`"en"`, `"pt"`, `"es"`).
#' @return A `shiny.tag` container listing version patch notes.
#' @noRd
bl_render_release_notes <- function(lang = "en") {
  note_li <- function(key) {
    shiny::tags$li(
      shiny::HTML(bl_i18n(key, lang)),
      `data-i18n-html` = key
    )
  }

  shiny::div(
    class = "bl-rn-list",
    shiny::div(
      class = "bl-rn-ver-card is-current",
      shiny::div(
        class = "bl-rn-ver-head",
        shiny::tags$span(class = "bl-rn-ver-num", "v1.1.1"),
        shiny::tags$span(
          class = "bl-rn-ver-tag",
          bl_i18n("rn_tag_current", lang),
          `data-i18n` = "rn_tag_current"
        )
      ),
      shiny::tags$ul(
        class = "bl-rn-bullets",
        note_li("rn_v111_b1"),
        note_li("rn_v111_b2"),
        note_li("rn_v111_b3"),
        note_li("rn_v111_b4")
      )
    ),
    shiny::div(
      class = "bl-rn-ver-card",
      shiny::div(
        class = "bl-rn-ver-head",
        shiny::tags$span(class = "bl-rn-ver-num", "v1.1.0")
      ),
      shiny::tags$ul(
        class = "bl-rn-bullets",
        note_li("rn_v110_b1"),
        note_li("rn_v110_b2"),
        note_li("rn_v110_b3"),
        note_li("rn_v110_b4")
      )
    ),
    shiny::tags$details(
      class = "bl-rn-ver-card bl-rn-details",
      shiny::tags$summary(
        class = "bl-rn-summary",
        shiny::tags$span(class = "bl-rn-ver-num", "v1.0.0")
      ),
      shiny::tags$ul(
        class = "bl-rn-bullets",
        note_li("rn_v100_b1"),
        note_li("rn_v100_b2")
      )
    )
  )
}

#' Show the Release Notes & Usability Feedback Modal Dialog
#'
#' @param lang Character. Interface language (`"en"`, `"pt"`, `"es"`).
#' @param pkg_ver Character scalar package version.
#' @return Invisibly calls `shiny::showModal()`.
#' @noRd
bl_show_release_notes_modal <- function(lang = "en", pkg_ver = NULL) {
  if (is.null(pkg_ver) || !nzchar(as.character(pkg_ver)[1L])) {
    pkg_ver <- tryCatch(as.character(utils::packageVersion("bibliolatam")), error = function(e) "1.1.1")
  }
  title_txt <- sprintf("%s \u00b7 v%s", bl_i18n("rn_modal_title", lang), pkg_ver)
  shiny::showModal(shiny::modalDialog(
    title = title_txt,
    size = "l",
    easyClose = TRUE,
    shiny::div(
      class = "bl-rn-modal-body",
      bl_render_feedback_callout(lang = lang, in_modal = TRUE, pkg_ver = pkg_ver),
      shiny::tags$h4(
        bl_i18n("rn_section_title", lang),
        `data-i18n` = "rn_section_title",
        class = "bl-rn-sec-heading"
      ),
      bl_render_release_notes(lang = lang)
    ),
    footer = shiny::tags$button(
      type = "button",
      class = "btn-primary-clean bl-rn-ack-btn",
      `data-dismiss` = "modal",
      `data-bs-dismiss` = "modal",
      `data-i18n` = "rn_ack_btn",
      bl_i18n("rn_ack_btn", lang)
    )
  ))
}
