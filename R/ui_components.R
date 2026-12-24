#' Apple-Style Pill Switch Wrapping a Native Shiny Checkbox Input
#'
#' Preserves 100% native Shiny checkbox input binding (`input[[inputId]]` and
#' `shiny::updateCheckboxInput(session, inputId, value = ...)`) without custom
#' JS bindings.
#'
#' @param inputId Character scalar input ID.
#' @param label_node Character or `shiny.tag` displayed on the left.
#' @param value Logical initial state. Default `FALSE`.
#' @return A `shiny.tag` container.
#' @noRd
bl_switch <- function(inputId, label_node, value = FALSE) {
  cb_attrs <- list(
    id = inputId,
    type = "checkbox",
    class = "bl-switch-input"
  )
  if (isTRUE(value)) {
    cb_attrs$checked <- "checked"
  }
  shiny::div(
    class = "form-group shiny-input-container bl-switch-row",
    shiny::tags$label(
      class = "bl-switch-label",
      `for` = inputId,
      shiny::tags$span(class = "bl-switch-text", label_node),
      shiny::tags$span(
        class = "bl-switch-wrap",
        do.call(shiny::tags$input, cb_attrs),
        shiny::tags$span(class = "bl-switch-track", `aria-hidden` = "true")
      )
    )
  )
}

#' Borderless Pastel Status Badge (Reference Image 4 Style)
#'
#' @param text Character scalar badge text.
#' @param tone Character tone: `"neutral"`, `"info"`, `"success"`, `"warn"`, `"danger"`.
#' @param icon Optional Lucide icon name (passed to `bl_icon()`).
#' @param class Optional extra CSS classes.
#' @return A `shiny.tag` span element.
#' @noRd
bl_badge <- function(text,
                     tone = c("neutral", "info", "success", "warn", "danger"),
                     icon = NULL,
                     class = "") {
  tone <- match.arg(tone)
  cls <- trimws(paste("bl-soft-badge", paste0("is-", tone), class))
  ico_node <- if (!is.null(icon) && nzchar(icon)) bl_icon(icon, 12) else NULL
  shiny::tags$span(class = cls, ico_node, shiny::tags$span(text))
}

#' Pulsing Shimmer Skeleton Table Overlay (Reference Image 3 Style)
#'
#' Rendered inside `.dw-table-viewport` and revealed only while a live search
#' request is running so the workspace feels calm and responsive.
#'
#' @param n Integer number of placeholder rows. Default `10L`.
#' @return A `shiny.tag` div with id `"blSkeletonOverlay"`.
#' @noRd
bl_skeleton_rows <- function(n = 10L) {
  n <- max(3L, as.integer(n))
  w_ti <- c("68%", "54%", "76%", "61%", "49%", "72%", "58%", "66%", "52%", "70%")
  w_au <- c("56%", "42%", "64%", "48%", "60%", "44%", "52%", "68%", "46%", "58%")
  w_so <- c("62%", "48%", "54%", "70%", "44%", "58%", "50%", "64%", "46%", "56%")

  rows <- lapply(seq_len(n), function(i) {
    idx <- ((i - 1L) %% length(w_ti)) + 1L
    shiny::div(
      class = "bl-skel-row",
      shiny::span(class = "bl-skel-bar", style = "width:1.4rem;"),
      shiny::span(class = "bl-skel-bar", style = "width:3.6rem;"),
      shiny::span(class = "bl-skel-bar", style = "width:2.4rem;"),
      shiny::div(shiny::span(class = "bl-skel-bar", style = sprintf("width:%s;", w_ti[idx]))),
      shiny::div(shiny::span(class = "bl-skel-bar", style = sprintf("width:%s;", w_au[idx]))),
      shiny::div(shiny::span(class = "bl-skel-bar", style = sprintf("width:%s;", w_so[idx]))),
      shiny::span(class = "bl-skel-dot")
    )
  })

  shiny::div(
    id = "blSkeletonOverlay",
    class = "bl-skel-overlay",
    `aria-hidden` = "true",
    rows
  )
}
