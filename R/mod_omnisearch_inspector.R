#' Build the Omnisearch Right Inspector Pane UI
#'
#' Clean Apple/Zotero-inspired reading & screening inspector with minimal
#' icon-only expand button (no redundant `<` / `>` or duplicate minimize icons)
#' and tactile 3-state PRISMA screening dock.
#'
#' @param lang Character. Interface language (`"en"`, `"pt"`, or `"es"`).
#' @return A `shiny.tag` aside element.
#' @noRd
bl_omnisearch_inspector_ui <- function(lang = "en") {
  shiny::tags$aside(
    class = "dw-right-pane",
    shiny::div(
      class = "dw-right-header",
      shiny::span(class = "bl-sb-heading", "Detalhes"),
      shiny::tags$button(
        type = "button",
        id = "dwExpandInspectorBtn",
        class = "bl-sb-icon-sq",
        title = "Abrir leitura expandida",
        `aria-label` = "Abrir leitura expandida",
        bl_icon("maximize", 15)
      )
    ),
    shiny::div(
      class = "dw-right-scroll",
      style = "padding:14px;",
      shiny::uiOutput("omniSideInspectorUI")
    ),
    shiny::div(
      class = "bl-insp-dock",
      shiny::div(
        class = "dw-sec-head",
        style = "margin-bottom:8px;",
        shiny::span("Triagem", class = "bl-sb-label"),
        shiny::span(class = "bl-count-pill", "I \u00b7 M \u00b7 E")
      ),
      shiny::div(
        class = "bl-triage-seg",
        shiny::actionButton("omniSideIncludeBtn", "Incluir", class = "bl-triage-btn"),
        shiny::actionButton("omniSideMaybeBtn", "D\u00favida", class = "bl-triage-btn"),
        shiny::actionButton("omniSideExcludeBtn", "Excluir", class = "bl-triage-btn")
      ),
      shiny::div(
        class = "bl-insp-dock-fields",
        shiny::div(
          class = "bl-inline-field",
          style = "grid-template-columns:56px minmax(0,1fr);margin-top:0;",
          shiny::tags$label(class = "bl-inline-lbl", `for` = "omniSideReason", "Motivo"),
          shiny::selectInput(
            "omniSideReason",
            label = NULL,
            choices = c(
              "Nenhum" = "",
              "Fora do escopo" = "out_of_scope",
              "Tipo documental" = "ineligible_type",
              "Contexto diferente" = "population_mismatch",
              "Dados insuficientes" = "insufficient_metadata",
              "Duplicata" = "residual_duplicate"
            ),
            selected = "",
            selectize = FALSE,
            width = "100%"
          )
        ),
        shiny::div(
          class = "bl-inline-field",
          style = "grid-template-columns:56px minmax(0,1fr);margin-top:6px;",
          shiny::tags$label(class = "bl-inline-lbl", `for` = "omniSideTag", "Tag"),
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
}

#' Format Raw Bibliographic Document Type & Language Codes for Human Reading
#'
#' @param val Character scalar raw code.
#' @param kind Either `"dt"` or `"la"`.
#' @return Friendly human-readable label.
#' @noRd
bl_humanize_meta_code <- function(val, kind = c("dt", "la")) {
  kind <- match.arg(kind)
  u <- toupper(trimws(as.character(val)))
  if (!nzchar(u)) return("")
  if (kind == "dt") {
    switch(
      u,
      "ARTICLE" = "Artigo",
      "JOURNAL ARTICLE" = "Artigo",
      "DISSERTATION" = "Disserta\u00e7\u00e3o",
      "MASTERTHESIS" = "Disserta\u00e7\u00e3o",
      "THESIS" = "Tese",
      "DOCTORALTHESIS" = "Tese",
      "BOOK" = "Livro",
      "BOOK CHAPTER" = "Cap\u00edtulo",
      "CONFERENCE" = "Anais",
      "PROCEEDINGS PAPER" = "Anais",
      "REVIEW" = "Revis\u00e3o",
      val
    )
  } else {
    switch(
      u,
      "PORTUGUESE" = "Portugu\u00eas",
      "PT" = "Portugu\u00eas",
      "POR" = "Portugu\u00eas",
      "SPANISH" = "Espanhol",
      "ES" = "Espanhol",
      "SPA" = "Espanhol",
      "ENGLISH" = "Ingl\u00eas",
      "EN" = "Ingl\u00eas",
      "ENG" = "Ingl\u00eas",
      "FRENCH" = "Franc\u00eas",
      val
    )
  }
}

#' Render Bibliographic Sheet Inside Right Inspector
#'
#' Pure helper called by `output$omniSideInspectorUI` in `omnisearchServer()`.
#'
#' @param row_df Single-row data frame for the selected record.
#' @param sel_id Character `_bl_id`.
#' @param st_key Character screening state (`"inc"`, `"may"`, or `"exc"`).
#' @param cur_tag Character tag for the record.
#' @param pos_terms Character vector of positive search terms to highlight.
#' @param neg_terms Character vector of negative/exclusion terms to highlight.
#' @param ascii_kw Logical whether to transliterate descriptors.
#' @return A `shiny.tag` sheet node.
#' @noRd
bl_render_side_inspector <- function(row_df,
                                     sel_id,
                                     st_key = "inc",
                                     cur_tag = "",
                                     pos_terms = character(0L),
                                     neg_terms = character(0L),
                                     ascii_kw = FALSE) {
  get_v <- function(col) {
    if (!col %in% names(row_df)) return("")
    v <- trimws(as.character(row_df[[col]][1L]))
    if (is.na(v) || toupper(v) == "NA") "" else v
  }

  ti_v <- get_v("TI")
  au_v <- get_v("AU")
  so_v <- get_v("SO")
  py_v <- get_v("PY")
  db_v <- toupper(get_v("DB"))
  dt_v <- bl_humanize_meta_code(get_v("DT"), "dt")
  la_v <- bl_humanize_meta_code(get_v("LA"), "la")
  di_v <- get_v("DI")
  rp_v <- get_v("RP")
  de_v <- get_v("DE")
  ab_v <- get_v("AB")
  cr_v <- get_v("CR")
  tc_v <- get_v("TC")
  ut_v <- get_v("UT")

  if (isTRUE(ascii_kw) && nzchar(de_v)) {
    de_v <- trimws(gsub("\\s+", " ", bl_strip_accents_ascii(de_v, preserve_case = TRUE)))
  }

  st_lbl <- if (st_key == "exc") "Exclu\u00eddo" else if (st_key == "may") "D\u00favida" else "Inclu\u00eddo"
  st_tone <- if (st_key == "exc") "danger" else if (st_key == "may") "warn" else "success"
  st_ico <- if (st_key == "exc") "x" else if (st_key == "may") "help-circle" else "check-circle"

  ti_node <- if (nzchar(ti_v)) shiny::HTML(bl_highlight_html(ti_v, pos_terms, neg_terms)) else "Sem t\u00edtulo"
  ab_node <- if (nzchar(ab_v)) {
    shiny::HTML(bl_highlight_html(ab_v, pos_terms, neg_terms))
  } else {
    shiny::tags$span("Resumo n\u00e3o dispon\u00edvel nesta base.", style = "color:var(--text-muted);font-style:italic;")
  }

  has_doi <- nzchar(di_v) && toupper(di_v) != "N/A"
  has_url <- grepl("^https?://", ut_v, ignore.case = TRUE)
  tc_num <- suppressWarnings(as.integer(tc_v))
  if (is.na(tc_num)) tc_num <- 0L

  di_node <- if (has_doi) {
    shiny::tags$a(
      href = paste0("https://doi.org/", di_v),
      target = "_blank",
      class = "bl-insp-link-pill",
      bl_icon("external-link", 12),
      shiny::span(paste0("DOI: ", di_v))
    )
  } else NULL

  ut_node <- if (has_url) {
    shiny::tags$a(
      href = ut_v,
      target = "_blank",
      class = "bl-insp-link-pill",
      bl_icon("external-link", 12),
      shiny::span("Abrir texto")
    )
  } else NULL

  tc_node <- shiny::span(
    class = "bl-insp-stat-pill",
    sprintf("%d %s", tc_num, if (tc_num == 1L) "cita\u00e7\u00e3o" else "cita\u00e7\u00f5es")
  )

  kw_items <- if (nzchar(de_v)) {
    items <- trimws(unlist(strsplit(de_v, "\\s*;\\s*")))
    items[nzchar(items)]
  } else character(0L)

  cr_items <- if (nzchar(cr_v)) {
    items <- trimws(unlist(strsplit(cr_v, "\\s*;\\s*")))
    items[nzchar(items)]
  } else character(0L)

  sub_parts <- c(dt_v, py_v, la_v)
  sub_parts <- sub_parts[nzchar(sub_parts)]

  field_check <- function(code, ok, label_full, desc_txt) {
    st_txt <- if (ok) "Presente" else "Ausente"
    shiny::tags$span(
      class = if (ok) "bl-field-check is-checked" else "bl-field-check",
      tabindex = "0",
      role = "note",
      `aria-label` = sprintf("%s (%s) - %s: %s", code, label_full, st_txt, desc_txt),
      shiny::tags$span(
        class = "bl-field-box",
        `aria-hidden` = "true",
        if (ok) bl_icon("check", 10) else NULL
      ),
      shiny::tags$span(class = "bl-field-code", code),
      shiny::tags$span(
        class = "bl-help-tooltip bl-field-tip",
        shiny::tags$span(
          class = "bl-field-tip-head",
          shiny::tags$strong(sprintf("%s \u2014 %s", code, label_full)),
          shiny::tags$span(
            class = if (ok) "bl-field-tip-st is-ok" else "bl-field-tip-st is-miss",
            st_txt
          )
        ),
        shiny::tags$span(class = "bl-field-tip-desc", desc_txt)
      )
    )
  }

  shiny::div(
    id = "dwSideSheetRoot",
    class = "dw-insp-sheet",
    `data-rid` = sel_id,
    shiny::div(
      class = "bl-insp-eyebrow",
      shiny::div(
        class = "bl-insp-eyebrow-left",
        if (nzchar(db_v)) shiny::span(class = "bl-src-tag", db_v) else NULL,
        if (length(sub_parts) > 0L) shiny::span(class = "bl-insp-submeta", paste(sub_parts, collapse = " \u00b7 ")) else NULL
      ),
      bl_badge(st_lbl, tone = st_tone, icon = st_ico)
    ),
    shiny::div(class = "dw-insp-title", ti_node),
    if (nzchar(cur_tag)) shiny::div(bl_badge(cur_tag, tone = "info")) else NULL,
    shiny::div(
      class = "dw-insp-meta",
      shiny::span("Autores", class = "dw-insp-meta-lbl"),
      shiny::span(if (nzchar(au_v)) au_v else "\u2014", class = "dw-insp-meta-val"),
      shiny::span("Publica\u00e7\u00e3o", class = "dw-insp-meta-lbl"),
      shiny::span(if (nzchar(so_v)) so_v else "\u2014", class = "dw-insp-meta-val"),
      if (nzchar(rp_v)) shiny::tagList(
        shiny::span("Orientador", class = "dw-insp-meta-lbl"),
        shiny::span(rp_v, class = "dw-insp-meta-val")
      ) else NULL
    ),
    shiny::div(
      class = "bl-insp-links-row",
      ut_node,
      di_node,
      tc_node
    ),
    shiny::div(
      shiny::div(
        class = "dw-sec-head",
        style = "margin-bottom:6px;",
        shiny::span("Resumo", class = "bl-sb-label")
      ),
      shiny::div(class = "dw-insp-abstract", ab_node)
    ),
    if (length(kw_items) > 0L) {
      shiny::div(
        shiny::div("Palavras-chave", class = "bl-sb-label", style = "margin-bottom:6px;"),
        shiny::div(
          class = "dw-kw-wrap",
          lapply(kw_items, function(kw) shiny::span(class = "dw-kw-chip", kw))
        )
      )
    } else NULL,
    if (length(cr_items) > 0L) {
      shiny::tags$details(
        class = "bl-insp-refs-details",
        shiny::tags$summary(
          sprintf("Refer\u00eancias citadas (%d)", length(cr_items))
        ),
        shiny::tags$ol(
          lapply(utils::head(cr_items, 30L), function(ref) shiny::tags$li(ref))
        )
      )
    } else NULL,
    shiny::div(
      class = "bl-insp-fields-bar",
      field_check("TI", nzchar(ti_v), "T\u00edtulo", "T\u00edtulo original do documento."),
      field_check("AU", nzchar(au_v), "Autores", "Autores normalizados para coautoria e lei de Lotka."),
      field_check("AB", nzchar(ab_v), "Resumo", "Texto do resumo para triagem PRISMA e an\u00e1lise lexical."),
      field_check("DE", nzchar(de_v), "Palavras-chave", "Descritores do autor para mapas tem\u00e1ticos e VOSviewer."),
      field_check("DOI", has_doi, "Identificador Digital", "Link permanente e chave exata de desduplica\u00e7\u00e3o."),
      field_check("CR", nzchar(cr_v), "Refer\u00eancias Citadas", "Lista de refer\u00eancias para co-cita\u00e7\u00e3o e acoplamento bibliogr\u00e1fico.")
    )
  )
}
