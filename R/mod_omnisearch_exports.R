# ==============================================================================
# Omnisearch Server Submodule: PRISMA-S Readiness, Thesaurus, R Script & Exports
# ==============================================================================

#' Omnisearch Server Submodule: PRISMA-S Readiness, Thesaurus, R Script & Exports
#'
#' @param ctx Named list of shared Shiny inputs, outputs, session, reactive
#'   values, and helper closures created in `omnisearchServer()`.
#' @return Invisibly returns `NULL`.
#' @noRd
mod_omnisearch_exports_server <- function(ctx) {
  input <- ctx$input
  output <- ctx$output
  values <- ctx$values
  omni_data <- ctx$omni_data
  omni_audit <- ctx$omni_audit
  omni_excluded_ids <- ctx$omni_excluded_ids
  omni_maybe_ids <- ctx$omni_maybe_ids
  omni_thesaurus_text <- ctx$omni_thesaurus_text
  omni_step4_doc_tab <- ctx$omni_step4_doc_tab
  omni_active_session_num <- ctx$omni_active_session_num
  get_lang <- ctx$get_lang
  ensure_bl_ids <- ctx$ensure_bl_ids
  strip_internal_cols <- ctx$strip_internal_cols
  active_included_data <- ctx$active_included_data
  active_excluded_data <- ctx$active_excluded_data
  sync_active_to_values <- ctx$sync_active_to_values
  persist_current_session <- ctx$persist_current_session
  build_reproducible_r_code <- ctx$build_reproducible_r_code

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
      sprintf("Data da execucao: %s | Motor: bibliolatam v%s\n\n", format(Sys.Date(), "%Y-%m-%d"), tryCatch(as.character(utils::packageVersion("bibliolatam")), error = function(e) "1.1.1")),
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

  invisible(NULL)
}
