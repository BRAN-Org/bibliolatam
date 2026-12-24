test_that("omnisearchUI returns valid Shiny tags, clean title, 2-column Advanced Settings with '?' hover tooltips, and no unsafe merge threshold controls", {
  skip_if_not_installed("shiny")

  ui <- omnisearchUI()
  expect_s3_class(ui, "shiny.tag.list")
  ui_str <- as.character(ui)

  # Clean heading without "Latin American" (kept only in the description banner)
  expect_true(grepl(">Omnisearch Engine<", ui_str, fixed = TRUE))
  expect_false(grepl(">Latin American Omnisearch Engine<", ui_str, fixed = TRUE))
  expect_true(grepl("Unified Latin American Search", ui_str, fixed = TRUE))

  # Core controls
  expect_true(grepl("omniQuery", ui_str))
  expect_true(grepl("omniYearStart", ui_str))
  expect_true(grepl("omniYearEnd", ui_str))
  expect_true(grepl("omniLimit", ui_str))
  expect_true(grepl("omniSources", ui_str))
  expect_true(grepl("omniDeduplicate", ui_str))
  expect_true(grepl("omniEnrichCR", ui_str))
  expect_true(grepl("omniSearchBtn", ui_str))
  expect_true(grepl("omniMetricsCards", ui_str))
  expect_true(grepl("dw-table-viewport", ui_str, fixed = TRUE))
  expect_true(grepl("omniPreviewTable", ui_str))
  expect_true(grepl("omniLoadSection", ui_str))

  # Validated merge defaults stay locked internally (not exposed as risky UI sliders)
  expect_false(grepl("omniMatchBy", ui_str, fixed = TRUE))
  expect_false(grepl("omniSimilarityThreshold", ui_str, fixed = TRUE))

  # Advanced Settings drawer (hidden by default) and all pertinent inputs
  expect_true(grepl("omniToggleAdvanced", ui_str, fixed = TRUE))
  expect_true(grepl("omniAdvancedPanel", ui_str, fixed = TRUE))
  expect_true(grepl("display: none;", ui_str, fixed = TRUE))
  expect_true(grepl("omniAdvancedChevron", ui_str, fixed = TRUE))
  expect_true(grepl("dw-acc-body-wrap", ui_str, fixed = TRUE))
  wb_js_path <- system.file("app", "www", "js", "workbench.js", package = "bibliolatam")
  expect_true(nzchar(wb_js_path) && file.exists(wb_js_path))
  wb_js <- paste(readLines(wb_js_path, warn = FALSE), collapse = "\n")
  expect_true(grepl("omniToggleAdvanced", wb_js, fixed = TRUE))
  expect_true(grepl("bl-prog-card", wb_js, fixed = TRUE))
  expect_false(grepl("addCustomMessageHandler\\([^,]+,\\s*function\\s*\\(\\s*\\)", wb_js, perl = TRUE))
  expect_true(grepl("omniDocTypeFilter", ui_str, fixed = TRUE))
  expect_true(grepl("omniLanguageFilter", ui_str, fixed = TRUE))
  expect_true(grepl("omniRequireDoi", ui_str, fixed = TRUE))
  expect_true(grepl("omniRequireAbstract", ui_str, fixed = TRUE))
  expect_true(grepl("omniNormalizeAuthors", ui_str, fixed = TRUE))
  expect_true(grepl("omniScieloCollections", ui_str, fixed = TRUE))
  expect_true(grepl("10.4067", ui_str, fixed = TRUE))
  expect_true(grepl("10.4321", ui_str, fixed = TRUE))
  expect_true(grepl("10.15517", ui_str, fixed = TRUE))
  expect_true(grepl("10.17843", ui_str, fixed = TRUE))
  expect_true(grepl("10.26461", ui_str, fixed = TRUE))
  expect_true(grepl("omniTimeout", ui_str, fixed = TRUE))
  expect_true(grepl("omniCsvSep", ui_str, fixed = TRUE))
  expect_true(grepl("omniCsvBom", ui_str, fixed = TRUE))
  expect_true(grepl("omniResetAdvancedBtn", ui_str, fixed = TRUE))

  # Square '?' hover tooltip badges & instant popover boxes for every setting
  expect_true(grepl('class="bl-help-badge"', ui_str, fixed = TRUE))
  expect_true(grepl('class="bl-help-tooltip"', ui_str, fixed = TRUE))
  comp_css_path <- system.file("app", "www", "css", "components.css", package = "bibliolatam")
  expect_true(nzchar(comp_css_path) && file.exists(comp_css_path))
  comp_css <- paste(readLines(comp_css_path, warn = FALSE), collapse = "\n")
  expect_true(grepl(".bl-help-badge:hover .bl-help-tooltip", comp_css, fixed = TRUE))
  expect_true(grepl("bl-tip-bottom", wb_js, fixed = TRUE))
  expected_tooltips <- c(
    "omni_help_dedup", "omni_help_enrich_cr",
    "omni_help_doc_types", "omni_help_languages",
    "omni_help_req_doi", "omni_help_req_ab", "omni_help_norm_au",
    "omni_help_scielo_col", "omni_help_timeout",
    "omni_help_csv_sep", "omni_help_csv_bom"
  )
  for (tk in expected_tooltips) {
    expect_true(
      grepl(sprintf('class="bl-help-tooltip" data-i18n="%s"', tk), ui_str, fixed = TRUE),
      info = paste("Missing instant hover tooltip box for:", tk)
    )
  }

  # Obsolete panel collapse toggle removed; Simple/Advanced sidebar controls present
  expect_false(grepl("omnisearchTogglePanel", ui_str, fixed = TRUE))
  expect_true(grepl("omnisearchContent", ui_str, fixed = TRUE))
  expect_true(grepl("dwSearchModeSeg", ui_str, fixed = TRUE))
  expect_true(grepl("dwModeSimpleBtn", ui_str, fixed = TRUE))
  expect_true(grepl("dwModeAdvBtn", ui_str, fixed = TRUE))
  expect_true(grepl("dwScopePresetSeg", ui_str, fixed = TRUE))
  expect_true(grepl("dwSourcePillsWrap", ui_str, fixed = TRUE))
  expect_true(grepl("dwExtraQueryRows", ui_str, fixed = TRUE))
  expect_true(grepl("dwAddAndRowBtn", ui_str, fixed = TRUE))
  expect_true(grepl("dwAddOrRowBtn", ui_str, fixed = TRUE))
  expect_true(grepl("dwAddNotRowBtn", ui_str, fixed = TRUE))
  expect_true(grepl("dwLiveFormulaPreview", ui_str, fixed = TRUE))
  expect_true(grepl("dwHistoryDrawer", ui_str, fixed = TRUE))
  expect_true(grepl("omniDownloadProject", ui_str, fixed = TRUE))
  expect_true(grepl("omniProjectUpload", ui_str, fixed = TRUE))
  expect_true(grepl("dwAccFilters", ui_str, fixed = TRUE))
  expect_true(grepl("dwAccTech", ui_str, fixed = TRUE))
  expect_true(grepl("dwAccLocalFiles", ui_str, fixed = TRUE))
  expect_false(grepl("dwLPanelQuery", ui_str, fixed = TRUE))
  expect_false(grepl("dwLTabSources", ui_str, fixed = TRUE))
  expect_false(grepl("dwCenterDupBtn", ui_str, fixed = TRUE))
  expect_false(grepl("dwStepDedup", ui_str, fixed = TRUE))
})

test_that("omnisearchServer hides preview empty-match message before any search is run", {
  skip_if_not_installed("shiny")

  shiny::testServer(omnisearchServer, {
    expect_null(output$omniMetricsCards)
    expect_null(output$omniPreviewHeader)
    expect_null(output$omniPreviewControls)
    expect_null(output$omniPreviewTable)
    expect_null(output$omniLoadSection)
  })
})

test_that("omnisearchServer does not use destructive removeUI on toggle and preserves state", {
  skip_if_not_installed("shiny")

  server_src <- paste(deparse(body(omnisearchServer)), collapse = "\n")
  expect_false(grepl("removeUI", server_src, fixed = TRUE))

  mock_df <- as_bibliometrix(
    data.frame(
      TI = c("Artigo Toggle 1", "Artigo Toggle 2"),
      AU = c("SILVA J", "GAMA G"),
      SO = c("REV A", "REV B"),
      PY = c(2022, 2023),
      DI = c("10.1590/tog1", "10.1590/tog2"),
      stringsAsFactors = FALSE
    ),
    dbsource = "scielo"
  )

  shiny::testServer(omnisearchServer, {
    omni_data(mock_df)
    omni_stats(list(total = 2L, sources = "scielo: 2", timespan = "2022 - 2023", unique_authors = 2L))
    session$flushReact()

    session$setInputs(omniScopePreset = "articles")
    session$flushReact()
    expect_equal(omni_scope_preset(), "articles")
    session$setInputs(omniScopePreset = "all")
    session$flushReact()
    expect_equal(omni_scope_preset(), "all")

    expect_equal(nrow(omni_data()), 2L)
    expect_equal(preview_filtered_data()$TI, c("Artigo Toggle 1", "Artigo Toggle 2"))
    expect_false(is.null(output$omniPreviewTable))
    expect_true(grepl("dw-corpus-table", output$omniPreviewTable$html, fixed = TRUE))
    expect_false(is.null(output$omniMetricsCards))
    expect_true(grepl("2022 - 2023", output$omniMetricsCards$html, fixed = TRUE))
  })
})

test_that("omnisearchServer handles CSV (comma, semicolon, UTF-8 BOM) and RData export handlers", {
  skip_if_not_installed("shiny")

  mock_df <- data.frame(
    TI = c("Estudo Omnisearch 1", "Estudo Omnisearch 2"),
    AU = c("SILVA J", "SANTOS M"),
    SO = c("REV TEST", "REV TEST"),
    PY = c(2021, 2022),
    DI = c("10.1590/t1", "10.1590/t2"),
    DB = c("scielo", "bdtd"),
    stringsAsFactors = FALSE
  )
  mock_df <- as_bibliometrix(mock_df, dbsource = "scielo")

  shiny::testServer(omnisearchServer, {
    expect_null(output$omniLoadSection)

    omni_data(mock_df)
    omni_stats(list(total = 2, sources = "scielo: 1 | bdtd: 1", timespan = "2021 - 2022", unique_authors = 2))
    session$setInputs(omniCsvSep = ",", omniCsvBom = FALSE)
    session$flushReact()

    load_sec <- output$omniLoadSection$html
    expect_true(grepl("omniDownloadCSV", load_sec))
    expect_true(grepl("omniDownloadRData", load_sec))
    expect_true(grepl("omniReloadBiblioshinyBtn", load_sec))

    # Default comma CSV without BOM
    csv_file <- output$omniDownloadCSV
    expect_true(file.exists(csv_file))
    csv_read <- utils::read.csv(csv_file, stringsAsFactors = FALSE)
    expect_equal(nrow(csv_read), 2L)
    expect_true("TI" %in% names(csv_read))

    # Semicolon CSV with UTF-8 BOM (Excel PT/ES compatibility)
    session$setInputs(omniCsvSep = ";", omniCsvBom = TRUE)
    session$flushReact()
    csv_bom_file <- output$omniDownloadCSV
    expect_true(file.exists(csv_bom_file))
    first_bytes <- readBin(csv_bom_file, what = "raw", n = 3L)
    expect_equal(first_bytes, as.raw(c(0xef, 0xbb, 0xbf)))
    csv_semi <- utils::read.csv2(csv_bom_file, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
    expect_equal(nrow(csv_semi), 2L)
    expect_true("TI" %in% names(csv_semi))

    # RData export handler
    rdata_file <- output$omniDownloadRData
    expect_true(file.exists(rdata_file))
    env <- new.env()
    load(rdata_file, envir = env)
    expect_true(exists("M", envir = env))
    expect_equal(nrow(env$M), 2L)
  })
})

test_that("omnisearchServer preview filtering, search, pagination, and bounds work cleanly", {
  skip_if_not_installed("shiny")

  n <- 12L
  mock_df <- as_bibliometrix(
    data.frame(
      TI = paste("Open Science Study", sprintf("%02d", seq_len(n))),
      AU = paste0("AUTHOR", seq_len(n), " A"),
      SO = rep(c("Revista SciELO", "BDTD USP"), length.out = n),
      PY = rep(2020:2023, length.out = n),
      DI = paste0("10.1590/test", seq_len(n)),
      stringsAsFactors = FALSE
    ),
    dbsource = "omnisearch"
  )
  mock_df$DB <- rep(c("scielo", "bdtd"), each = 6L)

  shiny::testServer(omnisearchServer, {
    omni_data(mock_df)
    omni_stats(list(total = n, sources = "scielo: 6 | bdtd: 6", timespan = "2020 - 2023", unique_authors = n))
    session$flushReact()

    expect_equal(nrow(preview_filtered_data()), 12L)
    expect_equal(omni_preview_page(), 1L)
    expect_true(grepl("Page 1 of 2 \u00b7 12 records", output$omniPreviewPageInfoText$html, fixed = TRUE))

    session$setInputs(omniPreviewPrevBtn = 1L)
    expect_equal(omni_preview_page(), 1L)

    session$setInputs(omniPreviewNextBtn = 1L)
    expect_equal(omni_preview_page(), 2L)
    expect_true(grepl("Page 2 of 2 \u00b7 12 records", output$omniPreviewPageInfoText$html, fixed = TRUE))

    session$setInputs(omniPreviewNextBtn = 2L)
    expect_equal(omni_preview_page(), 2L)

    session$setInputs(omniPreviewPageSizeSelect = "5")
    expect_equal(omni_preview_page(), 1L)
    expect_equal(omni_preview_page_size(), 5L)
    expect_true(grepl("Page 1 of 3 \u00b7 12 records", output$omniPreviewPageInfoText$html, fixed = TRUE))

    session$setInputs(omniPreviewNextBtn = 3L)
    expect_equal(omni_preview_page(), 2L)
    session$setInputs(omniPreviewSourceFilter = "bdtd")
    expect_equal(omni_preview_page(), 1L)
    expect_equal(nrow(preview_filtered_data()), 6L)
    expect_true(all(preview_filtered_data()$DB == "bdtd"))

    session$setInputs(omniPreviewSearchInput = "Study 09")
    expect_equal(nrow(preview_filtered_data()), 1L)
    expect_equal(preview_filtered_data()$TI[1], "Open Science Study 09")

    session$setInputs(omniPreviewSearchInput = "zzz_no_match_xyz")
    expect_equal(nrow(preview_filtered_data()), 0L)
    expect_true(grepl("No records match the current preview filter", output$omniPreviewTable$html))

    session$setInputs(omniPreviewSourceFilter = "all", omniPreviewSearchInput = "")
    expect_equal(nrow(preview_filtered_data()), 12L)
  })
})

test_that("omnisearchServer forwards Advanced Settings to omnisearch_bibliolatam and supports reset", {
  skip_if_not_installed("shiny")

  captured_args <- NULL
  mock_df <- as_bibliometrix(
    data.frame(
      TI = "Manual Push Study",
      AU = "GAMA G",
      SO = "R JOURNAL",
      PY = 2026,
      DI = "10.4067/adv1",
      AB = "Full abstract text.",
      DT = "ARTICLE",
      LA = "SPANISH",
      stringsAsFactors = FALSE
    ),
    dbsource = "omnisearch"
  )

  shared_values <- shiny::reactiveValues(M = NULL)
  wrapped_server <- function(input, output, session) {
    omnisearchServer(input, output, session, values = shared_values)
  }

  testthat::with_mocked_bindings(
    omnisearch_bibliolatam = function(...) {
      captured_args <<- list(...)
      mock_df
    },
    .package = "bibliolatam",
    {
      shiny::testServer(wrapped_server, {
        session$setInputs(
          current_lang = "pt",
          omniQuery = "ciencia abierta",
          omniSources = c("scielo", "lareferencia"),
          omniLimit = 25L,
          omniYearStart = 2020,
          omniYearEnd = 2026,
          omniDeduplicate = TRUE,
          omniEnrichCR = TRUE,
          omniNormalizeAuthors = FALSE,
          omniScieloCollections = c("cl", "es", "pe"),
          omniTimeout = 60,
          omniDocTypeFilter = c("ARTICLE"),
          omniLanguageFilter = c("SPANISH"),
          omniRequireDoi = TRUE,
          omniRequireAbstract = TRUE,
          omniSearchBtn = 1L
        )
        session$flushReact()

        expect_equal(captured_args$query, "ciencia abierta")
        expect_equal(captured_args$sources, c("scielo", "lareferencia"))
        expect_equal(captured_args$limit_per_source, 25L)
        expect_equal(captured_args$years, c(2020L, 2026L))
        expect_true(captured_args$enrich_references)
        expect_false(captured_args$normalize_authors)
        expect_equal(captured_args$scielo_collections, c("cl", "es", "pe"))
        expect_equal(captured_args$timeout, 60)
        expect_equal(captured_args$doc_types, "ARTICLE")
        expect_equal(captured_args$languages, "SPANISH")
        expect_true(captured_args$require_doi)
        expect_true(captured_args$require_abstract)
        expect_null(captured_args$match_by)
        expect_null(captured_args$similarity_threshold)

        expect_false(is.null(shared_values$M))
        expect_equal(nrow(shared_values$M), 1L)
        expect_equal(shared_values$M$TI[1], "Manual Push Study")

        shared_values$M <- NULL
        session$setInputs(omniReloadBiblioshinyBtn = 1L)
        session$flushReact()
        expect_false(is.null(shared_values$M))
        expect_equal(nrow(shared_values$M), 1L)

        expect_no_error({
          session$setInputs(omniResetAdvancedBtn = 1L)
          session$flushReact()
        })
      })
    }
  )
})

test_that("omnisearchServer PRISMA screening excludes individual/bulk records, supports undo/restore, and exports curated corpus only", {
  skip_if_not_installed("shiny")

  mock_df <- as_bibliometrix(
    data.frame(
      TI = c("Keep Study A", "Drop Covid Study B", "Drop Veterinary Study C", "Keep Study D"),
      AU = c("SILVA J", "GAMA G", "PEREZ M", "COSTA A"),
      SO = c("REV 1", "REV 2", "REV 3", "REV 4"),
      PY = c(2022, 2023, 2023, 2024),
      DI = c("10.1590/k1", "10.1590/d1", "10.1590/d2", "10.1590/k2"),
      AB = c("Abstract A.", "Covid abstract.", "Veterinary abstract.", "Abstract D."),
      DB = c("scielo", "dialnet", "spell", "teseo"),
      stringsAsFactors = FALSE
    ),
    dbsource = "omnisearch"
  )

  shiny::testServer(omnisearchServer, {
    omni_data(ensure_bl_ids(mock_df))
    omni_stats(list(total = 4L, sources = "scielo: 1", timespan = "2022 - 2024", unique_authors = 4L))
    omni_audit(list(raw_query = "study", boolean_string = "study", raw_total = 5L, duplicates_removed = 1L, sources_queried = c("scielo", "dialnet")))
    session$flushReact()

    expect_equal(nrow(active_included_data()), 4L)
    expect_false(is.null(output$omniInsightsPanel))
    expect_true(grepl("Annual Production", output$omniInsightsPanel$html))

    # 1. Exclude individual record
    session$setInputs(omniToggleExcludeRow = "rec_2")
    session$flushReact()
    expect_equal(nrow(active_included_data()), 3L)
    expect_equal(nrow(active_excluded_data()), 1L)

    # 2. Undo exclusion
    session$setInputs(omniUndoExcludeBtn = 1L)
    session$flushReact()
    expect_equal(nrow(active_included_data()), 4L)

    # 3. Bulk exclude filtered records matching "Drop"
    session$setInputs(omniPreviewSearchInput = "Drop")
    session$flushReact()
    expect_equal(nrow(preview_filtered_data()), 2L)
    session$setInputs(omniBulkExcludeBtn = 1L)
    session$flushReact()
    session$setInputs(omniPreviewSearchInput = "")
    session$flushReact()

    expect_equal(nrow(active_included_data()), 2L)
    expect_equal(nrow(active_excluded_data()), 2L)

    # 4. Verify CSV / RData / RIS / BibTeX export ONLY the 2 included records without _bl_id
    csv_f <- output$omniDownloadCSV
    csv_df <- utils::read.csv(csv_f, stringsAsFactors = FALSE)
    expect_equal(nrow(csv_df), 2L)
    expect_false("_bl_id" %in% names(csv_df))
    expect_true(all(csv_df$TI %in% c("Keep Study A", "Keep Study D")))

    rdata_f <- output$omniDownloadRData
    env <- new.env()
    load(rdata_f, envir = env)
    expect_equal(nrow(env$M), 2L)
    expect_false("_bl_id" %in% names(env$M))

    ris_f <- output$omniDownloadRIS
    expect_equal(sum(grepl("^ER  -", readLines(ris_f))), 2L)

    bib_f <- output$omniDownloadBib
    expect_true(file.exists(bib_f))

    prisma_f <- output$omniDownloadPrisma
    pr_json <- jsonlite::fromJSON(prisma_f)
    expect_equal(pr_json$prisma_flow$records_excluded_screening, 2L)
    expect_equal(pr_json$prisma_flow$studies_included_final, 2L)

    # 5. Inspect modal and R code modal run without error
    expect_no_error({
      session$setInputs(omniInspectRow = "rec_1")
      session$setInputs(omniShowRCodeBtn = 1L)
      session$flushReact()
    })

    # 6. Restore all
    session$setInputs(omniRestoreAllBtn = 1L)
    session$flushReact()
    expect_equal(nrow(active_included_data()), 4L)
  })
})

test_that("omnisearchUI and omnisearchServer wire dynamic per-source sub-configurations", {
  skip_if_not_installed("shiny")

  ui_str <- as.character(omnisearchUI())
  for (tok in c(
    "dwSourceSubconfigsWrap", "dwCondScielo", "dwCondSpell",
    "dwCondBdtd", "dwCondOpenAlex", "omniSpellAreas",
    "omniSpellIssns", "omniBdtdDegree", "omniOpenAlexOA", "omniDialnetType"
  )) {
    expect_true(grepl(tok, ui_str, fixed = TRUE), info = paste("Missing UI element:", tok))
  }

  captured_args <- NULL
  mock_df <- as_bibliometrix(
    data.frame(
      TI = "Subconfig Test",
      AU = "SILVA A",
      SO = "REV SUB",
      PY = 2024,
      DI = "10.1590/sub1",
      stringsAsFactors = FALSE
    ),
    dbsource = "spell"
  )

  testthat::with_mocked_bindings(
    omnisearch_bibliolatam = function(...) {
      captured_args <<- list(...)
      mock_df
    },
    .package = "bibliolatam",
    {
      shiny::testServer(omnisearchServer, {
        session$setInputs(
          current_lang = "pt",
          omniQuery = "gestao publica",
          omniSources = c("spell", "bdtd", "dialnet"),
          omniLimit = 20L,
          omniSpellAreas = "contab",
          omniSpellIssns = "0034-7590, 1982-7849",
          omniBdtdDegree = "doctoralThesis",
          omniDialnetType = "article",
          omniOpenAlexOA = TRUE,
          omniSearchBtn = 1L
        )
        session$flushReact()

        expect_equal(captured_args$spell_issns, c("0034-7590", "1982-7849"))
        expect_equal(captured_args$bdtd_degree, "doctoralThesis")
        expect_equal(captured_args$dialnet_type, "article")
        expect_true(captured_args$openalex_oa_only)
      })
    }
  )
})

test_that("right-pane inspector renders full readable abstract without 190px cutoff and exposes navigation/expand buttons", {
  skip_if_not_installed("shiny")

  ui_str <- as.character(omnisearchUI())
  expect_true(grepl("dw-workbench-grid right-collapsed", ui_str, fixed = TRUE))
  expect_true(grepl("dwExpandInspectorBtn", ui_str, fixed = TRUE))
  expect_true(grepl("omniShowDiagBtn", ui_str, fixed = TRUE))
  expect_false(grepl("dwPrevRecBtn", ui_str, fixed = TRUE))
  expect_false(grepl("dwNextRecBtn", ui_str, fixed = TRUE))
  expect_false(grepl("dwRightMinBtn", ui_str, fixed = TRUE))

  mock_df <- as_bibliometrix(
    data.frame(
      TI = "Sustentabilidade organizacional em larga escala",
      AU = "FEIL AA; SCHREIBER D",
      SO = "CADERNOS EBAPE.BR",
      PY = 2017,
      AB = paste(rep("Resumo extenso de sustentabilidade corporativa.", 10L), collapse = " "),
      DE = "SUSTENTABILIDADE; GESTAO AMBIENTAL",
      DI = "10.1590/1679-395157473",
      UT = "https://www.scielo.br/j/cebape/a/test",
      CR = "REF A 2010; REF B 2012",
      stringsAsFactors = FALSE
    ),
    dbsource = "scielo"
  )

  shiny::testServer(omnisearchServer, {
    omni_data(mock_df)
    session$setInputs(omniQuery = "sustentabilidade")
    session$flushReact()

    insp_html <- output$omniSideInspectorUI$html
    expect_false(is.null(insp_html))
    expect_false(grepl("max-height:190px", insp_html, fixed = TRUE))
    expect_true(grepl("dw-insp-abstract", insp_html, fixed = TRUE))
    expect_true(grepl("dw-insp-meta", insp_html, fixed = TRUE))
    expect_true(grepl("dw-kw-chip", insp_html, fixed = TRUE))
  })
})

test_that("local sessions CRUD, pruning, bare data.frame import, and PRISMA round-trip work in isolated temp dir", {
  skip_if_not_installed("shiny")

  tmp_dir <- tempfile("bl_sessions_test_")
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  old_opt <- getOption("bibliolatam.sessions_dir")
  options(bibliolatam.sessions_dir = tmp_dir)
  on.exit({
    options(bibliolatam.sessions_dir = old_opt)
    unlink(tmp_dir, recursive = TRUE)
  }, add = TRUE)

  mock_df <- as_bibliometrix(
    data.frame(
      TI = c("Estudo A sobre saude", "Estudo B sobre gestao"),
      AU = c("SILVA J", "SOUZA M"),
      SO = c("REV A", "REV B"),
      PY = c(2023, 2024),
      DI = c("10.1590/ses1", "10.1590/ses2"),
      stringsAsFactors = FALSE
    ),
    dbsource = "scielo"
  )
  mock_df$`_bl_id` <- c("rec_1", "rec_2")

  snap1 <- bl_make_project_snapshot(
    label = "saude publica",
    scope_preset = "articles",
    query_state = list(
      query = "saude publica",
      block2_and = "gestao",
      extra_and_blocks = c("avaliacao"),
      synonyms = "atencao primaria",
      exclude_terms = "veterinaria",
      sources = c("scielo", "spell")
    ),
    corpus_df = mock_df,
    stats = list(total = 2L, sources = "scielo: 2", timespan = "2023 - 2024", unique_authors = 2L),
    excluded_ids = "rec_2",
    maybe_ids = character(0L),
    exclusion_reasons = list(rec_2 = "out_of_scope"),
    record_tags = list(rec_1 = "empirico"),
    dismissed_pairs = "rec_1__rec_2",
    thesaurus_text = "sus; sistema unico de saude"
  )

  saved1 <- bl_session_save(snap1, max_keep = 2L)
  expect_s3_class(saved1, "bibliolatam_project")
  expect_equal(saved1$number, 1L)

  # Updating same session preserves number
  saved1_upd <- bl_session_save(saved1, max_keep = 2L)
  expect_equal(saved1_upd$number, 1L)

  # Bare data.frame validation works for .rds compatibility
  bare_proj <- bl_project_validate(mock_df[, c("TI", "AU", "SO", "PY", "DI", "DB")])
  expect_s3_class(bare_proj, "bibliolatam_project")
  expect_equal(nrow(bare_proj$corpus$data), 2L)
  expect_null(bl_project_validate(list(foo = "bar")))

  # Round-trip in shiny::testServer
  shiny::testServer(omnisearchServer, {
    session$setInputs(omniLoadSessionId = saved1$session_id)
    session$flushReact()

    expect_equal(nrow(omni_data()), 2L)
    expect_equal(omni_excluded_ids(), "rec_2")
    expect_equal(omni_exclusion_reasons()$rec_2, "out_of_scope")
    expect_equal(omni_record_tags()$rec_1, "empirico")
    expect_equal(omni_dismissed_pairs(), "rec_1__rec_2")
    expect_equal(omni_scope_preset(), "articles")
    expect_equal(omni_active_session_num(), 1L)
  })

  # Pruning beyond max_keep = 2 removes oldest session
  s2 <- bl_session_save(bl_make_project_snapshot(label = "query 2", corpus_df = mock_df), max_keep = 2L)
  Sys.sleep(0.05)
  s3 <- bl_session_save(bl_make_project_snapshot(label = "query 3", corpus_df = mock_df), max_keep = 2L)
  lst <- bl_session_list()
  expect_equal(length(lst), 2L)
  expect_equal(lst[[1L]]$session_id, s3$session_id)
  expect_true(bl_session_delete(s2$session_id))
  expect_equal(length(bl_session_list()), 1L)
})

test_that("workbench JS files have valid syntax and no unescaped onclick quotes", {
  js_files <- c("shell.js", "workbench.js")
  for (jf in js_files) {
    path <- system.file("app/www/js", jf, package = "bibliolatam")
    if (!nzchar(path)) {
      path <- testthat::test_path("..", "..", "inst", "app", "www", "js", jf)
    }
    expect_true(file.exists(path), info = paste("Missing JS asset:", jf))
    txt <- paste(readLines(path, warn = FALSE), collapse = "\n")
    expect_false(grepl("onclick=\"\\$\\('", txt), info = paste("Unescaped nested single quotes in", jf))
    if (nzchar(Sys.which("node"))) {
      status <- system2("node", c("--check", path), stdout = TRUE, stderr = TRUE)
      exit_code <- attr(status, "status")
      expect_true(is.null(exit_code) || exit_code == 0L, info = paste("node --check failed for", jf, paste(status, collapse = "\n")))
    }
  }
})

test_that("bl_render_side_inspector renders square metadata checkboxes with hover tooltips", {
  skip_if_not_installed("shiny")

  row_df <- data.frame(
    TI = "Open Science Study",
    AU = "SILVA, A",
    SO = "Rev Sci",
    PY = 2024L,
    DB = "scielo",
    DT = "ARTICLE",
    LA = "PORTUGUESE",
    DI = "10.1590/example",
    RP = "",
    DE = "",
    AB = "",
    CR = "",
    TC = 3L,
    UT = "",
    stringsAsFactors = FALSE
  )

  html <- as.character(bl_render_side_inspector(row_df, sel_id = "rec_1", st_key = "inc"))

  expect_true(grepl("bl-insp-fields-bar", html, fixed = TRUE))
  expect_true(grepl("bl-field-box", html, fixed = TRUE))
  expect_true(grepl("bl-field-tip", html, fixed = TRUE))

  # Checked items (TI, AU, DOI)
  expect_true(grepl('class="bl-field-check is-checked"[^>]*aria-label="TI \\(T', html, perl = TRUE))
  expect_true(grepl('class="bl-field-check is-checked"[^>]*aria-label="AU \\(Autores\\) - Presente', html, perl = TRUE))
  expect_true(grepl('class="bl-field-check is-checked"[^>]*aria-label="DOI \\(Identificador Digital\\) - Presente', html, perl = TRUE))

  # Unchecked items (AB, DE, CR)
  expect_true(grepl('class="bl-field-check"[^>]*aria-label="AB \\(Resumo\\) - Ausente', html, perl = TRUE))
  expect_true(grepl('class="bl-field-check"[^>]*aria-label="DE \\(Palavras-chave\\) - Ausente', html, perl = TRUE))
  expect_true(grepl('class="bl-field-check"[^>]*aria-label="CR \\(Refer', html, perl = TRUE))
  expect_true(grepl("CR \\(Refer[^)]+\\) - Ausente", html, perl = TRUE))
})

test_that("Exportar & Dados menu includes VOSviewer thesaurus modal trigger and download anchor", {
  skip_if_not_installed("shiny")

  mock_df <- data.frame(
    TI = "Open Science Study",
    AU = "SILVA, A",
    SO = "Rev Sci",
    PY = 2024L,
    DB = "scielo",
    DT = "ARTICLE",
    LA = "PORTUGUESE",
    DI = "10.1590/example",
    stringsAsFactors = FALSE
  )

  shiny::testServer(omnisearchServer, {
    omni_data(mock_df)
    session$flushReact()
    menu_html <- output$omniLoadSection$html
    expect_true(grepl("omniDownloadThesaurus", menu_html, fixed = TRUE))
    expect_true(grepl("omniOpenThesaurusModal", menu_html, fixed = TRUE))
    expect_true(grepl("Tesauro VOSviewer", menu_html, fixed = TRUE))
  })
})

test_that("omniBooleanPreviewUI compiles queries cleanly for crossref, openalex, and vufind", {
  skip_if_not_installed("shiny")

  shiny::testServer(omnisearchServer, {
    session$setInputs(
      omniQuery = "saude publica",
      omniSynonyms = "atencao primaria",
      omniExcludeTerms = "veterinaria",
      omniFieldScope = "title",
      omniExpandLang = FALSE
    )
    session$flushReact()
    preview_html <- output$omniBooleanPreviewUI$html
    expect_true(is.character(preview_html) && nzchar(preview_html))
    expect_true(grepl("Crossref:", preview_html, fixed = TRUE))
    expect_true(grepl("OpenAlex:", preview_html, fixed = TRUE))
    expect_true(grepl("VuFind+R:", preview_html, fixed = TRUE))
    expect_true(grepl("saude publica", preview_html, fixed = TRUE))
  })
})
