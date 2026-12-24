test_that("importHubUI and importHubServer ingest multi-file uploads, exclude, and export", {
  skip_if_not_installed("shiny")

  ui <- importHubUI()
  expect_s3_class(ui, "shiny.tag.list")
  ui_str <- as.character(ui)
  expect_true(grepl("hubFiles", ui_str, fixed = TRUE))
  expect_true(grepl("hubSourceType", ui_str, fixed = TRUE))
  expect_true(grepl("hubProcessBtn", ui_str, fixed = TRUE))

  f_spell <- system.file("extdata", "spell_sample.csv", package = "bibliolatam")
  if (!nzchar(f_spell)) f_spell <- testthat::test_path("../../inst/extdata/spell_sample.csv")

  shiny::testServer(importHubServer, {
    session$setInputs(
      hubFiles = data.frame(
        name = "spell_sample.csv",
        size = file.info(f_spell)$size,
        type = "text/csv",
        datapath = f_spell,
        stringsAsFactors = FALSE
      ),
      hubSourceType = "auto",
      hubDedup = TRUE,
      hubNormAuthors = TRUE,
      hubMergeActive = FALSE,
      hubProcessBtn = 1L
    )
    session$flushReact()

    expect_false(is.null(hub_data()))
    expect_equal(nrow(hub_included()), 5L)

    # Exclude 1 record before download
    first_id <- hub_data()$`_bl_id`[1L]
    session$setInputs(hubToggleExcludeRow = first_id)
    session$flushReact()
    expect_equal(nrow(hub_included()), 4L)

    # Export CSV / RData / RIS / BibTeX contain only 4 curated records
    csv_f <- output$hubDownloadCSV
    expect_equal(nrow(utils::read.csv(csv_f)), 4L)

    ris_f <- output$hubDownloadRIS
    expect_equal(sum(grepl("^ER  -", readLines(ris_f))), 4L)

    bib_f <- output$hubDownloadBib
    expect_true(file.exists(bib_f))
  })
})

test_that("settingsUI and settingsServer manage reactive settings, session clear, and API ping", {
  skip_if_not_installed("shiny")

  ui <- settingsUI()
  expect_s3_class(ui, "shiny.tag.list")
  ui_str <- as.character(ui)
  expect_true(grepl("settingsCrossrefMailto", ui_str, fixed = TRUE))
  expect_true(grepl("settingsOpenAlexKey", ui_str, fixed = TRUE))
  expect_true(grepl("settingsCheckApisBtn", ui_str, fixed = TRUE))

  shared_values <- shiny::reactiveValues(M = data.frame(TI = "A", stringsAsFactors = FALSE))
  shared_settings <- shiny::reactiveValues(
    timeout = 30, limit = 50L, crossref_mailto = "a@b.com",
    openalex_api_key = "", csv_sep = ",", csv_bom = FALSE
  )

  wrapped <- function(input, output, session) {
    settingsServer(input, output, session, values = shared_values, settings = shared_settings)
  }

  testthat::with_mocked_bindings(
    bl_http_get_text = function(...) '{"status":"ok"}',
    .package = "bibliolatam",
    {
      shiny::testServer(wrapped, {
        session$setInputs(
          settingsTimeout = 60,
          settingsLimit = 100L,
          settingsCrossrefMailto = "researcher@uni.edu",
          settingsOpenAlexKey = "oa_secret",
          settingsCsvSep = ";",
          settingsCsvBom = TRUE
        )
        session$flushReact()

        expect_equal(shared_settings$timeout, 60)
        expect_equal(shared_settings$limit, 100L)
        expect_equal(shared_settings$crossref_mailto, "researcher@uni.edu")
        expect_equal(shared_settings$openalex_api_key, "oa_secret")
        expect_equal(shared_settings$csv_sep, ";")
        expect_true(shared_settings$csv_bom)

        session$setInputs(settingsCheckApisBtn = 1L)
        session$flushReact()
        expect_true(grepl("ONLINE", output$settingsApiStatusUI$html))

        session$setInputs(settingsClearSessionBtn = 1L)
        session$flushReact()
        expect_null(shared_values$M)
      })
    }
  )
})
