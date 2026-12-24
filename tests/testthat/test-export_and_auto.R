test_that("export_ris, export_bibtex, and export_prisma_report generate valid outputs", {
  df <- as_bibliometrix(data.frame(
    AU = c("SILVA J; GAMA G", "LOPEZ M"),
    TI = c("Open Science in Brazil", "Tesis doctoral sobre datos"),
    SO = c("Revista Brasileira", "Universidad de Granada"),
    PY = c(2023, 2024),
    DI = c("10.1590/abc1", NA_character_),
    AB = c("Abstract 1.", "Resumen 2."),
    DE = c("open science; brazil", "datos; teseo"),
    DT = c("ARTICLE", "THESIS"),
    VL = c("10", NA_character_),
    BP = c("1", NA_character_),
    EP = c("15", NA_character_),
    stringsAsFactors = FALSE
  ), dbsource = "scielo")

  # RIS export
  tmp_ris <- tempfile(fileext = ".ris")
  export_ris(df, tmp_ris)
  expect_true(file.exists(tmp_ris))
  ris_lines <- readLines(tmp_ris, encoding = "UTF-8")
  expect_true(any(grepl("^TY  - JOUR", ris_lines)))
  expect_true(any(grepl("^TY  - THES", ris_lines)))
  expect_true(any(grepl("^DO  - 10.1590/abc1", ris_lines)))
  expect_equal(sum(grepl("^ER  -", ris_lines)), 2L)
  unlink(tmp_ris)

  # BibTeX export
  tmp_bib <- tempfile(fileext = ".bib")
  export_bibtex(df, tmp_bib)
  bib_txt <- paste(readLines(tmp_bib, encoding = "UTF-8"), collapse = "\n")
  expect_true(grepl("@article\\{", bib_txt))
  expect_true(grepl("@phdthesis\\{", bib_txt))
  expect_true(grepl("pages = \\{1--15\\}", bib_txt))
  unlink(tmp_bib)

  # PRISMA JSON and CSV reports
  excl <- df[2L, , drop = FALSE]
  excl$`_exclusion_reason` <- "out_of_scope"
  inc <- df[1L, , drop = FALSE]
  aud <- list(
    raw_query = "open science",
    boolean_string = "open science NOT covid",
    exclude_terms = "covid",
    sources_queried = c("scielo", "teseo"),
    raw_total = 4L,
    duplicates_removed = 2L
  )

  tmp_json <- tempfile(fileext = ".json")
  export_prisma_report(inc, excluded_df = excl, audit = aud, file = tmp_json)
  expect_no_warning(readLines(tmp_json, encoding = "UTF-8"))
  parsed <- jsonlite::fromJSON(tmp_json)
  expect_equal(parsed$prisma_flow$records_identified_raw, 4L)
  expect_equal(parsed$prisma_flow$duplicates_removed, 2L)
  expect_equal(parsed$prisma_flow$records_excluded_screening, 1L)
  expect_equal(parsed$prisma_flow$studies_included_final, 1L)
  unlink(tmp_json)

  # BibTeX escapes LaTeX specials in text fields while preserving DOI/URL raw
  df_spec <- as_bibliometrix(data.frame(
    AU = "SILVA J",
    TI = "C&T 100% open_data",
    SO = "Journal of R&D",
    PY = 2024,
    DI = "10.1590/0102_311x",
    UT = "https://example.org/a_b?x=1&y=2",
    stringsAsFactors = FALSE
  ), dbsource = "scielo")
  tmp_bib_spec <- tempfile(fileext = ".bib")
  export_bibtex(df_spec, tmp_bib_spec)
  bib_spec <- paste(readLines(tmp_bib_spec, encoding = "UTF-8"), collapse = "\n")
  expect_true(grepl("title = \\{C\\\\&T 100\\\\% open\\\\_data\\}", bib_spec))
  expect_true(grepl("journal = \\{Journal of R\\\\&D\\}", bib_spec))
  expect_true(grepl("doi = \\{10.1590/0102_311x\\}", bib_spec))
  expect_true(grepl("url = \\{https://example.org/a_b\\?x=1&y=2\\}", bib_spec))
  unlink(tmp_bib_spec)

  tmp_csv <- tempfile(fileext = ".csv")
  export_prisma_report(inc, excluded_df = excl, audit = aud, file = tmp_csv)
  p_csv <- utils::read.csv(tmp_csv, stringsAsFactors = FALSE)
  expect_equal(nrow(p_csv), 5L)
  unlink(tmp_csv)
})

test_that("read_bibliolatam auto-detects multiple files and deduplicates", {
  f_spell <- system.file("extdata", "spell_sample.csv", package = "bibliolatam")
  if (!nzchar(f_spell)) f_spell <- testthat::test_path("../../inst/extdata/spell_sample.csv")

  f_redalyc <- system.file("extdata", "redalyc_sample.bib", package = "bibliolatam")
  if (!nzchar(f_redalyc)) f_redalyc <- testthat::test_path("../../inst/extdata/redalyc_sample.bib")

  tmp_dial <- tempfile(fileext = ".ris")
  writeLines(c(
    "TY  - JOUR",
    "TI  - Estrategia e Desempenho Organizacional em PMEs Brasileiras",
    "AU  - Silva, Carlos Alberto",
    "JO  - RAC",
    "PY  - 2022",
    "DO  - 10.1590/1982-7849rac2022210045",
    "UR  - https://dialnet.unirioja.es/servlet/articulo?codigo=1",
    "ER  - "
  ), tmp_dial)

  merged <- read_bibliolatam(c(f_spell, f_redalyc, tmp_dial), source = "auto", deduplicate = TRUE)
  expect_s3_class(merged, "bibliometrixDB")
  sm <- attr(merged, "import_summary")
  expect_true(is.list(sm))
  expect_equal(nrow(sm$files), 3L)
  expect_equal(sm$files$detected_source, c("spell", "redalyc", "dialnet"))
  expect_true(sm$duplicates_removed >= 1L)
  unlink(tmp_dial)
})
