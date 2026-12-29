test_that("bl_strip_accents_ascii transliterates deterministically without NA or apostrophes", {
  fn <- bibliolatam:::bl_strip_accents_ascii
  expect_equal(fn("Secci\u00f3n"), "seccion")
  expect_equal(fn("Educa\u00e7\u00e3o & Ci\u00eancia"), "educacao & ciencia")
  expect_equal(fn("Col\u00b7lecci\u00f3 Catalana"), "colleccio catalana")
  expect_equal(trimws(gsub("\\s+", " ", fn("T\u00edtulo \u2014 \u201cTeste\u201d"))), "titulo teste")
  expect_equal(fn("Educa\u00e7\u00e3o", preserve_case = TRUE), "Educacao")
  expect_true(is.na(fn(NA_character_)))
})

test_that("UTF-8 validation prevents silent Latin-1 fallback on Catalan/Galician/Quechua files", {
  tf_utf8 <- tempfile(fileext = ".csv")
  on.exit(unlink(tf_utf8), add = TRUE)
  txt_utf8 <- c(
    "T\u00edtol,Autor,Resum",
    "\"Col\u00b7lecci\u00f3 de recerca en salut p\u00fablica\",\"P\u00e9rez, Anna\",\"Aquest estudi analitza la poblaci\u00f3 i l'educaci\u00f3.\""
  )
  writeLines(enc2utf8(txt_utf8), tf_utf8, useBytes = TRUE)
  expect_true(bibliolatam:::bl_is_valid_utf8_file(tf_utf8))
  lines_read <- bibliolatam:::bl_read_lines_utf8(tf_utf8)
  expect_true(grepl("Col\u00b7lecci\u00f3", lines_read[2L], fixed = TRUE))

  tf_lat1 <- tempfile(fileext = ".csv")
  on.exit(unlink(tf_lat1), add = TRUE)
  raw_lat1 <- iconv(enc2utf8("T\u00edtulo;Autor;Resumo\n\"Educa\u00e7\u00e3o e Sa\u00fade\";\"Silva, Jo\u00e3o\";\"An\u00e1lise regional.\""), from = "UTF-8", to = "latin1", toRaw = TRUE)[[1L]]
  writeBin(raw_lat1, tf_lat1)
  expect_false(bibliolatam:::bl_is_valid_utf8_file(tf_lat1))
  df_lat1 <- bibliolatam:::bl_read_csv_utf8(tf_lat1, sep = ";")
  expect_equal(nrow(df_lat1), 1L)
  expect_true(grepl("Educa\u00e7\u00e3o", df_lat1[[1L]][1L], fixed = TRUE))
})

test_that("normalize_title_str preserves non-Latin scripts and detect_pt_es_lang guards Catalan/Galician", {
  el_ti <- "\u0395\u03c0\u03b9\u03c3\u03c4\u03b7\u03bc\u03bf\u03bd\u03b9\u03ba\u03ae \u03ad\u03c1\u03b5\u03c5\u03bd\u03b1"
  ru_ti <- "\u041d\u0430\u0443\u0447\u043d\u044b\u0435 \u0438\u0441\u0441\u043b\u0435\u0434\u043e\u0432\u0430\u043d\u0438\u044f"
  expect_true(nzchar(bibliolatam:::normalize_title_str(el_ti)))
  expect_true(nzchar(bibliolatam:::normalize_title_str(ru_ti)))
  expect_false(identical(
    bibliolatam:::normalize_title_str(el_ti),
    bibliolatam:::normalize_title_str(ru_ti)
  ))

  ca_ti <- "La recerca en educaci\u00f3 i salut dels estudiants a Catalunya"
  gl_ti <- "Unha an\u00e1lise galega pola sa\u00fade p\u00fablica en Galicia"
  expect_true(is.na(bibliolatam:::detect_pt_es_lang(ca_ti)))
  expect_true(is.na(bibliolatam:::detect_pt_es_lang(gl_ti)))
})

test_that("Issue #50: parsers do not hardcode PORTUGUESE/SPANISH when language metadata is absent", {
  # Crossref/SciELO Spanish record missing language field
  es_item <- list(
    title = list("Evaluaci\u00f3n de la salud p\u00fablica y educaci\u00f3n en M\u00e9xico"),
    author = list(list(family = "Gomez", given = "Elena")),
    `container-title` = list("Revista Chilena de Salud"),
    issued = list(`date-parts` = list(list(2023L))),
    DOI = "10.4067/s0717-2023000100001",
    abstract = "Investigaci\u00f3n sobre atenci\u00f3n primaria y poblaci\u00f3n rural.",
    type = "journal-article"
  )
  df_sc <- bibliolatam:::parse_crossref_scielo_items(list(es_item))
  expect_equal(df_sc$LA[1L], "SPANISH")

  # Ambiguous cognate-only record missing language field -> NA
  amb_item <- list(
    title = list("Inteligencia artificial"),
    author = list(list(family = "Silva", given = "Ana")),
    `container-title` = list("Journal X"),
    issued = list(`date-parts` = list(list(2023L))),
    DOI = "10.1590/0000-2023",
    type = "journal-article"
  )
  df_amb <- bibliolatam:::parse_crossref_scielo_items(list(amb_item))
  expect_true(is.na(df_amb$LA[1L]))

  # VuFind bilingual record with Spanish primary title
  vf_rec <- list(
    list(
      title = "Pol\u00edticas de investigaci\u00f3n y gesti\u00f3n del conocimiento en Am\u00e9rica Latina",
      authors = list(primary = list("Perez, Carlos" = list())),
      publicationDates = list("2022"),
      formats = list("article"),
      languages = list("por", "spa"),
      summary = list("Resumen en espa\u00f1ol e portugu\u00eas.")
    )
  )
  df_vf <- bibliolatam:::parse_vufind_records(vf_rec, dbsource = "lareferencia")
  expect_equal(df_vf$LA[1L], "SPANISH")

  # Omnisearch drops Spanish record without declared language when languages = "PORTUGUESE"
  testthat::with_mocked_bindings(
    download_scielo_search = function(...) {
      as_bibliometrix(df_sc, dbsource = "scielo")
    },
    .package = "bibliolatam",
    {
      res <- suppressWarnings(
        omnisearch_bibliolatam(
          query = "salud",
          sources = "scielo",
          languages = "PORTUGUESE",
          progress = FALSE
        )
      )
      expect_equal(nrow(res), 0L)
    }
  )
})

test_that("Retry-After backoff helper and OpenAlex cursor pagination work correctly", {
  expect_equal(bibliolatam:::bl_compute_retry_delay("3", attempt = 0L, max_delay = 10), 3)
  expect_equal(bibliolatam:::bl_compute_retry_delay("99", attempt = 0L, max_delay = 10), 10)
  expect_equal(bibliolatam:::bl_compute_retry_delay(NULL, attempt = 0L, max_delay = 10), 0.4)
  expect_equal(bibliolatam:::bl_compute_retry_delay(NULL, attempt = 1L, max_delay = 10), 0.8)

  captured_urls <- character(0L)
  call_n <- 0L
  # Mock page 1 returning per_page (2) items with next_cursor, page 2 returning final item
  # Temporarily adjust limit = 55 so per_page is capped at 50? Better: verify with 2 full pages using per_page-sized batch
  testthat::with_mocked_bindings(
    bl_http_get_text = function(url, ...) {
      call_n <<- call_n + 1L
      captured_urls <<- c(captured_urls, url)
      if (call_n == 1L) {
        page1 <- lapply(1:50, function(k) list(id = paste0("W", k), title = paste("Work", k), language = "pt", publication_year = 2023L))
        jsonlite::toJSON(list(
          meta = list(count = 51L, next_cursor = "CUR_PAGE_2"),
          results = page1
        ), auto_unbox = TRUE)
      } else {
        jsonlite::toJSON(list(
          meta = list(count = 51L, next_cursor = NULL),
          results = list(list(id = "W51", title = "Work 51", language = "pt", publication_year = 2024L))
        ), auto_unbox = TRUE)
      }
    },
    .package = "bibliolatam",
    {
      items <- bibliolatam:::query_openalex_works(
        query = "saude",
        filter_expr = "locations.source.id:S4306401293",
        limit = 51L,
        languages = "PORTUGUESE",
        progress = FALSE
      )
      expect_length(items, 51L)
      expect_true(grepl("cursor=%2A", captured_urls[1L], fixed = TRUE))
      expect_true(grepl("language:pt", captured_urls[1L], fixed = TRUE))
      expect_true(grepl("cursor=CUR_PAGE_2", captured_urls[2L], fixed = TRUE))
    }
  )
})

test_that("Release notes and feedback callout render cleanly across pt, es, and en", {
  for (lg in c("pt", "es", "en")) {
    fb_html <- as.character(bibliolatam:::bl_render_feedback_callout(lang = lg, in_modal = TRUE, pkg_ver = "1.1.1"))
    expect_true(grepl("github.com/BRAN-Org/bibliolatam/issues/new", fb_html, fixed = TRUE))
    expect_true(grepl("mailto:gabrielngama@gmail.com", fb_html, fixed = TRUE))
    expect_true(grepl("bl-open-diag-trigger", fb_html, fixed = TRUE))

    rn_html <- as.character(bibliolatam:::bl_render_release_notes(lang = lg))
    expect_true(grepl("v1.1.1", rn_html, fixed = TRUE))
    expect_true(grepl("v1.1.0", rn_html, fixed = TRUE))
    expect_true(grepl("v1.0.0", rn_html, fixed = TRUE))
  }

  about_html <- as.character(bibliolatamInfoUI(lang = "pt"))
  expect_true(grepl("bl-feedback-callout", about_html, fixed = TRUE))
  expect_true(grepl("bl-rn-list", about_html, fixed = TRUE))
  expect_true(grepl("S4306401293", about_html, fixed = TRUE))

  skip_if_not_installed("shiny")
  app_obj <- run_app(launch.browser = FALSE, default_lang = "pt")
  req_env <- list(REQUEST_METHOD = "GET", PATH_INFO = "/", HTTP_HOST = "127.0.0.1", QUERY_STRING = "")
  resp_pt <- app_obj$httpHandler(req_env)
  expect_true(grepl("dwReleaseNotesBtn", resp_pt$content, fixed = TRUE))
})
