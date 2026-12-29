test_that("bibliolatam_sources and bibliolatam_configure_source manage overrides cleanly", {
  old_ov <- getOption("bibliolatam.source_overrides")
  on.exit(options(bibliolatam.source_overrides = old_ov), add = TRUE)

  srcs <- bibliolatam_sources()
  expect_true(is.data.frame(srcs))
  expect_true(all(c("scielo", "spell", "dialnet", "teseo", "bdtd", "oasisbr", "lareferencia") %in% srcs$id))
  expect_equal(nrow(srcs), 7L)

  srcs_all <- bibliolatam_sources(include_auxiliary = TRUE)
  expect_true(all(c("scielo_jats", "wikidata") %in% srcs_all$id))
  expect_equal(nrow(srcs_all), 9L)

  expect_error(bibliolatam_configure_source("invalid_db", base_url = "https://example.org"))

  bibliolatam_configure_source(
    "dialnet",
    openalex_source_id = "S9999999999",
    default_timeout = 45
  )
  srcs_ov <- bibliolatam_sources()
  expect_true(srcs_ov$has_override[srcs_ov$id == "dialnet"])
  expect_equal(srcs_ov$default_timeout[srcs_ov$id == "dialnet"], 45)

  captured_url <- NULL
  testthat::with_mocked_bindings(
    bl_http_get_text = function(url, ...) {
      captured_url <<- url
      '{"meta":{"count":0},"results":[]}'
    },
    .package = "bibliolatam",
    {
      suppressWarnings(download_dialnet("teste", limit = 1L, progress = FALSE))
    }
  )
  expect_true(grepl("S9999999999", captured_url, fixed = TRUE))

  bibliolatam_configure_source("dialnet", reset = TRUE)
  expect_equal(bibliolatam:::bl_get_source_config("dialnet")$openalex_source_id, "S4306401293")

  # SciELO prefix override reflects immediately in resolve_scielo_prefixes
  bibliolatam_configure_source("scielo", doi_prefixes = c(br = "10.1590", ar = "10.99999"))
  expect_equal(bibliolatam:::resolve_scielo_prefixes("ar"), "10.99999")
  bibliolatam_configure_source("scielo", reset = TRUE)
})

test_that("parse_boolean_query_string and multi-block build_bibliolatam_query preserve AND/OR/NOT precedence", {
  parsed <- bibliolatam:::parse_boolean_query_string('TI:("saude publica" OR "atencao primaria") AND ("inteligencia artificial") NOT (covid OR veterinaria)')
  expect_equal(parsed$field, "title")
  expect_length(parsed$blocks, 2L)
  expect_equal(parsed$blocks[[1L]], c("saude publica", "atencao primaria"))
  expect_equal(parsed$blocks[[2L]], "inteligencia artificial")
  expect_equal(parsed$exclude, c("covid", "veterinaria"))

  q <- build_bibliolatam_query(
    query = "saude publica",
    synonyms = "saude coletiva",
    and_blocks = c("aprendizado de maquina"),
    exclude = "covid",
    field = "title_abstract",
    expand_languages = TRUE,
    use_api = FALSE
  )
  expect_length(q$blocks, 2L)
  expect_true("public health" %in% q$blocks[[1L]])
  expect_true("salud publica" %in% q$blocks[[1L]])
  expect_true("machine learning" %in% q$blocks[[2L]])
  expect_true("aprendizaje automatico" %in% q$blocks[[2L]])
  expect_false("machine learning" %in% q$blocks[[1L]])
  expect_true(grepl(" AND ", q$boolean_string, fixed = TRUE))
  expect_true(grepl("NOT covid", q$boolean_string, fixed = TRUE))

  plan_cr <- bibliolatam:::compile_request_plan_for_backend(q, "crossref")
  expect_equal(plan_cr$query_param, "query.bibliographic")
  expect_true(length(plan_cr$queries) >= 2L)

  plan_vf <- bibliolatam:::compile_request_plan_for_backend(q, "vufind")
  expect_equal(plan_vf$vufind_type, "AllFields")
  expect_true(grepl(" AND ", plan_vf$query, fixed = TRUE))

  plan_oa <- bibliolatam:::compile_request_plan_for_backend(q, "openalex")
  expect_equal(plan_oa$openalex_field_filter, "title_and_abstract.search")

  # Multi-block deterministic post-filter requires >= 1 match per AND block
  df_test <- data.frame(
    TI = c(
      "Machine learning in public health systems",
      "Public health survey in Brazil",
      "Machine learning for finance"
    ),
    AB = c("Study on primary care.", "General study.", "Stock pricing."),
    DE = c("AI", "health", "finance"),
    stringsAsFactors = FALSE
  )
  kept <- bibliolatam:::apply_query_post_filters(df_test, and_blocks = q$blocks, field_scope = "title_abstract")
  expect_equal(nrow(kept), 1L)
  expect_equal(kept$TI[1L], "Machine learning in public health systems")
})

test_that("connectors push down native field parameters to Crossref, VuFind, and OpenAlex", {
  captured <- list()
  testthat::with_mocked_bindings(
    bl_http_get_text = function(url, ...) {
      captured[[length(captured) + 1L]] <<- url
      if (grepl("crossref.org", url, fixed = TRUE)) {
        '{"status":"ok","message":{"total-results":0,"items":[]}}'
      } else if (grepl("openalex.org", url, fixed = TRUE)) {
        '{"meta":{"count":0},"results":[]}'
      } else {
        '{"status":"OK","resultCount":0,"records":[]}'
      }
    },
    .package = "bibliolatam",
    {
      suppressWarnings(download_scielo_search("dengue", limit = 2L, field = "title", progress = FALSE))
      suppressWarnings(download_bdtd("educacao", limit = 2L, field = "author", progress = FALSE))
      suppressWarnings(download_dialnet("bibliometria", limit = 2L, field = "title", progress = FALSE))
    }
  )

  expect_true(grepl("query.title=dengue", captured[[1L]], fixed = TRUE))
  expect_true(grepl("type=Author", captured[[2L]], fixed = TRUE))
  expect_true(grepl("title.search:bibliometria", captured[[3L]], fixed = TRUE))
})

test_that("parse_crossref_items enriches TC, C1, SN, IS, BP/EP, and PU", {
  mock_item <- list(
    title = list("Cienciometria aberta na America Latina"),
    author = list(
      list(
        family = "Gama",
        given = "Gabriel",
        affiliation = list(list(name = "BRAN Org"))
      )
    ),
    `container-title` = list("Revista Brasileira de Cienciometria"),
    publisher = "Editora Aberta",
    ISSN = list("1234-5678"),
    volume = "12",
    issue = "3",
    page = "105\u2013122",
    `is-referenced-by-count` = 14L,
    issued = list(`date-parts` = list(list(2024L))),
    DOI = "10.1590/rbc.2024.105",
    type = "journal-article",
    language = "pt"
  )

  df <- bibliolatam:::parse_crossref_items(list(mock_item))
  expect_equal(df$TC[1L], 14)
  expect_equal(df$C1[1L], "BRAN Org")
  expect_equal(df$SN[1L], "1234-5678")
  expect_equal(df$IS[1L], "3")
  expect_equal(df$BP[1L], "105")
  expect_equal(df$EP[1L], "122")
  expect_equal(df$PU[1L], "Editora Aberta")
})

test_that("parse_vufind_records separates advisors into RP and rescues DOI from urls", {
  rec <- list(
    list(
      title = "Tese sobre dados abertos no Brasil",
      authors = list(
        primary = list("Silva, Ana" = list()),
        secondary = list("Pereira, Joao" = list())
      ),
      publicationDates = list("2023"),
      institutions = list("USP"),
      formats = list("doctoralThesis"),
      languages = list("por"),
      urls = list(
        list(url = "https://doi.org/10.11606/T.2023.001"),
        list(url = "https://teses.usp.br/item/1")
      )
    )
  )

  df <- bibliolatam:::parse_vufind_records(rec, dbsource = "bdtd")
  expect_equal(df$AU[1L], "SILVA A")
  expect_equal(df$RP[1L], "PEREIRA J")
  expect_false(grepl("PEREIRA", df$AU[1L], fixed = TRUE))
  expect_equal(df$DI[1L], "10.11606/T.2023.001")
})
