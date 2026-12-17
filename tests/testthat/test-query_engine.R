test_that("expand_query_multilingual resolves PT/ES/EN from lexicon and mocked Wikidata", {
  expect_error(expand_query_multilingual(""), NA)
  expect_error(expand_query_multilingual(NULL), "vetor de caracteres")

  # Offline lexicon match
  res_lex <- expand_query_multilingual("saude publica", use_api = FALSE)
  expect_s3_class(res_lex, "bibliolatam_expansions")
  expect_true("saude publica" %in% res_lex$expanded_terms)
  expect_true("salud publica" %in% res_lex$expanded_terms)
  expect_true("public health" %in% res_lex$expanded_terms)

  # Subset target languages
  res_es <- expand_query_multilingual("saude publica", target_languages = c("pt", "es"), use_api = FALSE)
  expect_true("salud publica" %in% res_es$expanded_terms)
  expect_false("public health" %in% res_es$expanded_terms)

  # Mocked Wikidata lookup for a term not in static lexicon
  mock_search <- '{"search":[{"id":"Q999999"}]}'
  mock_ent <- '{"entities":{"Q999999":{"labels":{"pt":{"value":"nanotecnologia verde"},"es":{"value":"nanotecnologia verde"},"en":{"value":"green nanotechnology"}}}}}'

  testthat::with_mocked_bindings(
    bl_http_get_text = function(url, ...) {
      if (grepl("wbsearchentities", url, fixed = TRUE)) mock_search else mock_ent
    },
    .package = "bibliolatam",
    {
      res_wd <- expand_query_multilingual("nanotecnologia verde", use_api = TRUE)
      expect_true("green nanotechnology" %in% res_wd$expanded_terms)
      expect_true(grepl("wikidata", res_wd$source))
    }
  )
})

test_that("build_bibliolatam_query builds boolean strings and compiles per backend", {
  q <- build_bibliolatam_query(
    query = "saude publica",
    synonyms = "saude coletiva, sus",
    exclude = "covid, veterinaria",
    field = "title",
    expand_languages = TRUE,
    use_api = FALSE
  )

  expect_s3_class(q, "bibliolatam_query")
  expect_equal(q$field, "title")
  expect_true("salud publica" %in% q$positive_terms)
  expect_true("public health" %in% q$positive_terms)
  expect_equal(q$exclude_terms, c("covid", "veterinaria"))
  expect_true(grepl('^TI:\\(', q$boolean_string))
  expect_true(grepl('NOT \\("covid" OR "veterinaria"\\)|NOT \\(covid OR veterinaria\\)', q$boolean_string))

  cr_q <- bibliolatam:::compile_query_for_backend(q, "crossref")
  expect_false(grepl("\\bNOT\\b", cr_q))
  expect_true(grepl("public health", cr_q))

  vf_q <- bibliolatam:::compile_query_for_backend(q, "vufind")
  expect_true(grepl("NOT \\(", vf_q))

  oa_q <- bibliolatam:::compile_query_for_backend(q, "openalex")
  expect_true(grepl("NOT \\(", oa_q))
})

test_that("apply_query_post_filters enforces NOT exclusions (accent/case/wildcard) and field scope", {
  df <- data.frame(
    TI = c(
      "Politicas de Saude Publica no Brasil",
      "Atendimento veterinario em saude publica",
      "Impacto da COVID-19 na atencao primaria",
      "Gestao hospitalar eficiente"
    ),
    AU = c("SILVA J", "PEREZ M", "GAMA G", "SANTOS A"),
    SO = c("REV SAUDE", "REV VET", "REV MED", "REV GESTAO"),
    AB = c(
      "Estudo sobre epidemiologia.",
      "Pesquisa em animais.",
      "Analise pandemica.",
      "Revisao narrativa sobre hospitais."
    ),
    DE = c("saude", "animais", "pandemia", "gestao"),
    stringsAsFactors = FALSE
  )

  # Exclude terms across TI/AB/DE with wildcard + accent insensitivity
  filtered <- bibliolatam:::apply_query_post_filters(
    df,
    exclude_terms = c("veterinar*", "covid*", "revisao narrativa")
  )
  expect_equal(nrow(filtered), 1L)
  expect_equal(filtered$TI[1L], "Politicas de Saude Publica no Brasil")

  # Field scoping to title only
  ti_only <- bibliolatam:::apply_query_post_filters(
    df,
    field_scope = "title",
    required_terms = "saude publica"
  )
  expect_equal(nrow(ti_only), 2L)
})
