test_that("normalize_doc_type_token maps multilingual DT variants and blocks cross-type merges", {
  raw <- c("Tese", "Disserta\u00e7\u00e3o de Mestrado", "doctoralThesis", "Artigo", "journal-article", "Review", "Book Chapter", NA_character_, "")
  norm <- normalize_doc_type_token(raw)
  expect_equal(norm[1L], "THESIS")
  expect_equal(norm[2L], "DISSERTATION")
  expect_equal(norm[3L], "THESIS")
  expect_equal(norm[4L], "ARTICLE")
  expect_equal(norm[5L], "ARTICLE")
  expect_equal(norm[6L], "ARTICLE")
  expect_equal(norm[7L], "BOOK CHAPTER")
  expect_true(is.na(norm[8L]))
  expect_true(is.na(norm[9L]))

  df_tese <- as_bibliometrix(data.frame(
    AU = "ALMEIDA R",
    TI = "Governanca aberta de dados cientificos em universidades publicas",
    SO = "Universidade Federal",
    PY = 2023,
    DT = "Tese",
    DI = NA_character_,
    stringsAsFactors = FALSE
  ), "bdtd")
  df_art <- as_bibliometrix(data.frame(
    AU = "ALMEIDA R",
    TI = "Governanca aberta de dados cientificos em universidades publicas",
    SO = "Ciencia da Informacao",
    PY = 2023,
    DT = "journal-article",
    DI = NA_character_,
    stringsAsFactors = FALSE
  ), "scielo")

  expect_equal(nrow(merge_bibliolatam(df_tese, df_art, match_by = c("doi", "title"))), 2L)
})

test_that("source-priority field fusion picks authoritative journal metadata regardless of df order", {
  df_oasis <- as_bibliometrix(data.frame(
    AU = "SANTOS M; LIMA P",
    TI = "Ciencia aberta e repositorios digitais / Open science and digital repositories",
    SO = "Repositorio Institucional USP",
    PY = 2023,
    VL = "1",
    IS = NA_character_,
    BP = "10",
    EP = NA_character_,
    DI = "10.1590/demo.2023.001",
    AB = "Resumo curto.",
    C1 = "USP",
    TC = 0L,
    CR = "REF A; REF B",
    DE = "ciencia aberta; Repositorios",
    stringsAsFactors = FALSE
  ), "oasisbr")

  long_abs <- paste(
    "Estudo empirico sobre infraestruturas abertas de comunicacao cientifica",
    "na America Latina com analise longitudinal de periodicos diamante."
  )
  df_scielo <- as_bibliometrix(data.frame(
    AU = "SANTOS M; LIMA P",
    TI = "Ciencia aberta e repositorios digitais na America Latina",
    SO = "Cadernos de Cienciometria",
    PY = 2023,
    VL = "12",
    IS = "2",
    BP = "45",
    EP = "62",
    DI = "10.1590/demo.2023.001",
    AB = long_abs,
    C1 = "Universidade de Sao Paulo, Escola de Comunicacoes e Artes, Sao Paulo, BR",
    TC = 18L,
    CR = "REF B; REF C",
    DE = "repositorios; acesso aberto",
    stringsAsFactors = FALSE
  ), "scielo")

  m_fwd <- merge_bibliolatam(df_oasis, df_scielo, match_by = c("doi", "title"))
  m_rev <- merge_bibliolatam(df_scielo, df_oasis, match_by = c("doi", "title"))

  expect_equal(nrow(m_fwd), 1L)
  expect_equal(m_fwd$SO, "Cadernos de Cienciometria")
  expect_equal(m_fwd$TI, "Ciencia aberta e repositorios digitais na America Latina")
  expect_equal(m_fwd$AB, long_abs)
  expect_equal(m_fwd$C1, "Universidade de Sao Paulo, Escola de Comunicacoes e Artes, Sao Paulo, BR")
  expect_equal(m_fwd$VL, "12")
  expect_equal(m_fwd$IS, "2")
  expect_equal(m_fwd$BP, "45")
  expect_equal(m_fwd$EP, "62")
  expect_equal(m_fwd$TC, 18L)
  expect_equal(m_fwd$DB, "oasisbr+scielo")
  expect_true(grepl("REF A", m_fwd$CR) && grepl("REF B", m_fwd$CR) && grepl("REF C", m_fwd$CR))
  expect_equal(length(unlist(strsplit(m_fwd$DE, "; "))), 3L)

  expect_equal(nrow(m_rev), 1L)
  expect_equal(m_rev$SO, "Cadernos de Cienciometria")
  expect_equal(m_rev$AB, long_abs)
  expect_equal(m_rev$TC, 18L)
  expect_equal(m_rev$DB, "scielo+oasisbr")
})

test_that("apply_merge_guardrails vetoes DOI, DT, year, part, and PT/ES conflicts in one place", {
  df1 <- data.frame(
    AU = "SILVA J",
    TI = "Analise epidemiologica da vacinacao infantil no Brasil: Parte 1",
    SO = "Rev Saude",
    PY = 2022,
    DT = "Artigo",
    DI = "10.1590/a1",
    LA = "PORTUGUESE",
    stringsAsFactors = FALSE
  )
  df2 <- data.frame(
    AU = rep("SILVA J", 6),
    TI = c(
      "Analise epidemiologica da vacinacao infantil no Brasil: Parte 1",
      "Analise epidemiologica da vacinacao infantil no Brasil: Parte 1",
      "Analise epidemiologica da vacinacao infantil no Brasil: Parte 1",
      "Analise epidemiologica da vacinacao infantil no Brasil: Parte 2",
      "Analisis epidemiologico de la vacunacion infantil en Brasil: Parte 1",
      "Analise epidemiologica da vacinacao infantil no Brasil: Parte 1"
    ),
    SO = rep("Rev Saude", 6),
    PY = c(2022, 2022, 2019, 2022, 2022, 2023),
    DT = c("article", "Tese", "article", "article", "article", "article"),
    DI = c("10.1590/diff", NA, NA, NA, NA, NA),
    LA = c("PORTUGUESE", "PORTUGUESE", "PORTUGUESE", "PORTUGUESE", "SPANISH", "PORTUGUESE"),
    stringsAsFactors = FALSE
  )
  ctx1 <- build_merge_context(df1)
  ctx2 <- build_merge_context(df2)
  surv <- apply_merge_guardrails(1L, seq_len(nrow(df2)), ctx1, ctx2, check_pt_es = TRUE)
  expect_equal(surv, 6L)
})

test_that("modular blocking index scales cleanly on 2000 synthetic records with exact recall", {
  n_each <- 1000L
  years_pool <- rep(2015:2024, each = 100L)
  base_ti <- sprintf("Estudo empirico sobre indicadores bibliometricos em redes abertas numero %04d", seq_len(n_each))
  base_au <- sprintf("AUTOR%04d A", seq_len(n_each))
  df1 <- as_bibliometrix(data.frame(
    AU = base_au,
    TI = base_ti,
    SO = sprintf("Periodico Regional %02d", (seq_len(n_each) %% 20L) + 1L),
    PY = years_pool,
    VL = as.character((seq_len(n_each) %% 10L) + 1L),
    BP = as.character(seq_len(n_each)),
    DI = c(sprintf("10.1590/bench.%04d", seq_len(200L)), rep(NA_character_, 800L)),
    stringsAsFactors = FALSE
  ), "scielo")

  # Plant 10 DOI dupes (1..10), 10 fuzzy-title dupes (201..210), and 10 structural dupes (501..510)
  other_ti <- sprintf("Pesquisa comparativa de governanca digital e transparencia municipal item %04d", seq_len(n_each))
  other_au <- sprintf("OUTRO%04d B", seq_len(n_each))
  df2 <- as_bibliometrix(data.frame(
    AU = other_au,
    TI = other_ti,
    SO = sprintf("Revista Outra %02d", (seq_len(n_each) %% 20L) + 1L),
    PY = years_pool,
    VL = as.character((seq_len(n_each) %% 10L) + 11L),
    BP = as.character(seq_len(n_each) + 5000L),
    DI = rep(NA_character_, n_each),
    stringsAsFactors = FALSE
  ), "oasisbr")

  # Plant duplicates
  df2[1:10, ] <- df1[1:10, ]
  df2[11:20, ] <- df1[201:210, ]
  df2$TI[11:20] <- paste0(df2$TI[11:20], " ")
  df2[21:30, ] <- df1[501:510, ]
  df2$TI[21:30] <- sprintf("Translated empirical research on open science networks index %04d", 1:10)

  t0 <- proc.time()
  merged <- merge_bibliolatam(df1, df2, match_by = c("doi", "title"), similarity_threshold = 0.90)
  elapsed <- as.numeric((proc.time() - t0)["elapsed"])
  stats <- attr(merged, "merge_stats")

  expect_equal(stats$doi_duplicates, 10L)
  expect_equal(stats$title_duplicates, 10L)
  expect_equal(stats$structural_duplicates, 10L)
  expect_equal(stats$total_duplicates, 30L)
  expect_equal(nrow(merged), 1970L)
  expect_lt(elapsed, 4.0)
})
