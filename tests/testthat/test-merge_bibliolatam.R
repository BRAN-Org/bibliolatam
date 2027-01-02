test_that("merge_bibliolatam validates inputs", {
  expect_error(merge_bibliolatam("nao sou df", data.frame()), "data frames")
  expect_error(merge_bibliolatam(data.frame(), data.frame()), "Ambos os data frames estao vazios")
})

test_that("merge_bibliolatam handles empty single inputs gracefully", {
  df_sample <- data.frame(
    AU = "SILVA J",
    TI = "Artigo Exemplo",
    SO = "Revista Exemplo",
    PY = 2023,
    DI = "10.1590/exemplo",
    stringsAsFactors = FALSE
  )
  df_sample <- as_bibliometrix(df_sample, dbsource = "scielo")

  # df1 is empty, df2 has data
  res1 <- merge_bibliolatam(data.frame(), df_sample)
  expect_s3_class(res1, "bibliometrixDB")
  expect_equal(nrow(res1), 1L)

  # df2 is empty, df1 has data
  res2 <- merge_bibliolatam(df_sample, data.frame())
  expect_s3_class(res2, "bibliometrixDB")
  expect_equal(nrow(res2), 1L)
})

test_that("merge_bibliolatam deduplicates by exact DOI and fuses metadata", {
  df1 <- data.frame(
    AU = c("SILVA J", "GAMA G"),
    TI = c("Artigo Um sobre Bibliometria", "Artigo Dois"),
    SO = c("Revista Brasileira de Pos-Graduacao", "Ciencia da Informacao"),
    PY = c(2021, 2022),
    DI = c("10.1590/01", "10.1590/02"),
    AB = c("Resumo original 1", NA),
    DE = c("bibliometria; scielo", "ciencia aberta"),
    CR = c("REF A; REF B", NA),
    stringsAsFactors = FALSE
  )
  df1 <- as_bibliometrix(df1, dbsource = "scielo")

  df2 <- data.frame(
    AU = c("SILVA J", "OLIVEIRA M"),
    TI = c("Artigo Um sobre Bibliometria", "Artigo Tres"),
    SO = c("Revista Brasileira de Pos-Graduacao", "Perspectivas"),
    PY = c(2021, 2023),
    DI = c("https://doi.org/10.1590/01", "10.1590/03"),
    AB = c(NA, "Resumo 3"),
    DE = c("scielo; producao cientifica", "acesso aberto"),
    CR = c("REF B; REF C", NA),
    stringsAsFactors = FALSE
  )
  df2 <- as_bibliometrix(df2, dbsource = "oasisbr")

  merged <- merge_bibliolatam(df1, df2, match_by = "doi")
  expect_s3_class(merged, "bibliometrixDB")
  # Expect 3 unique records (duplicate SILVA J merged, plus GAMA G and OLIVEIRA M)
  expect_equal(nrow(merged), 3L)

  # Merged record for SILVA J
  row_silva <- merged[merged$AU == "SILVA J", ]
  expect_equal(nrow(row_silva), 1L)
  expect_equal(row_silva$AB, "Resumo original 1") # Preservou resumo
  # Combined and deduplicated cited references
  expect_true(grepl("REF A", row_silva$CR))
  expect_true(grepl("REF B", row_silva$CR))
  expect_true(grepl("REF C", row_silva$CR))
  expect_equal(row_silva$DB, "scielo+oasisbr")
  # Merged keywords
  expect_true(grepl("bibliometria", row_silva$DE))
  expect_true(grepl("producao cientifica", row_silva$DE))
})

test_that("merge_bibliolatam deduplicates by fuzzy title when DOI is missing", {
  df1 <- data.frame(
    AU = c("SILVA J"),
    TI = c("Analise bibliometrica da producao cientifica latino-americana"),
    SO = c("Revista Latino-Americana"),
    PY = c(2020),
    DI = c(NA),
    stringsAsFactors = FALSE
  )
  df1 <- as_bibliometrix(df1, dbsource = "scielo")

  # Title differing only in punctuation/whitespace
  df2 <- data.frame(
    AU = c("SILVA JOAO"),
    TI = c("Análise bibliométrica da produção científica latino americana"),
    SO = c("Revista Latino-Americana"),
    PY = c(2020),
    DI = c(NA),
    stringsAsFactors = FALSE
  )
  df2 <- as_bibliometrix(df2, dbsource = "oasisbr")

  merged <- merge_bibliolatam(df1, df2, match_by = "title", similarity_threshold = 0.85)
  expect_equal(nrow(merged), 1L)
})

test_that("merge_bibliolatam preserves extra non-standard columns", {
  df1 <- data.frame(
    AU = "ALMEIDA R",
    TI = "Estudo de Caso 1",
    SO = "Revista Exemplo",
    PY = 2022,
    DI = "10.1590/extra1",
    CUSTOM_COL1 = "valor_especial_1",
    stringsAsFactors = FALSE
  )
  df1 <- as_bibliometrix(df1, dbsource = "scielo")

  df2 <- data.frame(
    AU = "ALMEIDA R",
    TI = "Estudo de Caso 1",
    SO = "Revista Exemplo",
    PY = 2022,
    DI = "10.1590/extra1",
    CUSTOM_COL2 = "valor_especial_2",
    stringsAsFactors = FALSE
  )
  df2 <- as_bibliometrix(df2, dbsource = "bdtd")

  merged <- merge_bibliolatam(df1, df2, match_by = "doi")
  expect_equal(nrow(merged), 1L)
  expect_true("CUSTOM_COL1" %in% names(merged) || "CUSTOM_COL2" %in% names(merged))
})

test_that("merge_bibliolatam prevents false positives between series parts (Parte I vs Parte II)", {
  # Two distinct articles from the same series (same author, same year, no DOI)
  df1 <- data.frame(
    AU = "SILVA J",
    TI = "Avaliacao da producao cientifica na pos graduacao brasileira: Parte I",
    SO = "Revista Brasileira de Pos-Graduacao",
    PY = 2022,
    DI = NA_character_,
    stringsAsFactors = FALSE
  )
  df1 <- as_bibliometrix(df1, dbsource = "scielo")

  df2 <- data.frame(
    AU = "SILVA J",
    TI = "Avaliacao da producao cientifica na pos graduacao brasileira: Parte II",
    SO = "Revista Brasileira de Pos-Graduacao",
    PY = 2022,
    DI = NA_character_,
    stringsAsFactors = FALSE
  )
  df2 <- as_bibliometrix(df2, dbsource = "oasisbr")

  # Even at >95% title similarity, the part guardrail must block merging
  merged <- merge_bibliolatam(df1, df2, match_by = "title", similarity_threshold = 0.90)
  expect_equal(nrow(merged), 2L)

  # Also check Arabic numerals ("Parte 1" vs "Parte 2")
  df1$TI <- "Estudo Cienciometrico Regional: Parte 1"
  df2$TI <- "Estudo Cienciometrico Regional: Parte 2"
  merged_num <- merge_bibliolatam(df1, df2, match_by = "title", similarity_threshold = 0.90)
  expect_equal(nrow(merged_num), 2L)

  # Same article using Roman numerals in one source and Arabic in the other must merge
  df1$TI <- "Estudo Cienciometrico Regional: Parte 1"
  df2$TI <- "Estudo Cienciometrico Regional: Parte I"
  merged_same <- merge_bibliolatam(df1, df2, match_by = "title", similarity_threshold = 0.90)
  expect_equal(nrow(merged_same), 1L)
})

test_that("merge_bibliolatam prevents false positives between distinct authors with similar/identical titles", {
  # Two editorials with identical titles in different journals by different authors
  df1 <- data.frame(
    AU = "SILVA J",
    TI = "Editorial: Os desafios da pesquisa cientifica na America Latina em tempos de crise",
    SO = "Ciencia da Informacao",
    PY = 2021,
    DI = NA_character_,
    stringsAsFactors = FALSE
  )
  df1 <- as_bibliometrix(df1, dbsource = "scielo")

  df2 <- data.frame(
    AU = "GAMA G; SANTOS M",
    TI = "Editorial: Os desafios da pesquisa cientifica na America Latina em tempos de crise",
    SO = "Perspectivas em Ciencia da Informacao",
    PY = 2021,
    DI = NA_character_,
    stringsAsFactors = FALSE
  )
  df2 <- as_bibliometrix(df2, dbsource = "oasisbr")

  # Identical title but disjoint authors must not merge
  merged <- merge_bibliolatam(df1, df2, match_by = "title", similarity_threshold = 0.90)
  expect_equal(nrow(merged), 2L)
})

test_that("merge_bibliolatam allows merge when author has minor phonetic spelling variation", {
  # Same article with Sousa vs Souza spelling variation
  df1 <- data.frame(
    AU = "SOUSA J",
    TI = "Acesso aberto diamante e infraestruturas comunitarias na ciencia contemporanea",
    SO = "Encontros Bibli",
    PY = 2023,
    DI = NA_character_,
    stringsAsFactors = FALSE
  )
  df1 <- as_bibliometrix(df1, dbsource = "scielo")

  df2 <- data.frame(
    AU = "SOUZA J",
    TI = "Acesso aberto diamante e infraestruturas comunitárias na ciência contemporânea",
    SO = "Encontros Bibli",
    PY = 2023,
    DI = NA_character_,
    stringsAsFactors = FALSE
  )
  df2 <- as_bibliometrix(df2, dbsource = "oasisbr")

  merged <- merge_bibliolatam(df1, df2, match_by = "title", similarity_threshold = 0.90)
  expect_equal(nrow(merged), 1L)
})

test_that("merge_bibliolatam bloqueia fusao por titulo quando ha conflito explicito de DOIs distintos (Achado #1)", {
  # Article and erratum/comment with identical title/author/year but distinct DOIs
  df1 <- data.frame(
    AU = "SILVA J",
    TI = "Estudo sobre acesso aberto na America Latina: analise cienciometrica",
    SO = "Revista de Ciencia da Informacao",
    PY = 2023,
    DI = "10.1590/rci.v50i1.001",
    stringsAsFactors = FALSE
  )
  df1 <- as_bibliometrix(df1, dbsource = "scielo")

  df2 <- data.frame(
    AU = "SILVA J",
    TI = "Estudo sobre acesso aberto na America Latina: analise cienciometrica",
    SO = "Revista de Ciencia da Informacao",
    PY = 2023,
    DI = "10.1590/rci.v50i1.001.errata", # DOI diferente
    stringsAsFactors = FALSE
  )
  df2 <- as_bibliometrix(df2, dbsource = "oasisbr")

  merged <- merge_bibliolatam(df1, df2, match_by = c("doi", "title"), similarity_threshold = 0.85)
  expect_equal(nrow(merged), 2L)
  expect_equal(attr(merged, "merge_stats")$total_duplicates, 0L)
})

test_that("merge_bibliolatam bloqueia fusao por titulo entre THESIS e ARTICLE homonimos sem DOI compartilhado (Achado #3)", {
  # Homonymous thesis/dissertation vs published article (same author, no shared DOI)
  df_thesis <- data.frame(
    AU = "ALMEIDA R",
    TI = "Politicas publicas de ciencia aberta no Brasil: trajetorias e desafios",
    SO = "Universidade de Sao Paulo (USP)",
    PY = 2022,
    DT = "THESIS",
    DI = NA_character_,
    stringsAsFactors = FALSE
  )
  df_thesis <- as_bibliometrix(df_thesis, dbsource = "bdtd")

  df_article <- data.frame(
    AU = "ALMEIDA R",
    TI = "Politicas publicas de ciencia aberta no Brasil: trajetorias e desafios",
    SO = "Perspectivas em Ciencia da Informacao",
    PY = 2023,
    DT = "ARTICLE",
    DI = NA_character_,
    stringsAsFactors = FALSE
  )
  df_article <- as_bibliometrix(df_article, dbsource = "scielo")

  merged <- merge_bibliolatam(df_thesis, df_article, match_by = c("doi", "title"), similarity_threshold = 0.90)
  expect_equal(nrow(merged), 2L)
  expect_equal(attr(merged, "merge_stats")$total_duplicates, 0L)
})

test_that("merge_bibliolatam deduplica internamente um unico dataset (intra-fonte) (Achado #3)", {
  # Duplicate records within the same source (e.g., mirrored in Oasisbr)
  df_single <- data.frame(
    AU = c("SANTOS M", "SANTOS M", "OLIVEIRA P"),
    TI = c(
      "Acesso aberto e soberania de dados no Sul Global",
      "Acesso aberto e soberania de dados no Sul Global",
      "Outro estudo cienciometrico regional"
    ),
    SO = c("Repositorio USP", "Repositorio UNESP", "Revista Iberoamericana"),
    PY = c(2022, 2022, 2023),
    DI = c("10.1111/repo.001", "10.1111/repo.001", "10.1111/repo.002"),
    CR = c("REF A", NA_character_, "REF C"),
    AB = c(NA_character_, "Resumo detalhado no segundo repositorio", "Resumo C"),
    stringsAsFactors = FALSE
  )
  df_single <- as_bibliometrix(df_single, dbsource = "oasisbr")

  deduped <- merge_bibliolatam(df_single, match_by = c("doi", "title"))
  expect_equal(nrow(deduped), 2L)
  expect_equal(attr(deduped, "merge_stats")$total_duplicates, 1L)

  # Verify complementary fields were fused (CR from row 1, AB from row 2)
  merged_rec <- deduped[grepl("SANTOS M", deduped$AU), ]
  expect_equal(merged_rec$CR, "REF A")
  expect_equal(merged_rec$AB, "Resumo detalhado no segundo repositorio")
})

test_that("merge_bibliolatam resolve sobrenomes compostos hispanicos entre bases com/sem virgula (Achado #4)", {
  df1 <- data.frame(
    AU = "GARCIA MARQUEZ G",
    TI = "Cien anos de soledad cientifica en las publicaciones iberoamericanas",
    SO = "Revista Mexicana de Sociologia",
    PY = 2021,
    DI = NA_character_,
    stringsAsFactors = FALSE
  )
  df1 <- as_bibliometrix(df1, dbsource = "scielo")

  df2 <- data.frame(
    AU = "MARQUEZ G",
    TI = "Cien anos de soledad cientifica en las publicaciones iberoamericanas",
    SO = "Revista Mexicana de Sociologia",
    PY = 2021,
    DI = NA_character_,
    stringsAsFactors = FALSE
  )
  df2 <- as_bibliometrix(df2, dbsource = "redalyc")

  merged <- merge_bibliolatam(df1, df2, match_by = "title", similarity_threshold = 0.90)
  expect_equal(nrow(merged), 1L)
})


test_that("merge_bibliolatam respeita janela temporal de PY (+- 1 ano) e bloqueia titulos recorrentes distantes", {
  df_2022 <- as_bibliometrix(data.frame(
    AU = "OLIVEIRA M; COSTA P",
    TI = "Indicadores anuais de ciencia tecnologia e inovacao nas universidades federais",
    SO = "Avaliacao (Campinas)",
    PY = 2022,
    DI = NA_character_,
    stringsAsFactors = FALSE
  ), "scielo")

  # Ahead-of-print / indexing lag (+1 year): must merge
  df_2023 <- df_2022
  df_2023$PY <- 2023
  expect_equal(nrow(merge_bibliolatam(df_2022, df_2023, match_by = "title")), 1L)

  # Recurring report/article 4 years apart (2018 vs 2022): must not merge
  df_2018 <- df_2022
  df_2018$PY <- 2018
  expect_equal(nrow(merge_bibliolatam(df_2022, df_2018, match_by = "title")), 2L)
})

test_that("merge_bibliolatam eleva threshold adaptativamente para 0.95 quando falta autoria (AU = NA)", {
  # Similarity ~0.92 (< 0.95) with missing author: must block
  df1 <- as_bibliometrix(data.frame(
    AU = NA_character_,
    TI = "Avaliacao da producao cientifica em saude coletiva nas regioes norte",
    SO = "Cadernos de Saude Publica",
    PY = 2022,
    DI = NA_character_,
    stringsAsFactors = FALSE
  ), "scielo")

  df2_92 <- as_bibliometrix(data.frame(
    AU = "BARROS F",
    TI = "Avaliacao da producao cientifica em saude coletiva nos estados sul",
    SO = "Cadernos de Saude Publica",
    PY = 2022,
    DI = NA_character_,
    stringsAsFactors = FALSE
  ), "oasisbr")

  expect_equal(nrow(merge_bibliolatam(df1, df2_92, match_by = "title", similarity_threshold = 0.90)), 2L)

  # Similarity >= 0.97 (single typo) with missing author: must merge
  df2_98 <- df2_92
  df2_98$TI <- "Avaliacao da producao cientifica em saude coletiva nas regioes nortes"
  expect_equal(nrow(merge_bibliolatam(df1, df2_98, match_by = "title", similarity_threshold = 0.90)), 1L)
})

test_that("merge_bibliolatam ignora titulos genericos curtos (< 15 caracteres) sem DOI", {
  df1 <- as_bibliometrix(data.frame(
    AU = c("MENEGHINI R", "PACKER A"),
    TI = c("Editorial", "Apresentação"),
    SO = c("SciELO em Perspectiva", "Ciencia da Informacao"),
    PY = c(2021, 2021),
    DI = c(NA_character_, NA_character_),
    stringsAsFactors = FALSE
  ), "scielo")

  df2 <- as_bibliometrix(data.frame(
    AU = c("MENEGHINI R", "PACKER A"),
    TI = c("Editorial", "Apresentacao"),
    SO = c("Outro Fasciculo", "Outro Fasciculo"),
    PY = c(2021, 2021),
    DI = c(NA_character_, NA_character_),
    stringsAsFactors = FALSE
  ), "oasisbr")

  expect_equal(nrow(merge_bibliolatam(df1, df2, match_by = "title")), 4L)
})

test_that("merge_bibliolatam protege sufixos agnaticos brasileiros (FILHO/JUNIOR/NETO) e prefixos hispanicos (SAN/SANTA)", {
  # 1. Same author with differently formatted generational suffix must merge
  df_a1 <- as_bibliometrix(data.frame(
    AU = "MOREIRA FILHO, CARLOS ALBERTO",
    TI = "Determinantes sociais e epidemiologia clinica na atencao primaria",
    SO = "Revista de Saude Publica", PY = 2022, DI = NA_character_, stringsAsFactors = FALSE
  ), "scielo")
  df_a2 <- as_bibliometrix(data.frame(
    AU = "MOREIRA FILHO C",
    TI = "Determinantes sociais e epidemiologia clinica na atencao primaria",
    SO = "Revista de Saude Publica", PY = 2022, DI = NA_character_, stringsAsFactors = FALSE
  ), "oasisbr")
  expect_equal(nrow(merge_bibliolatam(df_a1, df_a2, match_by = "title")), 1L)

  # 2. Distinct authors sharing malformed FILHO or SAN/SANTA prefix must not collide
  df_b1 <- as_bibliometrix(data.frame(
    AU = c("FILHO, JOAO", "SAN MARTIN J", "SANTA CRUZ R"),
    TI = c(
      "Politicas publicas de financiamento da educacao basica e superior",
      "Reformas institucionales y educacion publica en America Latina",
      "Salud comunitaria y participacion ciudadana en zonas rurales"
    ),
    SO = "Revista A", PY = 2022, DI = NA_character_, stringsAsFactors = FALSE
  ), "scielo")

  df_b2 <- as_bibliometrix(data.frame(
    AU = c("OLIVEIRA FILHO M", "SAN ROMAN F", "SANTA MARIA T"),
    TI = df_b1$TI,
    SO = "Revista B", PY = 2022, DI = NA_character_, stringsAsFactors = FALSE
  ), "oasisbr")

  expect_equal(nrow(merge_bibliolatam(df_b1, df_b2, match_by = "title")), 6L)
})

test_that("merge_bibliolatam bloqueia series assimetricas e marcadores espanhois (Volumen/Seccion/Tomo com subtitulo)", {
  # Asymmetric part marker (base title vs Parte 2) must block
  df_base <- as_bibliometrix(data.frame(
    AU = "DELGADO E", TI = "Comunicacion cientifica y acceso abierto en Iberoamerica",
    SO = "El Profesional de la Informacion", PY = 2021, DI = NA_character_, stringsAsFactors = FALSE
  ), "scielo")
  df_p2 <- df_base
  df_p2$TI <- "Comunicacion cientifica y acceso abierto en Iberoamerica: Parte 2"
  expect_equal(nrow(merge_bibliolatam(df_base, df_p2, match_by = "title", similarity_threshold = 0.85)), 2L)

  # Spanish series markers followed by identical subtitle
  df_es1 <- as_bibliometrix(data.frame(
    AU = c("RUIZ PEREZ R", "LOPEZ COZAR E", "JIMENEZ CONTRERAS E"),
    TI = c(
      "Historia social de la salud publica en Mexico, Volumen I: analisis regional",
      "Evaluacion de revistas cientificas iberoamericanas, Sección 1: marco teorico",
      "Estudios sobre educacion superior autonoma, Tomo I: epoca contemporanea"
    ),
    SO = "Salud Publica de Mexico", PY = 2022, DI = NA_character_, stringsAsFactors = FALSE
  ), "scielo")
  df_es2 <- df_es1
  df_es2$TI <- c(
    "Historia social de la salud publica en Mexico, Volumen II: analisis regional",
    "Evaluacion de revistas cientificas iberoamericanas, Sección 2: marco teorico",
    "Estudios sobre educacion superior autonoma, Tomo II: epoca contemporanea"
  )
  expect_equal(nrow(merge_bibliolatam(df_es1, df_es2, match_by = "title", similarity_threshold = 0.85)), 6L)
})

test_that("normalize_title_str transliterates accents and typographic punctuation without NA across OSes", {
  raw <- c("Secci\u00f3n 1\u20132: \u201cEducaci\u00f3n\u00a0p\u00fablica\u201d", "Avalia\u00e7\u00e3o & Gest\u00e3o \u2014 Parte I", NA_character_)
  norm <- normalize_title_str(raw)
  expect_false(is.na(norm[1L]))
  expect_false(is.na(norm[2L]))
  expect_equal(norm[3L], "")
  expect_equal(norm[1L], "seccion 1 2 educacion publica")
  expect_equal(norm[2L], "avaliacao gestao parte i")
  expect_equal(extract_part_token(norm[1L]), "sec_1")
})

test_that("merge_bibliolatam aplica todos os guardrails no modo intra-fonte (df2 = NULL) e em cascata Reduce", {
  # Intra-source: 1 true title dup + 1 DT conflict + 1 DOI conflict + 1 Parte 1/2 series
  df_intra <- as_bibliometrix(data.frame(
    AU = c(
      "VARGAS L", "VARGAS L",
      "MENDES C", "MENDES C",
      "ROCHA D", "ROCHA D",
      "TORRES P", "TORRES P"
    ),
    TI = c(
      "Governanca de dados de pesquisa em universidades publicas brasileiras",
      "Governança de dados de pesquisa em universidades públicas brasileiras",
      "Arquitetura de repositorios digitais federados na ciencia aberta",
      "Arquitetura de repositorios digitais federados na ciencia aberta",
      "Impacto cienciometrico de periodicos diamante na saude coletiva",
      "Impacto cienciometrico de periodicos diamante na saude coletiva",
      "Diretrizes de curadoria digital em acervos cientificos: Parte 1",
      "Diretrizes de curadoria digital em acervos cientificos: Parte 2"
    ),
    SO = rep("Transinformacao", 8),
    PY = rep(2023, 8),
    DT = c("ARTICLE", "ARTICLE", "THESIS", "ARTICLE", "ARTICLE", "ARTICLE", "ARTICLE", "ARTICLE"),
    DI = c(NA, NA, NA, NA, "10.1590/r1", "10.1590/r1.errata", NA, NA),
    stringsAsFactors = FALSE
  ), "oasisbr")

  res_intra <- merge_bibliolatam(df_intra, match_by = c("doi", "title"), similarity_threshold = 0.90)
  # Only the first pair (VARGAS L) merges; the other 3 are blocked -> 7 rows
  expect_equal(nrow(res_intra), 7L)
  expect_equal(attr(res_intra, "merge_stats")$total_duplicates, 1L)

  # 3-source Reduce merge (SciELO + Oasisbr + Redalyc) preserving CR and DB provenance
  b1 <- as_bibliometrix(data.frame(
    AU = "GARCIA MARQUEZ G", TI = "Cienciometria regional y soberania cientifica en America Latina",
    SO = "Investigacion Bibliotecologica", PY = 2022, DI = NA_character_,
    CR = "REF_SCIELO_1", DE = "cienciometria", DB = "scielo", stringsAsFactors = FALSE
  ), "scielo")
  b2 <- as_bibliometrix(data.frame(
    AU = "MARQUEZ G", TI = "Cienciometria regional y soberania cientifica en America Latina",
    SO = "Investigacion Bibliotecologica", PY = 2022, DI = "10.22201/iibi.2022.01",
    CR = "REF_OASIS_2", DE = "acceso abierto", DB = "oasisbr", stringsAsFactors = FALSE
  ), "oasisbr")
  b3 <- as_bibliometrix(data.frame(
    AU = "GARCIA-MARQUEZ, G", TI = "Cienciometria regional y soberania cientifica en America Latina",
    SO = "Investigacion Bibliotecologica", PY = 2022, DI = "10.22201/iibi.2022.01",
    CR = "REF_REDALYC_3", DE = "america latina", DB = "redalyc", stringsAsFactors = FALSE
  ), "redalyc")

  cascaded <- Reduce(function(x, y) merge_bibliolatam(x, y, match_by = c("doi", "title")), list(b1, b2, b3))
  expect_equal(nrow(cascaded), 1L)
  expect_equal(cascaded$DB, "scielo+oasisbr+redalyc")
  expect_true(all(sapply(c("REF_SCIELO_1", "REF_OASIS_2", "REF_REDALYC_3"), grepl, cascaded$CR)))
  expect_equal(length(unique(cascaded$SR)), 1L)
})

test_that("merge_bibliolatam handles DOI separator variants safely while blocking digit-boundary shifts (Kara et al. 2025)", {
  # 1. Same article with '_' vs '-' DOI separator variant merges by title+author
  d1 <- as_bibliometrix(data.frame(
    AU = "ALMEIDA R; COSTA M",
    TI = "Epidemiologia social e acesso aberto na saude coletiva latino-americana",
    SO = "Revista de Saude Publica",
    PY = 2023,
    DI = "10.7189/jogh.12_05057",
    stringsAsFactors = FALSE
  ), "scielo")
  d2 <- d1
  d2$DI <- "10.7189/jogh.12-05057"
  res_var <- merge_bibliolatam(d1, d2, match_by = c("doi", "title"))
  expect_equal(nrow(res_var), 1L)
  expect_equal(attr(res_var, "merge_stats")$title_duplicates, 1L)

  # 2. Shifted digit boundary (vol 5 p 350 vs vol 53 p 50) must block
  p1 <- as_bibliometrix(data.frame(
    AU = "SILVA J",
    TI = "Estudo experimental sobre espalhamento de particulas em redes",
    SO = "Physical Review C",
    PY = 2022,
    DI = "10.1103/physrevc.5.350",
    stringsAsFactors = FALSE
  ), "scielo")
  p2 <- p1
  p2$DI <- "10.1103/physrevc.53.50"
  res_shift <- merge_bibliolatam(p1, p2, match_by = c("doi", "title"))
  expect_equal(nrow(res_shift), 2L)
})

test_that("merge_bibliolatam resolves translated non-DOI editions via structural SO+VL+BP+AU fallback safely", {
  # 1. Same article in PT (Oasisbr) and EN (SciELO) without DOI, matching SO/VL/BP/AU
  pt_ed <- as_bibliometrix(data.frame(
    AU = "FERREIRA L; SANTOS M",
    TI = "Determinantes sociais da saude mental na atencao primaria brasileira",
    SO = "Cadernos de Saude Publica",
    PY = 2022,
    VL = "38",
    BP = "15",
    DI = NA_character_,
    CR = "REF_PT_1",
    stringsAsFactors = FALSE
  ), "oasisbr")
  en_ed <- as_bibliometrix(data.frame(
    AU = "FERREIRA L; SANTOS M",
    TI = "Social determinants of mental health in Brazilian primary care",
    SO = "Cadernos de Saúde Pública",
    PY = 2022,
    VL = "38.0",
    BP = "15-29",
    DI = NA_character_,
    CR = "REF_EN_2",
    stringsAsFactors = FALSE
  ), "scielo")

  merged_tr <- merge_bibliolatam(pt_ed, en_ed, match_by = c("doi", "title"))
  expect_equal(nrow(merged_tr), 1L)
  expect_equal(attr(merged_tr, "merge_stats")$structural_duplicates, 1L)
  expect_true(grepl("REF_PT_1", merged_tr$CR) && grepl("REF_EN_2", merged_tr$CR))

  # 2. Different article in same journal/volume/year with different start page must not merge
  other_pg <- en_ed
  other_pg$BP <- "42"
  expect_equal(nrow(merge_bibliolatam(pt_ed, other_pg, match_by = c("doi", "title"))), 2L)

  # 3. Disjoint authors in same journal/volume/page must not merge
  other_au <- en_ed
  other_au$AU <- "ZIMMERMANN K"
  expect_equal(nrow(merge_bibliolatam(pt_ed, other_au, match_by = c("doi", "title"))), 2L)

  # 4. Distinct valid DOIs block structural fallback too
  diff_doi_1 <- pt_ed; diff_doi_1$DI <- "10.1590/csp.2022.001"
  diff_doi_2 <- en_ed; diff_doi_2$DI <- "10.1590/csp.2022.002"
  expect_equal(nrow(merge_bibliolatam(diff_doi_1, diff_doi_2, match_by = c("doi", "title"))), 2L)
})

test_that("merge_bibliolatam resolves bilingual concatenated OAI-PMH titles without DOI safely", {
  # 1. Monolingual PT title vs bilingual title joined with " / " (~2x length, no DOI)
  mono_pt <- as_bibliometrix(data.frame(
    AU = "ALMEIDA C; COSTA R",
    TI = "Determinantes sociais da saude mental na atencao primaria brasileira",
    SO = "Cadernos de Saude Publica",
    PY = 2023,
    DI = NA_character_,
    CR = "REF_SCIELO_1",
    stringsAsFactors = FALSE
  ), "scielo")
  biling_slash <- as_bibliometrix(data.frame(
    AU = "ALMEIDA C; COSTA R",
    TI = "Determinantes sociais da saude mental na atencao primaria brasileira / Social determinants of mental health in Brazilian primary care",
    SO = "Oasisbr Repository",
    PY = 2023,
    DI = NA_character_,
    CR = "REF_OASIS_2",
    stringsAsFactors = FALSE
  ), "oasisbr")

  m_slash <- merge_bibliolatam(mono_pt, biling_slash, match_by = c("doi", "title"))
  expect_equal(nrow(m_slash), 1L)
  expect_true(grepl("REF_SCIELO_1", m_slash$CR) && grepl("REF_OASIS_2", m_slash$CR))

  # 2. Monolingual EN title vs bilingual title joined with " = "
  mono_en <- as_bibliometrix(data.frame(
    AU = "ALMEIDA C; COSTA R",
    TI = "Social determinants of mental health in Brazilian primary care",
    SO = "Public Health Reports",
    PY = 2023,
    DI = NA_character_,
    stringsAsFactors = FALSE
  ), "scielo")
  biling_eq <- biling_slash
  biling_eq$TI <- "Determinantes sociais da saude mental na atencao primaria brasileira = Social determinants of mental health in Brazilian primary care"
  expect_equal(nrow(merge_bibliolatam(mono_en, biling_eq, match_by = c("doi", "title"))), 1L)

  # 3. Disjoint authors still block even with matching bilingual segment
  biling_diff_au <- biling_slash
  biling_diff_au$AU <- "ZIMMERMANN K"
  expect_equal(nrow(merge_bibliolatam(mono_pt, biling_diff_au, match_by = c("doi", "title"))), 2L)

  # 4. Intra-source deduplication also handles concatenated bilingual titles
  intra_df <- rbind(mono_pt, biling_slash)
  intra_dedup <- deduplicate_internal(intra_df, match_by = c("doi", "title"))
  expect_equal(nrow(intra_dedup), 1L)
})

test_that("merge_bibliolatam blocks PT<->ES cross-lingual cognate collisions without DOI", {
  # 1. Distinct PT vs ES cognate-topic articles with sibling Iberian surnames (no LA, no DOI)
  art_pt <- as_bibliometrix(data.frame(
    AU = "RODRIGUES M; GOMES A",
    TI = "Analise epidemiologica da vacinacao infantil na atencao primaria de saude",
    SO = "Revista Brasileira de Epidemiologia",
    PY = 2023,
    DI = NA_character_,
    LA = NA_character_,
    stringsAsFactors = FALSE
  ), "scielo")
  art_es <- as_bibliometrix(data.frame(
    AU = "RODRIGUEZ M; GOMEZ A",
    TI = "Analisis epidemiologico de la vacunacion infantil en la atencion primaria de salud",
    SO = "Revista Espanola de Salud Publica",
    PY = 2023,
    DI = NA_character_,
    LA = NA_character_,
    stringsAsFactors = FALSE
  ), "redalyc")
  expect_equal(nrow(merge_bibliolatam(art_pt, art_es, match_by = c("doi", "title"))), 2L)

  # 2. Same block when LA is explicitly "pt" vs "es"
  art_pt_la <- art_pt; art_pt_la$LA <- "pt"
  art_es_la <- art_es; art_es_la$LA <- "es"
  expect_equal(nrow(merge_bibliolatam(art_pt_la, art_es_la, match_by = c("doi", "title"))), 2L)

  # 3. Avoid false negative when normalized titles are identical (e.g., EN title with differing LA)
  en_1 <- as_bibliometrix(data.frame(
    AU = "SILVA J",
    TI = "Machine learning approaches for tropical forest monitoring",
    SO = "Journal A",
    PY = 2023,
    LA = "pt",
    stringsAsFactors = FALSE
  ), "oasisbr")
  en_2 <- en_1; en_2$LA <- "es"; en_2$DB <- "REDALYC"
  expect_equal(nrow(merge_bibliolatam(en_1, en_2, match_by = c("doi", "title"))), 1L)

  # 4. True duplicate in the same language (PT with vs without accents) still merges
  art_pt_acc <- art_pt
  art_pt_acc$TI <- "An\u00e1lise epidemiol\u00f3gica da vacina\u00e7\u00e3o infantil na aten\u00e7\u00e3o prim\u00e1ria de sa\u00fade"
  expect_equal(nrow(merge_bibliolatam(art_pt, art_pt_acc, match_by = c("doi", "title"))), 1L)
})
