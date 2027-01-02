test_that("as_bibliometrix rejects invalid inputs", {
  expect_error(as_bibliometrix("nao sou df"), "precisa ser um data.frame")
  expect_error(as_bibliometrix(data.frame()), "df esta vazio")
  expect_error(
    as_bibliometrix(data.frame(TI = "Artigo 1", PY = 2024)),
    "Faltam colunas essenciais"
  )
})

test_that("as_bibliometrix converts records and builds clean multi-row SR", {
  raw_df <- data.frame(
    AU = c("SILVA, J; SANTOS, M", "GAMA, G"),
    TI = c("Estudo Bibliometrico", "Ciencia Aberta"),
    SO = c("Revista XPTO", "Revista ABC"),
    PY = c("2023", "2024"),
    stringsAsFactors = FALSE
  )

  res <- as_bibliometrix(raw_df, dbsource = "spell")

  expect_s3_class(res, "bibliometrixDB")
  expect_equal(attr(res, "dbsource"), "spell")
  expect_type(res$PY, "double")
  expect_type(res$TC, "double")
  expect_equal(res$TC, c(0, 0))
  expect_true("CR" %in% names(res))
  expect_true(is.na(res$CR[1]))
  expect_equal(res$DB[1], "spell")
  expect_true(all(c("SR", "SR_FULL", "JI", "J9") %in% names(res)))
  expect_true(!is.na(res$SR[1]) && nzchar(res$SR[1]))
  expect_equal(res$SR[1], "SILVA, J, 2023, REVISTA XPTO")
  expect_equal(res$SR[2], "GAMA, G, 2024, REVISTA ABC")
})

test_that("as_bibliometrix keeps columns consistent for rbind across connectors", {
  d_no_c1 <- as_bibliometrix(data.frame(
    AU = c("SILVA, J", "GAMA, G"),
    TI = c("Study 1", "Study 2"),
    SO = c("Journal A", "Journal B"),
    PY = c(2023, 2024),
    stringsAsFactors = FALSE
  ), dbsource = "bdtd")

  d_blank_c1 <- as_bibliometrix(data.frame(
    AU = c("LIMA, P", "SOUZA, A"),
    TI = c("Study 3", "Study 4"),
    SO = c("Journal C", "Journal D"),
    PY = c(2022, 2023),
    C1 = c("", "   "),
    stringsAsFactors = FALSE
  ), dbsource = "scielo")

  d_with_c1 <- as_bibliometrix(data.frame(
    AU = "SANTOS, M",
    TI = "Study 5",
    SO = "Journal E",
    PY = 2024,
    C1 = "Univ Sao Paulo, Brazil",
    VL = "12",
    IS = "3",
    BP = "45",
    EP = "60",
    PU = "Editora X",
    stringsAsFactors = FALSE
  ), dbsource = "scielo")

  expected_cols <- c("AU_UN", "AU1_UN", "AU_CO", "AU1_CO", "VL", "IS", "BP", "EP", "PU")
  expect_true(all(expected_cols %in% names(d_no_c1)))
  expect_true(all(expected_cols %in% names(d_blank_c1)))
  expect_true(all(expected_cols %in% names(d_with_c1)))
  expect_identical(names(d_no_c1), names(d_blank_c1))
  expect_identical(names(d_no_c1), names(d_with_c1))
  expect_true(all(is.na(d_blank_c1$C1)))
  expect_true(all(is.na(d_no_c1$AU_UN)))
  expect_equal(d_with_c1$AU1_CO, "BRAZIL")

  combined <- rbind(d_no_c1, d_blank_c1, d_with_c1)
  expect_equal(nrow(combined), 5L)
})

test_that("as_bibliometrix clears punctuation-only C1 when no AU_UN can be extracted", {
  d_punct <- as_bibliometrix(data.frame(
    AU = "SILVA, J",
    TI = "Study",
    SO = "Journal",
    PY = 2023,
    C1 = "; , ;",
    stringsAsFactors = FALSE
  ), dbsource = "scielo")

  expect_true(is.na(d_punct$C1[1]))
  expect_true(is.na(d_punct$AU_UN[1]))
})

test_that("as_bibliometrix preserves existing TC and CR", {
  raw_df <- data.frame(
    AU = "ALMEIDA R",
    TI = "Impacto da Ciencia",
    SO = "Revista Cientifica",
    PY = 2021,
    TC = 15,
    CR = "REF 1; REF 2",
    DI = "10.1590/test",
    stringsAsFactors = FALSE
  )

  res <- as_bibliometrix(raw_df, dbsource = "scielo")
  expect_equal(res$TC, 15)
  expect_equal(res$CR, "REF 1; REF 2")
  expect_equal(res$DI, "10.1590/test")
})

test_that("as_bibliometrix handles factors and missing years", {
  raw_df <- data.frame(
    AU = factor("COSTA L"),
    TI = factor("Titulo em Fator"),
    SO = factor("Revista Fator"),
    PY = factor("s.d.")
  )

  res <- as_bibliometrix(raw_df, dbsource = "oasisbr")
  expect_s3_class(res, "bibliometrixDB")
  expect_type(res$TI, "character")
  expect_type(res$AU, "character")
  expect_true(is.na(res$PY[1]))
})

test_that("as_bibliometrix is idempotent on bibliometrixDB objects", {
  raw_df <- data.frame(
    AU = "SILVA J",
    TI = "Artigo Idempotente",
    SO = "Revista",
    PY = 2022,
    stringsAsFactors = FALSE
  )
  res1 <- as_bibliometrix(raw_df, dbsource = "scielo")
  res2 <- as_bibliometrix(res1, dbsource = "scielo")
  expect_s3_class(res2, "bibliometrixDB")
  expect_equal(nrow(res1), nrow(res2))
  expect_identical(names(res1), names(res2))
})
