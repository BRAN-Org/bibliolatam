test_that("read_spell rejeita arquivo invalido", {
  expect_error(read_spell("arquivo_fantasma.csv"), "Arquivo nao encontrado")
  expect_error(read_spell(123), "Arquivo nao encontrado")
})

test_that("read_spell le fixture da anpad e normaliza colunas", {
  sample_file <- testthat::test_path("../../inst/extdata/spell_sample.csv")
  
  # se rodar via R CMD check, pega direto do pacote instalado
  if (!file.exists(sample_file)) {
    sample_file <- system.file("extdata", "spell_sample.csv", package = "bibliolatam")
  }
  
  expect_true(file.exists(sample_file))

  # testa conversao automatica ativada
  M <- read_spell(sample_file, convert = TRUE)

  expect_s3_class(M, "bibliometrixDB")
  expect_equal(attr(M, "dbsource"), "spell")
  expect_equal(nrow(M), 5L)
  expect_type(M$PY, "double")
  expect_equal(M$PY[1], 2022)
  expect_equal(M$DT[1], "ARTICLE")

  # testa normalizacao de autoria estilo wos
  expect_equal(M$AU[1], "SILVA CA; FERREIRA MC")
  expect_equal(M$AU[2], "GAMA G; OLIVEIRA LH")

  # testa limpeza de doi
  expect_true(!grepl("^https?://", M$DI[1]))
  expect_equal(M$DI[1], "10.1590/1982-7849rac2022210045")

  # testa com convert = FALSE
  df_raw <- read_spell(sample_file, convert = FALSE)
  expect_false("bibliometrixDB" %in% class(df_raw))
  expect_true(is.data.frame(df_raw))
})

test_that("read_spell handles UTF-8 BOM, page ranges, extra fields, RIS, BibTeX, and multi-file", {
  # UTF-8 BOM CSV with ISSN, language, affiliation, and page range
  tmp_bom <- tempfile(fileext = ".csv")
  bom_csv <- paste0(
    "\ufeff",
    "Titulo;Autores;Periodico;Ano;Paginas;ISSN;Idioma;Afiliacao;Tipo;DOI\n",
    "\"Gestao Publica Inovadora\";\"Silva, Maria\";\"Revista RAP\";2023;\"10-28\";\"1982-3134\";\"pt\";\"FGV\";\"Caso de Ensino\";\"https://doi.org/10.1590/rap2023\"\n"
  )
  writeBin(charToRaw(enc2utf8(bom_csv)), tmp_bom)

  df_bom <- read_spell(tmp_bom, convert = TRUE, normalize_authors = FALSE)
  expect_equal(nrow(df_bom), 1L)
  expect_equal(df_bom$BP[1L], "10")
  expect_equal(df_bom$EP[1L], "28")
  expect_equal(df_bom$SN[1L], "1982-3134")
  expect_equal(df_bom$LA[1L], "PORTUGUESE")
  expect_equal(df_bom$C1[1L], "FGV")
  expect_equal(df_bom$DT[1L], "CASE_STUDY")
  expect_equal(df_bom$AU[1L], "Silva, Maria")
  unlink(tmp_bom)

  # RIS + multi-file read
  tmp_ris <- tempfile(fileext = ".ris")
  writeLines(c(
    "TY  - JOUR",
    "TI  - Contabilidade Gerencial Moderna",
    "AU  - Costa, Joao",
    "JO  - RCO",
    "PY  - 2024",
    "ER  - "
  ), tmp_ris)

  tmp_bib <- tempfile(fileext = ".bib")
  writeLines(c(
    "@article{spell2024,",
    "  author = {Mendes, Ana},",
    "  title = {Turismo Sustentavel},",
    "  journal = {RBTur},",
    "  year = {2024}",
    "}"
  ), tmp_bib)

  df_multi <- read_spell(c(tmp_ris, tmp_bib))
  expect_s3_class(df_multi, "bibliometrixDB")
  expect_equal(nrow(df_multi), 2L)
  unlink(c(tmp_ris, tmp_bib))
})

test_that("download_spell queries Crossref with SPELL ISSNs cleanly", {
  expect_error(download_spell(""), "string de busca nao vazia")
  expect_error(download_spell("a", limit = 0), "inteiro positivo")

  mock_cr <- jsonlite::toJSON(list(
    status = "ok",
    message = list(
      items = list(
        list(
          title = list("Governanca em Administracao Publica"),
          author = list(list(family = "Silva", given = "Joao")),
          `container-title` = list("Revista de Administracao Contemporanea"),
          issued = list(`date-parts` = list(list(2023L))),
          DOI = "10.1590/1982-7849rac2023001",
          type = "journal-article",
          language = "pt",
          score = 42.5
        )
      )
    )
  ), auto_unbox = TRUE)

  captured_urls <- NULL
  testthat::with_mocked_bindings(
    bl_http_get_batch = function(urls, ...) {
      captured_urls <<- urls
      list(mock_cr)
    },
    .package = "bibliolatam",
    {
      df <- download_spell("governanca", limit = 5L, years = c(2020, 2024), issns = c("1982-7849", "0034-7590"), progress = FALSE)
      expect_true(grepl("issn:1982-7849", captured_urls[1L], fixed = TRUE))
      expect_true(grepl("from-pub-date:2020,until-pub-date:2024", captured_urls[1L], fixed = TRUE))
      expect_s3_class(df, "bibliometrixDB")
      expect_equal(attr(df, "dbsource"), "spell")
      expect_equal(nrow(df), 1L)
    }
  )
})
