test_that("download_dialnet queries OpenAlex S4306401293 and reconstructs abstracts", {
  expect_error(download_dialnet(""), "string de busca nao vazia")
  expect_error(download_dialnet("x", limit = 0), "inteiro positivo")

  mock_json <- jsonlite::toJSON(list(
    meta = list(count = 1L),
    results = list(
      list(
        id = "https://openalex.org/W123",
        title = "Bibliometria en revistas iberoamericanas",
        display_name = "Bibliometria en revistas iberoamericanas",
        publication_year = 2023L,
        language = "es",
        type = "article",
        doi = "https://doi.org/10.3989/redc.2023.1",
        cited_by_count = 7L,
        primary_location = list(
          landing_page_url = "https://dialnet.unirioja.es/servlet/articulo?codigo=999",
          source = list(display_name = "Revista Espanola de Documentacion Cientifica", issn_l = "0210-0614")
        ),
        locations = list(),
        authorships = list(
          list(
            author = list(display_name = "Maria Garcia Perez"),
            institutions = list(list(display_name = "CSIC"))
          )
        ),
        abstract_inverted_index = list(
          "Analisis" = list(0L),
          "bibliometrico" = list(1L),
          "abierto." = list(2L)
        ),
        keywords = list(list(display_name = "Bibliometria"), list(display_name = "Acceso abierto")),
        biblio = list(volume = "46", issue = "2", first_page = "1", last_page = "15")
      )
    )
  ), auto_unbox = TRUE)

  captured_url <- NULL
  testthat::with_mocked_bindings(
    bl_http_get_text = function(url, ...) {
      captured_url <<- url
      mock_json
    },
    .package = "bibliolatam",
    {
      df <- download_dialnet("bibliometria", limit = 5L, years = c(2020, 2024), api_key = "test_key", progress = FALSE)
      expect_true(grepl("S4306401293", captured_url, fixed = TRUE))
      expect_true(grepl("publication_year:2020-2024", captured_url, fixed = TRUE))
      expect_true(grepl("api_key=test_key", captured_url, fixed = TRUE))

      expect_s3_class(df, "bibliometrixDB")
      expect_equal(attr(df, "dbsource"), "dialnet")
      expect_equal(nrow(df), 1L)
      expect_equal(df$AB[1L], "Analisis bibliometrico abierto.")
      expect_equal(df$TC[1L], 7)
      expect_equal(df$DI[1L], "10.3989/REDC.2023.1")
      expect_equal(df$LA[1L], "SPANISH")
    }
  )
})

test_that("read_dialnet parses RIS, BibTeX, and CSV files cleanly", {
  expect_error(read_dialnet("missing_dialnet.ris"), "Arquivo nao encontrado")

  tmp_ris <- tempfile(fileext = ".ris")
  writeLines(c(
    "TY  - JOUR",
    "TI  - Ciencia abierta en Espana",
    "AU  - Lopez, Ana",
    "AU  - Perez, Juan",
    "JO  - El Profesional de la Informacion",
    "PY  - 2022",
    "DO  - 10.3145/epi.2022.01",
    "KW  - Ciencia abierta",
    "KW  - Repositorios",
    "SP  - 10",
    "EP  - 25",
    "ER  - "
  ), tmp_ris)

  df_ris <- read_dialnet(tmp_ris)
  expect_s3_class(df_ris, "bibliometrixDB")
  expect_equal(attr(df_ris, "dbsource"), "dialnet")
  expect_equal(df_ris$BP[1L], "10")
  expect_equal(df_ris$EP[1L], "25")
  expect_true(grepl("LOPEZ A", df_ris$AU[1L]))
  unlink(tmp_ris)

  tmp_bib <- tempfile(fileext = ".bib")
  writeLines(c(
    "@article{test2023,",
    "  author = {Gomez, Carlos and Ruiz, Elena},",
    "  title = {Analisis de redes cientificas},",
    "  journal = {Ibersid},",
    "  year = {2023},",
    "  pages = {45--60},",
    "  doi = {10.5555/ibersid.2023}",
    "}"
  ), tmp_bib)
  df_bib <- read_dialnet(tmp_bib)
  expect_equal(nrow(df_bib), 1L)
  expect_equal(df_bib$BP[1L], "45")
  expect_equal(df_bib$EP[1L], "60")
  unlink(tmp_bib)
})

test_that("download_teseo and read_teseo handle Spanish doctoral dissertations accurately", {
  expect_error(download_teseo(""), "string de busca nao vazia")

  mock_teseo_json <- jsonlite::toJSON(list(
    meta = list(count = 1L),
    results = list(
      list(
        id = "https://openalex.org/W987",
        title = "Inteligencia artificial en bibliotecas universitarias",
        publication_year = 2024L,
        language = "es",
        type = "dissertation",
        doi = NULL,
        cited_by_count = 0L,
        primary_location = list(landing_page_url = "https://hdl.handle.net/10481/999", source = NULL),
        locations = list(),
        authorships = list(
          list(
            author = list(display_name = "Lucia Fernandez"),
            institutions = list(list(display_name = "Universidad de Granada"))
          )
        ),
        abstract_inverted_index = list("Tesis" = list(0L), "doctoral." = list(1L)),
        keywords = list(list(display_name = "Bibliotecas"))
      )
    )
  ), auto_unbox = TRUE)

  captured_url <- NULL
  testthat::with_mocked_bindings(
    bl_http_get_text = function(url, ...) {
      captured_url <<- url
      mock_teseo_json
    },
    .package = "bibliolatam",
    {
      df <- download_teseo("bibliotecas", limit = 3L, progress = FALSE)
      expect_true(grepl("type:dissertation", captured_url, fixed = TRUE))
      expect_true(grepl("country_code:ES", captured_url, fixed = TRUE))
      expect_s3_class(df, "bibliometrixDB")
      expect_equal(attr(df, "dbsource"), "teseo")
      expect_equal(attr(df, "backend"), "openalex_es_dissertations")
      expect_equal(df$DT[1L], "THESIS")
      expect_equal(df$SO[1L], "UNIVERSIDAD DE GRANADA")
    }
  )

  # read_teseo CSV
  tmp_csv <- tempfile(fileext = ".csv")
  writeLines(c(
    "Titulo,Autor,Director,Universidad,Ano,Descriptores,Resumen",
    "\"Estudio doctoral sobre datos\",\"Morales, Laura\",\"Navarro, Pedro\",\"Universidad Complutense\",2023,\"Datos abiertos; Espana\",\"Resumen completo.\""
  ), tmp_csv)
  df_csv <- read_teseo(tmp_csv)
  expect_s3_class(df_csv, "bibliometrixDB")
  expect_equal(attr(df_csv, "dbsource"), "teseo")
  expect_equal(df_csv$DT[1L], "THESIS")
  expect_equal(df_csv$RP[1L], "NAVARRO P")
  unlink(tmp_csv)

  # read_teseo HTML
  tmp_html <- tempfile(fileext = ".html")
  writeLines(c(
    "<html><body><dl>",
    "<dt>Titulo:</dt><dd>Analisis semantico en humanidades</dd>",
    "<dt>Autor:</dt><dd>Torres, Miguel</dd>",
    "<dt>Director:</dt><dd>Sanchez, Isabel</dd>",
    "<dt>Universidad:</dt><dd>Universidad de Salamanca</dd>",
    "<dt>Fecha de lectura:</dt><dd>15/06/2022</dd>",
    "<dt>Descriptores UNESCO:</dt><dd>Linguistica; Humanidades</dd>",
    "<dt>Resumen:</dt><dd>Texto del resumen.</dd>",
    "</dl></body></html>"
  ), tmp_html)
  df_html <- read_teseo(tmp_html)
  expect_equal(nrow(df_html), 1L)
  expect_equal(df_html$PY[1L], 2022)
  expect_equal(df_html$RP[1L], "SANCHEZ I")
  expect_equal(df_html$DT[1L], "THESIS")
  unlink(tmp_html)
})
