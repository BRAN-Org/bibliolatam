# ==============================================================================
# Offline Recorded API Contract Tests + Opt-In Live Upstream Schema Monitor
# ==============================================================================

read_contract_fixture <- function(name) {
  path <- testthat::test_path("fixtures", "contracts", name)
  stopifnot(file.exists(path))
  paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

expect_bibliolatam_contract <- function(df, expected_db, min_rows = 1L) {
  expect_s3_class(df, "bibliometrixDB")
  expect_gte(nrow(df), min_rows)
  required_tags <- c("AU", "TI", "SO", "PY", "DI", "AB", "LA", "DT", "TC", "RP", "DB", "SR")
  expect_true(
    all(required_tags %in% names(df)),
    info = paste("Missing canonical tags:", paste(setdiff(required_tags, names(df)), collapse = ", "))
  )
  expect_true(all(!is.na(df$TI) & nzchar(trimws(as.character(df$TI)))))
  expect_true(is.numeric(df$PY))
  expect_true(is.numeric(df$TC))
  expect_true(all(toupper(df$DB) == toupper(expected_db)))
}

test_that("offline API contract: Crossref/SciELO fixture parses into canonical bibliometrixDB", {
  payload <- read_contract_fixture("crossref_scielo_sample.json")
  local_mocked_bindings(
    bl_http_get_text = function(...) payload,
    .package = "bibliolatam"
  )
  df <- download_scielo_search("saude", limit = 2L, progress = FALSE)
  expect_bibliolatam_contract(df, expected_db = "SCIELO", min_rows = 1L)
})

test_that("offline API contract: Crossref/SPELL fixture parses into canonical bibliometrixDB", {
  payload <- read_contract_fixture("crossref_spell_sample.json")
  local_mocked_bindings(
    bl_http_get_text = function(...) payload,
    bl_http_get_batch = function(urls, ...) rep(list(payload), length(urls)),
    .package = "bibliolatam"
  )
  df <- download_spell("gestao", limit = 2L, issns = "1982-7849", progress = FALSE)
  expect_bibliolatam_contract(df, expected_db = "SPELL", min_rows = 1L)
})

test_that("offline API contract: OpenAlex/Dialnet fixture parses into canonical bibliometrixDB", {
  payload <- read_contract_fixture("openalex_dialnet_sample.json")
  local_mocked_bindings(
    bl_http_get_text = function(...) payload,
    .package = "bibliolatam"
  )
  df <- download_dialnet("educacion", limit = 2L, progress = FALSE)
  expect_bibliolatam_contract(df, expected_db = "DIALNET", min_rows = 1L)
})

test_that("offline API contract: OpenAlex/TESEO fixture parses into canonical bibliometrixDB", {
  payload <- read_contract_fixture("openalex_teseo_sample.json")
  local_mocked_bindings(
    bl_http_get_text = function(...) payload,
    .package = "bibliolatam"
  )
  df <- download_teseo("educacion", limit = 2L, progress = FALSE)
  expect_bibliolatam_contract(df, expected_db = "TESEO", min_rows = 1L)
})

test_that("offline API contract: VuFind/BDTD fixture parses into canonical bibliometrixDB", {
  payload <- read_contract_fixture("vufind_bdtd_sample.json")
  local_mocked_bindings(
    bl_http_get_text = function(...) payload,
    .package = "bibliolatam"
  )
  df <- download_bdtd("ciencia", limit = 2L, progress = FALSE)
  expect_bibliolatam_contract(df, expected_db = "BDTD", min_rows = 1L)
})

test_that("offline API contract: VuFind/Oasisbr fixture parses into canonical bibliometrixDB", {
  payload <- read_contract_fixture("vufind_oasisbr_sample.json")
  local_mocked_bindings(
    bl_http_get_text = function(...) payload,
    .package = "bibliolatam"
  )
  df <- download_oasisbr("ciencia", limit = 2L, progress = FALSE)
  expect_bibliolatam_contract(df, expected_db = "OASISBR", min_rows = 1L)
})

test_that("offline API contract: VuFind/LA Referencia fixture parses into canonical bibliometrixDB", {
  payload <- read_contract_fixture("vufind_lareferencia_sample.json")
  local_mocked_bindings(
    bl_http_get_text = function(...) payload,
    .package = "bibliolatam"
  )
  df <- download_lareferencia("salud", limit = 2L, progress = FALSE)
  expect_bibliolatam_contract(df, expected_db = "LAREFERENCIA", min_rows = 1L)
})

test_that("live upstream API contracts and OpenAlex Dialnet source ID remain valid", {
  skip_on_cran()
  skip_if(!identical(Sys.getenv("BL_RUN_LIVE_CONTRACTS"), "true"))

  # Validate canonical OpenAlex source ID registered for Dialnet
  dialnet_cfg <- bibliolatam:::bl_get_source_config("dialnet")
  src_url <- paste0("https://api.openalex.org/sources/", dialnet_cfg$openalex_source_id)
  src_raw <- bibliolatam:::bl_http_get_text(src_url, timeout = 25, retries = 2L)
  src_obj <- jsonlite::fromJSON(src_raw, simplifyVector = FALSE)
  expect_true(grepl("Dialnet", src_obj$display_name, ignore.case = TRUE))
  expect_gt(as.numeric(src_obj$works_count), 50000)

  # Run lightweight 1-record live probes across all 7 online connectors
  expect_bibliolatam_contract(download_scielo_search("saude", limit = 1L, timeout = 25, progress = FALSE), "SCIELO", 1L)
  expect_bibliolatam_contract(download_spell("management", limit = 1L, issns = "1982-7849", timeout = 25, progress = FALSE), "SPELL", 1L)
  expect_bibliolatam_contract(download_dialnet("educacion", limit = 1L, timeout = 25, progress = FALSE), "DIALNET", 1L)
  expect_bibliolatam_contract(download_teseo("educacion", limit = 1L, timeout = 25, progress = FALSE), "TESEO", 1L)
  expect_bibliolatam_contract(download_bdtd("ciencia", limit = 1L, timeout = 25, progress = FALSE), "BDTD", 1L)
  expect_bibliolatam_contract(download_oasisbr("ciencia", limit = 1L, timeout = 25, progress = FALSE), "OASISBR", 1L)
  expect_bibliolatam_contract(download_lareferencia("salud", limit = 1L, timeout = 25, progress = FALSE), "LAREFERENCIA", 1L)
})
