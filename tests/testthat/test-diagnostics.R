test_that("diagnostics isolates cache under TESTTHAT and redacts sensitive API keys", {
  old_opt <- getOption("bibliolatam.diag_dir")
  old_last <- .bl_diag_env$last_run
  on.exit({
    options(bibliolatam.diag_dir = old_opt)
    .bl_diag_env$last_run <- old_last
  }, add = TRUE)

  options(bibliolatam.diag_dir = NULL)
  diag_dir <- bl_diag_dir()
  if (!interactive()) {
    expect_true(grepl(basename(tempdir()), diag_dir, fixed = TRUE))
  }
  expect_identical(formals(bibliolatam_last_run)$copy, FALSE)

  td <- tempfile("bl_diag_test_")
  options(bibliolatam.diag_dir = td)

  run <- bl_diag_start(
    query = "saude publica",
    sources = c("scielo", "dialnet"),
    params = list(
      openalex_api_key = "secret123",
      crossref_token = "tok456",
      timeout = 30
    )
  )
  expect_equal(run$params$openalex_api_key, "***REDACTED***")
  expect_equal(run$params$crossref_token, "***REDACTED***")
  expect_equal(run$params$timeout, 30)

  bl_diag_event("fetch", "Consultando SciELO", source = "scielo", status = "info")
  bl_diag_event("fetch", "Timeout simulado", source = "dialnet", status = "error")
  bl_diag_finish(status = "partial", total_records = 12L)

  expect_true(file.exists(file.path(td, "last_run.rds")))
  expect_true(file.exists(file.path(td, "last_run.log")))

  res <- bibliolatam_last_run(copy = FALSE, print = FALSE)
  expect_true(is.list(res))
  expect_false(res$copied)
  expect_true(grepl("PARTIAL", res$issue_markdown, fixed = TRUE))
  expect_true(grepl("DIALNET", res$issue_markdown, fixed = TRUE))
  expect_true(grepl("Timeout simulado", res$issue_markdown, fixed = TRUE))
  expect_false(grepl("secret123", res$issue_markdown, fixed = TRUE))
  expect_false(grepl("tok456", res$issue_markdown, fixed = TRUE))
  expect_true(grepl("***REDACTED***", res$issue_markdown, fixed = TRUE))

  log_txt <- paste(readLines(res$log_file, warn = FALSE), collapse = "\n")
  expect_false(grepl("secret123", log_txt, fixed = TRUE))
  expect_false(grepl("tok456", log_txt, fixed = TRUE))

  unlink(td, recursive = TRUE)
})
