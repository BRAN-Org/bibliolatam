test_that("run_app constructs a valid unified 4-workspace shiny.appobj across configurations", {
  skip_if_not_installed("shiny")

  # Default English
  app_en <- run_app(launch.browser = FALSE)
  expect_s3_class(app_en, "shiny.appobj")
  expect_true(is.list(app_en))
  expect_true("httpHandler" %in% names(app_en) || "server" %in% names(app_en) || "ui" %in% names(app_en))

  # Portuguese default
  app_pt <- run_app(default_lang = "pt", launch.browser = FALSE)
  expect_s3_class(app_pt, "shiny.appobj")

  # Spanish default
  app_es <- run_app(default_lang = "es", launch.browser = FALSE)
  expect_s3_class(app_es, "shiny.appobj")

  # Custom host and port options
  app_custom <- run_app(port = 8888, host = "0.0.0.0", launch.browser = FALSE)
  expect_s3_class(app_custom, "shiny.appobj")

  # Invalid language rejection
  expect_error(run_app(default_lang = "fr", launch.browser = FALSE))

  # Verify unified 4-workspace controls (Search Studio, Import & Merge Hub, Settings, About)
  req_env <- list(REQUEST_METHOD = "GET", PATH_INFO = "/", HTTP_HOST = "127.0.0.1", QUERY_STRING = "")
  resp_pt <- app_pt$httpHandler(req_env)
  expect_true(grepl("omniQuery", resp_pt$content, fixed = TRUE))
  expect_true(grepl("omniExcludeTerms", resp_pt$content, fixed = TRUE))
  expect_true(grepl("omniExpandLang", resp_pt$content, fixed = TRUE))
  expect_true(grepl("dialnet", resp_pt$content, fixed = TRUE))
  expect_true(grepl("teseo", resp_pt$content, fixed = TRUE))
  expect_true(grepl("spell", resp_pt$content, fixed = TRUE))
  expect_true(grepl("hubFiles", resp_pt$content, fixed = TRUE))
  expect_true(grepl("settingsCrossrefMailto", resp_pt$content, fixed = TRUE))

  # Externalized CSS assets via htmlDependency & zero Google Fonts CDN
  expect_false(grepl("fonts.googleapis", resp_pt$content, fixed = TRUE))
  expect_true(grepl("css/tokens.css", resp_pt$content, fixed = TRUE))
  expect_true(grepl("css/base.css", resp_pt$content, fixed = TRUE))
  expect_true(grepl("css/sidebar.css", resp_pt$content, fixed = TRUE))
  expect_true(grepl("css/inspector.css", resp_pt$content, fixed = TRUE))
  expect_true(grepl("css/modals.css", resp_pt$content, fixed = TRUE))
  expect_true(grepl("css/components.css", resp_pt$content, fixed = TRUE))
  expect_true(grepl("js/shell.js", resp_pt$content, fixed = TRUE))
  expect_true(grepl("js/workbench.js", resp_pt$content, fixed = TRUE))
  css_files <- c("tokens.css", "base.css", "layout.css", "sidebar.css", "inspector.css", "modals.css", "components.css", "grid.css")
  for (cf in css_files) {
    p <- system.file("app", "www", "css", cf, package = "bibliolatam")
    expect_true(nzchar(p) && file.exists(p), info = paste("Missing CSS asset:", cf))
  }
  base_css <- paste(readLines(system.file("app", "www", "css", "base.css", package = "bibliolatam"), warn = FALSE), collapse = "\n")
  shell_js <- paste(readLines(system.file("app", "www", "js", "shell.js", package = "bibliolatam"), warn = FALSE), collapse = "\n")

  # Root rem zoom contract (A- / A / A+ stepper)
  expect_true(grepl("calc(14px * var(--dw-zoom, 1)) !important", base_css, fixed = TRUE))
  expect_false(grepl("html, body", base_css, fixed = TRUE))
  expect_true(grepl("dwFontDec", resp_pt$content, fixed = TRUE))
  expect_true(grepl("dwFontReset", resp_pt$content, fixed = TRUE))
  expect_true(grepl("dwFontInc", resp_pt$content, fixed = TRUE))
  expect_true(grepl("window._dwZoom", shell_js, fixed = TRUE))
  expect_false(grepl("font-size:\\s*[0-9.]+px", as.character(omnisearchUI()), perl = TRUE))

  # Simplified topbar shows only Omnisearch (without the 4 numbered workflow tabs)
  expect_true(grepl(">Omnisearch<", resp_pt$content, fixed = TRUE))
  expect_false(grepl('data-i18n="dw_step_2"', resp_pt$content, fixed = TRUE))
  expect_false(grepl('data-i18n="dw_step_3"', resp_pt$content, fixed = TRUE))
  expect_false(grepl('data-i18n="dw_step_4"', resp_pt$content, fixed = TRUE))
})
