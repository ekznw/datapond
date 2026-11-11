test_that("Windows subprocess environment leaves the R session alone", {
  inherited <- c(PATH = "rtools-path", TEXLIVE_PREFER_OWN = "0")
  env <- datapond:::document_tool_env("windows", inherited)
  expect_identical(env[["TEXLIVE_PREFER_OWN"]], "1")
  expect_identical(env[["PATH"]], "rtools-path")
  expect_null(datapond:::document_tool_env("unix", inherited))
})

test_that("Quarto selection overrides a different PATH XeLaTeX", {
  bin <- tempfile(); dir.create(bin)
  on.exit(unlink(bin, recursive = TRUE), add = TRUE)
  exe <- file.path(bin, if (.Platform$OS.type == "windows") "xelatex.exe" else "xelatex")
  file.create(exe)
  testthat::local_mocked_bindings(document_tool_run = function(command, args, ...) {
    expect_identical(command, "/test/quarto")
    list(status = 0L, stdout = paste("Checking LaTeX....................OK",
      "Using: TinyTex", paste0("Path: ", bin), "Version: 2026", sep = "\n"), stderr = "")
  }, .package = "datapond")
  tex <- datapond:::document_tex_environment(list(ok = TRUE, path = "/test/quarto"))
  expect_identical(tex$path, exe)
  expect_identical(tex$distribution, "TinyTeX")
})

test_that("missing tools still allow independent DOCX and HTML checks", {
  calls <- character()
  testthat::local_mocked_bindings(
    document_quarto_path = function() "/test/quarto",
    document_python_path = function() "/test/python",
    document_tool_probe = function(path, ...) list(ok = nzchar(path), path = path, detail = "Available"),
    document_tex_environment = function(quarto) list(path = "", distribution = "Unknown", log = "", version = ""),
    document_tools_render_check = function(quarto, distribution, kinds, ...) {
      calls <<- kinds
      setNames(lapply(kinds, function(x) list(ok = TRUE, detail = "Rendered", log = "")), kinds)
    }, .package = "datapond")
  report <- datapond::check_document_tools(quiet = TRUE)
  expect_identical(calls, c("docx", "html"))
  expect_false(report$ready)
  expect_true(all(report$checks$ready[8:9]))
  expect_false(any(report$checks$ready[6:7]))
  expect_match(paste(datapond:::document_tools_guidance(report), collapse = " "), "quarto install tinytex")
})

test_that("missing Quarto reports platform guidance without rendering", {
  testthat::local_mocked_bindings(document_quarto_path = function() "",
    document_tool_probe = function(path, ...) list(ok = FALSE, path = path, detail = "Not found"),
    document_tools_render_check = function(...) stop("Must not render"), .package = "datapond")
  report <- datapond::check_document_tools(quiet = TRUE)
  expect_false(report$ready)
  expect_match(paste(datapond:::document_tools_guidance(report), collapse = " "), "Install Quarto")
})

test_that("render formats are separate and PDFs use theme auto-install", {
  calls <- list()
  testthat::local_mocked_bindings(document_tool_run = function(command, args, wd, ...) {
    calls[[length(calls) + 1L]] <<- list(args = args, wd = wd)
    expect_false(any(grepl("latex-auto-install:false", args, fixed = TRUE)))
    expect_true("--no-execute" %in% args)
    format <- args[which(args == "--to") + 1L]
    if (format != "pdf") file.create(file.path(wd, paste0("data_dev.", format)))
    list(status = if (format == "pdf") 1L else 0L,
      stdout = if (format == "pdf") "LaTeX Error: File `xurl.sty' not found. tlmgr install failed" else "",
      stderr = "")
  }, .package = "datapond")
  result <- datapond:::document_tools_render_check("/test/quarto", "TinyTeX")
  expect_length(calls, 4L)
  expect_false(result$metadata$ok)
  expect_false(result$pdf$ok)
  expect_true(result$docx$ok)
  expect_true(result$html$ok)
  expect_match(result$metadata$detail, "xurl.sty", fixed = TRUE)
  expect_match(result$metadata$log, "tlmgr install failed", fixed = TRUE)
})

test_that("automatic package resolution is reported from Quarto output", {
  testthat::local_mocked_bindings(document_tool_run = function(command, args, wd, ...) {
    file.create(file.path(wd, "check.pdf"))
    list(status = 0L, stdout = "Installing LaTeX package xurl with tlmgr", stderr = "")
  }, .package = "datapond")
  result <- datapond:::document_tools_render_check("/test/quarto", kinds = "metadata")$metadata
  expect_true(result$installed)
  expect_match(result$detail, "installed by Quarto")
})

test_that("offline and MiKTeX failures have specific diagnosis", {
  f <- datapond:::document_pdf_diagnosis
  expect_match(f("LaTeX Error: File `xurl.sty' not found. Connection timed out", "TinyTeX"), "xurl.sty", fixed = TRUE)
  expect_match(f("LaTeX Error: File `xurl.sty' not found.", "MiKTeX"), "MiKTeX Console", fixed = TRUE)
  expect_match(f("repository unreachable", "TinyTeX"), "network or repository")
  expect_match(f("Permission denied", "TinyTeX"), "permissions")
  expect_match(f("fontspec error: font not found", "MiKTeX"), "Missing fonts")
  expect_match(f("Unexpected Pandoc error", "TinyTeX"), "Quarto rendering error")
})

test_that("existing dependencies do not trigger installers", {
  calls <- character()
  testthat::local_mocked_bindings(document_tool_run = function(command, args, wd, ...) {
    calls <<- c(calls, paste(args, collapse = " "))
    file.create(file.path(wd, "check.pdf"))
    list(status = 0L, stdout = "PDF rendered", stderr = "")
  }, .package = "datapond")
  result <- datapond:::document_tools_render_check("/test/quarto", kinds = "metadata")$metadata
  expect_true(result$ok)
  expect_false(result$installed)
  expect_false(any(grepl("tlmgr|install tinytex", calls)))
})

test_that("font check compiles with both required font names", {
  testthat::local_mocked_bindings(document_tool_run = function(command, args, wd, ...) {
    tex <- paste(readLines(file.path(wd, "fonts.tex")), collapse = "\n")
    expect_match(tex, "TeX Gyre Heros", fixed = TRUE)
    expect_match(tex, "TeX Gyre Cursor", fixed = TRUE)
    file.create(file.path(wd, "fonts.pdf"))
    list(status = 0L, stdout = "", stderr = "")
  }, .package = "datapond")
  expect_true(datapond:::document_font_check(list(ok = TRUE, path = "/test/xelatex"))$ok)
})

test_that("setup alias never installs software", {
  testthat::local_mocked_bindings(check_document_tools = function(...) list(ready = FALSE),
    document_tool_run = function(...) stop("Must not install"), .package = "datapond")
  expect_false(datapond::setup_document_tools(quiet = TRUE)$ready)
})

test_that("Configuration checks only on request", {
  local_trusted_access_fixture()
  calls <- 0L
  testthat::local_mocked_bindings(check_document_tools = function(...) {
    calls <<- calls + 1L
    checks <- data.frame(tool = "Quarto", ready = TRUE, detail = "1.9")
    list(ready = TRUE, verified = TRUE, fonts = list(ok = TRUE), checks = checks, logs = list(quarto = "OK"),
      quarto = list(ok = TRUE, path = "/test/quarto"), xelatex = list(ok = TRUE, path = "/test/xelatex"), python = list(ok = TRUE),
      tex = list(distribution = "TinyTeX"))
  }, .package = "datapond")
  shiny::testServer(datapond:::mod_document_tools_server, {
    session$flushReact()
    expect_identical(calls, 0L)
    session$setInputs(check = 1)
    expect_identical(calls, 1L)
    expect_match(output$status, "Document generation is ready", fixed = TRUE)
    expect_match(output$logs, "OK", fixed = TRUE)
  })
})

test_that("MiKTeX is identified from active XeLaTeX, despite other TeX on PATH", {
  testthat::local_mocked_bindings(
    document_quarto_path = function() "/test/quarto",
    document_python_path = function() "/test/python",
    document_tex_environment = function(quarto) list(path = "/miktex/xelatex", distribution = "TeX Live or other", log = "Quarto check", version = ""),
    document_tool_probe = function(path, ...) list(ok = TRUE, path = path,
      detail = if (identical(path, "/miktex/xelatex")) "MiKTeX XeTeX 4.0" else "Available"),
    document_font_check = function(...) list(ok = FALSE, detail = "Missing fonts", log = "fontspec error"),
    document_tools_render_check = function(quarto, distribution, kinds, ...) {
      expect_identical(distribution, "MiKTeX")
      setNames(lapply(kinds, function(x) list(ok = x %in% c("docx", "html"),
        detail = if (x %in% c("docx", "html")) "Rendered" else "Missing fonts",
        log = "fontspec error")), kinds)
    }, .package = "datapond")
  report <- datapond::check_document_tools(quiet = TRUE)
  expect_identical(report$tex$distribution, "MiKTeX")
  expect_true(all(report$checks$ready[8:9]))
  expect_match(paste(datapond:::document_tools_guidance(report), collapse = " "), "MiKTeX Console")
})

test_that("failed font compilation is separate from DOCX and HTML", {
  testthat::local_mocked_bindings(document_tool_run = function(command, args, wd, ...) {
    list(status = 1L, stdout = "! Missing font: TeX Gyre Cursor", stderr = "")
  }, .package = "datapond")
  result <- datapond:::document_font_check(list(ok = TRUE, path = "/test/xelatex"))
  expect_false(result$ok)
  expect_match(result$detail, "TeX Gyre Cursor", fixed = TRUE)
})

test_that("optional local Quarto integration renders all EKZNW outputs", {
  skip_if(Sys.getenv("DATAPOND_DOCUMENT_INTEGRATION") != "1")
  quarto <- datapond:::document_tool_probe(datapond:::document_quarto_path())
  skip_if_not(quarto$ok)
  tex <- datapond:::document_tex_environment(quarto)
  skip_if_not(identical(tex$distribution, "TinyTeX"))
  result <- datapond:::document_tools_render_check(quarto$path, tex$distribution)
  expect_true(all(vapply(result, `[[`, logical(1), "ok")))
})
