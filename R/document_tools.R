# Only Quarto's PDF renderer may install missing TeX packages. Installing Quarto
# or TinyTeX remains a manual task for the user or IT.
document_tool_env <- function(os_type = .Platform$OS.type, inherited = Sys.getenv()) {
  if (!identical(os_type, "windows")) return(NULL)
  inherited["TEXLIVE_PREFER_OWN"] <- "1"
  inherited
}

document_tool_run <- function(command, args, wd = NULL, timeout = 180000, echo = FALSE) {
  tryCatch(processx::run(command, args, wd = wd, timeout = timeout,
    error_on_status = FALSE, echo = echo, env = document_tool_env()), error = function(e)
      list(status = 1L, stdout = "", stderr = conditionMessage(e)))
}

document_quarto_path <- function() {
  configured <- Sys.getenv("DATAPOND_QUARTO", Sys.getenv("QUARTO_PATH", ""))
  if (nzchar(configured)) {
    if (dir.exists(configured)) configured <- file.path(configured,
      if (.Platform$OS.type == "windows") "quarto.cmd" else "quarto")
    return(configured)
  }
  path <- unname(Sys.which("quarto"))
  if (!nzchar(path)) {
    bundled <- Sys.getenv("RSTUDIO_QUARTO", "")
    if (nzchar(bundled)) {
      candidates <- file.path(c(bundled, file.path(bundled, "bin")),
        if (.Platform$OS.type == "windows") "quarto.cmd" else "quarto")
      found <- candidates[file.exists(candidates)]
      if (length(found)) path <- found[1]
    }
  }
  path
}

document_python_path <- function() {
  path <- Sys.getenv("DATAPOND_RELEASE_PYTHON", "")
  if (!nzchar(path)) path <- unname(Sys.which("python3"))
  if (!nzchar(path)) path <- unname(Sys.which("python"))
  path
}

document_tool_probe <- function(path, args = "--version", pattern = NULL) {
  if (!nzchar(path)) return(list(ok = FALSE, detail = "Not found", path = ""))
  result <- document_tool_run(path, args, timeout = 15000)
  output <- trimws(paste(result$stdout, result$stderr))
  ok <- identical(as.integer(result$status), 0L) &&
    (is.null(pattern) || grepl(pattern, output))
  list(ok = ok, path = path, detail = if (nzchar(output)) strsplit(output, "\n")[[1]][1] else
    if (ok) "Available" else "Could not run")
}

# Quarto's own check is authoritative: a PATH xelatex can be different from
# the one Quarto selects (notably when Quarto-managed TinyTeX is installed).
document_quarto_tex <- function(quarto) {
  result <- document_tool_run(quarto, "check", timeout = 90000)
  output <- paste(result$stdout, result$stderr, sep = "\n")
  clean <- gsub("\033\\[[0-9;]*[[:alpha:]]", "", output)
  block <- sub(".*Checking LaTeX", "Checking LaTeX", clean)
  if (identical(block, clean) && !grepl("Checking LaTeX", clean, fixed = TRUE))
    block <- ""
  block <- strsplit(block, "Checking (Chrome|basic|Python|R |Jupyter|Knitr|Julia)", perl = TRUE)[[1]][1]
  field <- function(name) {
    match <- regmatches(block, regexec(paste0("(?m)^\\s*", name, ":\\s*([^\\r\\n]+)"), block, perl = TRUE))[[1]]
    if (length(match) > 1L) trimws(match[2]) else ""
  }
  using <- field("Using")
  bin <- field("Path")
  version <- field("Version")
  distribution <- if (grepl("tinytex", paste(using, bin), ignore.case = TRUE)) "TinyTeX" else
    if (grepl("miktex", paste(using, bin), ignore.case = TRUE)) "MiKTeX" else
      if (nzchar(using) || nzchar(bin)) "TeX Live or other" else "Unknown"
  exe <- if (.Platform$OS.type == "windows") "xelatex.exe" else "xelatex"
  path <- if (nzchar(bin)) file.path(bin, exe) else ""
  if (nzchar(path) && !file.exists(path)) path <- ""
  list(path = path, distribution = distribution, using = using, version = version,
    log = output, latex_found = nzchar(using) || nzchar(bin))
}

document_tex_environment <- function(quarto) {
  active <- if (quarto$ok) document_quarto_tex(quarto$path) else
    list(path = "", distribution = "Unknown", using = "", version = "", log = "", latex_found = FALSE)
  active
}

document_pdf_diagnosis <- function(output, distribution = "Unknown") {
  package <- regmatches(output, regexec("File [`']([^`']+\\.sty)['`] not found", output, perl = TRUE))[[1]]
  missing <- if (length(package) > 1L) package[2] else ""
  installer <- grepl("install|tlmgr|repository|CTAN", output, ignore.case = TRUE)
  repair <- if (identical(distribution, "MiKTeX"))
    "Open MiKTeX Console, check package installation settings and install or repair the reported dependency. Quarto-managed TinyTeX is the preferred alternative (quarto install tinytex)." else
    "Check internet access, the TeX repository and write permissions, then retry. For a fresh setup, run quarto install tinytex manually."
  if (nzchar(missing)) return(paste0("Missing LaTeX dependency: ", missing, ". ",
    if (installer) "Quarto attempted automatic installation but could not resolve it. " else "", repair))
  if (grepl("font.*(not found|cannot be found|unavailable|cannot be loaded)|could not resolve font|fontspec error", output, ignore.case = TRUE))
    return(paste("Missing fonts: TeX Gyre Heros or TeX Gyre Cursor may be unavailable.", repair))
  if (grepl("permission denied|access is denied|not writable|read-only file system", output, ignore.case = TRUE))
    return(paste("File permissions prevent PDF rendering or dependency installation.", repair))
  if (grepl("repository|network|internet|connection|could not resolve host|download failed|timeout", output, ignore.case = TRUE))
    return(paste("LaTeX package installation failed: network or repository unavailable.", repair))
  if (grepl("tlmgr|package installation failed|unable to install", output, ignore.case = TRUE))
    return(paste("LaTeX package installation failed.", repair))
  "Quarto rendering error. See the full diagnostic log."
}

document_tools_render_check <- function(quarto, distribution = "Unknown",
                                        kinds = c("metadata", "pdf", "docx", "html"), quiet = TRUE) {
  directory <- tempfile("datapond-document-check-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  results <- list()
  for (kind in kinds) {
    stage <- file.path(directory, kind); dir.create(stage)
    if (kind == "metadata") {
      if (!file.copy(datapond_resource("ekznw_document_theme"), stage, recursive = TRUE))
        stop("Could not stage the metadata theme.")
      file.rename(file.path(stage, "ekznw_document_theme"), file.path(stage, "ekznw-theme"))
      writeLines(c("---", "title: Document tools check", "metadata-files: [ekznw-theme/ekznw.yml]",
        "execute:", "  enabled: false", "---", "# EKZNW theme check", "Fonts, logo and table rendering.",
        "", "| Field | Value |", "|---|---|", "| Result | Test document |"), file.path(stage, "check.qmd"))
      source <- "check.qmd"; format <- "pdf"; expected <- "check.pdf"
    } else {
      template <- datapond_resource("data_dev_template")
      if (!all(file.copy(file.path(template, c("data_dev.qmd", "ekznw-theme")), stage, recursive = TRUE)))
        stop("Could not stage the development template.")
      source <- "data_dev.qmd"; format <- kind; expected <- paste0("data_dev.", kind)
    }
    if (!quiet) message("Rendering ", if (kind == "metadata") "metadata PDF" else paste("development", toupper(kind)), ".")
    result <- document_tool_run(quarto, c("render", source, "--to", format, "--no-execute"),
      wd = stage, timeout = if (format == "pdf") 900000 else 180000)
    log <- trimws(paste(result$stdout, result$stderr, sep = "\n"))
    ok <- identical(as.integer(result$status), 0L) && file.exists(file.path(stage, expected))
    installed <- ok && format == "pdf" && grepl("installing.*(package|font)|installing.*\\.sty|tlmgr install", log, ignore.case = TRUE)
    detail <- if (ok) paste0("Rendered ", expected, if (installed) "; missing LaTeX dependencies were installed by Quarto" else "") else
      if (format == "pdf") document_pdf_diagnosis(log, distribution) else
        paste0("Quarto rendering error for ", toupper(format), ". See the full diagnostic log.")
    results[[kind]] <- list(ok = ok, detail = detail, log = log, status = result$status,
      installed = installed)
  }
  results
}

document_font_check <- function(xelatex) {
  if (!xelatex$ok) return(list(ok = FALSE, detail = "Not tested: XeLaTeX unavailable", log = ""))
  stage <- tempfile("datapond-font-check-"); dir.create(stage)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  writeLines(c("\\documentclass{article}", "\\usepackage{fontspec}",
    "\\IfFontExistsTF{TeX Gyre Heros}{}{\\errmessage{Missing font: TeX Gyre Heros}}",
    "\\IfFontExistsTF{TeX Gyre Cursor}{}{\\errmessage{Missing font: TeX Gyre Cursor}}",
    "\\begin{document}Font check\\end{document}"), file.path(stage, "fonts.tex"))
  result <- document_tool_run(xelatex$path,
    c("-interaction=nonstopmode", "-halt-on-error", "-no-shell-escape", "fonts.tex"), wd = stage)
  log <- paste(result$stdout, result$stderr, sep = "\n")
  ok <- identical(as.integer(result$status), 0L) && file.exists(file.path(stage, "fonts.pdf"))
  list(ok = ok, detail = if (ok) "TeX Gyre Heros and TeX Gyre Cursor available" else
    if (grepl("Missing font", log, fixed = TRUE)) paste("Missing fonts:",
      paste(regmatches(log, gregexpr("TeX Gyre (Heros|Cursor)", log))[[1]], collapse = ", ")) else
      "Font compilation failed; see full diagnostic log", log = log)
}

#' Check DataPond document tools
#'
#' Checks Quarto, the XeLaTeX selected by Quarto, required fonts, Python 3.9+,
#' and each EKZNW output independently. Quarto may install missing TeX packages
#' while rendering PDFs. It never installs Quarto or TinyTeX automatically.
#' @param verify Render temporary examples. If FALSE, readiness is unverified.
#' @param quiet Suppress printed status and guidance.
#' @return Invisibly, a report with `ready`, `checks`, probes, and full `logs`.
#' @export
check_document_tools <- function(verify = TRUE, quiet = FALSE) {
  quarto <- document_tool_probe(document_quarto_path())
  tex <- document_tex_environment(quarto)
  xelatex <- document_tool_probe(tex$path)
  if (identical(tex$distribution, "TeX Live or other")) {
    if (grepl("miktex", xelatex$detail, ignore.case = TRUE)) tex$distribution <- "MiKTeX"
    else if (grepl("TeX Live", xelatex$detail, ignore.case = TRUE)) tex$distribution <- "TeX Live"
  }
  python <- document_tool_probe(document_python_path(),
    c("-c", "import sys, json, zipfile, hashlib; assert sys.version_info >= (3, 9); print(sys.version.split()[0])"))
  fonts <- if (verify) document_font_check(xelatex) else list(ok = FALSE, detail = "Not tested", log = "")
  outputs <- setNames(lapply(c("metadata", "pdf", "docx", "html"), function(x)
    list(ok = FALSE, detail = "Not tested", log = "")), c("metadata", "pdf", "docx", "html"))
  if (verify && quarto$ok) {
    kinds <- if (xelatex$ok) names(outputs) else c("docx", "html")
    outputs[kinds] <- document_tools_render_check(quarto$path, tex$distribution, kinds)
    if (!xelatex$ok) for (kind in c("metadata", "pdf"))
      outputs[[kind]]$detail <- "XeLaTeX unavailable in Quarto's active TeX environment"
  }
  items <- c(list(Quarto = quarto, XeLaTeX = xelatex,
    `TeX distribution` = list(ok = xelatex$ok, detail = tex$distribution),
    `Python 3.9+` = python, `Required fonts` = fonts),
    setNames(outputs, c("Metadata PDF", "Development PDF", "Development DOCX", "Development HTML")))
  checks <- data.frame(tool = names(items),
    ready = vapply(items, function(x) isTRUE(x$ok), logical(1)),
    detail = vapply(items, function(x) x$detail, character(1)), row.names = NULL)
  report <- list(ready = verify && all(checks$ready), checks = checks, quarto = quarto,
    xelatex = xelatex, python = python, tex = tex, fonts = fonts, outputs = outputs,
    logs = c(list(quarto = tex$log, fonts = fonts$log), lapply(outputs, `[[`, "log")), verified = verify)
  if (!quiet) document_tools_show(report)
  invisible(report)
}

document_tools_guidance <- function(report) {
  guidance <- character()
  if (!report$quarto$ok) guidance <- c(guidance, if (.Platform$OS.type == "windows")
    "Install Quarto in PowerShell: winget install --id Posit.Quarto --exact" else
    "Install Quarto for your Linux distribution from https://quarto.org/docs/get-started/.")
  if (report$quarto$ok && !report$xelatex$ok) guidance <- c(guidance,
    "Install Quarto-managed TinyTeX manually: quarto install tinytex. Restart R, then check again.")
  if (report$xelatex$ok && !report$fonts$ok && report$verified &&
      !identical(report$tex$distribution, "MiKTeX"))
    guidance <- c(guidance, "The active TeX environment cannot compile the required fonts. Quarto-managed TinyTeX is recommended; see the full font log.")
  if (!report$python$ok) guidance <- c(guidance,
    "Install Python 3.9+ or set DATAPOND_RELEASE_PYTHON to its executable path.")
  if (identical(report$tex$distribution, "MiKTeX") &&
      any(!report$checks$ready[report$checks$tool %in% c("Required fonts", "Metadata PDF", "Development PDF")]))
    guidance <- c(guidance, "Repair reported fonts or packages in MiKTeX Console. Quarto-managed TinyTeX is the preferred alternative.")
  guidance
}

document_tools_show <- function(report) {
  print(report$checks, row.names = FALSE)
  guidance <- document_tools_guidance(report)
  if (length(guidance)) message(paste(guidance, collapse = "\n"))
  if (report$ready) message("Document generation is ready.") else
    message("Document tools need attention. Full render logs are in report$logs.")
  invisible(report)
}

#' @rdname check_document_tools
#' @param install Retained for compatibility. Software installation is manual;
#'   this argument no longer installs TinyTeX.
#' @export
setup_document_tools <- function(install = TRUE, quiet = FALSE) {
  check_document_tools(quiet = quiet)
}

mod_document_tools_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tags$details(class = "config-help",
    shiny::tags$summary("Document tools"),
    shiny::p("Check Quarto, XeLaTeX, fonts, Python and each document format. Quarto may install missing PDF packages; it does not install software."),
    shiny::actionButton(ns("check"), "Check document tools"),
    shiny::verbatimTextOutput(ns("status")),
    shiny::tags$details(shiny::tags$summary("Full diagnostic logs"),
      shiny::verbatimTextOutput(ns("logs"))),
    shiny::p("For a new installation, install Quarto, then run quarto install tinytex in a terminal."))
}

mod_document_tools_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    status <- shiny::reactiveVal("Not checked in this session.")
    logs <- shiny::reactiveVal("Run the check to see diagnostic logs.")
    output$logs <- shiny::renderText({ access_require("read"); logs() })
    output$status <- shiny::renderText({ access_require("read"); status() })
    shiny::observeEvent(input$check, {
      access_require("admin", touch = TRUE)
      tryCatch({
        report <- shiny::withProgress(message = "Checking document tools", value = 0.2,
          check_document_tools(quiet = TRUE))
        guidance <- document_tools_guidance(report)
        logs(paste(paste0(names(report$logs), ":\n", unlist(report$logs)), collapse = "\n\n"))
        status(paste(c(if (report$ready) "Document generation is ready." else "Document tools need attention.",
          paste0(report$checks$tool, ": ", ifelse(report$checks$ready, "OK", "Needs attention"),
            " \u2014 ", report$checks$detail),
          if (nzchar(report$quarto$path)) paste("Quarto path:", report$quarto$path),
          if (nzchar(report$xelatex$path)) paste("XeLaTeX path:", report$xelatex$path),
          guidance), collapse = "\n"))
      }, error = function(e) status(conditionMessage(e)))
    })
  })
}
