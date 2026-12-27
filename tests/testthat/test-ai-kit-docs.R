# The kit's words and its check say one thing (#1149): a template's mapping
# of names to values, the page titles a study's header prints, the column
# widths, a listing's records -- and the kit's own examples pass its check

test_that(".ai_drop_page_titles(): the titles blocks go, a page left empty goes too", {
  x <- paste(c("id: T-1", "page:", "  titles:", "    \"1\": {center: T}", "    \"2\": {center: U}",
               "content:", "  - a", "", "outputs:", "  - id: T-2", "    page:", "      titles:",
               "        \"1\": {center: V}", "      footer:", "        \"1\": {left: F}",
               "assumptions: []"), collapse = "\n")
  y <- strsplit(.ai_drop_page_titles(x), "\n", fixed = TRUE)[[1L]]
  expect_identical(y, c("id: T-1", "content:", "  - a", "", "outputs:", "  - id: T-2", "    page:",
                        "      footer:", "        \"1\": {left: F}", "assumptions: []"))
  # (a text without titles: as it was)
  expect_identical(.ai_drop_page_titles("a:\n  b: 1"), "a:\n  b: 1")
})

test_that("the kit teaches a listing's records as the flat list of definitions", {
  txt <- paste(.ai_blank_spec_md(), collapse = "\n")
  expect_no_match(txt, "source: dataset", fixed = TRUE)
  expect_match(txt, "  - id: ae_ser\n    from: ADAE", fixed = TRUE)
  for (f in c("tflspec-ai-toc-shell-guide.md", "tflspec-ai-user-manual.md")) {
    g <- paste(readLines(system.file("ai", f, package = "tflplanner"), warn = FALSE, encoding = "UTF-8"),
               collapse = "\n")
    expect_no_match(g, "source: dataset", fixed = TRUE)
  }
})

test_that("the kit's text teaches no data steps: a figure's data are data rows", {
  fs <- list.files(system.file("ai", package = "tflplanner"), "[.]md$", recursive = TRUE, full.names = TRUE)
  expect_gt(length(fs), 0L)
  for (f in fs) {
    g <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    expect_no_match(g, "{step:", fixed = TRUE)
    expect_no_match(g, "source: code", fixed = TRUE)
  }
})

kitdoc_study <- function(root) {
  ad <- file.path(root, "adam")
  dir.create(ad, recursive = TRUE, showWarnings = FALSE)
  for (x in c("adsl", "adae", "adrs", "adlb", "adtte")) {
    df <- getExportedValue("tflspec", x)
    for (v in names(df)) if (is.factor(df[[v]])) df[[v]] <- as.character(df[[v]])
    haven::write_xpt(df, file.path(ad, paste0(x, ".xpt")))
  }
  d <- file.path(root, "study")
  copy_init_series(d)
  tfl_ai_prepare(unit = "toc", d, system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner"),
                 adam = normalizePath(ad, winslash = "/"), quiet = TRUE, size = 3L)
  d
}
kitdoc_answer <- function(...) paste(c("```yaml", ..., "```"), collapse = "\n")

test_that("the kit's own examples pass its check: templates.md and instructions-table.md", {
  skip_on_cran()
  skip_if_not_installed("haven")
  root <- withr::local_tempdir()
  d <- kitdoc_study(root)
  in_header <- .ai_prompt_titles_in_header(d)
  # the YAML blocks of a kit file: an answer as it is, a report file as an answer of one
  blocks <- function(x) {
    st <- which(x == "```yaml")
    lapply(st, function(i) {
      j <- i + which(x[(i + 1L):length(x)] == "```")[1L]
      x[(i + 1L):(j - 1L)]
    })
  }
  as_answer <- function(b) {
    if (startsWith(b[1L], "tflspec_ai:")) return(b)
    # (a draft file's `ai:` block is the answer's `assumptions:`, not a report key)
    at <- which(b == "ai:")
    if (length(at)) {
      end <- at + 1L
      while (end <= length(b) && grepl("^ ", b[end])) end <- end + 1L
      b <- b[-(at:(end - 1L))]
    }
    id <- sub("^id: *", "", b[startsWith(b, "id:")][1L])
    c(sprintf("tflspec_ai: {task: table, version: 1, outputs: [%s]}", id), "outputs:",
      paste0("  ", ifelse(seq_along(b) == 1L, "- ", "  "), b), "assumptions: []")
  }
  is_report <- function(b) {
    startsWith(b[1L], "tflspec_ai:") ||
      (startsWith(b[1L], "id:") && any(b %in% c("kind: table", "kind: listing")))
  }
  n <- 0L
  for (f in c("templates.md", "instructions-table.md")) {
    x <- readLines(file.path(d, "ai", f), warn = FALSE, encoding = "UTF-8")
    # (when the study's header prints the titles, no example writes them)
    if (length(in_header)) expect_false(any(grepl("^ *titles:", x)), info = f)
    for (b in Filter(is_report, blocks(x))) {
      a <- tfl_ai_parse(kitdoc_answer(as_answer(b)), "table")
      p <- tfl_ai_check(a, tfl_ai_context("table", outputs = names(a$outputs), study_dir = d))
      expect_false(any(p$severity == "error"), info = paste(f, b[1L], paste(p$problem, collapse = "; ")))
      n <- n + 1L
    }
  }
  expect_gte(n, 3L)
  # a study whose header prints the titles: templates.md's examples write none
  testthat::local_mocked_bindings(.ai_prompt_titles_in_header = function(study_dir) "title",
                                  .package = "tflplanner")
  txt <- .ai_templates_file_text(d)
  expect_match(txt, "template:", fixed = TRUE)
  expect_false(any(grepl("^ *titles:", strsplit(txt, "\n", fixed = TRUE)[[1L]])))
})

test_that("a study whose header prints the titles: the instructions it is given write none in their examples", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- kitdoc_study(withr::local_tempdir())
  real <- tflspec::.ai_spec_settings
  testthat::local_mocked_bindings(.ai_spec_settings = function(study_dir) {
    s <- real(study_dir)
    s$titles_in_header <- "title"
    s
  }, .package = "tflspec")
  # (the instructions written again: the skeleton's section goes in afresh)
  for (f in list.files(file.path(d, "ai"), "^instructions-.*[.]md$", full.names = TRUE)) {
    x <- readLines(f, warn = FALSE, encoding = "UTF-8")
    at <- which(x == "## The skeleton (what a draft holds)")
    if (length(at)) writeLines(x[seq_len(at[1L] - 1L)], f, useBytes = TRUE)
  }
  .ai_instructions_spec(d)
  for (f in c("instructions-table.md", "instructions-figure.md")) {
    x <- readLines(file.path(d, "ai", f), warn = FALSE, encoding = "UTF-8")
    expect_true(any(x == "## The skeleton (what a draft holds)"), info = f)
    expect_false(any(grepl("^ *titles:\\s*$", x)), info = f)
  }
})

test_that("the figure draft example is a v3 template report: no data steps, no plot:", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- kitdoc_study(withr::local_tempdir())
  x <- readLines(system.file("ai", "prompts", "templates-figure-draft.md", package = "tflplanner"),
                 warn = FALSE, encoding = "UTF-8")
  st <- which(x == "```yaml")[1L]
  b <- x[(st + 1L):(st + which(x[(st + 1L):length(x)] == "```")[1L] - 1L)]
  f <- file.path(d, "ai", "spec", "outputs", "F-14-2-1.yml")
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  writeLines(b, f, useBytes = TRUE)
  o <- tflspec::tfl_read_output(f)
  expect_identical(o$template$name %||% o$template[[1L]], "tflspec_v1/f_km")
  expect_null(o$data$steps)
  expect_null(o$plot)
  # (the template resolves: its data and arguments as the series takes them)
  r <- tryCatch(tflspec::tfl_template_resolve(o, study = d), error = function(e) e)
  expect_false(inherits(r, "error"), info = if (inherits(r, "error")) conditionMessage(r))
})
