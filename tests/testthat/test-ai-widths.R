# The AI's reports always have column widths: what a draft leaves out, the
# build makes for itself (tflspec's rule, .tfl_default_widths()) and never
# writes into the draft (6-4-1-7; the copy into the study does, step 4),
# with the assumption that they are the default ones

# The widths a report was built with: of its program's last plan_columns()
# (`rtf` its RTF, the program beside it)
aw_built <- function(rtf) {
  out <- NULL
  walk <- function(e) {
    if (is.call(e)) {
      if (identical(deparse(e[[1L]])[1L], "plan_columns") && is.call(e$widths)) out <<- as.list(eval(e$widths))
      for (x in as.list(e)) if (!missing(x)) walk(x)
    }
  }
  for (e in as.list(parse(sub("[.]rtf$", ".R", rtf), encoding = "UTF-8"))) walk(e)
  out
}

test_that("6-4-1-7: a table with no widths is built with the usual layout's, its draft left as it is", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("rtfreporter")
  root <- withr::local_tempdir()
  ad <- file.path(root, "adam")
  dir.create(ad)
  for (x in c("adsl", "adae", "adrs", "adlb", "adtte")) {
    df <- getExportedValue("tflspec", x)
    for (v in names(df)) if (is.factor(df[[v]])) df[[v]] <- as.character(df[[v]])
    haven::write_xpt(df, file.path(ad, paste0(x, ".xpt")))
  }
  d <- file.path(root, "study")
  book <- system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner")
  copy_init_series(d)
  tfl_ai_prepare(unit = "toc", d, book, adam = ad, quiet = TRUE, size = 3L)
  ai_drafts_from_fixtures(d)
  drafts <- list.files(file.path(d, "ai", "spec", "outputs"), full.names = TRUE)
  before <- tools::md5sum(drafts)
  suppressMessages(tfl_ai_collect_answers(d))
  res <- suppressMessages(tfl_ai_run(d, requests = c("demographics-1", "ae-1")))
  expect_identical(tools::md5sum(drafts), before)
  # (tflspec's rule: one width a printed column, by name, in characters;
  # the stub at least 12)
  for (f in res$reports$rtf[res$reports$request %in% c("demographics-1", "ae-1")]) {
    w <- aw_built(file.path(d, f))
    expect_null(w$.values, info = f)
    expect_true(length(w) >= 2L && all(unlist(w) > 0), info = f)
    expect_true(w[[1L]] >= 12L, info = f)
  }
  # each report whose widths R set says so: an assumption
  ass <- yaml::read_yaml(file.path(d, "spec", "_assumptions.yml"))
  wa <- Filter(function(x) identical(x$item, "widths"), ass)
  expect_true(all(c("T-14-1-1", "T-14-3-1") %in% vapply(wa, `[[`, "", "output_id")))
  expect_match(wa[[1L]]$assumption, "default proportions, set for now", fixed = TRUE)
  # run again: kept (the file as it is now is what was built)
  res2 <- suppressMessages(tfl_ai_run(d, requests = c("demographics-1", "ae-1")))
  b <- res2$reports$built[res2$reports$request %in% c("demographics-1", "ae-1")]
  expect_true(all(b == "kept"))
})

test_that("the default rule: the user's three tiers, the row headings keeping their content", {
  w <- function(body, stub = 1L, ...) tflspec:::.tfl_default_widths(body, stub, ...)
  vals <- function(k) stats::setNames(as.list(rep("40 (51.3%)", k)), paste0("C", seq_len(k)))
  tab <- function(stub, k) as.data.frame(c(list(row_label = stub), vals(k)))
  age <- c("Age group, n (%)", "    65-80")
  # 1: each value 60 / (n + 1) % of the 120, the stub the rest -- 70:30,
  # 60:20:20, 55:15:15:15
  expect_identical(unname(as.vector(w(tab(age, 1)))), c(84L, 36L))
  expect_identical(unname(as.vector(w(tab(age, 2)))), c(72L, 24L, 24L))
  x <- w(tab(age, 3))
  expect_identical(unname(as.vector(x)), c(66L, 18L, 18L, 18L))
  expect_identical(attr(x, "tier"), 1L)
  expect_identical(names(x), c("row_label", "C1", "C2", "C3"))
  # 2: ten value columns of 12 leave nothing; of 8 (two lines) the stub its
  # content (18)
  y <- w(tab(age, 10))
  expect_identical(attr(y, "tier"), 2L)
  expect_true(all(y[-1L] == 8L))
  expect_identical(unname(y[1L]), 40L)
  # a long stub (28, kept up to 30) with twelve columns stays at 2: 24 is
  # less than it keeps, but two value columns or more
  long <- "a long row heading of text"
  t2 <- w(tab(long, 12))
  expect_identical(attr(t2, "tier"), 2L)
  expect_identical(unname(t2[1L]), 24L)
  # 3: with fourteen, 8 is left: all equal, the stub two
  z <- w(tab(long, 14))
  expect_identical(attr(z, "tier"), 3L)
  expect_identical(unname(z[1L]), 2L * unname(z[2L]))
  expect_true(all(z[-1L] == z[2L]))
})

test_that("a table that says its widths is left as it is", {
  o <- spec_output("table", "T-1", content = list(
    tflspec::tfl_item("table_plan", list(cols = "TRT01A")),
    tflspec::tfl_item("plan_columns", list(widths = list(row_label = 5, .values = 2)))))
  expect_true(tflspec::.ai_has_widths(o))
  expect_null(tflspec::.ai_table_widths(o, o, NULL))
})

test_that("a listing's columns get widths from their variables and headers", {
  vars <- data.frame(dataset = "ADAE", variable = c("USUBJID", "ASTDT", "ASTDY", "AEDECOD"),
                     kind = c("char", "date", "num", "char"), stringsAsFactors = FALSE)
  col <- function(v, label, width = NULL) {
    tflspec::tfl_call("listing_col", c(list(vars = as.list(v), label = label), if (!is.null(width)) list(width = width)))
  }
  o <- spec_output("listing", "L-1", content = list(tflspec::tfl_item("plan_listing", list(cols = list(
    col("USUBJID", "Subject"), col("ASTDT", "Start date"), col("ASTDY", "Study day of onset"),
    col(c("AEBODSYS", "AEDECOD"), "SOC / PT"), col("ASTDY", "Day", width = 6))))))
  o$data <- list(list(id = "adae_sub", from = "ADAE"))
  w <- vapply(tflspec:::.ai_listing_widths(o, vars)$content[[1L]]$args$cols, function(cl) cl$args$width, 1)
  expect_identical(unname(w), c(12, 10, 18, 20, 6))
  # a table is not touched
  t1 <- spec_output("table", "T-1", content = list(tflspec::tfl_item("table_plan", list(cols = "TRT01A"))))
  expect_identical(tflspec:::.ai_listing_widths(t1, vars), t1)
})

# ---- the widths are those of the draft being built (#639) ----
# made at each build from what it prints: a rewritten draft that changes the
# columns has widths for the new ones, not the old names.

aw639_study <- function(root) {
  ad <- file.path(root, "adam")
  dir.create(ad, recursive = TRUE, showWarnings = FALSE)
  for (x in c("adsl", "adlb")) {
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

# the Issue's draft: the series' shift template, its codelists optional, its widths optional
aw639_draft <- function(d, codelists = FALSE, title = "Table 14.3.5", widths = NULL) {
  cl <- c("    codelists:",
          paste0("      ", c("ANRIND", "BNRIND"),
                 ": [{value: LOW, label: Low}, {value: NORMAL, label: Normal}, {value: HIGH, label: High}]"))
  ai_drafts_from_answer(d, paste(c("```yaml",
    "tflspec_ai: {task: table, version: 1, outputs: [T-14-3-5]}",
    "outputs:",
    "  - id: T-14-3-5",
    "    kind: table",
    "    label: Shift table",
if (codelists) cl,
    "    template:",
    "      name: tflspec_v1/t_shift",
    "      population: SAF", "      from: ADLB", "      by: TRT01A", "      where: \"ONTRTFL == 'Y'\"",
    if (!is.null(widths)) c("    content:", paste0("      - plan_columns: {widths: ", widths, "}")),
    sprintf("    page: {titles: {\"1\": {center: %s}}}", title),
    "assumptions: []", "```"), collapse = "\n"), "table")
}

aw639_run <- function(d) {
  res <- suppressMessages(tfl_ai_run(d, requests = "labs-1"))
  rp <- res$reports[res$reports$output_id == "T-14-3-5", , drop = FALSE]
  list(rp = rp, widths = aw_built(file.path(d, rp$rtf)),
       key = .ai_built_read(d)$key[.ai_built_read(d)$output_id == "T-14-3-5"])
}

aw639_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
}

test_that("a rewritten draft that adds codelists gets widths for its new columns (#639)", {
  aw639_skip()
  d <- aw639_study(withr::local_tempdir())
  aw639_draft(d)
  r1 <- aw639_run(d)
  expect_true(r1$rp$status %in% c("ok", "warning"))
  expect_true(any(grepl("____LOW$", names(r1$widths))))
  expect_false(any(grepl("____Low$", names(r1$widths))))
  # rewritten with codelists, still no widths
  aw639_draft(d, codelists = TRUE)
  r2 <- aw639_run(d)
  expect_true(r2$rp$status %in% c("ok", "warning"))
  expect_false(is.na(r2$rp$rtf))
  expect_true(file.exists(file.path(d, r2$rp$rtf)))
  expect_true(any(grepl("____Low$", names(r2$widths))))
  expect_false(any(grepl("____LOW$", names(r2$widths))))
})

test_that("a draft run again is kept (#639)", {
  aw639_skip()
  d <- aw639_study(withr::local_tempdir())
  aw639_draft(d)
  r1 <- aw639_run(d)
  expect_identical(r1$rp$built, "built")
  expect_true(length(r1$widths) > 1L)
  r2 <- aw639_run(d)
  expect_identical(r2$rp$built, "kept")
  expect_identical(r2$key, r1$key)
  expect_identical(r2$widths, r1$widths)
})

test_that("a rewrite that changes only a title gets the same widths (#639)", {
  aw639_skip()
  d <- aw639_study(withr::local_tempdir())
  aw639_draft(d)
  r1 <- aw639_run(d)
  aw639_draft(d, title = "Table 14.3.5 shift")
  r2 <- aw639_run(d)
  expect_true(r2$rp$status %in% c("ok", "warning"))
  expect_identical(r2$rp$built, "built")
  expect_identical(r2$widths, r1$widths)
})

test_that("the study's code lists reach a rewritten draft by the variable's name: its columns take their labels (#639, SR1546)", {
  aw639_skip()
  d <- aw639_study(withr::local_tempdir())
  aw639_draft(d)
  r1 <- aw639_run(d)
  expect_true(any(grepl("____LOW$", names(r1$widths))))
  f <- file.path(d, "spec", "defaults.yml")
  y <- yaml::read_yaml(f)
  y$codelists <- list(ANRIND = list(list(value = "LOW", label = "Low"), list(value = "NORMAL", label = "Normal"),
                                    list(value = "HIGH", label = "High")),
                      BNRIND = list(list(value = "LOW", label = "Low"), list(value = "NORMAL", label = "Normal"),
                                    list(value = "HIGH", label = "High")))
  yaml::write_yaml(y, f)
  # the same draft written again: the study's lists are taken by the
  # variable's name where the draft defines none (SR1546, the owner's yes of
  # 12-27, which replaces canon 2026-11-17): the columns take the labels, and
  # the widths are the same numbers under the labels' names
  aw639_draft(d)
  r2 <- aw639_run(d)
  expect_true(r2$rp$status %in% c("ok", "warning"))
  expect_false(is.na(r2$rp$rtf))
  expect_true(any(grepl("____Low$", names(r2$widths))))
  expect_false(any(grepl("____LOW$", names(r2$widths))))
  expect_setequal(sub("____.*$", "", names(r2$widths)), sub("____.*$", "", names(r1$widths)))
  expect_length(r2$widths, length(r1$widths))
})

test_that("a draft with its own widths is left alone (#639)", {
  aw639_skip()
  d <- aw639_study(withr::local_tempdir())
  aw639_draft(d)
  r1 <- aw639_run(d)
  own <- r1$widths
  own[[1L]] <- own[[1L]] + 2L
  txt <- paste0("{", paste(sprintf("\"%s\": %s", names(own), unlist(own)), collapse = ", "), "}")
  aw639_draft(d, widths = txt)
  r2 <- aw639_run(d)
  expect_true(r2$rp$status %in% c("ok", "warning"))
  expect_identical(r2$widths, own)
})
