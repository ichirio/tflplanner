# A TOC's column with a template's name: the report's first template
# (spec 2-1-4).  A report that has a template keeps its own

toc_heads <- c("Output ID", "Type", "Title", "Population", "Footnote", "Datasets")

# The TOC rows `rows` (with a column headed `column`, NULL none) read by the
# company's rules and compared with `p`
toc_read_for <- function(p, rows, column = "Template", rules = toc_rules(home = tempfile()),
                         last = NULL) {
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f))
  writeLines(c(paste(c(toc_heads, column), collapse = ","), rows), f)
  r <- toc_import_read(f, rules)
  sp <- .toc_as_taken(p, toc_import_spec(r))
  list(result = r, spec = sp, changes = toc_changes(p, sp, last))
}
toc_take <- function(p, x) {
  suppressMessages(toc_apply(p, x$spec, x$changes,
                             populations = c("T-91" = "SAF", "L-91" = "SAF")))
}
tpl_name <- function(p, id) .tpl_of(p, id)$name

toc_named <- c(
  "T-91,Table,Disposition,Safety Analysis Set,TOC footnote,ADSL,t_disposition",
  "T-92,Table,Demographics,,,,tflspec_v1/t_dm_baseline",
  "T-93,Table,No name,,,,",
  "T-94,Table,Unknown,,,,m_demog",
  "T-95,Table,A style,,,,page_standard",
  "T-96,Table,A figure's,,,,f_km",
  "L-91,Listing,Records,Safety Analysis Set,TOC footnote,ADVS,l_records")

test_that("the column is found by its heading: both rule sets, and a company's own", {
  rules <- toc_rules(home = tempfile())
  for (set in names(rules)) {
    for (h in c("Template", "Template Name", "TFL Template")) {
      expect_identical(toc_map_for(c("Title", h), rules[[set]])$template, h, info = paste(set, h))
    }
  }
  # (another item, as before)
  m <- toc_map_for(c("Title", "Std Shell", "Template"), rules[["two-phase"]])
  expect_identical(c(m$std_shell, m$template), c("Std Shell", "Template"))
  std <- .builtin_standards()
  i <- std$toc_map$item == "template" & std$toc_map$rule_set == "standard"
  std$toc_map$columns[i] <- "Program kind"
  x <- toc_read_for(new_planner(series = "tflspec_v1"),
                    "T-91,Table,A,,,,t_disposition", column = "Program kind",
                    rules = toc_rules(standards = std))
  expect_identical(attr(x$spec, "templates"), c("T-91" = "t_disposition"))
})

test_that("a name of the study's series is the new report's template; others are said", {
  p <- open_study(sample_for_add())$planner
  x <- toc_read_for(p, toc_named)
  expect_identical(names(attr(x$spec, "templates")),
                   c("T-91", "T-92", "T-94", "T-95", "T-96", "L-91"))
  y <- toc_take(p, x)
  expect_identical(tpl_name(y, "T-91"), "tflspec_v1/t_disposition")
  expect_identical(tpl_name(y, "T-92"), "tflspec_v1/t_dm_baseline")
  expect_identical(tpl_name(y, "L-91"), "tflspec_v1/l_records")
  for (id in c("T-93", "T-94", "T-95", "T-96")) expect_null(tpl_name(y, id), info = id)
  none <- attr(y, "no_template")
  expect_identical(none$output_id, c("T-94", "T-95", "T-96"))
  expect_identical(none$why, c("series", "series", "kind"))
  expect_identical(.toc_no_template_lines(none),
                   c("No such template, the report has none: T-94 (m_demog), T-95 (page_standard).",
                     "The template is for another type of report: T-96 (f_km)."))
  # the set, the listing's dataset and the TOC's footnotes stay; a report of
  # a template has no analysis data of the TOC's datasets
  for (id in c("T-91", "L-91")) {
    expect_identical(tflspec::tfl_report_set(y$spec$outputs[[id]], y$spec$study), "SAF", info = id)
    fn <- .pgs_lines(.pgs_spec(y), id, "footnotes")
    expect_identical(fn$left[!fn$omitted & !is.na(fn$left)], "TOC footnote", info = id)
  }
  expect_identical(.tpl_of(y, "L-91")$args$from, "ADVS")
  z <- suppressMessages(toc_apply(p, x$spec, x$changes, make_data = TRUE))
  expect_true("T-91" %in% attr(z, "of_template"))
})

test_that("no column, or empty cells: as before", {
  p <- open_study(sample_for_add())$planner
  rows <- "T-91,Table,Disposition,Safety Analysis Set,TOC footnote,ADSL"
  a <- toc_read_for(p, rows, column = NULL)
  b <- toc_read_for(p, paste0(rows, ","))
  expect_length(attr(a$spec, "templates"), 0L)
  y <- toc_take(p, a)
  expect_identical(toc_take(p, b)$spec, y$spec)
  expect_null(tpl_name(y, "T-91"))
  expect_null(attr(y, "no_template"))
})

test_that("taken in again: a report with none gets it, one with a template keeps its own", {
  p <- open_study(sample_for_add())$planner
  rows <- c("T-91,Table,Disposition,Safety Analysis Set,TOC footnote,ADSL,",
            "T-92,Table,Demographics,,,,")
  a <- toc_read_for(p, rows)
  y <- toc_take(p, a)
  last <- toc_snapshot(a$spec, toc_title_offset(p))
  named <- paste0(rows, c("t_disposition", "t_dm_baseline"))
  b <- toc_read_for(y, named, last = last)
  expect_identical(b$changes$reports$status, c("changed", "changed"))
  info <- b$changes$info[b$changes$info$name == "TEMPLATE", ]
  expect_identical(info$toc, c("tflspec_v1/t_disposition", "tflspec_v1/t_dm_baseline"))
  expect_identical(info$action, c("add", "add"))
  z <- toc_take(y, b)
  expect_identical(tpl_name(z, "T-91"), "tflspec_v1/t_disposition")
  # again, with another name and one that is none: nothing asked, nothing said
  other <- paste0(rows, c("t_dm_baseline", "m_demog"))
  c_ <- toc_read_for(z, other, last = toc_snapshot(b$spec, toc_title_offset(p), last))
  expect_identical(c_$changes$reports$status, c("same", "same"))
  w <- toc_take(z, c_)
  expect_identical(tpl_name(w, "T-91"), "tflspec_v1/t_disposition")
  expect_null(attr(w, "no_template"))
  # a new report that got it at once: the same TOC again changes nothing
  # (t_disposition has a fixed footnote line, the TOC's stands after it)
  d <- toc_read_for(p, named[1L])
  v <- toc_take(p, d)
  again <- toc_read_for(v, named[1L], last = toc_snapshot(d$spec, toc_title_offset(p)))
  expect_identical(again$changes$reports$status, "same")
  expect_identical(nrow(again$changes$lines), 0L)
  # ... and a template chosen by hand after an import
  h <- .spec_choose_template(y, "T-91", "tflspec_v1/t_disposition")
  expect_identical(toc_read_for(h, rows, last = last)$changes$reports$status, c("same", "same"))
})

test_that("an AI request names the template the study's report has", {
  s <- open_study(sample_for_add())
  s$planner <- toc_take(s$planner, toc_read_for(s$planner, toc_named[c(1L, 3L)]))
  s <- suppressMessages(save_study(s))
  ctx <- list(ai_templates = TRUE, study_dir = s$path,
              titles = data.frame(output_id = c("T-91", "T-93"),
                                  title = c("Disposition", "Demographics")))
  l <- .ai_files_lines("table", NULL, ctx)
  expect_true("- T-91: `tflspec_v1/t_disposition` (the report's: use this one)" %in% l)
  # (no template in its file: those likely from its title)
  expect_match(grep("^- T-93:", l, value = TRUE), "t_dm_baseline", fixed = TRUE)
  expect_false(any(grepl("T-93.*use this one", l)))
})
