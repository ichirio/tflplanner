# The planner's rows given from the study's object (R/rows_view.R,
# tflplanner#1513) against the rows the planner holds.

rv_parts <- c("sheets", "ard", "lf")

# A frame's rows by report (the study's: ""), each with the frame's columns
rv_by_report <- function(d) {
  if (!"output_id" %in% names(d)) return(d)
  id <- ifelse(is.na(d$output_id), "", d$output_id)
  lapply(split(seq_len(nrow(d)), factor(id, sort(unique(id), method = "radix"))), function(i) {
    x <- d[i, , drop = FALSE]
    rownames(x) <- NULL
    x
  })
}

# `new` is `held`: every sheet's columns, their order, and the rows of each
# report and of the study, in their order.  (Where one report's rows stand
# among the others' is not compared here: the writers keep a report's place
# in what the planner holds.  `whole`: compared too.)
rv_same <- function(p, label, whole = character()) {
  held <- .planner_body(p)
  new <- .rows_view(p)
  for (k in rv_parts) {
    expect_identical(names(new[[k]]), names(held[[k]]), label = paste(label, k))
    for (s in names(held[[k]])) {
      a <- new[[k]][[s]]
      b <- held[[k]][[s]]
      rownames(a) <- rownames(b) <- NULL
      if (paste(k, s) %in% whole) {
        expect_identical(a, b, label = paste(label, k, s))
      } else {
        expect_identical(names(a), names(b), label = paste(label, k, s, "columns"))
        expect_identical(rv_by_report(a), rv_by_report(b), label = paste(label, k, s, "rows"))
      }
    }
  }
  expect_identical(new$outputs, held$outputs, label = paste(label, "outputs"))
  figs <- held$fig_designs[!vapply(held$fig_designs %||% list(), is.null, NA)]
  expect_identical(new$fig_designs[sort(names(new$fig_designs))], figs[sort(names(figs))],
                   label = paste(label, "figure designs"))
  expect_identical(new$study, held$study, label = paste(label, "study"))
  expect_identical(new$setup, held$setup, label = paste(label, "setup"))
}

# every sheet in its whole order but `but`
rv_whole <- function(p, but = character()) {
  held <- .planner_body(p)
  setdiff(unlist(lapply(rv_parts, function(k) paste(k, names(held[[k]])))), but)
}

rv_forget <- function() {
  .rv_kept$reports <- list()
  .rv_kept$studies <- list()
}

# SAMPLE with reports of every form: written as files, the TOC in another
# order than the files
rv_report <- function(id, more, template = "tflspec_v1/style_table", kind = "table") {
  c("spec_version: 3", paste("id:", id), paste("kind:", kind), paste("label:", id),
    "template:", paste("  name:", template), more)
}
rv_data <- c("data:", "  - id: adsl_saf", "    from: ADSL", "    population: SAF")
rv_summary <- function(id, more = NULL) {
  c("spec_version: 3", paste("id:", id), "kind: table", paste("label:", id), "template:",
    "  name: tflspec_v1/t_summary", "  from: ADSL", "  population: SAF", "  by: TRT01A",
    "  continuous: AGE", "  categorical: [SEX, RACE]", more)
}
# the 37 reports of create_sample_study()
rv_sample <- function(env = parent.frame()) {
  local_home(env = env)
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  open_study(s$meta$study_id)
}
rv_study <- function(env = parent.frame()) {
  s <- rv_sample(env)
  out <- file.path(s$path, "spec", "outputs")
  write <- function(id, lines) writeLines(lines, file.path(out, paste0(id, ".yml")))
  # analyses written by hand, R and unset values, a note
  write("X-9", rv_report("X-9", c(rv_data,
    "analysis:",
    "  - id: STACK",
    "    method: cards::ard_stack",
    "    data: adsl_saf",
    "    by: [TRT01A]",
    "    args: !r .by_stats = FALSE",
    "  - id: CONT",
    "    parent: STACK",
    "    method: continuous",
    "    variables: [AGE]",
    "    formats: {mean: 2, sd: 3}",
    "  - id: TOT",
    "    method: categorical",
    "    data: adsl_saf",
    "    denominator: !unset",
    "    where: {SEX: F}",
    "    variables: [SEX]",
    "note: check the denominator")))
  # a template's report: with tokens; adding processing; with a list of the study's
  write("X-2", c(rv_summary("X-2"), "tokens:", "  MYTOK: abc"))
  write("X-3", rv_summary("X-3", c("analysis:", "  - id: MORE", "    method: continuous",
                                   "    data: adsl_sub", "    variables: [WEIGHTBL]")))
  write("X-4", c(rv_summary("X-4"), "codelists:", "  SEX: {list: SEXL}", "note: of the study's list"))
  # code of its own
  write("X-5", rv_report("X-5", c("data:", "  source: code", "  code: |", "    d <- data.frame(a = 1)",
                                  "content: !r tfl <- d")))
  # a listing with data of its own
  write("X-1", rv_report("X-1", c("data:", "  - id: adae_x", "    from: ADAE", "    population: SAF",
    "    where: !r AESEV == \"SEVERE\"", "content:", "  - plan_listing:", "      cols:",
    "        - fn: listing_col", "          args: {vars: [USUBJID], label: Subject}"),
    "tflspec_v1/page_standard", "listing"))
  d <- file.path(s$path, "spec", "defaults.yml")
  lines <- readLines(d)
  writeLines(append(lines, c("  SEXL:", "    - {value: F, label: Female}", "    - {value: M, label: Male}"), grep("^codelists:", lines)), d)
  toc <- file.path(s$path, "spec", "toc.yml")
  t <- readLines(toc)
  entry <- function(id) c(paste("  - id:", id), "    kind: table", paste("    label:", id), "    population: SAF")
  at <- grep("^outputs:", t)
  # (X-8 is planned: no file)
  writeLines(c(t[seq_len(at)], unlist(lapply(c("X-9", "X-5", "X-8"), entry)), t[-seq_len(at)],
               unlist(lapply(c("X-4", "X-3", "X-2", "X-1"), entry))), toc)
  suppressMessages(open_study(s$meta$study_id))
}

test_that("the sample study's rows are those the planner holds, each converted alone", {
  s <- rv_sample()
  p <- s$planner
  expect_length(p$spec$outputs, 37L)
  rv_forget()
  # (the tables sheet: tflspec puts a report whose row has a note or items
  # kept whole only after the others; by report it is the same)
  rv_same(p, "open", rv_whole(p, "sheets tables"))
  for (id in c("14.1.1", "14.3.3.1", "14.3.1.1", "16.2.1", "14.2.2.1")) {
    for (sheet in c("report", "tables", "codelists", "tokens")) {
      expect_identical(.sheet_of(p, sheet, id), sheet_rows(p, sheet, id), ignore_attr = "row.names",
                       label = paste(id, sheet))
    }
    a <- .lf_of(p, "listings", id)
    expect_identical(a, .view_lf_rows(p, "listings", id), ignore_attr = "row.names")
    expect_identical(.fig_of(p, id), .fig_list(p, id))
  }
  expect_identical(.sheet_of(p, "report", NA_character_), sheet_rows(p, "report", NA_character_),
                   ignore_attr = "row.names")
  expect_identical(.sheet_of(p, "tokens"), sheet_rows(p, "tokens"))
  expect_identical(.ard_of(p, "populations", "14.1.1"), p$ard$populations)
  expect_identical(.outputs_of(p), p$outputs)
  # the ARD's fingerprints from these rows
  ids <- .ard_report_ids(p)
  made <- s
  made$planner$ard <- .rows_view(p)$ard
  expect_identical(.ard_hash_variants(made, ids), .ard_hash_variants(s, ids))
})

test_that("... and of reports of every form, after opening and after each edit", {
  s <- rv_study()
  p <- s$planner
  expect_true(all(c("X-9", "X-1", "X-2", "X-3", "X-4", "X-5") %in% p$outputs$output_id))
  expect_false(is.null(p$spec$outputs[["X-4"]]))
  rv_same(p, "open", rv_whole(p, "sheets tables"))

  a <- ard_rows(p, "analyses", "X-9")
  a$label[a$analysis_id == "TOT"] <- "Total"
  p <- set_ard_rows(p, "analyses", "X-9", a)
  rv_same(p, "ARD rows")
  p <- set_report_population(p, "14.1.1", "FAS")
  rv_same(p, "analysis set")
  p <- .spec_set_item(p, "14.1.2", "plan_paginate_rows", list(max_rows = 20))
  rv_same(p, "a card")
  p <- set_study_token(p, "STATUS", "FINAL")
  rv_same(p, "study token")
  p <- set_study_codelist(p, "SEXL", data.frame(value = c("M", "F"), label = c("Men", "Women")))
  rv_same(p, "study list")
  l <- lf_rows(p, "listings", "X-1")
  l$sort <- "USUBJID"
  p <- set_lf_rows(p, "listings", "X-1", l)
  rv_same(p, "listing")
  p <- set_report_process_code(p, "X-9", "ard <- ard")
  rv_same(p, "own processing")
  p <- add_output(p, "X-7", description = "New", population = "SAF")
  rv_same(p, "new report")
  p <- rename_output(p, "X-2", "X-6")
  rv_same(p, "renamed")
  p <- remove_output(p, "14.1.4")
  rv_same(p, "removed")
})

# the groups converted by `expr`, one name a report and group
rv_groups_of <- function(expr) {
  got <- character()
  real <- .rv_convert
  testthat::local_mocked_bindings(.rv_convert = function(study, outs, id, groups) {
    got <<- c(got, groups)
    real(study, outs, id, groups)
  }, .package = "tflplanner")
  force(expr)
  got
}
# ... and the reports converted (the calls)
rv_converted <- function(expr) {
  n <- 0L
  real <- .rv_convert
  testthat::local_mocked_bindings(.rv_convert = function(study, outs, id, groups) {
    n <<- n + 1L
    real(study, outs, id, groups)
  }, .package = "tflplanner")
  force(expr)
  n
}
# how often tflspec's check of a table runs in `expr`
rv_checked <- function(expr) {
  n <- 0L
  real <- tflspec:::.sheets_said
  testthat::local_mocked_bindings(.sheets_said = function(...) {
    n <<- n + 1L
    real(...)
  }, .package = "tflspec")
  force(expr)
  n
}

test_that("one edit converts its one report, asking again none", {
  s <- rv_sample()
  p <- s$planner
  rv_forget()
  expect_identical(rv_converted(.rows_view(p)), 37L)
  expect_identical(rv_converted(.rows_view(p)), 0L)
  p <- .spec_set_item(p, "14.1.2", "plan_paginate_rows", list(max_rows = 20))
  expect_identical(rv_converted(.sheet_of(p, "layout", "14.1.2")), 1L)
  p <- .spec_set_item(p, "14.1.3", "plan_paginate_rows", list(max_rows = 20))
  # (14.1.3, and 14.1.2's other groups: only its table sheets were asked)
  expect_identical(rv_converted(.rows_view(p)), 2L)
  expect_identical(rv_converted(.rows_view(p)), 0L)
  rv_forget()
  expect_identical(rv_converted(.ard_of(p, "analyses", "14.1.1")), 1L)
  expect_identical(rv_converted(.lf_of(p, "listings", "16.2.1")), 1L)
  expect_identical(rv_converted(.sheet_of(p, "report", NA_character_)), 0L)
})

test_that("a change of the study's templates, defaults, code lists or tokens is seen at once", {
  s <- rv_study()
  p <- s$planner
  .rows_view(p)

  p <- set_study_token(p, "STATUS", "FINAL")
  d <- .sheet_of(p, "tokens", NA_character_)
  expect_identical(d$value[d$name == "STATUS"], "FINAL")
  p <- set_study_codelist(p, "SEXL", data.frame(value = c("M", "F"), label = c("Men", "Women")))
  expect_identical(.sheet_of(p, "codelists", "X-4")$label, c("Men", "Women"))

  # the study's copy of its series: the same planner, a template file changed
  s$planner <- p
  s <- suppressMessages(save_study(s))
  p <- s$planner
  before <- .ard_of(p, "analyses", "X-2")
  f <- file.path(s$path, "spec", "series", "tflspec_v1", "templates", "t_summary.yml")
  lines <- readLines(f, encoding = "UTF-8")
  at <- grep("median", lines, fixed = TRUE)
  expect_gt(length(at), 0L)
  writeLines(gsub("median", "geomean", lines, fixed = TRUE), f, useBytes = TRUE)
  after <- .ard_of(p, "analyses", "X-2")
  expect_false(identical(after, before))
  outs <- p$spec$outputs["X-2"]
  fresh <- .planner_from_spec(.spec_study_lean(p$spec$study, outs), outs)
  d <- fresh$ard$analyses
  d <- d[!is.na(d$output_id) & d$output_id == "X-2", ]
  rownames(d) <- NULL
  expect_identical(after, d)

  # spec/defaults.yml changed on disk and read again (the template as it was: a
  # planner opened again keeps the rows it was saved with for what has not changed)
  writeLines(lines, f, useBytes = TRUE)
  d <- file.path(s$path, "spec", "defaults.yml")
  writeLines(sub("label: Women", "label: Girls", readLines(d, encoding = "UTF-8"), fixed = TRUE), d, useBytes = TRUE)
  p2 <- suppressMessages(open_study(s$meta$study_id))$planner
  expect_true("Girls" %in% .sheet_of(p2, "codelists", "X-4")$label)
  rv_same(p2, "defaults")
})

test_that("a reader converts its own group alone; the table group only when asked for it", {
  s <- rv_sample()
  p <- s$planner
  rv_forget()
  id <- "14.1.1"
  expect_identical(rv_checked({
    expect_identical(rv_groups_of(.ard_of(p, "analyses", id)), "ard")
    expect_identical(rv_groups_of(.sheet_of(p, "report", id)), "report")
    expect_identical(rv_groups_of(.sheet_of(p, "footnotes", id)), character())
    expect_identical(rv_groups_of(.sheet_of(p, "codelists", id)), "codelists")
    expect_identical(rv_groups_of(.lf_of(p, "listings", id)), "listing")
    expect_identical(rv_groups_of(.fig_of(p, id)), "figures")
  }), 0L)
  expect_identical(rv_groups_of(.sheet_of(p, "layout", id)), "content")
  expect_identical(rv_groups_of(.sheet_of(p, "tables", id)), character())
  # the whole view without the table sheets: no table checked, the other
  # sheets as in the whole view
  rv_forget()
  others <- setdiff(.rv_groups, "content")
  expect_identical(rv_checked(narrow <- .rows_view(p, others)), 0L)
  whole <- NULL
  expect_identical(rv_groups_of(whole <- .rows_view(p)), rep("content", 37L))
  content <- names(whole$sheets)[vapply(names(whole$sheets), function(x) .rv_group("sheets", x) == "content", NA)]
  keep <- setdiff(names(whole$sheets), content)
  expect_identical(narrow$sheets[keep], whole$sheets[keep])
  for (k in setdiff(names(whole), "sheets")) expect_identical(narrow[[k]], whole[[k]], label = k)
})

# A report's ARD rows as .ard_of() gives them have the columns that report
# opens alone; filtered out of the planner's they have every report's, blank
test_that("a report's ARD fingerprints are the same from its own rows", {
  s <- rv_study()
  p <- s$planner
  # (a few of each: with condition rows or calls of their own, without, the
  # reports written here)
  open <- unique(stats::na.omit(c(p$ard$conditions$output_id, p$ard$ards$output_id)))
  ids <- intersect(c(utils::head(open, 2L), "X-9", "X-2", "X-3", "14.1.1"), .ard_report_ids(p))
  expect_gt(length(ids), 3L)
  narrower <- FALSE
  for (id in ids) {
    ard <- p$ard
    for (sh in names(ard)) {
      own <- .ard_of(p, sh, id)
      if ("output_id" %in% names(own)) own <- .rv_bind(own[0L, , drop = FALSE], list(.ard_of(p, sh, NA_character_), own))
      ard[[sh]] <- own
      narrower <- narrower || ncol(own) < ncol(p$ard[[sh]])
    }
    made <- s
    made$planner$ard <- structure(ard, class = class(p$ard))
    expect_identical(.ard_hash_variants(made, id), .ard_hash_variants(s, id), label = id)
  }
  # (the study opens columns: the two ways did differ)
  expect_true(narrower)
})
