# The planner's rows, made from the study's object when asked (R/rows_view.R, tflplanner#1513)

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

test_that("a report's rows asked for alone are its rows of the whole sheet", {
  p <- rv_study()$planner
  expect_true(all(c("X-9", "X-1", "X-2", "X-3", "X-4", "X-5") %in% output_ids(p)))
  whole <- c(as.list(p$sheets), p$ard, p$lf)
  forget_rows()
  # (the columns a report has not are not in its own rows)
  same <- function(d, s, id) {
    w <- whole[[s]]
    if ("output_id" %in% names(w)) w <- w[w$output_id %in% id, , drop = FALSE]
    rownames(w) <- rownames(d) <- NULL
    for (k in setdiff(names(w), names(d))) expect_true(all(is.na(w[[k]])), info = paste(id, s, k))
    expect_identical(d, w[names(d)], info = paste(id, s))
  }
  for (id in c("14.1.1", "14.3.3.1", "14.3.1.1", "16.2.1", "14.2.2.1", "X-9", "X-4", "X-1", NA)) {
    for (s in names(p$sheets)) same(sheet_rows(p, s, id), s, id)
    for (s in names(p$ard)) same(.planner_rows(p, "ard", s, id), s, id)
    for (s in names(p$lf)) same(.planner_rows(p, "lf", s, id), s, id)
  }
  expect_identical(.fig_list(p, "14.2.2.1"), p$fig_designs[["14.2.2.1"]])
})

test_that("the rows of many reports made together are those of each made alone", {
  for (p in list(rv_sample()$planner, rv_study()$planner)) {
    forget_rows()
    m <- .rv_made(p$spec)
    all <- .rv_reports(m, m$ids, .rv_first)
    forget_rows()
    m <- .rv_made(p$spec)
    for (id in m$ids) expect_identical(all[[id]], .rv_reports(m, id, .rv_first)[[id]], info = id)
  }
  # one of them says something: it is known which, and the others have their rows
  p$spec$outputs[["X-9"]]$ard$analyses[[2L]]$name <- "x"
  forget_rows()
  m <- .rv_made(p$spec)
  got <- suppressWarnings(.rv_reports(m, m$ids, .rv_first))
  ids <- setdiff(m$ids, "X-9")
  expect_identical(got[ids], all[ids])
  said <- vapply(m$ids, function(id) length(unlist(.rv_kept$reports[[.rv_at(m, id)]]$said)) > 0L, NA)
  expect_identical(m$ids[said], "X-9")
})

test_that("the rows after each edit are those made anew", {
  p <- rv_study()$planner
  expect_view_of_spec(p, "open")
  a <- ard_rows(p, "analyses", "X-9")
  a$label[a$analysis_id == "TOT"] <- "Total"
  l <- lf_rows(p, "listings", "X-1")
  l$sort <- "USUBJID"
  edits <- list(
    ard = function(p) set_ard_rows(p, "analyses", "X-9", a),
    set = function(p) set_report_population(p, "14.1.1", "FAS"),
    card = function(p) .spec_set_item(p, "14.1.2", "plan_paginate_rows", list(max_rows = 20)),
    token = function(p) set_study_token(p, "STATUS", "FINAL"),
    list = function(p) set_study_codelist(p, "SEXL", data.frame(value = c("M", "F"), label = c("Men", "Women"))),
    listing = function(p) set_lf_rows(p, "listings", "X-1", l),
    process = function(p) set_report_process_code(p, "X-9", "ard <- ard"),
    add = function(p) add_output(p, "X-7", description = "New", population = "SAF"),
    rename = function(p) rename_output(p, "X-2", "X-6"),
    remove = function(p) remove_output(p, "14.1.4"),
    order = function(p) .set_list_order(p, rev(output_ids(p))))
  for (k in names(edits)) {
    p <- edits[[k]](p)
    expect_view_of_spec(p, k)
  }
  expect_identical(ard_rows(p, "analyses", "X-9")$label[3L], "Total")
  expect_identical(sheet_rows(p, "codelists", "X-4")$label, c("Men", "Women"))
  expect_false("14.1.4" %in% p$ard$analyses$output_id)
  expect_identical(p$outputs$output_id[1L], .toc_ids(p$spec$study$toc$outputs)[1L])
})

# the groups converted by `expr`, one name a conversion and group
rv_groups_of <- function(expr) {
  got <- character()
  real <- .rv_convert
  testthat::local_mocked_bindings(.rv_convert = function(study, outs, groups) {
    got <<- c(got, groups)
    real(study, outs, groups)
  }, .package = "tflplanner")
  force(expr)
  got
}
# ... and the conversions
rv_converted <- function(expr) {
  n <- 0L
  real <- .rv_convert
  testthat::local_mocked_bindings(.rv_convert = function(study, outs, groups) {
    n <<- n + 1L
    real(study, outs, groups)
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

test_that("an edit converts no content of any report until somebody asks; asking again makes nothing", {
  p <- rv_sample()$planner
  forget_rows()
  # (the first screen's groups of all reports in one conversion for the reports
  # that name a template, one for the others)
  asked <- rv_groups_of(p$outputs)
  expect_true(all(table(asked) <= 2L), info = paste(asked, collapse = " "))
  expect_setequal(asked, setdiff(.rv_groups, "content"))
  expect_identical(rv_converted(p$outputs), 0L)
  # (the table sheets of all, together too)
  expect_true(rv_converted(p$sheets$layout) %in% 1:2)
  # (the second time the very object is there: nothing is bound, either)
  local({
    testthat::local_mocked_bindings(.rv_bind = function(...) stop("made again"), .rv_reports = function(...) stop("made again"))
    for (k in 1:2) expect_identical(nrow(p$outputs), 37L)
    expect_gt(nrow(p$sheets$layout), 20L)
  })
  expect_identical(rv_checked(p <- .spec_set_item(p, "14.1.2", "plan_paginate_rows", list(max_rows = 20))), 0L)
  expect_false("content" %in% rv_groups_of(p <- set_page_line(p, "14.1.2", "footnotes", "left", 1, "A note")))
  # asked for: that report's, and no other's
  expect_identical(rv_groups_of(sheet_rows(p, "layout", "14.1.2")), "content")
  expect_identical(rv_groups_of(p$sheets$layout), character())
})

test_that("a reader converts its own group alone; the table group only when asked for it", {
  p <- rv_sample()$planner
  forget_rows()
  id <- "14.1.1"
  expect_identical(rv_checked({
    expect_identical(rv_groups_of(ard_rows(p, "analyses", id)), "ard")
    expect_identical(rv_groups_of(sheet_rows(p, "report", id)), "report")
    expect_identical(rv_groups_of(sheet_rows(p, "footnotes", id)), character())
    expect_identical(rv_groups_of(sheet_rows(p, "codelists", id)), "codelists")
    expect_identical(rv_groups_of(.view_lf_rows(p, "listings", id)), "listing")
    expect_identical(rv_groups_of(.fig_list(p, id)), "figures")
    expect_identical(rv_groups_of(sheet_rows(p, "report", NA_character_)), character())
  }), 0L)
  expect_identical(rv_groups_of(sheet_rows(p, "tables", id)), "content")
  expect_identical(rv_groups_of(sheet_rows(p, "layout", id)), character())
})

test_that("a change of the study's templates or defaults is seen when the study is read again", {
  s <- rv_study()
  id <- s$meta$study_id
  before <- ard_rows(s$planner, "analyses", "X-2")
  f <- file.path(s$path, "spec", "series", "tflspec_v1", "templates", "t_summary.yml")
  lines <- readLines(f, encoding = "UTF-8")
  expect_gt(length(grep("median", lines, fixed = TRUE)), 0L)
  writeLines(gsub("median", "p25", lines, fixed = TRUE), f, useBytes = TRUE)
  # (the copy as it is now, the spec's texts as they were)
  after <- ard_rows(.view_of_copy(s$planner, s$path), "analyses", "X-2")
  expect_false(identical(after, before))
  p <- suppressMessages(open_study(id))$planner
  expect_identical(ard_rows(p, "analyses", "X-2"), after)
  expect_view_of_spec(p)

  d <- file.path(s$path, "spec", "defaults.yml")
  writeLines(sub("label: Female", "label: Girls", readLines(d, encoding = "UTF-8"), fixed = TRUE), d, useBytes = TRUE)
  p <- suppressMessages(open_study(id))$planner
  expect_true("Girls" %in% sheet_rows(p, "codelists", "X-4")$label)
})

test_that("a save's stamps are in no row", {
  p <- rv_sample()$planner
  rows <- function(p) list(as.list(p$sheets), p$study, p$ard, p$outputs, p$setup)
  was <- rows(p)
  for (k in c("created", "updated", "tflplanner", "packages")) p$spec$study$study[[k]] <- "STAMP"
  forget_rows()
  expect_identical(rows(p), was)
})

test_that("the rows an ARD edit works on never leave it, also after an error in the middle", {
  p <- rv_sample()$planner
  id <- "14.1.1"
  seen <- NULL
  q <- .ard_edit(p, id, function(d) {
    seen <<- attr(d, "ard_draft")
    a <- ard_rows(d, "analyses", id)
    a$label[1L] <- "Drafted"
    set_ard_rows(d, "analyses", id, a)
  })
  expect_false(is.null(seen))
  expect_null(attr(q, "ard_draft"))
  expect_identical(ard_rows(q, "analyses", id)$label[1L], "Drafted")
  was <- p
  expect_error(.ard_edit(p, id, function(d) {
    d <- set_ard_rows(d, "analyses", id, ard_rows(d, "analyses", id)[0L, ])
    stop("in the middle")
  }), "in the middle")
  expect_identical(p, was)
  expect_null(attr(p, "ard_draft"))
  expect_gt(nrow(ard_rows(p, "analyses", id)), 0L)
})

test_that("a contradiction in a report's analyses is refused at the edit and said at the open; a read never stops", {
  s <- rv_study()
  p <- s$planner
  o <- p$spec$outputs[["X-9"]]
  bad <- list(
    list(o$ard$analyses[[1L]], c(o$ard$analyses[[2L]], list(name = "x"))),
    list(o$ard$analyses[[1L]], modifyList(o$ard$analyses[[2L]], list(label = list(a = list(1, 2))))),
    list(o$ard$analyses[[1L]], modifyList(o$ard$analyses[[2L]], list(analysis_ids = list(SEX = "Q")))))
  why <- c("on a nested item", "is a map of single values", "is a map of its variables")
  for (k in seq_along(bad)) {
    x <- o
    x$ard$analyses <- bad[[k]]
    expect_error(.spec_set_report(p, "X-9", x), why[k])
  }
  # the same written into the file by hand: a problem of the study, as before
  f <- file.path(s$path, "spec", "outputs", "X-9.yml")
  lines <- readLines(f)
  writeLines(append(lines, "    name: x", grep("parent: STACK", lines)), f)
  s2 <- suppressMessages(open_study(s$meta$study_id))
  expect_identical(s2$spec$status, "invalid")
  expect_match(paste(s2$spec$problems$message, collapse = " "), why[1L])
  # rows asked for all the same: none of that report's, the others' there
  p$spec$outputs[["X-9"]]$ard$analyses <- bad[[1L]]
  expect_identical(nrow(ard_rows(p, "analyses", "X-9")), 0L)
  expect_gt(nrow(p$ard$analyses), 50L)
  expect_true("X-9" %in% p$outputs$output_id)
})

test_that("the study's own sheets and the report ids are read without the rows of a report", {
  skip_on_cran()
  s <- rv_sample()
  forget_rows()
  made <- 0L
  real <- .sheets_expand
  testthat::local_mocked_bindings(.sheets_expand = function(study, outputs) {
    made <<- made + length(outputs)
    real(study, outputs)
  })
  p <- s$planner
  ids <- output_ids(p)
  ds <- .study_rows(p, "datasets")
  po <- .study_rows(p, "populations")
  st <- .study_rows(p, "study")
  .datasets_as_delivered(p, s$path)
  expect_identical(made, 0L)
  # the same as the whole's
  expect_identical(list(ds, po, st), unname(p$ard[c("datasets", "populations", "study")]))
  expect_identical(ids, p$outputs$output_id)
  expect_identical(made, length(ids))
})

test_that("no function asks a planner for every report's rows to read the study's own sheets or the ids", {
  dir <- test_path("../../R")
  skip_if_not(file.exists(file.path(dir, "rows_view.R")), "the package's source is not here")
  l <- unlist(lapply(list.files(dir, "[.]R$", full.names = TRUE), function(f) {
    x <- readLines(f, encoding = "UTF-8", warn = FALSE)
    paste0(basename(f), ": ", x[!grepl("^\\s*#", x)])
  }))
  re <- "(planner|\\$p|\\b[xp])\\$(ard\\$(datasets|populations|study)|outputs\\$output_id)\\b"
  expect_identical(setdiff(grep(re, l, value = TRUE, perl = TRUE),
                           "planner.R:   if (inherits(x, \"tflplanner\")) .rv_made(x$spec)$ids else x$outputs$output_id"), character())
})

test_that("a study made with its reports has the rows of them all in the file: the first check makes none", {
  skip_on_cran()
  skip_if_not(all(nzchar(.code_hash_rec$builds)), "a package without a build time keeps none")
  s <- rv_sample()
  f <- .rv_file(.rv_made(s$planner$spec))
  unlink(f)
  for (k in ls(.rv_kept)) assign(k, list(), envir = .rv_kept)
  .rv_make_all(s)
  for (k in ls(.rv_kept)) assign(k, list(), envir = .rv_kept)
  expect_identical(rv_converted(study_review(s, data = "none", ard = FALSE, lang = "en")), 0L)
  # (without the file, in whatever order the groups are asked: a template's items are
  # filled in once a report)
  forget_rows()
  real <- .sheets_expand
  filled <- character()
  testthat::local_mocked_bindings(.sheets_expand = function(study, outputs) {
    filled <<- c(filled, names(outputs))
    real(study, outputs)
  })
  for (g in c("content", "report", "ard", "listing")) .rv_reports(.rv_made(s$planner$spec), output_ids(s$planner), g)
  expect_identical(anyDuplicated(filled), 0L)
  # (the makers of such studies do it)
  expect_true(all(vapply(list(.sample_make, .make_big_study), function(f) ".rv_make_all" %in% all.names(body(f)), NA)))
})

test_that("the reports' rows are kept for the next R session: none is made again, a changed report alone, all by another maker", {
  skip_on_cran()
  skip_if_not(all(nzchar(.code_hash_rec$builds)), "a package without a build time keeps none")
  s <- rv_sample()
  forget_rows()
  # a new session: the file alone is left
  next_session <- function() for (k in ls(.rv_kept)) assign(k, list(), envir = .rv_kept)
  made <- character()
  real <- .sheets_expand
  testthat::local_mocked_bindings(.sheets_expand = function(study, outputs) {
    made <<- c(made, names(outputs))
    real(study, outputs)
  })
  asked <- function(p) {
    made <<- character()
    list(p$outputs, p$ard, p$lf, p$fig_designs)
  }
  p <- s$planner
  ids <- output_ids(p)
  was <- asked(p)
  expect_setequal(made, ids)
  next_session()
  expect_identical(asked(p), was)
  expect_identical(made, character())
  # a check's too, the table sheets with them, made together
  forget_rows()
  r <- study_review(s, data = "none", ard = FALSE, lang = "en")
  next_session()
  made <- character()
  got <- lapply(stats::setNames(nm = table_sheets()), function(k) p$sheets[[k]])
  expect_identical(asked(p), was)
  expect_identical(made, character())
  forget_rows()
  for (id in ids) .rv_reports(.rv_made(p$spec), id)
  expect_identical(lapply(stats::setNames(nm = table_sheets()), function(k) p$sheets[[k]]), got)
  # (the session's own methods, set by a profile, count; the study's during a check do not)
  plain <- .rv_maker()
  expect_identical(.with_study_catalogs(s$path, .rv_maker()), plain)
  withr::with_options(list(tflspec.ard_methods = tflspec::tfl_ard_methods()), {
    expect_false(identical(.rv_maker(), plain))
    expect_identical(.with_study_catalogs(s$path, .rv_maker()), .rv_maker())
  })
  # one report's edit
  forget_rows()
  asked(p)
  next_session()
  q <- .set_report_label(p, ids[3L], "Another title")
  now <- asked(q)
  expect_identical(unique(made), ids[3L])
  expect_identical(now[[1L]]$description[3L], "Another title")
  # a save keeps them as they are then
  s$planner <- q
  s <- suppressMessages(save_study(s))
  next_session()
  s <- open_study(s$meta$study_id)
  expect_identical(asked(s$planner)[[1L]]$description[3L], "Another title")
  expect_identical(made, character())
  # the study's own definition (every report's), another maker, a file that does not read
  next_session()
  asked(.spec_set_study_value(s$planner, c("settings", "treatment"), "TRT02A"))
  expect_setequal(made, ids)
  next_session()
  withr::with_options(list(tflspec.another = "x"), asked(s$planner))
  expect_setequal(made, ids)
  f <- .rv_file(.rv_made(s$planner$spec))
  expect_true(file.exists(f))
  writeLines("no rds", f)
  next_session()
  asked(s$planner)
  expect_setequal(made, ids)
  # a save with no row made leaves the file; a file with no report is none
  next_session()
  was <- tools::md5sum(f)
  .rv_write_file(.rv_made(s$planner$spec))
  expect_identical(tools::md5sum(f), was)
  # whatever else stands there is no file: the same rows, made anew
  good <- readRDS(f)
  bytes <- readBin(f, "raw", file.size(f))
  was <- asked(s$planner)
  one <- function(change) { x <- good; x$reports[[2L]] <- change(x$reports[[2L]]); saveRDS(x, f) }
  bad <- list(
    empty = function() file.create(f),
    "cut off" = function() writeBin(utils::head(bytes, length(bytes) %/% 2L), f),
    "a text" = function() saveRDS("rows", f),
    "no reports" = function() saveRDS(good[c("env", "key")], f),
    "reports empty" = function() { x <- good; x$reports <- list(); saveRDS(x, f) },
    "reports without names" = function() { x <- good; x$reports <- unname(x$reports); saveRDS(x, f) },
    "another version" = function() { x <- good; x$env$builds[1L] <- "before"; saveRDS(x, f) },
    "another definition" = function() { x <- good; x$key <- "x"; saveRDS(x, f) },
    "a report without its key" = function() one(function(r) r["groups"]),
    "a report without groups" = function() one(function(r) r["key"]),
    "a group of another kind" = function() one(function(r) { r$groups$report <- "x"; r }))
  for (k in names(bad)) {
    bad[[k]]()
    next_session()
    expect_identical(asked(s$planner), was, label = k)
    expect_setequal(made, ids)
  }
  saveRDS(good, f)
  next_session()
  expect_identical(asked(s$planner), was)
  expect_identical(made, character())
})
