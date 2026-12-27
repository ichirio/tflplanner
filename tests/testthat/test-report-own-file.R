# A report copied or renamed is the same report: its file line for line, the
# id apart -- for every kind of report of the sample study, as its template
# writes it and converted to code

skip_on_cran()
skip_if_quick()  # slow: it makes and saves the sample study (helper.R)

.own_file <- function(s, id) file.path(s$path, "spec", "outputs", paste0(id, ".yml"))
.own_lines <- function(s, id) readLines(.own_file(s, id), encoding = "UTF-8", warn = FALSE)
.own_kind <- function(p, id) {
  paste(report_info(p, id)$type, paste(p$spec$outputs[[id]]$template$name, collapse = "+"))
}
# the rows of a report in every sheet, its id apart
.own_rows <- function(p, id) {
  d <- c(p$sheets, p$ard[c("analysis_data", .ard_report_sheets)], p$lf)
  lapply(d, function(x) {
    x <- as.data.frame(x[x$output_id %in% id, sort(setdiff(names(x), "output_id")), drop = FALSE])
    rownames(x) <- NULL
    x
  })
}
# `ids`: each copied, then renamed, in one save; read back from the files
.own_same <- function(now, was, to, id, info) {
  i <- grep("^id:", now)
  expect_identical(sub(to, id, now[i], fixed = TRUE), grep("^id:", was, value = TRUE), info = info)
  expect_identical(now[-i], was[-grep("^id:", was)], info = info)
}
# `ids`: each copied, then renamed: its file as a save writes it, its rows.
# `saved`: those written by a save, and read back
.own_check <- function(s, home, say, ids, saved) {
  p <- s$planner
  was <- lapply(stats::setNames(ids, ids), function(id) .own_lines(s, id))
  rows <- lapply(stats::setNames(ids, ids), function(id) .own_rows(p, id))
  copied <- stats::setNames(sprintf("ZC-%d", seq_along(ids)), ids)
  renamed <- stats::setNames(sprintf("ZR-%d", seq_along(ids)), ids)
  # (a copy is written by the same function: every second one here)
  copies <- ids[c(TRUE, FALSE)]
  new <- function(id) c(if (id %in% copies) copied[[id]], renamed[[id]])
  for (id in ids) {
    if (id %in% copies) p <- copy_output(p, id, copied[[id]])
    p <- rename_output(p, id, renamed[[id]])
  }
  sp <- .spec_in_step(p)$spec
  for (id in ids) for (to in new(id)) {
    .own_same(sp$text[[sp$where[[to]]]], was[[id]], to, id, paste(say, id))
    expect_identical(.own_rows(p, to), rows[[id]], info = paste(say, id))
  }
  # (what a removed or renamed report leaves on the sheets another report of
  # that id would take)
  left <- unlist(lapply(p$ard, function(x) x$output_id))
  expect_false(any(ids %in% left))
  q <- p
  for (id in copies) q <- remove_output(q, copied[[id]])
  expect_false(any(copied %in% unlist(lapply(q$ard, function(x) x$output_id))))

  p <- s$planner
  for (id in saved) p <- rename_output(copy_output(p, id, copied[[id]]), id, renamed[[id]])
  s$planner <- p
  s <- suppressWarnings(suppressMessages(save_study(s, home = home)))
  back <- suppressMessages(open_study(s$path, home = home))$planner
  for (id in saved) for (to in c(copied[[id]], renamed[[id]])) {
    .own_same(.own_lines(s, to), was[[id]], to, id, paste("saved,", say, id))
    expect_identical(.own_rows(back, to), rows[[id]], info = paste("saved,", say, id))
  }
}

test_that("2-2-2-2, 2-2-2-3 every kind of report copied or renamed keeps its whole file, as a template and as code", {
  home <- local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE, home = home))
  # a comment, too
  f <- .own_file(s, output_ids(s$planner)[2L])
  y <- readLines(f, encoding = "UTF-8")
  writeLines(append(y, "# checked with the statistician", grep("^id:", y)), f, useBytes = TRUE)
  s <- suppressMessages(open_study(s$path, home = home))
  ids <- output_ids(s$planner)
  ids <- ids[!duplicated(vapply(ids, function(id) .own_kind(s$planner, id), ""))]
  expect_gt(length(ids), 10L)
  expect_true(basename(f) %in% paste0(ids, ".yml"))
  .own_check(s, home, "template", ids, saved = ids[2L])

  # the same study, one report of each template converted to code
  home <- local_home()
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE, home = home))
  p <- .spec_in_step(s$planner)
  for (id in ids) {
    if (!is.null(.tpl_of(p, id))) p <- .tpl_to_code(p, id)
  }
  s$planner <- p
  suppressWarnings(suppressMessages(save_study(s, home = home)))
  s <- suppressMessages(open_study(s$path, home = home))
  # (a converted report is what its file says, read anew too)
  expect_identical(.own_rows(s$planner, ids), .own_rows(.planner_from_yaml(s$path), ids))
  expect_false(any(vapply(ids, function(id) !is.null(.tpl_of(s$planner, id)), NA)))
  # (there is something to lose)
  expect_gt(NROW(s$planner$ard$conditions), 0L)
  expect_gt(NROW(s$planner$ard$ards), 0L)
  has <- function(sh) intersect(ids, s$planner$ard[[sh]]$output_id)
  .own_check(s, home, "code", ids, saved = unique(c(has("conditions")[1L], has("ards")[1L], "14.2.2.1")))
})

test_that("a report whose rows say all its file does is copied without the study bridged whole; one with a comment keeps it", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  f <- file.path(s$path, "spec", "outputs", "T-14-1-2.yml")
  writeLines(c("# checked by hand", readLines(f, encoding = "UTF-8")), f)
  p <- suppressMessages(open_study(s$meta$study_id))$planner
  whole <- 0L
  real <- .spec_bridge
  local_mocked_bindings(.spec_bridge = function(..., only = NULL) {
    if (is.null(only)) whole <<- whole + 1L
    real(..., only = only)
  })
  a <- copy_output(p, "T-14-1-1", "T-14-1-8")
  a <- copy_output(a, "T-14-1-1", "T-14-1-9")
  a <- rename_output(a, "T-14-1-9", "T-14-1-7")
  expect_identical(whole, 0L)
  b <- copy_output(a, "T-14-1-2", "T-14-1-6B")
  expect_true("# checked by hand" %in% .spec_in_step(b)$spec$text[["spec/outputs/T-14-1-6B.yml"]])
  same <- function(id) sub("^id:.*$", "id:", .spec_in_step(a)$spec$text[[paste0("spec/outputs/", id, ".yml")]])
  expect_identical(same("T-14-1-8"), same("T-14-1-1"))
})
