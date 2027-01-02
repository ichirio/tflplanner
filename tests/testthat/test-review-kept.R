# The review's rows are kept while all it reads is the same (.review_key()): a
# save alone keeps them, a change of anything read makes them again

skip_on_cran()
skip_if_quick()  # slow: it writes and opens the sample study (helper.R)

.rk_study <- function(env = parent.frame()) {
  home <- local_home(env)
  suppressMessages(sample_study_copy(home))
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  suppressMessages(save_study(s, home = home))
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  .use_study(s$path)
  s
}
# How often the rules ran for `expr` (in place of them: no rows)
.rk_ran <- function(expr) {
  n <- 0L
  local_mocked_bindings(.review_planner = function(p, facts = NULL) {
    n <<- n + 1L
    .review_bind(NULL)
  })
  force(expr)
  n
}
.rk_look <- function(s, data = "cached") invisible(study_review(s, data = data, lang = "en"))
dm <- "T-14-1-3"

test_that("a save alone keeps the review's rows, and they are the ones made anew", {
  # covr writes its counts into the library meanwhile, and the rules run again
  skip_on_covr()
  s <- .rk_study()
  s$planner <- .set_report_info(s$planner, dm, "OUTPUT_LABEL", "Another label")
  s$planner <- set_ard_rows(s$planner, "populations", "",
                            s$planner$ard$populations[-1L, , drop = FALSE])
  was <- study_review(s, data = "cached", lang = "en")
  expect_true("R05" %in% was$rule)
  expect_identical(.rk_ran(s <- suppressMessages(save_study(s))), 0L)
  # (what the save leaves, and its stamps of another time)
  s$planner$spec$study$study$updated <- "2001-01-01 00:00:00"
  expect_identical(.rk_ran(kept <- study_review(s, data = "cached", lang = "en")), 0L)
  .review_memo$planner_key <- NULL
  expect_equal(study_review(s, data = "cached", lang = "en"), kept)
  expect_equal(kept, was)
  # the study's title edited and saved: no rule reads its words
  s$meta$title <- "Another title"
  s <- suppressMessages(save_study(s))
  expect_identical(.rk_ran(.rk_look(s)), 0L)
  # ... but whether there is one
  s$planner <- .spec_set_study_value(s$planner, "title", NULL)
  expect_identical(.rk_ran(.rk_look(s)), 1L)
})

test_that("each edit of the definition has the rules run again", {
  s <- .rk_study()
  p <- s$planner
  study <- function(f) .spec_study_edit(p, f)
  o <- p$spec$outputs[[dm]]
  o$note <- "another"
  changed <- list(
    view = .set_report_info(p, dm, "OUTPUT_LABEL", "Another label"),
    report = .spec_set_output(p, dm, o),
    removed = remove_output(p, dm),
    set = study(function(st) {
      st$data$populations[[1L]]$label <- "Another set"
      st
    }),
    dataset = study(function(st) {
      st$data$datasets[[1L]]$path <- "other/file.xpt"
      st
    }),
    codelist = set_study_codelist(p, "SEX", data.frame(value = c("M", "F"), label = c("Men", "Women"))),
    setting = .spec_set_study_value(p, c("settings", "treatment"), "TRT01A"),
    token = set_study_token(p, "COMPANY", "Another company"),
    series = .spec_set_study_cells(p, utils::modifyList(.cells_study(p), list(default = "{n} of {N}"))))
  for (k in names(changed)) {
    .rk_ran(.rk_look(s))
    x <- s
    x$planner <- changed[[k]]
    expect_identical(.rk_ran(.rk_look(x)), 1L, info = k)
    expect_identical(.rk_ran(.rk_look(x)), 0L, info = k)
  }
})

test_that("each file and setting the review reads beside the definition has the rules run again", {
  s <- .rk_study()
  look <- function() .rk_look(s)
  again <- function(what) {
    expect_identical(.rk_ran(look()), 1L, info = what)
    expect_identical(.rk_ran(look()), 0L, info = what)
  }
  .rk_ran(look())
  # the study's copy of its series: a template, the methods, the statistics, an R file
  copy <- list.files(file.path(s$path, "spec", "series"), recursive = TRUE, full.names = TRUE)
  for (f in c("style_table[.]yml$", "ard_methods[.]yml$", "ard_statistics[.]yml$")) {
    at <- grep(f, copy, value = TRUE)[1L]
    writeLines(c(readLines(at, encoding = "UTF-8"), "# another line"), at, useBytes = TRUE)
    again(f)
  }
  r <- file.path(dirname(grep("ard_methods[.]yml$", copy, value = TRUE)[1L]), "R", "another.R")
  dir.create(dirname(r), showWarnings = FALSE)
  writeLines("another_fn <- function(x) x", r)
  again("R/")
  # a report's ARD
  f <- file.path(s$path, .report_ard_rel(dm))
  ard <- cards::ard_categorical(data.frame(SEX = c("M", "F")), variables = "SEX")
  ard$output_id <- dm
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  saveRDS(ard, f)
  again("an ARD")
  # a data file: its facts are those of the file before
  d <- s$planner$ard$datasets
  d <- .data_file(s$path, d$path[match("ADSL", d$dataset)])
  expect_true(file.exists(d))
  study_review(s, data = "read", lang = "en")
  Sys.setFileTime(d, Sys.time() + 60)
  again("a data file")
  # the packages: one of the makers, and any other (its library's folder)
  was <- .code_hash_rec$builds
  .code_hash_rec$builds[["tflspec"]] <- "another build"
  again("a package's version")
  .code_hash_rec$builds <- was
  libs <- .libPaths()
  .libPaths(c(withr_tempdir(), libs))
  again("the libraries")
  .libPaths(libs)
  look()
  old <- options(tflspec.another = TRUE)
  again("an option")
  options(old)
  look()
  local({
    local_mocked_bindings(tflplanner_language = function() "ja")
    again("the language")
  })
  # no study open: what the packages and the standards are is not followed, nothing is kept
  .use_study(NULL)
  expect_identical(.rk_ran(look()), 1L)
  expect_identical(.rk_ran(look()), 1L)
})
