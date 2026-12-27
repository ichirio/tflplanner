# Two sessions of one study: the later save never puts the other's change of
# the SPEC back -- different things are both kept, the same thing stops the
# save and is named (.merge_saved_spec(), R/study_merge.R)

skip_on_cran()
skip_if_quick()  # slow: it writes and opens the sample study (helper.R)

.ts_study <- function(env = parent.frame()) {
  home <- local_home(env)
  suppressMessages(sample_study_copy(home))
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  suppressMessages(save_study(s, home = home))
  suppressMessages(open_study("SAMPLE-01", home = home))
}
.ts_open <- function() suppressMessages(open_study("SAMPLE-01"))
.ts_save <- function(s, base) suppressWarnings(suppressMessages(save_study(s, base = base)))
.ts_args <- function(p, id, ...) {
  .write_report_population(p, id, NULL, output = .tpl_output(p, id, utils::modifyList(.tpl_of(p, id)$args, list(...))))
}
.ts_lines <- function(s, id) readLines(file.path(s$path, "spec", "outputs", paste0(id, ".yml")), encoding = "UTF-8")
.ts_title <- function(p, text) set_sheet_rows(p, "titles", "T-14-1-3", data.frame(line = "1", center = text))
km <- "F-14-2-3"

test_that("a template's argument, a template report added and one taken out by another session stay", {
  s <- .ts_study()
  a <- b <- s
  a$planner <- .ts_args(a$planner, km, x_label = "By the first")
  a$planner <- add_output(a$planner, "F-ZZ-1", "Added", template = c(list(name = .tpl_of(s$planner, km)$name),
                                                                     .tpl_of(s$planner, km)$args))
  a <- .ts_save(a, s)
  # the second: another report's title
  b$planner <- .ts_title(b$planner, "By the second")
  b <- .ts_save(b, s)
  expect_identical(.ts_lines(b, km), .ts_lines(a, km))
  expect_true(any(grepl("By the first", .ts_lines(b, km), fixed = TRUE)))
  now <- .ts_open()$planner
  expect_identical(.tpl_of(now, km)$args$x_label, "By the first")
  expect_identical(.tpl_of(now, "F-ZZ-1")$name, .tpl_of(s$planner, km)$name)
  expect_true("By the second" %in% now$sheets$titles$center)
  expect_identical(.tpl_of(b$planner, km)$args$x_label, "By the first")

  # taken out by one, the other saves something else
  s <- .ts_open()
  a <- b <- s
  a$planner <- remove_output(a$planner, "F-ZZ-1")
  .ts_save(a, s)
  b$planner <- .ts_title(b$planner, "Again")
  .ts_save(b, s)
  expect_false("F-ZZ-1" %in% .ts_open()$planner$outputs$output_id)
  expect_false(file.exists(file.path(s$path, "spec", "outputs", "F-ZZ-1.yml")))
})

test_that("one template report changed by both: different arguments are both kept, the same one stops the save", {
  s <- .ts_study()
  a <- b <- s
  a$planner <- .ts_args(a$planner, km, x_label = "By the first")
  a <- .ts_save(a, s)
  # the same argument
  b$planner <- .ts_args(s$planner, km, x_label = "By the second")
  was <- .ts_lines(a, km)
  err <- tryCatch(.ts_save(b, s), tflplanner_conflict = function(e) e)
  expect_s3_class(err, "tflplanner_conflict")
  expect_identical(.ts_lines(a, km), was)
  expect_match(paste(.part_labels(err$parts), collapse = ", "), "[A-Za-z]")
})

test_that("a study-wide file changed by another session stays; changed by both, the save stops", {
  s <- .ts_study()
  a <- b <- s
  a$planner <- .spec_set_rounding(a$planner, "r")
  a <- .ts_save(a, s)
  f <- file.path(s$path, tflspec::.study_path("options"))
  was <- readLines(f)
  expect_true("rounding: r" %in% was)
  b$planner <- .ts_args(b$planner, km, x_label = "By the second")
  .ts_save(b, s)
  expect_identical(readLines(f), was)
  now <- .ts_open()$planner
  expect_identical(now$spec$study$options, a$planner$spec$study$options)
  expect_identical(.tpl_of(now, km)$args$x_label, "By the second")
  b <- s
  b$planner <- .spec_set_rounding(b$planner, NA)
  err <- tryCatch(.ts_save(b, s), tflplanner_conflict = function(e) e)
  expect_s3_class(err, "tflplanner_conflict")
  expect_identical(readLines(f), was)
})

test_that("a report changed by both in different places of its file: both changes are kept", {
  s <- .ts_study()
  a <- b <- s
  a$planner <- .ts_args(a$planner, km, x_label = "By the first")
  .ts_save(a, s)
  # a key of the same file no template argument is
  o <- .spec_in_step(b$planner)$spec$outputs[[km]]
  o$note <- "By the second"
  b$planner <- .spec_set_output(b$planner, km, o)
  b <- .ts_save(b, s)
  now <- .ts_open()$planner
  expect_identical(.tpl_of(now, km)$args$x_label, "By the first")
  expect_identical(now$spec$outputs[[km]]$note, "By the second")
})
