# A save of a study whose object is the truth says the study's fields, the two places of
# study_layout() and the save's stamps into the object itself (tflplanner#1513): nothing is
# made again from the view's rows.  Fictional data only.

skip_if_quick()

# how often the view's rows are turned back into a study
nb_count <- function(env = parent.frame()) {
  n <- new.env()
  n$n <- 0L
  run <- .spec_bridge_run
  study <- .spec_bridge_study
  local_mocked_bindings(.spec_bridge_run = function(...) {
    n$n <- n$n + 1L
    run(...)
  }, .spec_bridge_study = function(...) {
    n$n <- n$n + 1L
    study(...)
  }, .env = env)
  n
}

nb_yml <- function(s) readLines(file.path(s$path, "study.yml"), encoding = "UTF-8", warn = FALSE)

# the study with `lines` as its study.yml, taken in
nb_hand <- function(s, lines) {
  writeLines(lines, file.path(s$path, "study.yml"), useBytes = TRUE)
  suppressMessages(reload_from_spec(s$meta$study_id))
}

nb_old <- "updated: '2000-01-01 00:00:00'"

test_that("a new study: its places and stamps are in study.yml, and no row is made back into a study", {
  local_home()
  n <- nb_count()
  s <- suppressMessages(create_study("DMY-001", series = "tflspec_v1", title = "A study"))
  expect_identical(n$n, 0L)
  y <- yaml::yaml.load(paste(nb_yml(s), collapse = "\n"))
  expect_identical(y$settings[c("output_path", "program_dir")],
                   list(output_path = "output/tfl", program_dir = "programs/tfl"))
  expect_identical(y$created, format(Sys.Date()))
  expect_match(y$updated, "^[0-9]{4}-")
  expect_identical(y$tflplanner, as.character(utils::packageVersion("tflplanner")))
  # (`ai:` is written into the file after the save, and the key order is the file's)
  file <- .spec_load(s$path)$study$study
  obj <- s$planner$spec$study$study
  expect_identical(obj[sort(names(obj))], file[sort(setdiff(names(file), "ai"))])
})

test_that("the study's fields saved: their lines alone change, the file's own lines stay, `updated` with them only", {
  local_home()
  s <- suppressMessages(create_study("DMY-001", series = "tflspec_v1", title = "A study", compound = "ACME-1"))
  x <- sub("^updated: .*$", nb_old, nb_yml(s))
  x <- sub("^settings:$", "# above the settings\nsettings:  # inline", x)
  s <- nb_hand(s, c("# a note on the study", x, "# a note at the end"))
  n <- nb_count()
  before <- nb_yml(s)
  s <- suppressMessages(save_study(s))
  expect_identical(nb_yml(s), before)
  s$meta$title <- "Another title"
  s$meta$compound <- NA_character_
  s$meta$description <- "line one\nline two"
  .write_draft(s)
  s <- suppressMessages(save_study(s))
  expect_identical(n$n, 0L)
  after <- nb_yml(s)
  expect_true(all(c("# a note on the study", "# above the settings", "settings:  # inline",
                    "# a note at the end", "title: Another title") %in% after))
  expect_false(any(c(nb_old, "compound: ACME-1") %in% after))
  expect_identical(setdiff(before, after), c("title: A study", "compound: ACME-1", nb_old))
  expect_identical(s$planner$spec$study, .spec_load(s$path)$study)
  again <- suppressMessages(open_study("DMY-001"))
  expect_identical(again$meta$description, "line one\nline two")
  expect_identical(again$spec$status, "same")
})

test_that("a study.yml that does not say the two places: a save after a study edit writes them", {
  local_home()
  s <- suppressMessages(create_study("DMY-001", series = "tflspec_v1", title = "A study"))
  s <- nb_hand(s, grep("^ +(output_path|program_dir):", nb_yml(s), invert = TRUE, value = TRUE))
  s$planner <- set_study_token(s$planner, "COMPANY", "Fictional Pharma")
  n <- nb_count()
  s <- suppressMessages(save_study(s))
  expect_identical(n$n, 0L)
  expect_true(all(c("  output_path: output/tfl", "  program_dir: programs/tfl") %in% nb_yml(s)))
  expect_identical(s$planner$spec$study, .spec_load(s$path)$study)
})

test_that("new_planner(study = ) says the settings in the study's object", {
  p <- new_planner(c(rounding = "r", treatment = "TRT01A", sd_missing = "", output_path = "o"),
                   series = "tflspec_v1")
  expect_identical(p$spec$study$study$settings[c("output_path", "treatment", "sd_missing")],
                   list(output_path = "o", treatment = "TRT01A", sd_missing = ""))
  expect_identical(tflspec::tfl_study_rounding(p$spec$study), "r")
  expect_identical(unname(p$study[c("rounding", "output_path", "treatment", "sd_missing")]),
                   c("r", "o", "TRT01A", ""))
  expect_identical(.planner_body(p), p$spec$base)
})
