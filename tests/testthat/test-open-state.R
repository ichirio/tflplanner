# Opening a study compares the files with the state (#1126): the files are
# the source.
skip_on_cran()

state_edit <- function(id, home, edit) {
  f <- .state_file(id, home)
  st <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  writeLines(enc2utf8(.json(edit(st))), f, useBytes = TRUE)
  if (exists(f, envir = .state_seen)) rm(list = f, envir = .state_seen)
}

# the sample study with a report of one condition (a row of the sheet
# conditions) and a shift table (rows of the sheet ards), saved
state_study <- function(home) {
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(sample_study_copy(home))
  f <- file.path(home, "T-WOMEN.yml")
  writeLines(c("spec_version: 3", "id: T-WOMEN", "kind: table", "label: Women",
               "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
               "data:", "  - {id: adsl_sub, from: ADSL, population: SAF}",
               "analysis:", "  - id: WOMEN", "    label: Women", "    method: cards::ard_tabulate",
               "    data: adsl_sub", "    variables: [TRT01A]", "    params: [where]", "    conditions:",
               "      - {where: !r 'SEX == \"F\"'}"), f)
  p <- .spec_add_output(.spec_ensure(s$planner), tflspec::tfl_read_output(f))
  p <- .spec_add_output(p, tflspec::tfl_output("T-SHIFT", "table", template = .tpl_write_args(
    list(name = "tflspec_v1/t_shift"),
    list(population = "SAF", from = "ADVS", by = "TRT01A"))))
  s$planner <- p
  suppressMessages(save_study(s, home = home))
}

test_that("a fresh save opens as it is, without the files being written again to compare", {
  skip_on_cran()
  home <- local_home()
  s <- state_study(home)
  local_mocked_bindings(.yaml_normal = function(s) stop("not needed"))
  o <- suppressMessages(open_study(s$meta$study_id))
  expect_identical(o$spec$status, "same")
  expect_false(is.null(o$planner$spec))
})

test_that("a state that disagrees with the files in an analysis sheet opens as the files say", {
  skip_on_cran()
  home <- local_home()
  s <- state_study(home)
  id <- s$meta$study_id
  f <- .state_file(id, home)
  kept <- readBin(f, "raw", file.size(f))
  want <- .rows_by_report(suppressMessages(open_study(id)))$planner$ard
  none <- function(d) lapply(d, function(v) list())
  edits <- list(
    analyses = function(st) {
      st$planner$ard$analyses$label[[1L]] <- "Not what the files say"
      st
    },
    conditions = function(st) {
      st$planner$ard$conditions <- none(st$planner$ard$conditions)
      st
    },
    ards = function(st) {
      st$planner$ard$ards <- none(st$planner$ard$ards)
      st
    },
    analysis_data = function(st) {
      st$planner$ard$analysis_data$where[[1L]] <- "AGE > 200"
      st
    })
  for (sheet in names(edits)) {
    expect_gt(nrow(want[[sheet]]), 0L, label = sheet)
    writeBin(kept, f)
    state_edit(id, home, edits[[sheet]])
    expect_message(o <- open_study(id), "did not agree", info = sheet)
    expect_identical(o$spec$status, "restated", info = sheet)
    expect_true(paste0("ard:", sheet) %in% o$spec$parts, info = sheet)
    expect_identical(.rows_by_report(o)$planner$ard[[sheet]], want[[sheet]], info = sheet)
    expect_false(identical(o$spec$was$planner$ard[[sheet]], want[[sheet]]), info = sheet)
    expect_message(o <- open_study(id), NA)
    expect_identical(o$spec$status, "same", info = sheet)
  }
})

test_that("a program written from the wrong state is not current, and the next save writes it again", {
  skip_on_cran()
  home <- local_home()
  s <- state_study(home)
  id <- s$meta$study_id
  prog <- file.path(s$path, "programs/ard/T-WOMEN.R")
  good <- readLines(prog)
  expect_true(any(grepl("SEX == \"F\"", good, fixed = TRUE)))
  state_edit(id, home, function(st) {
    st$planner$ard$conditions <- lapply(st$planner$ard$conditions, function(v) list())
    st
  })
  writeLines(gsub("SEX == \"F\"", "TRUE", good, fixed = TRUE), prog)
  o <- suppressMessages(open_study(id))
  expect_identical(o$spec$status, "restated")
  suppressMessages(save_study(o, home = home, base = o))
  expect_true(any(grepl("SEX == \"F\"", readLines(prog), fixed = TRUE)))
})

test_that("files that do not read never win: the state is kept and nothing is saved over them", {
  skip_on_cran()
  home <- local_home()
  s <- state_study(home)
  id <- s$meta$study_id
  broken <- file.path(s$path, "spec/outputs/T-WOMEN.yml")
  writeLines("id: [", broken)
  # (the record is of the broken file itself)
  state_edit(id, home, function(st) {
    st$files <- .spec_fingerprints(s$path)
    st
  })
  f <- .state_file(id, home)
  was <- unname(tools::md5sum(f))
  o <- suppressWarnings(suppressMessages(open_study(id)))
  expect_identical(o$spec$status, "invalid")
  expect_true(any(grepl("T-WOMEN", paste(o$spec$problems$file, o$spec$problems$message))))
  expect_identical(unname(tools::md5sum(f)), was)
  expect_error(suppressMessages(save_study(o, home = home)), class = "tflplanner_spec_invalid")
  expect_identical(readLines(broken), "id: [")

  # a file that cannot be read
  skip_on_os("windows")
  Sys.chmod(broken, "000")
  on.exit(Sys.chmod(broken, "644"), add = TRUE)
  skip_if(file.access(broken, 4L) == 0L, "read all the same (root)")
  o <- suppressWarnings(suppressMessages(open_study(id)))
  expect_identical(o$spec$status, "invalid")
  expect_true(any(grepl("T-WOMEN", paste(o$spec$problems$file, o$spec$problems$message))))
  expect_identical(unname(tools::md5sum(f)), was)
})
