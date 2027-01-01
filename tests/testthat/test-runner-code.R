# The runner of the official runs (tfl_runner_code(), moved from tflspec): the
# base-R file tflplanner ships and the manifest of the study's programs that
# goes in front of it.  Fictional data only; nothing is written outside
# tempdir().

runner_manifest <- function() {
  list(
    root = "runs",
    study = "S-1",
    spec = "spec",
    programs = list(
      ard = c("programs/ard/ard_t_demo.R", "programs/ard/ard_t_ae.R"),
      tfl = c("programs/tfl/t_demo.R", "programs/tfl/t_ae.R")),
    ard_outputs = c(ard_t_demo.R = "T-1", ard_t_ae.R = "T-2"),
    report_ids = c(`programs/tfl/t_demo.R` = "T-1",
                   `programs/tfl/t_ae.R` = "T-2"),
    needs = list(`programs/tfl/t_ae.R` = "T-1"),
    unresolved = c(`programs/tfl/t_demo.R` = "no source"),
    sets = list(main = c("T-1", "T-2")),
    outputs = list(`programs/tfl/t_demo.R` = "output/tfl/t_demo.rtf",
                   `programs/tfl/t_ae.R` = c("output/tfl/t_ae.rtf",
                                             "output/tfl/t_ae.pdf")),
    support = list(ard = "programs/ard/setup.R",
                   tfl = c("programs/tfl/setup.R", "spec/study.yml"),
                   all = character()),
    data = list(`programs/ard/ard_t_demo.R` = "data/adsl.csv",
                `programs/ard/ard_t_ae.R` = character()),
    data_vars = c(`data/adsl.csv` = "path_adam"),
    data_dirs = c(adam = "data/adam", sdtm = "data/sdtm", other = "data/other"),
    sources = "programs/ard/functions/f.R",
    check_code = c("programs/company_setup.R", "programs/study_user.R"),
    kind = "run",
    paths = list())
}

# a manifest with every field filled
runner_manifest_full <- function() {
  list(
    root = "runs", study = "S-1", spec = "spec",
    programs = list(ard = c("programs/ard/ard_a.R", "programs/ard/ard_b.R"),
                    tfl = c("programs/tfl/t_a.R", "programs/tfl/t_b.R")),
    ard_outputs = c(ard_a.R = "T-A", ard_b.R = "T-B"),
    report_ids = c(`programs/tfl/t_a.R` = "T-A", `programs/tfl/t_b.R` = "T-B"),
    needs = list(`programs/tfl/t_b.R` = c("T-A", "T-C")),
    unresolved = c(`programs/tfl/t_a.R` = "no source"),
    sets = list(main = c("T-A", "T-B")),
    outputs = list(`programs/tfl/t_a.R` = "output/tfl/t_a.rtf",
                   `programs/tfl/t_b.R` = c("output/tfl/t_b.rtf", "output/tfl/t_b.pdf")),
    support = list(ard = "programs/ard/setup.R",
                   tfl = c("programs/tfl/setup.R", "spec/study.yml"),
                   all = "renv.lock"),
    data = list(`programs/ard/ard_a.R` = c("data/adam/adsl.csv", "data/adam/adae.csv")),
    data_vars = c(`data/adam/adsl.csv` = "path_adam", `data/other/x.csv` = ""),
    data_dirs = c(adam = "data/adam", sdtm = "data/sdtm", other = "data/other"),
    sources = c("programs/ard/functions/f.R", "input/x.csv"),
    check_code = c("programs/company_setup.R", "programs/study_user.R"),
    kind = "run", paths = list())
}

# a manifest of one report
runner_manifest_min <- function() {
  list(
    root = "runs", study = "S-1", spec = "spec",
    programs = list(ard = "programs/ard/ard_t1.R", tfl = "programs/tfl/t1.R"),
    ard_outputs = c(ard_t1.R = "T-1"),
    report_ids = c(`programs/tfl/t1.R` = "T-1"),
    needs = list(), unresolved = character(), sets = list(),
    outputs = list(`programs/tfl/t1.R` = "output/tfl/t1.rtf"),
    support = list(ard = character(), tfl = character(), all = character()),
    data = list(), data_vars = character(), data_dirs = c(adam = "data/adam"),
    sources = character(), check_code = character(), kind = "run", paths = list())
}

runner_head <- function(m) {
  code <- tfl_runner_code(m)
  env <- new.env(parent = baseenv())
  eval(parse(text = code[seq_len(which(code == "")[[1L]] - 1L)]), envir = env)
  env
}

test_that("tfl_runner_file() is the shipped runner", {
  f <- tfl_runner_file()
  expect_true(nzchar(f))
  expect_true(file.exists(f))
  expect_identical(basename(dirname(f)), "batch")
  expect_identical(basename(f), "runner.R")
})

test_that("tfl_runner_code(): the head, then the runner's lines", {
  code <- tfl_runner_code(runner_manifest())
  runner <- readLines(tfl_runner_file(), warn = FALSE, encoding = "UTF-8")
  n <- length(code) - length(runner)
  expect_gt(n, 10L)
  expect_identical(utils::tail(code, length(runner)), runner)
  head_lines <- code[seq_len(n)]
  expect_match(head_lines[[1L]], "^# ---- the study's programs")
  expect_identical(head_lines[[2L]], ".batch_root <- \"runs\"")
  expect_identical(head_lines[[3L]], ".batch_study <- \"S-1\"")
  expect_identical(head_lines[[4L]], ".batch_spec <- \"spec\"")
  # (the study ARD's place is fixed: no field names it)
  expect_false(any(startsWith(head_lines, ".batch_ard ")))
  expect_identical(head_lines[[n]], "")
  for (nm in c("programs", "ard_outputs", "report_ids", "needs", "unresolved", "sets",
               "outputs", "support", "data", "data_vars", "data_dirs", "sources",
               "check_code", "kind", "paths")) {
    expect_true(any(startsWith(head_lines, paste0(".batch_", nm, " <- "))), nm)
  }
  # no call line: the caller adds it
  expect_false(any(grepl("^run_batch[(]", code)))
})

test_that("tfl_runner_code(): kind and paths are checked", {
  m <- runner_manifest()
  m$kind <- "other"
  expect_error(tfl_runner_code(m), "manifest[$]kind`")
  m <- runner_manifest()
  m$paths <- list(data = c(ADSL = "a.rds"))
  expect_error(tfl_runner_code(m), "manifest[$]paths`.*run")
  m$kind <- "preview"
  expect_no_error(tfl_runner_code(m))
  m$paths <- list(data = "a.rds")
  expect_error(tfl_runner_code(m), "manifest[$]paths`.*named")
  m$paths <- list(elsewhere = "a")
  expect_error(tfl_runner_code(m), "manifest[$]paths`")
  m$paths <- list(output = c("a", "b"))
  expect_error(tfl_runner_code(m), "manifest[$]paths`.*output")
})

test_that("tfl_runner_code(): a study with no programs still gives the head", {
  m <- runner_manifest()
  m$programs <- list(ard = character(), tfl = character())
  m$ard_outputs <- character()
  m$report_ids <- character()
  m$needs <- list()
  m$unresolved <- character()
  m$sets <- list()
  m$outputs <- list()
  m$data <- list()
  code <- tfl_runner_code(m)
  expect_true(".batch_report_ids <- character()" %in% code)
  expect_true(".batch_needs <- list()" %in% code)
})

test_that("the runner picks reports by name in a study with no ARD program, or no report program", {
  # a study of figures and listings alone: nothing makes an ARD
  plan <- function(m, ...) {
    env <- new.env()
    eval(parse(text = tfl_runner_code(m)), env)
    env$.batch_plan(c("ard", "tfl"), c(...))
  }
  m <- runner_manifest()
  m$needs <- list()
  m$unresolved <- character()
  no_ard <- m
  no_ard$programs$ard <- character()
  no_ard$ard_outputs <- character()
  for (name in c("T-2", "t_ae.R", "t_ae")) {
    got <- plan(no_ard, name)$selected
    expect_length(got$ard, 0L)
    expect_identical(got$tfl, "programs/tfl/t_ae.R")
  }
  # (the whole study, one left out, a named batch: no missing value among them)
  expect_identical(plan(no_ard)$selected, no_ard$programs)
  left <- plan(no_ard, "--exclude=T-2")
  expect_identical(left$selected$tfl, "programs/tfl/t_demo.R")
  expect_identical(left$excluded, "programs/tfl/t_ae.R")
  expect_identical(plan(no_ard, "--batch=main")$selected, no_ard$programs)
  expect_error(plan(no_ard, "T-9"), "The name 'T-9' stands for no output.", fixed = TRUE)
  no_tfl <- m
  no_tfl$programs$tfl <- character()
  no_tfl$report_ids <- character()
  no_tfl$outputs <- list()
  expect_identical(plan(no_tfl, "T-2")$selected$ard, "programs/ard/ard_t_ae.R")
  # with both: the id, and each program's own name, as before
  expect_identical(plan(m, "T-2")$selected, list(ard = "programs/ard/ard_t_ae.R", tfl = "programs/tfl/t_ae.R"))
  expect_identical(plan(m, "ard_t_ae", "T-2")$selected$tfl, "programs/tfl/t_ae.R")
})

test_that("tfl_runner_code(): an empty element stays character()", {
  m <- runner_manifest()
  m$sets$none <- character()
  m$outputs[["programs/tfl/t_demo.R"]] <- character()
  m$needs[["programs/tfl/t_demo.R"]] <- character()
  code <- tfl_runner_code(m)
  env <- new.env()
  eval(parse(text = code[seq_len(which(code == "")[[1L]])]), env)
  expect_identical(env$.batch_sets, m$sets)
  expect_identical(env$.batch_outputs, m$outputs)
  expect_identical(env$.batch_needs, m$needs)
  expect_identical(env$.batch_data, m$data)
})

test_that("tfl_runner_code(): a missing field stops, naming it", {
  for (f in names(runner_manifest())) {
    m <- runner_manifest()
    m[[f]] <- NULL
    expect_error(tfl_runner_code(m), paste0("manifest[$]", f, "`"), info = f)
  }
  expect_error(tfl_runner_code("runs"), "named list")
  expect_error(tfl_runner_code(c(runner_manifest(), list(extra = 1))),
               "manifest[$]extra`")
  # the retired `ard` (the study ARD's file) is not a field any more
  expect_error(tfl_runner_code(c(runner_manifest(), list(ard = "output/ard/ard.rds"))),
               "manifest[$]ard` is not a field of the manifest")
})

test_that("tfl_runner_code(): a field of the wrong type stops, naming it", {
  wrong <- list(
    root = 1, study = character(), spec = NA_character_, programs = list(ard = "a"),
    ard_outputs = c("T-1"), report_ids = list("T-1"), needs = "T-1",
    unresolved = c("x"),
    sets = list("T-1"), outputs = c(a = "b"), support = list(ard = "a"),
    data = 1, data_vars = c("path_adam"), data_dirs = 1, sources = NA_character_,
    check_code = list("a"), kind = "x", paths = "a")
  for (f in names(wrong)) {
    m <- runner_manifest()
    m[[f]] <- wrong[[f]]
    expect_error(tfl_runner_code(m), paste0("manifest[$]", f, "`"), info = f)
  }
  m <- runner_manifest()
  m$programs$tfl <- 1:2
  expect_error(tfl_runner_code(m), "manifest[$]programs`")
  m <- runner_manifest()
  m$needs[[1L]] <- 1
  expect_error(tfl_runner_code(m), "manifest[$]needs`")
  m <- runner_manifest()
  m$root <- NA_character_
  expect_error(tfl_runner_code(m), "manifest[$]root`")
})

test_that("tfl_runner_code(): the names must agree", {
  m <- runner_manifest()
  names(m$needs) <- "programs/tfl/t_other.R"
  expect_error(tfl_runner_code(m), "manifest[$]needs`.*t_other")
  m <- runner_manifest()
  names(m$unresolved) <- "programs/tfl/t_other.R"
  expect_error(tfl_runner_code(m), "manifest[$]unresolved`.*t_other")
  m <- runner_manifest()
  names(m$ard_outputs)[[1L]] <- "ard_t_other.R"
  expect_error(tfl_runner_code(m), "manifest[$]ard_outputs`.*ard_t_other")
  m <- runner_manifest()
  m$report_ids <- m$report_ids[1L]
  expect_error(tfl_runner_code(m), "manifest[$]report_ids`.*t_ae")
  m <- runner_manifest()
  m$outputs <- m$outputs[2L]
  expect_error(tfl_runner_code(m), "manifest[$]outputs`.*t_demo")
})

test_that("the runner file is base R", {
  pd <- utils::getParseData(parse(tfl_runner_file(), keep.source = TRUE))
  pkg <- unique(pd$text[pd$token == "SYMBOL_PACKAGE"])
  expect_true(all(pkg %in% c("utils", "tools", "stats")), info = toString(pkg))
  calls <- pd$text[pd$token == "SYMBOL_FUNCTION_CALL"]
  # (loadNamespace() only in session_info.txt: the versions of the packages
  # the run's programs used, read after they ran)
  expect_false(any(calls %in% c("library", "require")))
  # requireNamespace() only asks whether an optional engine is there (logrx)
  rn <- grep("requireNamespace(", readLines(tfl_runner_file()), fixed = TRUE, value = TRUE)
  expect_true(all(grepl("requireNamespace(\"logrx\"", rn, fixed = TRUE)), info = toString(rn))
  expect_false(any(grepl("^(tfl|tflspec|tflplanner)", pkg)))
  # no call of tflspec's or tflplanner's functions
  expect_false(any(grepl("^(tfl_|tflplanner)", calls)))
})

test_that("tfl_runner_code() parses", {
  expect_no_error(parse(text = tfl_runner_code(runner_manifest())))
})

test_that("tfl_runner_code(): data_dirs is named by the layout keys", {
  m <- runner_manifest()
  m$data_dirs <- c("data/adam", "data/sdtm")
  expect_error(tfl_runner_code(m), "manifest[$]data_dirs`")
})

test_that("the manifest's field list is the fields of a valid manifest, nothing more", {
  expect_setequal(.runner_fields, names(runner_manifest_full()))
  expect_length(.runner_fields, 18L)
  expect_false(anyDuplicated(.runner_fields) > 0L)
})

test_that("a valid manifest passes the check and gives TRUE without printing", {
  expect_invisible(.runner_check(runner_manifest_full()))
  expect_true(.runner_check(runner_manifest_full()))
})

test_that("a stop from the manifest check starts with the function's name and has no call", {
  m <- runner_manifest_full()
  m$root <- NULL
  expect_error(tfl_runner_code(m), "^tfl_runner_code\\(\\): `manifest\\$root` is missing\\.$")
  err <- tryCatch(tfl_runner_code(m), error = function(e) e)
  expect_null(conditionCall(err))
})

test_that("every field of the manifest is written to the head and reads back as given", {
  m <- runner_manifest_full()
  env <- runner_head(m)
  expect_identical(env$.batch_root, m$root)
  expect_identical(env$.batch_study, m$study)
  expect_identical(env$.batch_spec, m$spec)
  expect_identical(env$.batch_programs, m$programs)
  expect_identical(env$.batch_ard_outputs, m$ard_outputs)
  expect_identical(env$.batch_report_ids, m$report_ids)
  expect_identical(env$.batch_needs, m$needs)
  expect_identical(env$.batch_unresolved, m$unresolved)
  expect_identical(env$.batch_sets, m$sets)
  expect_identical(env$.batch_outputs, m$outputs)
  expect_identical(env$.batch_support, m$support)
  expect_identical(env$.batch_data, m$data)
  expect_identical(env$.batch_data_vars, m$data_vars)
  expect_identical(env$.batch_data_dirs, m$data_dirs)
  expect_identical(env$.batch_sources, m$sources)
  expect_identical(env$.batch_check_code, m$check_code)
  expect_identical(env$.batch_kind, "run")
  expect_identical(env$.batch_paths, list())
})

test_that("a data folder variable of \"\" (no variable maps the file) is kept in the head", {
  env <- runner_head(runner_manifest_full())
  expect_identical(unname(env$.batch_data_vars[["data/other/x.csv"]]), "")
})

test_that("backslashes, quotes and line breaks in strings are escaped and read back", {
  m <- runner_manifest_full()
  m$root <- "runs\\with \"quote\""
  m$spec <- "spec\\sub"
  m$study <- "S 1\nline two"
  m$check_code <- c("a \\ b.R", "tab\there.R")
  env <- runner_head(m)
  expect_identical(env$.batch_root, m$root)
  expect_identical(env$.batch_spec, m$spec)
  expect_identical(env$.batch_study, m$study)
  expect_identical(env$.batch_check_code, m$check_code)
})

test_that("a preview with every path written: they all read back", {
  m <- runner_manifest_full()
  m$kind <- "preview"
  m$paths <- list(data = c(adsl = "/fictional/adsl.rds", adae = "/fictional/adae.rds"),
                  company_setup = "/fictional/company_setup.R",
                  study_user = "/fictional/study_user.R",
                  output = "/fictional/out")
  env <- runner_head(m)
  expect_identical(env$.batch_kind, "preview")
  expect_identical(env$.batch_paths, m$paths)
})

test_that("a preview with no paths is allowed and writes list()", {
  m <- runner_manifest_full()
  m$kind <- "preview"
  expect_no_error(code <- tfl_runner_code(m))
  expect_true(".batch_paths <- list()" %in% code)
  expect_true(".batch_kind <- \"preview\"" %in% code)
})

test_that("paths: an unnamed list, or two names alike, stops", {
  m <- runner_manifest_full()
  m$kind <- "preview"
  m$paths <- list("/fictional/out")
  expect_error(tfl_runner_code(m), "manifest\\$paths` must be a named list")
  m$paths <- list(output = "/fictional/a", output = "/fictional/b")
  expect_error(tfl_runner_code(m), "manifest\\$paths` must be a named list")
})

test_that("paths: an empty string for one of the three strings stops", {
  m <- runner_manifest_full()
  m$kind <- "preview"
  for (k in c("company_setup", "study_user", "output")) {
    m$paths <- stats::setNames(list(""), k)
    expect_error(tfl_runner_code(m), paste0("`", k, "` must be one non-empty string"), info = k)
  }
})

test_that("an ARD output is named by the program's file name, not its path", {
  m <- runner_manifest_full()
  names(m$ard_outputs)[[1L]] <- "programs/ard/ard_a.R"
  expect_error(tfl_runner_code(m), "manifest\\$ard_outputs` names an ARD program that is not in")
})

test_that("data, sources and check_code are not matched against the programs", {
  m <- runner_manifest_full()
  m$data <- list(`programs/other/unknown.R` = "data/adam/x.csv")
  m$sources <- "input/not-on-disk.csv"
  m$check_code <- "programs/not-on-disk.R"
  expect_no_error(env <- runner_head(m))
  expect_identical(env$.batch_data, m$data)
})

test_that("an extra element of programs is accepted and left out of the head", {
  m <- runner_manifest_full()
  m$programs$misc <- "programs/misc.R"
  env <- runner_head(m)
  expect_named(env$.batch_programs, c("ard", "tfl"))
})

test_that("an ARD program list with the same file name twice names it in the stop", {
  m <- runner_manifest_full()
  m$programs$ard <- c("programs/ard/a/ard_a.R", "programs/ard/b/ard_a.R", "programs/ard/ard_b.R")
  expect_error(tfl_runner_code(m), "manifest\\$programs` `ard` has two programs named ard_a\\.R\\.")
})

test_that("the code is the head followed by whatever runner file tfl_runner_file() gives", {
  f <- tempfile(fileext = ".R")
  on.exit(unlink(f), add = TRUE)
  writeLines(c("# fictional runner", "x <- 1"), f)
  local_mocked_bindings(tfl_runner_file = function() f)
  code <- tfl_runner_code(runner_manifest_full())
  expect_identical(utils::tail(code, 2L), c("# fictional runner", "x <- 1"))
  expect_identical(code[[which(code == "")[[1L]] + 1L]], "# fictional runner")
  expect_type(code, "character")
  expect_false(anyNA(code))
})

test_that("a runner file that is empty gives the head and a blank line only", {
  f <- tempfile(fileext = ".R")
  on.exit(unlink(f), add = TRUE)
  file.create(f)
  local_mocked_bindings(tfl_runner_file = function() f)
  code <- tfl_runner_code(runner_manifest_full())
  expect_identical(code[[length(code)]], "")
  expect_gt(length(code), 10L)
})

test_that("a manifest that is a data frame, or a list with an empty or NA name, stops", {
  expect_error(tfl_runner_code(data.frame(root = "runs")), "`manifest` must be a named list")
  m <- runner_manifest_min()
  names(m)[[2L]] <- ""
  expect_error(tfl_runner_code(m), "`manifest` must be a named list")
  m <- runner_manifest_min()
  names(m)[[2L]] <- NA
  expect_error(tfl_runner_code(m), "`manifest` must be a named list")
  m <- runner_manifest_min()
  expect_error(tfl_runner_code(c(m, list(root = "x"))), "`manifest` must be a named list")
  expect_error(tfl_runner_code(list()), "manifest[$]root` is missing")
  expect_error(tfl_runner_code(NULL), "`manifest` must be a named list")
})

test_that("one string fields: empty, two values, NA stop", {
  for (v in list("", c("runs", "runs2"), NA_character_, character())) {
    m <- runner_manifest_min()
    m$study <- v
    expect_error(tfl_runner_code(m), "manifest[$]study` must be one non-empty string", info = deparse(v))
  }
})

test_that("programs: not a list, or without tfl, or with NA, stops", {
  m <- runner_manifest_min()
  m$programs <- c(ard = "a.R", tfl = "b.R")
  expect_error(tfl_runner_code(m), "`ard` and `tfl`")
  m <- runner_manifest_min()
  m$programs$tfl <- NULL
  expect_error(tfl_runner_code(m), "`ard` and `tfl`")
  m <- runner_manifest_min()
  m$programs$ard <- c("programs/ard/ard_t1.R", NA)
  expect_error(tfl_runner_code(m), "`ard` must be a character vector")
})

test_that("named character vectors: no names, two names alike, an NA name stop", {
  m <- runner_manifest_min()
  m$data_dirs <- c(adam = "data/adam", adam = "data/adam2")
  expect_error(tfl_runner_code(m), "manifest[$]data_dirs` must be a named character vector")
  m <- runner_manifest_min()
  m$data_vars <- stats::setNames("path_adam", NA)
  expect_error(tfl_runner_code(m), "manifest[$]data_vars`")
  m <- runner_manifest_min()
  m$unresolved <- c(`programs/tfl/t1.R` = NA_character_)
  expect_error(tfl_runner_code(m), "manifest[$]unresolved`")
})

test_that("named lists: an element with NA, or two names alike, stop", {
  m <- runner_manifest_min()
  m$sets <- list(main = c("T-1", NA))
  expect_error(tfl_runner_code(m), "manifest[$]sets` must be a named list of character vectors")
  m <- runner_manifest_min()
  m$data <- list(`programs/tfl/t1.R` = "a.csv", `programs/tfl/t1.R` = "b.csv")
  expect_error(tfl_runner_code(m), "manifest[$]data`")
  m <- runner_manifest_min()
  m$outputs <- list(`programs/tfl/t1.R` = NULL)
  expect_error(tfl_runner_code(m), "manifest[$]outputs`")
})

test_that("support: not a list, an element missing, or NA in one, stops", {
  for (s in list("a", list(ard = character(), tfl = character()),
                 list(ard = character(), tfl = NA_character_, all = character()))) {
    m <- runner_manifest_min()
    m$support <- s
    expect_error(tfl_runner_code(m), "manifest[$]support` must be a list with", info = deparse(s))
  }
})

test_that("kind: two values, or an empty one, stops", {
  m <- runner_manifest_min()
  m$kind <- c("run", "preview")
  expect_error(tfl_runner_code(m), "manifest[$]kind` must be")
  m$kind <- ""
  expect_error(tfl_runner_code(m), "manifest[$]kind` must be")
})

test_that("paths: a data frame, a data with NA or no names, a study_user of two values stop", {
  m <- runner_manifest_min()
  m$kind <- "preview"
  m$paths <- data.frame(data = "x")
  expect_error(tfl_runner_code(m), "manifest[$]paths` must be a named list")
  m$paths <- list(data = c(adsl = NA_character_))
  expect_error(tfl_runner_code(m), "`data` must be a named character vector")
  m$paths <- list(data = "adsl.csv")
  expect_error(tfl_runner_code(m), "`data` must be a named character vector")
  m$paths <- list(study_user = c("a.R", "b.R"))
  expect_error(tfl_runner_code(m), "`study_user` must be one non-empty string")
  m$paths <- list(company_setup = NA_character_)
  expect_error(tfl_runner_code(m), "`company_setup` must be one non-empty string")
})

test_that("a preview with paths: an empty data stays character(), the strings are written", {
  m <- runner_manifest_min()
  m$kind <- "preview"
  m$paths <- list(data = stats::setNames(character(), character()),
                  output = "C:/Users/me/preview out")
  env <- runner_head(m)
  expect_identical(env$.batch_paths$data, character())
  expect_identical(env$.batch_paths$output, "C:/Users/me/preview out")
  m$paths <- list(data = c(adsl = "C:\\data\\adsl.sas7bdat", `ad sl` = "D:/x \"q\".xpt"))
  env <- runner_head(m)
  expect_identical(env$.batch_paths$data, m$paths$data)
})

test_that("the names of the manifest are compared as written: a Windows path is another program", {
  m <- runner_manifest_min()
  m$report_ids <- c(`programs\\tfl\\t1.R` = "T-1")
  expect_error(tfl_runner_code(m),
               "manifest[$]report_ids` names a program that is not in `programs[$]tfl`: programs\\\\tfl\\\\t1.R")
  m <- runner_manifest_min()
  m$outputs <- list(`Programs/tfl/t1.R` = "output/tfl/t1.rtf")
  expect_error(tfl_runner_code(m), "manifest[$]outputs` names a program")
  m <- runner_manifest_min()
  m$ard_outputs <- c(ARD_T1.R = "T-1")
  expect_error(tfl_runner_code(m), "manifest[$]ard_outputs` names an ARD program that is not in")
})

test_that("a runner file that is not installed stops", {
  local_mocked_bindings(tfl_runner_file = function() "")
  expect_error(tfl_runner_code(runner_manifest_min()), "the runner file is not installed")
  local_mocked_bindings(tfl_runner_file = function() file.path(tempdir(), "no-such-runner.R"))
  expect_error(tfl_runner_code(runner_manifest_min()), "the runner file is not installed")
})

test_that("the head reads back as the manifest: names with quotes and backticks too", {
  m <- runner_manifest_min()
  p <- "programs/tfl/t `1` \"q\".R"
  m$programs$tfl <- p
  m$report_ids <- stats::setNames("T-1", p)
  m$outputs <- stats::setNames(list(c("output/tfl/a.rtf", "output/tfl/a.pdf")), p)
  m$needs <- stats::setNames(list(c("T-2", "T-3")), p)
  m$unresolved <- stats::setNames("ref analysis: T-9", p)
  m$sets <- list(`first set` = c("T-1", "T-2"), empty = character())
  m$sources <- c("programs/ard/functions/f.R", "input/x.csv")
  env <- runner_head(m)
  expect_identical(env$.batch_programs$tfl, p)
  expect_identical(env$.batch_report_ids, m$report_ids)
  expect_identical(env$.batch_outputs, m$outputs)
  expect_identical(env$.batch_needs, m$needs)
  expect_identical(env$.batch_unresolved, m$unresolved)
  expect_identical(env$.batch_sets, m$sets)
  expect_identical(env$.batch_sources, m$sources)
  expect_identical(env$.batch_check_code, character())
  expect_identical(env$.batch_paths, list())
  expect_identical(env$.batch_kind, "run")
})
