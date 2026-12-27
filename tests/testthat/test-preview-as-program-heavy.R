# The preview and the written program give the same numbers and the same
# table text, over every report of the sample study (SR1378 and the rule
# behind it: one way to the numbers).  The preview is what the app shows
# (tflspec::tfl_build_ard() and tfl_run_output(), from the study's spec); the
# program is what tflplanner writes and the official run (run_batch()) runs.
# Two states are held: the sample as it is, with its define.xml metadata
# (adam_meta: a variable's code list), and the same study with the code lists
# taken out of adam_meta (settings: adam_levels: none).  About two minutes, so
# only the CI job "sample run" runs it (TFLPLANNER_HEAVY=true).

# The reports whose difference is known and waits, each with its reason.
# ANY_RECORD (the subjects with a record, never printed): tflspec adds the
# analysis to a table's ARD definition, tflplanner's definition has none, so
# the preview's ARD has its rows and the program's has not.  Its rows are left
# out of the comparison for these reports; the table text is compared as it is.
pp_any_record_waits <- c(
  "T-14-2-1", "T-14-2-2", "T-14-2-3")
# A listing label written `A\nB` is a line break in the program and was not
# in the preview (the preview-only change of tflspec's listing labels):
# L-16-2-7's table text is left out until it is in.
pp_text_waits <- c("L-16-2-7")
# A figure's RTF is a picture and its pages carry no table text: its ARD only.
pp_text <- function(rtf) {
  rows <- grep("cellx", readLines(rtf, warn = FALSE), value = TRUE)
  rows <- gsub(" +", " ", gsub("\\\\u160\\?|\\\\[a-z0-9-]+|[{}]", " ", rows))
  rows <- trimws(rows)
  rows[!grepl("Generated on", rows)]
}
pp_ard <- function(a, drop = character()) {
  a <- as.data.frame(a)
  for (n in names(a)) {
    if (is.list(a[[n]])) a[[n]] <- vapply(a[[n]], function(x) tryCatch(paste(unlist(x), collapse = "/"), error = function(e) "<object>"), "")
  }
  a <- a[!a$analysis_id %in% drop, intersect(c("analysis_id", "group1", "group1_level", "group2",
                                              "group2_level", "variable", "variable_level",
                                              "context", "stat_name", "stat"), names(a)), drop = FALSE]
  a[] <- lapply(a, as.character)
  a[do.call(order, unname(a)), , drop = FALSE]
}

# the sample made and its programs run; the preview of each report beside it
pp_compare <- function(adam_levels = NULL, only = NULL) {
  home <- withr::local_tempdir(.local_envir = parent.frame())
  withr::local_options(tflplanner.home = home, .local_envir = parent.frame())
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  s <- suppressMessages(create_sample_study(run = FALSE))
  if (!is.null(adam_levels)) {
    y <- yaml::read_yaml(file.path(s$path, "study.yml"))
    y$settings$adam_levels <- adam_levels
    write_study_yml(s$path, y)
    s <- suppressMessages(save_study(open_study(s$path), spec = "overwrite"))
  }
  b <- suppressMessages(run_batch(s, c("ard", "tfl"), only = only))
  expect_true(b$ok)
  st <- tflspec::tfl_read_study_spec(s$path)
  ids <- sub("[.]yml$", "", list.files(file.path(s$path, "spec", "outputs"), "[.]yml$"))
  if (!is.null(only)) ids <- intersect(ids, only)
  # (the program's table text first: the preview writes the same file)
  prog <- lapply(stats::setNames(ids, ids), function(id) {
    f <- file.path(b$batch, "output", "tfl", paste0(id, ".rtf"))
    if (file.exists(f)) pp_text(f)
  })
  kind <- vapply(ids, function(id) tflspec::tfl_read_outputs(s$path)[[id]]$kind, "")
  list(path = s$path, batch = b$batch, st = st, ids = ids, prog = prog, kind = kind)
}

pp_check <- function(x) {
  old <- setwd(x$path)
  on.exit(setwd(old), add = TRUE)
  n_ard <- 0L
  n_text <- 0L
  for (id in x$ids) {
    f <- file.path(x$batch, "output", "ard", "report", paste0(id, ".rds"))
    if (file.exists(f)) {
      n_ard <- n_ard + 1L
      drop <- if (id %in% pp_any_record_waits) "ANY_RECORD" else character()
      pre <- suppressWarnings(suppressMessages(
        tflspec::tfl_build_ard(x$st, dir = x$path, output_id = id, save = FALSE)))
      pr <- readRDS(f)
      expect_identical(pp_ard(pre, drop), pp_ard(pr[pr$output_id %in% id, , drop = FALSE], drop),
                       label = paste(id, "ARD"))
    }
    if (!x$kind[[id]] %in% "figure" && !id %in% pp_text_waits && !is.null(x$prog[[id]])) {
      n_text <- n_text + 1L
      rtf <- suppressWarnings(suppressMessages(tflspec::tfl_run_output(id, dir = x$path)))
      expect_identical(pp_text(rtf), x$prog[[id]], label = paste(id, "table text"))
    }
  }
  # (the comparison is not empty)
  expect_gt(n_ard, 0L)
  expect_gt(n_text, 0L)
  invisible(c(ard = n_ard, text = n_text))
}

skip_pp <- function() {
  skip_on_cran()
  skip_if_not(identical(tolower(Sys.getenv("TFLPLANNER_HEAVY")), "true"),
              "heavy test: set TFLPLANNER_HEAVY=true")
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  skip_if(length(tflplanner:::.sample_missing()) > 0L,
          "packages the sample's programs need are missing")
}

test_that("SR1389: preview and program agree on every report of the sample (define.xml state: adam_meta lists the variables)", {
  skip_pp()
  x <- pp_compare()
  expect_gt(length(x$ids), 15L)
  n <- pp_check(x)
  expect_gt(n[["ard"]], 12L)
  expect_gt(n[["text"]], 10L)
})

test_that("SR1389: preview and program agree on a report whose variables no code list maps (adam_levels: none)", {
  skip_pp()
  # the demographics with a RACE list of its own report, and the AE tables:
  # without adam_meta no variable is listed by the study
  x <- pp_compare("none", only = c("T-14-1-1", "T-14-1-1C", "T-14-1-2"))
  expect_gt(length(x$ids), 1L)
  pp_check(x)
})
