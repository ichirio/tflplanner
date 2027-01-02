# A field that names columns, a data set, an analysis set or a function holds
# names; a call in one is refused, read as text, and nothing runs (6-4-1-4-1).
# Each place is one trace: the text calls `file.create()` on a file in a
# temporary folder, and the file must not be there afterwards.

nf_study <- function() ra_study(withr::local_tempdir(.local_envir = parent.frame()), where = "AGE > 0")

nf_dir <- function(d) file.path(d, "ai", "spec", "outputs")

nf_set <- function(d, field, value) {
  f <- file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml")
  y <- readLines(f, encoding = "UTF-8")
  i <- grep("^    method: continuous", y)[1L]
  j <- i + 1L
  # the AGE analysis' own field: `by:` and `variables:` are lists of one name
  k <- which(seq_along(y) > i & grepl(sprintf("^    %s:", field), y))[1L]
  stopifnot(!is.na(k))
  y[k + 1L] <- sprintf("      - '%s'", value)
  writeLines(y, f, useBytes = TRUE)
}

test_that("a call in a field that names columns is refused, and nothing runs", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  for (field in c("by", "variables")) {
    for (how in c("call", "assign")) {
      d <- nf_study()
      trace <- file.path(normalizePath(tempdir(), "/"), paste0("TRACE_nf_", field, how))
      unlink(trace)
      nf_set(d, field, if (how == "call") sprintf('file.create("%s")', trace) else sprintf('ard_x <- file.create("%s")', trace))
      rows <- tfl_ai_check_r(nf_dir(d))
      hit <- rows[rows$kind == "column" & grepl(field, rows$item), ]
      expect_gt(nrow(hit), 0L)
      expect_match(hit$message[1L], "only (a plain name|plain column names)")
      res <- suppressMessages(suppressWarnings(tfl_ai_run(d, rtf = FALSE)))
      expect_identical(res$reports$status[res$reports$output_id == "T-14-1-1"], "error")
      suppressMessages(suppressWarnings(tfl_ai_collect_answers(d)))
      suppressMessages(suppressWarnings(.ai_collect(d, build = TRUE)))
      expect_false(file.exists(trace), info = paste(field, how))
    }
  }
})

test_that("a function name is asked by its whole name, not its beginning", {
  expect_identical(.ai_r_allow_rule("ard_summary", "cards"), "allow")
  expect_identical(.ai_r_allow_rule("ard_x <- file.create(\"a\")"), "none")
  expect_identical(.ai_r_allow_rule("ard_x <- file.create(\"a\")", "cards"), "none")
  expect_identical(.ai_r_allow_rule("ard_no_such_function_in_cards", "cards"), "none")
  expect_identical(.ai_r_allow_rule("geom_point"), "allow")
  expect_identical(.ai_r_allow_rule("geom_point(); file.create('a')"), "none")
  expect_identical(.ai_r_allow_rule("file.create"), "deny")
})

test_that("a method is judged by its whole name too", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  d <- nf_study()
  trace <- file.path(normalizePath(tempdir(), "/"), "TRACE_nf_method")
  unlink(trace)
  f <- file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml")
  y <- readLines(f, encoding = "UTF-8")
  i <- grep("^    method: continuous", y)[1L]
  y[i] <- sprintf("    method: 'ard_x <- file.create(\"%s\")'", trace)
  writeLines(y, f, useBytes = TRUE)
  rows <- tfl_ai_check_r(nf_dir(d))
  expect_true(any(grepl("method", rows$item) & rows$kind %in% c("denied", "unknown")))
  suppressMessages(suppressWarnings(tfl_ai_run(d, rtf = FALSE)))
  suppressMessages(suppressWarnings(.ai_collect(d, build = TRUE)))
  expect_false(file.exists(trace))
})

test_that("a text a template takes from its arguments is judged where it lands, as written plain text", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  d <- nf_study()
  trace <- file.path(normalizePath(tempdir(), "/"), "TRACE_nf_tpl")
  unlink(trace)
  for (arg in c("where", "by")) {
    f <- file.path(d, "ai", "spec", "outputs", "T-9-9-9.yml")
    writeLines(c("id: T-9-9-9", "kind: table", "label: Fictional summary", "template:",
                 "  name: tflspec_v1/t_summary", "  from: ADSL", "  population: SAF",
                 if (arg == "where") sprintf("  where: 'file.create(\"%s\") | TRUE'", trace) else "  where: ~",
                 if (arg == "by") sprintf("  by: 'file.create(\"%s\")'", trace) else "  by: TRT01A",
                 "  continuous: AGE"), f, useBytes = TRUE)
    rows <- tfl_ai_check_r(nf_dir(d), study = d)
    hit <- rows[rows$output_id == "T-9-9-9" & grepl("file.create", rows$message), ]
    expect_gt(nrow(hit), 0L)
    suppressMessages(suppressWarnings(tfl_ai_run(d, rtf = FALSE)))
    expect_false(file.exists(trace), info = arg)
  }
})

test_that("a package's internal function (:::) is not in a draft", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  d <- nf_study()
  f <- file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml")
  y <- readLines(f, encoding = "UTF-8")
  at <- grep("^    where: ", y)[1L]
  y[at] <- "    where: !r base:::nchar(Sys.getenv(\"HOME\")) > 0"
  writeLines(y, f, useBytes = TRUE)
  rows <- tfl_ai_check_r(nf_dir(d))
  expect_true(any(grepl(":::", rows$message, fixed = TRUE)))
})

test_that("the series' figure helpers are allowed by their exact names, their prefixes are not", {
  expect_identical(.ai_r_allow_rule("theme_tfl", NA_character_), "allow")
  expect_identical(.ai_r_allow_rule("scale_colour_tfl", NA_character_), "allow")
  expect_identical(.ai_r_allow_rule("scale_fill_tfl", NA_character_), "allow")
  expect_false(identical(.ai_r_allow_rule("theme_not_a_function", NA_character_), "allow"))
})

test_that("a made-up company template: what a draft gives it is refused where it lands, and nothing runs", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  d <- nf_study()
  tp <- file.path(d, "spec", "series", "tflspec_v1", "templates")
  dir.create(tp, recursive = TRUE, showWarnings = FALSE)
  file.copy(testthat::test_path("fixtures", "trace-tpl", c("x_trace.yml", "x_outer.yml")), tp)
  trace <- file.path(normalizePath(tempdir(), "/"), "TRACE_nf_company")
  pl <- sprintf("'file.create(\"%s\")'", trace)
  cases <- list(
    list(tpl = "x_trace", arg = c(p_when = pl), refused = TRUE),                     # (a) yes/no
    list(tpl = "x_trace", arg = c(p_derive = pl), refused = TRUE),                   # (b) derive of R, placed
    list(tpl = "x_trace", arg = c(p_off = pl), refused = TRUE),                     # (c) card left out, its param in the template's !r text
    list(tpl = "x_trace", arg = c(p_other = pl), refused = TRUE),                   # (d) other value not given: still R
    list(tpl = "x_trace", arg = c(p_other = pl, p_flag = "b"), refused = TRUE),      # (d) given
    list(tpl = "x_outer", arg = c(q_in = pl), refused = TRUE),                      # (e) renamed, left out: still R
    list(tpl = "x_outer", arg = c(q_in = pl, p_when = "true"), refused = TRUE),      # (e) renamed, placed
    list(tpl = "x_trace", arg = c(p_free = pl), refused = TRUE))                     # no declared kind
  for (k in seq_along(cases)) {
    cs <- cases[[k]]
    unlink(trace)
    f <- file.path(nf_dir(d), "T-9-9-8.yml")
    writeLines(c("id: T-9-9-8", "kind: table", "label: Fictional", "template:",
                 paste0("  name: tflspec_v1/", cs$tpl), "  from: ADSL", "  population: SAF", "  by: [TRT01A]", "  continuous: [AGE]",
                 paste0("  ", names(cs$arg), ": ", unname(cs$arg))), f, useBytes = TRUE)
    rows <- tfl_ai_check_r(nf_dir(d), study = d)
    rows <- rows[rows$output_id == "T-9-9-8", ]
    expect_identical(any(grepl("file.create|yes or no|TRUE or FALSE", rows$message)), cs$refused, info = k)
    suppressMessages(suppressWarnings(tfl_ai_run(d, rtf = FALSE)))
    suppressMessages(suppressWarnings(.ai_collect(d, build = TRUE)))
    expect_false(file.exists(trace), info = k)
  }
})

test_that("a draft file is read one way whatever its ending: .yaml goes through the list, a pair is refused", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  d <- nf_study()
  src <- file.path(nf_dir(d), "T-14-1-1.yml")
  trace <- file.path(normalizePath(tempdir(), "/"), "TRACE_nf_yaml")
  unlink(trace)
  y <- readLines(src, encoding = "UTF-8")
  at <- grep("^    where: ", y)[1L]
  y[at] <- sprintf("    where: !r file.create(\"%s\")", trace)
  # a denied call in a .yaml, with the report's own .yml removed
  file.remove(src)
  y[grep("^id: ", y)[1L]] <- "id: T-14-1-1"
  writeLines(y, file.path(nf_dir(d), "T-14-1-1.yaml"), useBytes = TRUE)
  st <- .ai_draft_state(d, file.path("ai", "spec", "outputs"), "T-14-1-1")
  expect_identical(st$kind, "refused")
  res <- suppressMessages(suppressWarnings(tfl_ai_adopt(d, "T-14-1-1")))
  expect_false(identical(res$status[res$output_id == "T-14-1-1"], "adopted"))
  expect_false(file.exists(file.path(d, "spec", "outputs", "T-14-1-1.yml")))
  # a clean .yml beside it: refused with a word, neither adopted
  writeLines(sub("file.create.*$", "AGE > 0", y), src, useBytes = TRUE)
  st <- .ai_draft_state(d, file.path("ai", "spec", "outputs"), "T-14-1-1")
  expect_identical(st$kind, "refused")
  expect_match(st$why, "both there")
  expect_false(file.exists(trace))
})

test_that("the scales functions are on the list by their exact names; a refused text is named with its place", {
  for (f in c("oob_squish", "oob_censor", "oob_keep", "oob_squish_infinite", "oob_censor_any",
              "rescale", "rescale_mid", "rescale_max", "rescale_none")) {
    expect_identical(.ai_r_allow_rule(f, NA_character_), "allow", info = f)
  }
  expect_false(identical(.ai_r_allow_rule("oob_other", NA_character_), "allow"))
  row <- tflspec:::.r_exprs_rows("T-1", "content", "content$titles", "text", "by {f()}",
                                 expr = list(quote(f())))
  r <- .ai_check_r_row(row)
  expect_true(any(grepl("the text \"by {f()}\" runs code", r$message, fixed = TRUE)))
})

test_that("a scales label function that works out a text is not on the list; the number and date formats are", {
  for (f in c("label_percent", "label_number", "label_comma", "label_date_short", "label_pvalue")) {
    expect_identical(.ai_r_allow_rule(f, NA_character_), "allow", info = f)
  }
  for (f in c("label_glue", "label_parse", "label_math", "label_bquote", "label_other")) {
    expect_false(identical(.ai_r_allow_rule(f, NA_character_), "allow"), info = f)
  }
})

test_that("a draft's text that names the study's code lists beside a function off the list is refused, and nothing runs", {
  skip_on_cran()
  skip_if_not_installed("haven")
  withr::local_options(tflplanner.home = withr::local_tempdir())
  d <- nf_study()
  trace <- file.path(normalizePath(tempdir(), "/"), "TRACE_nf_codelists")
  unlink(trace)
  f <- file.path(d, "ai", "spec", "outputs", "T-9-9-9.yml")
  writeLines(c("id: T-9-9-9", "kind: table", "label: Fictional summary", "template:",
               "  name: tflspec_v1/t_summary", "  from: ADSL", "  population: SAF",
               sprintf("  where: !r 'toupper(names(study$codelists$SEX)) %%in%% \"M\" | file.create(\"%s\")'", trace),
               "  by: TRT01A", "  continuous: AGE"), f, useBytes = TRUE)
  rows <- tfl_ai_check_r(nf_dir(d), study = d)
  expect_gt(nrow(rows[rows$output_id == "T-9-9-9" & grepl("file.create", rows$message), ]), 0L)
  suppressMessages(suppressWarnings(tfl_ai_run(d, rtf = FALSE)))
  suppressMessages(suppressWarnings(tfl_ai_collect_answers(d)))
  suppressMessages(suppressWarnings(.ai_collect(d, build = TRUE)))
  expect_false(file.exists(trace))
})

test_that("every helper tflspec ships is decided on the list; a name of one cannot be given a value by a draft", {
  f <- system.file("helpers", "study_helpers.R", package = "tflspec")
  skip_if(!nzchar(f))
  txt <- readLines(f, encoding = "UTF-8")
  shipped <- sub(" <- function.*$", "", grep("^[A-Za-z][A-Za-z0-9_.]* <- function", txt, value = TRUE))
  expect_gt(length(shipped), 50L)
  rule <- vapply(shipped, function(n) .ai_r_allow_rule(n, "study"), "")
  # (a helper a later version ships is none of the two until somebody decides)
  expect_identical(names(rule)[!rule %in% c("allow", "deny", "method")], character(), info = "decide these on the list")
  for (n in c("range_levels", "tfl_check_values", "one_record_each", "tfl_check_ref")) expect_identical(rule[[n]], "allow", info = n)
  for (n in c("read_ard", "save_ard", "read_csv_data")) expect_identical(rule[[n]], "deny", info = n)
  for (n in c("ard_adjusted_means", "tfl_min_n", "ard_odds_ratio")) expect_identical(rule[[n]], "method", info = n)
  # (the name stands for the shipped function: a draft cannot define it, bind it, or take it as a formal)
  for (code in list(quote(range_levels <- function(d, ...) d), quote(assign("range_levels", function(d) d)),
                    quote(f <- function(range_levels) range_levels(1)), quote(tfl_check_values <- 1))) {
    row <- tflspec:::.r_exprs_rows("T-1", "content", "content$then", "r", paste(deparse(code), collapse = " "), expr = list(code))
    r <- .ai_check_r_row(row)
    expect_gt(nrow(r), 0L, label = paste(deparse(code), collapse = " "))
  }
})

test_that("every method of the function dictionary is accepted by its name, another text in its arguments is refused", {
  skip_on_cran()
  skip_if_not_installed("yaml")
  f <- system.file("series", "tflspec_v1", "ard_methods.yml", package = "tflspec")
  skip_if(!nzchar(f))
  m <- yaml::read_yaml(f)$methods
  methods <- unique(c(vapply(m, function(x) x$method, ""),
                      unlist(lapply(m, function(x) sub("^.*::", "", x$call %||% NA_character_)))))
  methods <- methods[!is.na(methods)]
  # (the shipped helpers that are methods: ard_odds_ratio, ard_hierarchical_worst, ard_adjusted_means ...)
  methods <- unique(c(methods, "ard_odds_ratio", "ard_hierarchical_worst", "ard_adjusted_means"))
  expect_gt(length(methods), 10L)
  trace <- file.path(normalizePath(tempdir(), "/"), "TRACE_method_args")
  unlink(trace)
  for (me in methods) {
    d <- withr::local_tempdir()
    writeLines(c("id: T-8", "kind: table", "template: {name: tflspec_v1/t_summary}", "label: Fictional",
                 "analysis:", sprintf("  - {id: A1, method: %s, variables: [AGE]}", me)), file.path(d, "T-8.yml"))
    r <- tfl_ai_check_r(d)
    expect_false(any(grepl("method", r$item) & r$kind %in% c("unknown", "call", "pkg", "denied", "method")),
                 info = paste("method", me))
    writeLines(c("id: T-8", "kind: table", "template: {name: tflspec_v1/t_summary}", "label: Fictional",
                 "analysis:", sprintf("  - {id: A1, method: %s, variables: [AGE], args: !r 'file.create(\"%s\")'}", me, trace)),
               file.path(d, "T-8.yml"))
    r <- tfl_ai_check_r(d)
    expect_true(any(grepl("file.create", r$message, fixed = TRUE)), info = paste("args of", me))
  }
  expect_false(file.exists(trace))
})

test_that("the tidiers cardx documents and cards' summary functions pass by name; their arguments are read as any other's", {
  for (n in list(c("broom", "tidy"), c("broom.helpers", "tidy_with_broom_or_parameters"), c("broom.helpers", "tidy_parameters"),
                 c("broom.helpers", "tidy_broom"), c("broom.helpers", "tidy_plus_plus"), c("cards", "continuous_summary_fns"))) {
    expect_identical(.ai_r_allow_rule(n[2], n[1]), "allow", info = paste(n, collapse = "::"))
  }
  expect_identical(.ai_r_allow_rule("augment", "broom"), "none")
  code <- quote(cards::continuous_summary_fns(other_stats = list(x = function(v) file.create("x"))))
  row <- tflspec:::.r_exprs_rows("T-1", "content", "content$then", "r", paste(deparse(code), collapse = " "), expr = list(code))
  expect_gt(nrow(.ai_check_r_row(row)), 0L)
})
