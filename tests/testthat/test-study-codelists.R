# A report's ARD takes the code lists it has of its own (the codelists sheet):
# no layer gives it one since tflspec#857 (the study's lists are
# study$codelists, the ADaM levels come from study$adam_meta).  The programs,
# builds and hashes all read them through .study_codelists().
# Fictional data (cards::ADSL).

skip_on_cran()
skip_if_not("tfl_report_codelists" %in% getNamespaceExports("tflspec"))

cl_home <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "ws")))
  home
}

cl_trt <- "TRT01A: [{value: Placebo}, {value: Xanomeline Low Dose}, {value: Xanomeline High Dose}]"

cl_planner <- function() {
  # (the company's tokens the built-in page header says: with none it stops)
  p <- with_sample_tokens(add_output(new_planner(), "DM"))
  p$ard$datasets <- data.frame(dataset = "ADSL", path = "data/adam/adsl.rds")
  p$ard$populations <- data.frame(population_id = "SAF", dataset = "ADSL",
                                  where = "SAFFL == \"Y\"")
  p$ard$analyses <- data.frame(
    output_id = c("DM", "DM"), analysis_id = c("BIGN", "AGE"),
    method = c("categorical", "continuous"), population_id = "SAF",
    by = c(NA, "TRT01A"), variables = c("TRT01A", "AGE"))
  for (s in names(p$ard)) p$ard[[s]] <- .normalize_ard_sheet(p$ard[[s]], s)
  rows_planner(p)
}

# A study of the YAML spec, in step with its files, with: DM and DM2
# extending the defaults (code list SEX there); DM3 extending the
# defaults, with a list SEX of its own; and
# a left-over spec/codelists.yml (read by no one since tflspec #659) if
# `file`.
cl_study <- function(id, file = TRUE) {
  p <- cl_planner()
  a <- p$ard$analyses
  a[3, ] <- NA
  a[3, c("output_id", "analysis_id", "method", "population_id", "variables")] <-
    c("DM", "SEX", "categorical", "SAF", "SEX")
  p$ard$analyses <- .normalize_ard_sheet(a, "analyses")
  p <- rows_planner(p)
  p <- copy_output(p, "DM", "DM2")
  p <- copy_output(p, "DM", "DM3")
  p <- set_codelist(p, "DM3", data.frame(variable = "SEX", value = c("F", "M"),
                                         label = c("OwnF", "OwnM"), order = c("1", "2")))
  s <- new_study(id, planner = p)
  saveRDS(cards::ADSL, file.path(s$path, "data", "adam", "adsl.rds"))
  sp <- file.path(s$path, "spec")
  # (a study with no lists has `{}` for its defaults.yml: no key can follow it)
  dflt <- file.path(sp, "defaults.yml")
  x <- if (file.exists(dflt)) readLines(dflt, encoding = "UTF-8", warn = FALSE) else {
    paste0("spec_version: ", tflspec::.spec_version)
  }
  x <- x[!grepl("^[{][}][[:space:]]*$", x)]
  writeLines(c(x, "codelists:", "  SEX: [{value: F, label: DefF}, {value: M, label: DefM}]"),
             dflt, useBytes = TRUE)
  if (file) writeLines(cl_file_text, file.path(sp, "codelists.yml"))
  # (taken in as an open does it: the files changed outside are read)
  open_study(id)
}

cl_file_text <- "ANRIND: [{value: LOW, label: Low}, {value: HIGH, label: High}]"

# A study of one report (DM) in step with its files, nothing in the layers
cl_plain <- function(id) {
  s <- new_study(id, planner = cl_planner())
  saveRDS(cards::ADSL, file.path(s$path, "data", "adam", "adsl.rds"))
  save_study(s)
}

# spec/codelists.yml added outside the app, with a change to DM's file (an
# open then checks the programs of the reports it changes)
cl_outside <- function(s) {
  writeLines(cl_file_text, file.path(s$path, "spec", "codelists.yml"))
  f <- file.path(s$path, "spec", "outputs", "DM.yml")
  x <- readLines(f)
  writeLines(sub("^id: DM$", "id: DM\nlabel: Changed outside", x), f)
  invisible(s)
}

# the planner with an edit the spec has not taken in (the view ahead)
cl_ahead <- function(p, id = "DM") {
  p$outputs$description[p$outputs$output_id == id] <- "Ahead of the spec"
  p
}
# a program without its banner (the date, the description)
cl_body <- function(x) x[!grepl("^#", x)]
# a table program without its plan_labels() step: tflspec writes one merged
# step from the study's code lists when the program is generated from the
# spec (tflspec #796); the view ahead of the spec (the sheets path) has none.
# Nor does it have the page the spec path writes from the built-in standard
# page configuration (tokens, the section's header and footer): those lines
# go too, so what is compared is the table.
cl_unlabel <- function(x) {
  x <- cl_unpage(x)
  i <- grep("  plan_labels(", x, fixed = TRUE)
  if (!length(i)) return(x)
  i <- i[1L]
  # (its last line: `)` when it ends the pipe, `) |>` when a step follows,
  # as a fold of the style's cards may put after it)
  one <- grepl("\\)( \\|>)?$", x[i]) && !endsWith(x[i], "(")
  j <- if (one) i else i + which(grepl("^  \\)( \\|>)?$", x[-seq_len(i)]))[1L]
  last <- !endsWith(x[j], "|>")
  x <- x[-(i:j)]
  if (last) x[i - 1L] <- sub(" |>", "", x[i - 1L], fixed = TRUE)
  x
}
cl_unpage <- function(x) {
  # (its tokens = list(...) argument, on one line or several)
  i <- grep("^  tokens = list\\(", x)[1L]
  if (!is.na(i)) {
    j <- if (grepl("),$", x[i])) i else i - 1L + which(x[-seq_len(i - 1L)] == "  ),")[1L]
    x <- x[-(i:j)]
  }
  x <- x[!grepl("^  rtf_section\\(header = ", x)]
  sub(", auto_section = TRUE", "", x, fixed = TRUE)
}

cl_ard <- function(s, id) .ard_spec_code(.ard_spec(s$planner$ard), id,
                                         codelists = .study_codelists(s$planner))
cl_labels <- function(cl, id, var) cl$label[cl$output_id == id & cl$variable == var]

test_that("a left-over spec/codelists.yml is ignored: its lists reach no report and no sheet", {
  cl_home()
  s <- cl_study("CL1")
  cp <- file.path(s$path, "spec", "codelists.yml")
  expect_true(file.exists(cp))
  # (the planner's spec has not read it: tflspec says so, once)
  expect_false(file.path("spec", "codelists.yml") %in% names(s$planner$spec$text))
  expect_false(anyNA(s$planner$sheets$codelists$output_id))
  expect_false("ANRIND" %in% s$planner$sheets$codelists$variable)
  cl <- .study_codelists(s$planner)
  expect_false(anyNA(cl$output_id))
  expect_false("ANRIND" %in% cl$variable)
  s2 <- save_study(s)
  expect_null(s2$ard_problem)
  for (id in c("DM", "DM2", "DM3")) {
    expect_true(file.exists(file.path(s$path, "programs", "ard", paste0(id, ".R"))))
  }
  expect_false(any(grepl("ANRIND", readLines(file.path(s$path, "programs", "ard", "DM.R")))))
  # (nor the ARS)
  txt <- paste(utils::capture.output(utils::str(.ars_build(s2)$ars, max.level = 99)),
               collapse = "
")
  expect_false(grepl("ANRIND", txt, fixed = TRUE))
})

test_that("a report has its own lists, and the study's by a variable's name where it defines none (open rows, SR1546)", {
  cl_home()
  s <- cl_study("CL2")
  cl <- .study_codelists(s$planner)
  expect_setequal(unique(cl$output_id), c("DM", "DM2", "DM3"))
  # (DM and DM2 define no SEX: the study's list, flagged open; DM3 has its own)
  expect_identical(cl_labels(cl, "DM", "SEX"), c("DefF", "DefM"))
  expect_identical(cl_labels(cl, "DM2", "SEX"), c("DefF", "DefM"))
  expect_identical(cl_labels(cl, "DM3", "SEX"), c("OwnF", "OwnM"))
  expect_true(all(cl$open[cl$output_id %in% c("DM", "DM2") & cl$variable == "SEX"]))
  expect_false(any(cl$open[cl$output_id == "DM3" & cl$variable == "SEX"], na.rm = TRUE))
  # the sheet's columns and the ARD program's marks
  expect_setequal(setdiff(names(cl), c("open", "drop_empty")), setdiff(names(s$planner$sheets$codelists), "note"))
  # the programs
  expect_true(any(grepl("^cl_sex <- ", cl_ard(s, "DM"))))
  expect_true(any(grepl("^cl_sex <- ", cl_ard(s, "DM2"))))
  # (the ARD program: the list's codes in its order -- since tflspec's
  # CANON-3 without labels, which are the report program's plan_labels();
  # the labelled form is the tflspec before it)
  expect_true(any(c("cl_sex <- c(\"F\", \"M\")", "cl_sex <- c(F = \"OwnF\", M = \"OwnM\")") %in%
                    cl_ard(s, "DM3")))
})

test_that("an own list written by the app wins at once; one removed is the study's by name again", {
  cl_home()
  s <- cl_study("CL3")
  p <- s$planner
  # DM: an own list, written into the report's object
  p <- set_codelist(p, "DM", data.frame(variable = "SEX", value = c("M", "F"),
                                        label = c("EditM", "EditF"), order = c("1", "2")))
  expect_identical(.planner_body(p), p$spec$base)
  cl <- .study_codelists(p)
  expect_identical(cl_labels(cl, "DM", "SEX"), c("EditM", "EditF"))
  # DM3: the own list removed: the report defines none, so the study's list
  # (defaults.yml) is taken by the variable's name
  p <- .spec_put_codelists(p, "DM3", p$sheets$codelists[0L, , drop = FALSE])
  expect_identical(nrow(sheet_rows(p, "codelists", "DM3")), 0L)
  cl <- .study_codelists(p)
  expect_identical(cl_labels(cl, "DM3", "SEX"), c("DefF", "DefM"))
})

test_that("an own list with no layer behind it, removed, gives no rows and does not come back from the spec", {
  cl_home()
  s <- cl_study("CL3B")
  p <- set_codelist(s$planner, "DM3", data.frame(variable = "AGEGR1", value = c("a", "b"),
                                                 label = c("A", "B"), order = c("1", "2")))
  p <- save_study(`$<-`(s, "planner", p))$planner
  expect_identical(cl_labels(.study_codelists(p), "DM3", "AGEGR1"), c("A", "B"))
  expect_identical(.planner_body(p), p$spec$base)
  own <- sheet_rows(p, "codelists", "DM3")
  p <- .spec_put_codelists(p, "DM3", own[!own$variable %in% "AGEGR1", , drop = FALSE])
  expect_identical(.planner_body(p), p$spec$base)
  expect_false("AGEGR1" %in% .study_codelists(p)$variable[.study_codelists(p)$output_id %in% "DM3"])
})

test_that("a report that cannot be resolved does not stop the lists: the sheet's rows stand", {
  cl_home()
  s <- cl_study("CL4")
  p <- s$planner
  p$spec$outputs[["DM2"]]$extends <- "nothing_here"
  cl <- expect_no_error(.study_codelists(p))
  expect_setequal(unique(cl$output_id), c("DM", "DM3"))
})

test_that("the ARD built with a report's own lists is built, not outdated (programs, tflspec's build, the batch's hash)", {
  cl_home()
  s <- save_study(cl_study("CL6"))
  # (a new study sets a rounding: tflspec's fingerprint counts it, the app's
  # too, tflplanner#1336)
  expect_false(is.null(tflspec::tfl_study_rounding(s$planner$spec$study)))
  # the ARD program of the planner
  u <- update_study_ard(s, "DM2")
  expect_true(u$ok)
  expect_identical(ard_status(s)$state[ard_status(s)$output_id == "DM2"], "built")
  # the study ARD tflspec builds from the spec, with the lists it takes from
  # the layers: its fingerprint is the one the planner reads
  sp <- s$planner$spec$study
  suppressMessages(tflspec::tfl_build_ard(sp, dir = s$path, output_id = "DM", save = TRUE))
  expect_identical(ard_status(s)$state[ard_status(s)$output_id == "DM"], "built")
  # batch_code()'s hash, as it writes it
  spec <- structure(s$planner$ard, class = "tfl_ard_spec")
  st <- .read_ard_status(s)
  h <- tflspec::tfl_ard_spec_hash(spec, "DM", dir = s$path,
                                  codelists = .study_codelists(s$planner))
  # (the console's build counts the rounding too: the app's now; the batch's
  # fingerprint of the definition alone is the same definition)
  expect_identical(.ard_hash_now(s, "DM"), st$definition[st$output_id == "DM"])
  expect_true(h %in% .ard_hash_accepted(s, "DM"))
})

test_that("a study with no rounding line and no define.xml: the console's ARD is built, and so is an ARD recorded with the fingerprint of the definition alone", {
  cl_home()
  s <- save_study(cl_study("CL7"))
  f <- file.path(s$path, "spec", "options.yml")
  y <- readLines(f, encoding = "UTF-8")
  writeLines(y[!startsWith(y, "rounding:")], f, useBytes = TRUE)
  s <- suppressMessages(open_study(s$path))
  expect_null(tflspec::.adam_meta_used(s$planner$spec$study))
  suppressMessages(tflspec::tfl_build_ard(s$planner$spec$study, dir = s$path, output_id = "DM", save = TRUE))
  expect_identical(ard_status(s)$state[ard_status(s)$output_id == "DM"], "built")
  expect_identical(.read_ard_status(s)$definition[1L], .ard_hash_now(s, "DM"))
  # (the fingerprint of the definition alone: an ARD the app made before)
  h <- tflspec::tfl_ard_spec_hash(structure(s$planner$ard, class = "tfl_ard_spec"), "DM",
                                  dir = s$path, codelists = .study_codelists(s$planner))
  expect_true(h %in% .ard_hash_accepted(s, "DM"))
  r <- .read_ard_status(s)
  r$definition <- h
  .write_ard_record(s, r)
  expect_identical(ard_status(s)$state[ard_status(s)$output_id == "DM"], "built")
})

test_that("no spec: the sheet's lists as they are", {
  p <- .empty_view()
  expect_null(.study_codelists(p))
  # (a planner of no study spec has its rows in the view only: set_codelist() makes the spec, so the rows are put in)
  p$sheets$codelists <- data.frame(output_id = "DM", variable = "SEX", value = c("F", "M"), label = NA_character_,
                                   order = c("1", "2"), under = NA_character_, list = NA_character_,
                                   stringsAsFactors = FALSE)
  expect_null(p$spec)
  expect_identical(.study_codelists(p), p$sheets$codelists)
  # a spec of no report: the same rows, as an ARD program takes them
  p$spec <- list(study = tflspec::tfl_read_study_spec(withr_tempdir()), outputs = list(),
                 base = .planner_body(p))
  cl <- .study_codelists(p)
  expect_identical(cl[c("output_id", "variable", "value", "order")],
                   p$sheets$codelists[c("output_id", "variable", "value", "order")])
})

test_that("the code lists' screen reads the sheet's rows of its report", {
  cl_home()
  s <- cl_study("CL7")
  p <- s$planner
  # (R/codelists.R's grid: sheet_rows(rv$p, "codelists", report()))
  expect_identical(nrow(sheet_rows(p, "codelists", "DM")), 0L)
  expect_identical(nrow(sheet_rows(p, "codelists", "DM2")), 0L)
  expect_identical(sheet_rows(p, "codelists", "DM3")$label, c("OwnF", "OwnM"))
  # (the study's list by name is not a row of the report's own: DM's SEX is the study's, open)
  cl <- .study_codelists(p)
  expect_false(any(cl$output_id == "DM" & is.na(cl$open)))
})

# ---- spec/codelists.yml: left over, ignored -----------------------------------
# A row with no report can only be an old workbook's now; tflspec's
# tfl_table_spec() refuses such a row, so every call that hands the sheets
# to tflspec leaves them out (.codelists_of_reports()).

test_that(".codelists_of_reports() drops the rows with no report and nothing else", {
  expect_null(.codelists_of_reports(NULL))
  d <- data.frame(output_id = c(NA, "DM"), variable = c("A", "SEX"), value = c("x", "F"))
  expect_identical(.codelists_of_reports(d)$variable, "SEX")
  e <- d[0, ]
  expect_identical(.codelists_of_reports(e), e)
  expect_identical(.codelists_of_reports(d["variable"]), d["variable"])
})

test_that("spec/codelists.yml added outside the app is not taken in; the file changed with it is", {
  cl_home()
  s <- cl_plain("CL10")
  cl_outside(s)
  o <- open_study("CL10")
  expect_identical(o$spec$status, "adopted")
  expect_null(o$spec$problems)
  expect_identical(o$spec$files$file, file.path("spec", "outputs", "DM.yml"))
  expect_false(any(grepl("codelists", o$spec$parts)))
  expect_identical(o$planner$outputs$description[o$planner$outputs$output_id == "DM"], "Changed outside")
  expect_false("ANRIND" %in% o$planner$sheets$codelists$variable)
  expect_false(anyNA(o$planner$sheets$codelists$output_id))
})

test_that("a program is written with the view ahead of the spec, like the one from the spec", {
  cl_home()
  s <- cl_study("CL11")
  p <- s$planner
  expect_false(anyNA(p$sheets$codelists$output_id))
  expect_false(is.null(.code_spec(p)))
  ahead <- cl_ahead(p)
  # (the view ahead of its spec is bridged -- that report alone, #1203 G1 --
  # not the planner's own spec, PR-3b: one report, one program by either path)
  expect_false(identical(.code_spec(ahead), ahead$spec))
  for (id in c("DM", "DM2", "DM3")) {
    a <- program_code(p, id)
    b <- expect_no_error(program_code(cl_ahead(p, id), id))
    expect_false(any(grepl("does not hold", b, fixed = TRUE)))
    # the inherited lists are the ARD program's (set_levels()): neither
    # table program has a line for them; the labels reach the table through
    # one plan_labels() (the sheets path has the lists its sheets hold: an
    # own list, not the inherited ones)
    expect_identical(cl_body(cl_unlabel(b)), cl_body(cl_unlabel(a)), info = id)
  }
})

test_that("the ARS reads a report's own lists: a condition on a label stops", {
  # tflspec #796: the data hold the codes, so a `where` written with a label
  # stops in the ARS as in the ARD program, and says the code to write
  cl_home()
  s <- cl_study("CL13")
  p <- s$planner
  i <- which(p$ard$analyses$output_id == "DM3" & p$ard$analyses$analysis_id == "AGE")
  p$ard$analyses$where[i] <- "SEX == \"OwnF\""
  s$planner <- p
  # (OwnF is DM3's own label of F)
  expect_error(.ars_build(s), "SEX: write \"F\" for \"OwnF\"", fixed = TRUE)
})

test_that("the study is saved after an edit, and spec/codelists.yml is left as it is", {
  cl_home()
  s <- cl_plain("CL14")
  cl_outside(s)
  o <- open_study("CL14")
  cp <- file.path(s$path, "spec", "codelists.yml")
  md5 <- unname(tools::md5sum(cp))
  p <- cl_ahead(o$planner)
  o$planner <- p
  # the edit taken into the spec (the bridge), then saved
  y <- expect_no_error(.spec_sync(p, o$meta))
  expect_identical(unname(tools::md5sum(cp)), md5)
  o2 <- expect_no_error(save_study(o))
  expect_identical(unname(tools::md5sum(cp)), md5)
  # written back from the last save, and a save over the files
  expect_no_error(write_spec(o2))
  expect_identical(unname(tools::md5sum(cp)), md5)
  expect_no_error(save_study(o2, spec = "overwrite"))
  expect_identical(unname(tools::md5sum(cp)), md5)
  # (and still no list of it in a report's)
  expect_false("ANRIND" %in% open_study("CL14")$planner$sheets$codelists$variable)
})

test_that("a file added outside is not removed by a save over the files; a study without it gets none", {
  cl_home()
  s <- cl_plain("CL15")
  cp <- file.path(s$path, "spec", "codelists.yml")
  expect_false(file.exists(cp))
  write_spec(s)
  save_study(s, spec = "overwrite")
  expect_false(file.exists(cp))
  # added outside after the last save: the save over the files leaves it
  writeLines(cl_file_text, cp)
  md5 <- unname(tools::md5sum(cp))
  save_study(s, spec = "overwrite")
  expect_identical(unname(tools::md5sum(cp)), md5)
})

test_that("rows with no report are an old workbook's: the old format; a left-over file's lists are not", {
  cl_home()
  s <- cl_study("CL16")
  expect_false(anyNA(s$planner$sheets$codelists$output_id))
  expect_false("codelists" %in% .old_format(s$planner))
  # a planner of a workbook with a row of no report
  p <- s$planner
  p$spec <- NULL
  p$sheets$codelists[nrow(p$sheets$codelists) + 1L, ] <- NA
  p$sheets$codelists[nrow(p$sheets$codelists), c("variable", "value")] <- c("ANRIND", "LOW")
  expect_true("codelists" %in% .old_format(p))
})

test_that("a re-saved spec file with only its line ends changed is no change to the study", {
  cl_home()
  s <- cl_study("CL17")
  f <- file.path(s$path, "spec", "outputs", "DM.yml")
  # (the other line ends than the file has, so its bytes do change: on
  # Windows writeLines() has already written these with CRLF)
  raw <- readBin(f, "raw", file.size(f))
  x <- readLines(f)
  eol <- if (as.raw(13L) %in% raw) "\n" else "\r\n"
  writeBin(charToRaw(paste0(paste(x, collapse = eol), eol)), f)
  expect_false(identical(readBin(f, "raw", file.size(f)), raw))
  re <- readBin(f, "raw", file.size(f))
  # (8-4-4-3: the line ends alone are no change: the same study, and the file is left as it is)
  o <- open_study("CL17")
  expect_identical(o$spec$status, "same")
  expect_null(o$spec$parts)
  expect_identical(readBin(f, "raw", file.size(f)), re)
})

test_that("a change to a left-over spec/codelists.yml is no change to the study", {
  cl_home()
  s <- cl_study("CL18")
  cp <- file.path(s$path, "spec", "codelists.yml")
  writeLines("ANRIND: [{value: LOW, label: Lower}, {value: HIGH, label: High}]", cp)
  md5 <- unname(tools::md5sum(cp))
  o <- open_study("CL18")
  expect_identical(o$spec$status, "same")
  expect_null(o$spec$parts)
  expect_false("Lower" %in% o$planner$sheets$codelists$label)
  expect_false(anyNA(o$planner$sheets$codelists$output_id))
  expect_identical(unname(tools::md5sum(cp)), md5)
  # removed outside: no change either
  unlink(cp)
  expect_identical(open_study("CL18")$spec$status, "same")
})

test_that("the other readers of the sheets leave an old workbook's rows with no report out too", {
  cl_home()
  s <- cl_study("CL19")
  s$planner$sheets$codelists[nrow(s$planner$sheets$codelists) + 1L, ] <- NA
  s$planner$sheets$codelists[nrow(s$planner$sheets$codelists), c("variable", "value")] <-
    c("ANRIND", "LOW")
  expect_true(anyNA(s$planner$sheets$codelists$output_id))
  expect_false(anyNA(.study_table_spec(s)$codelists$output_id))
  # (preview_pages() of the sheets -- a planner with no spec; with one it
  # plans the report resolved, #964 -- builds the table spec first: it stops
  # later, on no data)
  p <- s$planner
  p$spec <- NULL
  msg <- tryCatch(preview_pages(p, "DM", data.frame()),
                  error = function(e) conditionMessage(e))
  expect_false(grepl("has no `output_id`", msg, fixed = TRUE))
})

# ---- a study saved before tflspec #659 ----------------------------------------
# Its record lists spec/codelists.yml, and the folder still has the file.

# the messages of `expr` (tflspec's, once a read) by their text
cl_messages <- function(expr) {
  msgs <- character()
  withCallingHandlers(expr, message = function(m) {
    msgs <<- c(msgs, conditionMessage(m))
    invokeRestart("muffleMessage")
  })
  msgs
}

test_that("a study recorded with spec/codelists.yml opens as it was: no change, no parts, no error", {
  cl_home()
  s <- cl_study("CL20")
  cp <- file.path(s$path, "spec", "codelists.yml")
  md5 <- unname(tools::md5sum(cp))
  rel <- file.path("spec", "codelists.yml")
  # the record of the earlier version: the file in its fingerprints
  f <- .state_file("CL20")
  st <- .read_state("CL20")
  expect_false(rel %in% names(st$files))
  st$files[[rel]] <- list(md5 = md5, size = file.size(cp))
  writeLines(.json(st), f)
  expect_true(rel %in% names(.read_state("CL20")$files))
  before <- s$planner$sheets$codelists
  msgs <- cl_messages(o <- open_study("CL20"))
  expect_identical(o$spec$status, "same")
  expect_null(o$spec$parts)
  expect_null(o$spec$problems)
  expect_identical(o$planner$sheets$codelists, before)
  expect_false(anyNA(o$planner$sheets$codelists$output_id))
  expect_identical(.study_codelists(o$planner), .study_codelists(s$planner))
  # (tflspec says once per open that the file is not read)
  expect_identical(sum(grepl("codelists.yml", msgs, fixed = TRUE)), 1L)
  # a repeat open and a save are quiet too
  msgs2 <- cl_messages(o2 <- open_study("CL20"))
  expect_identical(o2$spec$status, "same")
  expect_identical(o2$planner$sheets$codelists, before)
  expect_identical(sum(grepl("codelists.yml", msgs2, fixed = TRUE)), 1L)
  msgs3 <- cl_messages(o3 <- save_study(o2))
  expect_identical(sum(grepl("codelists.yml", msgs3, fixed = TRUE)), 0L)
  expect_null(o3$ard_problem)
  expect_identical(o3$planner$sheets$codelists, before)
  expect_identical(unname(tools::md5sum(cp)), md5)
  expect_identical(open_study("CL20")$spec$status, "same")
  expect_false(rel %in% names(.read_state("CL20")$files))
})

test_that("an import takes no spec/codelists.yml in: alone it is no definition file, in a folder it is left out", {
  cl_home()
  s <- cl_study("CL21")
  d <- withr_tempdir()
  one <- file.path(d, "lists.yml")
  writeLines(cl_file_text, one)
  expect_true(is.na(.import_place(one, character())))
  expect_error(preview_spec_import("CL21", one), "No definition file")
  # a copy of the study folder (an export) with the file in it
  dir.create(file.path(d, "copy", "spec"), recursive = TRUE)
  file.copy(file.path(s$path, "study.yml"), file.path(d, "copy", "study.yml"))
  writeLines(cl_file_text, file.path(d, "copy", "spec", "codelists.yml"))
  expect_true(is.na(.import_place(file.path(d, "copy", "spec", "codelists.yml"), character(),
                                  "spec/codelists.yml")))
  stage <- .stage_import(s$path, file.path(d, "copy"), output_ids(s$planner))
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  expect_false("codelists.yml" %in% basename(attr(stage, "placed")))
})
