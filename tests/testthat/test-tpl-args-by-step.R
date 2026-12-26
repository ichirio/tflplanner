# A template report writes its arguments directly under `template:`, beside
# `name:` (plan 23, P2): the one form tflspec reads since PR-3b
# (tflspec#1083), which stops on the old ones -- flat `template: args:` and
# by step (`template: analysis:` / `content:`, #751 item 1).  The cards still
# read the old forms as one map; tflplanner writes a series template's
# report in the direct form, and a built-in template's as tflspec's
# tfl_output holds it (one list `args`, which tfl_write_output() writes
# directly under `template:`), never a part.

# The twin T-14-1-1T (a file in the direct form) with its template as the
# old form wrote it -- `args:` and the step sections -- for the reader
tpl_by_step <- function() {
  o <- yaml::read_yaml(testthat::test_path("fixtures", "twins", "T-14-1-1T.yml"))
  t <- o$template
  o$template <- list(name = t$name, args = t["population"],
                     analysis = t[c("by", "continuous", "categorical", "missing_row")],
                     content = t[c("labels", "cells", "max_rows")])
  o
}

test_that("a template's arguments by step are read as one map, flat ones first", {
  o <- tpl_by_step()
  a <- .tpl_args_of(o$template)
  expect_identical(a$continuous, "AGE")
  expect_identical(a$by, "TRT01A")
  expect_identical(a$labels$AGE, "Age (years)")
  expect_identical(a$max_rows, 26L)
  # (flat `args:` alone, as before)
  expect_identical(.tpl_args_of(list(name = "x", args = list(by = "ARM"))), list(by = "ARM"))
  # (a name in both: the later in the file, here the flat value written
  # last -- the twin's own `args:`, its set, comes first: A2-T)
  t2 <- o$template
  t2$args <- NULL
  t2$args <- list(max_rows = 10L)
  expect_identical(.tpl_args_of(t2)$max_rows, 10L)
  # (not a map: not a step section)
  expect_identical(.tpl_args_of(list(name = "x", content = "a")), list())
})

test_that(".tpl_of() gives T-14-1-1T's values, and .tpl_output() writes them back directly (plan 23, P2)", {
  o <- tpl_by_step()
  p <- list(spec = list(outputs = list(`T-14-1-1T` = o)))
  tp <- .tpl_of(p, "T-14-1-1T")
  expect_identical(tp$name, "tflspec_v1/t_summary")
  expect_true(all(c("by", "continuous", "categorical", "labels", "cells") %in% names(tp$args)))
  # (unchanged: the same values in the file's order, moved up out of
  # `args:` and the step sections; the source dataset, which the file does
  # not say, written at its default, tflspec SR1286)
  w <- .tpl_output(p, "T-14-1-1T", tp$args)
  expect_identical(w$template, c(list(name = "tflspec_v1/t_summary", from = "ADSL"), .tpl_args_of(o$template)))
  expect_identical(names(w$template), c("name", "from", "population", "by", "continuous", "categorical", "missing_row",
                                        "labels", "cells", "max_rows"))
  # (an edit: in its place, no `args:`, no step section -- the twin's set a
  # value like the others, A2-T)
  args <- tp$args
  args$max_rows <- 20L
  args$continuous <- c("AGE", "HEIGHTBL")
  w <- .tpl_output(p, "T-14-1-1T", args)
  expect_false(any(c("args", "data", "analysis", "content", "page") %in% names(w$template)))
  expect_identical(w$template$population, "SAF")
  expect_identical(w$template$max_rows, 20L)
  expect_identical(w$template$continuous, c("AGE", "HEIGHTBL"))
  expect_identical(.tpl_args_of(w$template)$max_rows, 20L)
  # (a removed argument is gone; the report's own fields stay)
  args$max_rows <- NULL
  w <- .tpl_output(p, "T-14-1-1T", args)
  expect_false("max_rows" %in% names(.tpl_args_of(w$template)))
  expect_false("max_rows" %in% names(w$template))
  expect_identical(w$tokens$OUTPUT_POPULATION, "Safety Analysis Set")
  expect_identical(w$page$footnotes[["1"]]$left, "SD = Standard Deviation.")
})

test_that("the source dataset is written again when it is cleared or the template is changed (tflspec SR1286)", {
  p <- list(spec = list(outputs = list(`T-14-1-1T` = tpl_by_step())))
  args <- .tpl_of(p, "T-14-1-1T")$args
  # (a value of the report's own stays)
  expect_identical(.tpl_output(p, "T-14-1-1T", c(args, list(from = "ADSLX")))$template$from, "ADSLX")
  expect_identical(.tpl_output(p, "T-14-1-1T", c(args, list(from = NULL)))$template$from, "ADSL")
  w <- .tpl_output(p, "T-14-1-1T", args["by"], name = "tflspec_v1/t_shift")
  expect_identical(w$template$from, "ADLB")
})

test_that("a series report flat or by step is written back directly under template:, its values and order kept", {
  # (flat `args:`: moved up, a new value after the file's)
  t <- list(name = "tflspec_v1/t_summary", args = list(by = "TRT01A", max_rows = 30L))
  w <- .tpl_write_args(t, list(continuous = "AGE", by = "TRT01A", max_rows = 12L))
  expect_identical(w, list(name = "tflspec_v1/t_summary", by = "TRT01A", max_rows = 12L, continuous = "AGE"))
  # (a name in two places is read in the file's order, the later winning,
  # as tflspec's .tr_given(); written once, where it first came)
  t2 <- list(name = "s/x", args = list(by = "ARM"), analysis = list(by = "TRT01A", continuous = "AGE"))
  expect_identical(.tpl_args_of(t2)$by, "TRT01A")
  w <- .tpl_write_args(t2, .tpl_args_of(t2))
  expect_identical(w, list(name = "s/x", by = "TRT01A", continuous = "AGE"))
  expect_identical(.tpl_args_of(w), .tpl_args_of(t2))
  # (a value left out goes; no emptied section is left)
  w <- .tpl_write_args(t2, list(continuous = "AGE"))
  expect_identical(w, list(name = "s/x", continuous = "AGE"))
  # (every step section, and a value already direct, in the file's order)
  t3 <- list(name = "s/x", data = list(from = "ADSL"), by = "C", content = list(max_rows = 3L),
             page = list(title = "T"))
  w <- .tpl_write_args(t3, .tpl_args_of(t3))
  expect_identical(w, list(name = "s/x", from = "ADSL", by = "C", max_rows = 3L, title = "T"))
  # (the twin by step: the same values, read the same)
  o <- tpl_by_step()
  w <- .tpl_write_args(o$template, .tpl_args_of(o$template))
  expect_identical(w, c(list(name = o$template$name), .tpl_args_of(o$template)))
  expect_identical(.tpl_args_of(w), .tpl_args_of(o$template))
})

test_that("a new series report is written direct; a section's name that is an own parameter stays a value", {
  w <- .tpl_write_args(list(name = "tflspec_v1/t_summary"), list(continuous = "AGE", max_rows = 9L))
  expect_identical(w, list(name = "tflspec_v1/t_summary", continuous = "AGE", max_rows = 9L))
  # (an argument whose step the template does not say: direct as well)
  w <- .tpl_write_args(list(name = "tflspec_v1/t_summary"), list(nosuch = 1L))
  expect_identical(w, list(name = "tflspec_v1/t_summary", nosuch = 1L))
  # (no values: the name alone)
  expect_identical(.tpl_write_args(list(name = "s/x"), list()), list(name = "s/x"))
  # (`ard:` is no section of a series template -- tflspec reads it as an
  # argument named ard and stops -- so it is a value here too, kept until
  # the card's values leave it out)
  t3 <- list(name = "tflspec_v1/t_summary", ard = list(by = "TRT01A"))
  expect_identical(names(.tpl_args_of(t3)), "ard")
  w <- .tpl_write_args(t3, list(by = "TRT01A", continuous = "AGE"))
  expect_identical(w, list(name = "tflspec_v1/t_summary", by = "TRT01A", continuous = "AGE"))
  # (a template whose own parameter is named `data`: its map is that value,
  # not a section -- neither flattened nor dropped -- while `analysis:` is one)
  prm <- list(data = list(name = "data"), by = list(name = "by"))
  local_mocked_bindings(.tpl_params = function(name) prm, .package = "tflplanner")
  d <- list(from = "ADSL", where = "SAFFL == 'Y'")
  t4 <- list(name = "s/x", data = d, analysis = list(by = "ARM"))
  expect_identical(.tpl_args_of(t4), list(data = d, by = "ARM"))
  w <- .tpl_write_args(t4, .tpl_args_of(t4))
  expect_identical(w, list(name = "s/x", data = d, by = "ARM"))
  expect_identical(.tpl_args_of(w), .tpl_args_of(t4))
})

test_that("a built-in template's report keeps its arguments in one args list, an old part read into it", {
  t <- list(name = "demog", args = list(by = "TRT01A", max_rows = 30L))
  w <- .tpl_write_args(t, list(by = "TRT01A", max_rows = 12L, continuous = "AGE"))
  expect_identical(w, list(name = "demog", args = list(by = "TRT01A", max_rows = 12L, continuous = "AGE")))
  # (a value of an old part, `analysis:` / `content:`, goes into `args`, the
  # part goes: tflspec#1083 reads none in a file)
  b <- list(name = "demog", args = list(by = "ARM"), analysis = list(continuous = "AGE"),
            content = list(max_rows = 9L))
  w <- .tpl_write_args(b, list(by = "ARM", continuous = "WEIGHT", zzz = TRUE))
  expect_identical(w, list(name = "demog", args = list(by = "ARM", continuous = "WEIGHT", zzz = TRUE)))
  # (a new report: flat)
  expect_identical(.tpl_write_args(list(name = "demog"), list(by = "TRT01A")),
                   list(name = "demog", args = list(by = "TRT01A")))
})

test_that("T-14-1-1T in SAMPLE-01 has no empty required argument and its preview code runs", {
  skip_on_cran()
  ok <- tryCatch(is.data.frame(tflspec::tfl_arg_defs(template = "tflspec_v1/t_summary")), error = function(e) FALSE)
  skip_if(!isTRUE(ok), "this tflspec has no series templates (tflspec#824)")
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  f <- testthat::test_path("fixtures", "twins", "T-14-1-1T.yml")
  expect_true(file.copy(f, file.path(s$path, "spec", "outputs", "T-14-1-1T.yml")))
  toc_file <- file.path(s$path, "spec", "toc.yml")
  toc <- yaml::read_yaml(toc_file)
  toc$outputs <- c(toc$outputs, list(list(id = "T-14-1-1T", kind = "table", label = "Demographics",
                                          population = "SAF")))
  yaml::write_yaml(toc, toc_file)
  # (its template copied into the study, as the app copies it when a template report is added)
  invisible(tfl_copy_templates(s$path))
  s <- suppressMessages(reload_from_spec(s, home = home))
  p <- s$planner
  tp <- .tpl_of(p, "T-14-1-1T")
  expect_identical(tp$args$continuous, "AGE")
  expect_length(.tpl_missing(tp$name, tp$args, p$spec$study), 0L)
  # (an edit written back directly under `template:`: tflspec reads the
  # new value, and the unedited values the same as by step)
  args <- tp$args
  args$max_rows <- 12L
  w <- .tpl_output(p, "T-14-1-1T", args)
  expect_identical(w$template$max_rows, 12L)
  expect_null(w$template$content)
  w2 <- .tpl_output(p, "T-14-1-1T", tp$args)
  sp <- .code_spec(p)
  a <- tflspec::tfl_resolve_output(sp$outputs[["T-14-1-1T"]], sp$study)
  b <- tflspec::tfl_resolve_output(w2, sp$study)
  expect_identical(b$content, a$content)
  expect_identical(b$ard, a$ard)
  e <- tflspec::tfl_resolve_output(w, sp$study)
  expect_false(identical(e$content, a$content))
})

test_that("the arguments are read where tflspec reads them: directly under template:, and a built-in template's analysis: (#751 item 1)", {
  # (a series template: an argument directly under `template:` is one)
  t <- list(name = "s/x", continuous = "AGE", analysis = list(by = "TRT01A"))
  expect_identical(.tpl_args_of(t), list(continuous = "AGE", by = "TRT01A"))
  # (written back directly, the section's value moved up; a new one after
  # them; one left out goes)
  w <- .tpl_write_args(t, list(continuous = c("AGE", "WEIGHTBL"), by = "TRT01A", max_rows = 9L))
  expect_identical(w, list(name = "s/x", continuous = c("AGE", "WEIGHTBL"), by = "TRT01A", max_rows = 9L))
  expect_identical(.tpl_args_of(w)$max_rows, 9L)
  w <- .tpl_write_args(t, list(by = "TRT01A"))
  expect_false("continuous" %in% names(w))
  expect_identical(.tpl_args_of(w), list(by = "TRT01A"))
  # (an empty map is no section for tflspec: an argument)
  expect_identical(.tpl_args_of(list(name = "s/x", content = list())), list(content = list()))
  # (a built-in template: args:, then its analysis: and content: parts; other keys, the old ard: too, are not read)
  b <- list(name = "demog", args = list(by = "ARM"), analysis = list(continuous = "AGE", by = "X"),
            content = list(max_rows = 9L), ard = list(categorical = "SEX"))
  expect_identical(.tpl_args_of(b), list(by = "ARM", continuous = "AGE", max_rows = 9L))
})

test_that("the reader agrees with tflspec's for a series template (#751 item 1)", {
  given <- tryCatch(get(".tr_given", envir = asNamespace("tflspec")), error = function(e) NULL)
  skip_if(is.null(given), "this tflspec has no .tr_given()")
  # (the direct form, the one tflspec reads since tflspec#1083: a step
  # section is an argument of that name there, which the template has not)
  cases <- list(
    list(name = "s/x", by = "A", continuous = "AGE"),
    list(name = "s/x", continuous = "AGE", max_rows = 3L, title = "T"),
    list(name = "s/x", from = "ADSL", by = "C", labels = list(AGE = "Age")))
  for (t in cases) {
    a <- .tpl_args_of(t)
    expect_identical(a[order(names(a))], {
      g <- given(t, names(a), "s/x", "test")
      g[order(names(g))]
    })
  }
})

test_that("T-14-1-1T's analysis set is seen in step 1 (data) (#751 item 6)", {
  skip_on_cran()
  ok <- tryCatch(is.data.frame(tflspec::tfl_arg_defs(template = "tflspec_v1/t_summary")), error = function(e) FALSE)
  skip_if(!isTRUE(ok), "this tflspec has no series templates (tflspec#824)")
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  expect_true(file.copy(testthat::test_path("fixtures", "twins", "T-14-1-1T.yml"),
                        file.path(s$path, "spec", "outputs", "T-14-1-1T.yml")))
  toc_file <- file.path(s$path, "spec", "toc.yml")
  toc <- yaml::read_yaml(toc_file)
  toc$outputs <- c(toc$outputs, list(list(id = "T-14-1-1T", kind = "table", label = "Demographics",
                                          population = "SAF")))
  yaml::write_yaml(toc, toc_file)
  invisible(tfl_copy_templates(s$path))
  s <- suppressMessages(reload_from_spec(s, home = home))
  suppressMessages(save_study(s, home = home))
  # what tflspec resolves: the template's analysis data, with the report's set
  expect_identical(.o_population(s$planner$spec$outputs[["T-14-1-1T"]]), "SAF")
  ad <- .tpl_resolved(s$planner, "T-14-1-1T")$ard$analysis_data
  expect_identical(vapply(ad, function(x) as.character(x$id), ""), "adsl_sub", ignore_attr = TRUE)
  expect_identical(as.character(ad[[1L]]$from), "ADSL")
  # the data step shows them: the analysis data as a card each (R/data_card.R),
  # the set as the template's argument of role population -- no line or
  # table of its own above them
  shiny::testServer(server_for(s$meta$study_id), {
    session$setInputs(target = "T-14-1-1T", nav = "make", step = "data")
    session$flushReact()
    h <- paste(as.character(output$tpl_card_data$html), collapse = "")
    expect_match(h, 'id="tpl_dc1"', fixed = TRUE)
    expect_match(h, "adsl_sub", fixed = TRUE)
    expect_false(grepl("<code>SAF</code>", h, fixed = TRUE))
    expect_false(grepl('class="table table-sm small mb-0"', h, fixed = TRUE))
  })
})
