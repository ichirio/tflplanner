# The builder's rows of a template report whose plan_labels() values are R
# (t_dm_baseline's value_labels default, `!r study$codelists$SEX`): no
# heading is read from them, and the form as drawn after the preview writes
# no own plan_labels(); a value in R written back stays R (D1).

test_that("a template's R value labels are no heading: not copied into content, kept as R (D1)", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  nm <- "tflspec_v1/t_dm_baseline"
  invisible(tfl_copy_templates(s$path, nm))
  s <- suppressMessages(reload_from_spec(s, home = home))
  id <- "T-14-1-9"
  o <- tflspec::tfl_output(id, "table", label = "Demographics by sex and race",
                           template = .tpl_write_args(list(name = nm),
                                                      list(categorical = c("SEX", "RACE"))))
  p <- .spec_add_output(s$planner, o, label = "Demographics by sex and race")
  its <- builder_items(p, id)
  # (the template's default: R)
  expect_s3_class(.builder_args(its, "plan_labels")$SEX, "tfl_r")
  # no variable's heading read from it
  vr_was <- .builder_vars_rows(its)
  expect_false(any(c("SEX", "RACE") %in% vr_was$variable))
  # the form after the preview: SEX and RACE from the ARD, no heading of
  # the report's own -- nothing written
  tb <- .builder_tables_own(p, id, its)
  vr <- data.frame(variable = c("SEX", "RACE"), label = NA_character_, order = NA_character_,
                   levels = NA_character_, empty_levels = NA_character_, under = NA_character_)
  w <- .builder_items_from_rows(its, tb, vr, vr_was)
  expect_false("plan_labels" %in% vapply(w, function(x) x$fn, ""))
  # a heading given: written, the R values beside it still R
  vr <- rbind(vr, data.frame(variable = "AGE", label = "Age (years)", order = NA_character_,
                             levels = NA_character_, empty_levels = NA_character_,
                             under = NA_character_))
  w <- Filter(function(x) identical(x$fn, "plan_labels"), .builder_items_from_rows(its, tb, vr, vr_was))
  expect_length(w, 1L)
  p2 <- .builder_item_write(p, id, "plan_labels", w[[1L]]$args)
  txt <- p2$spec$text[[paste0("spec/outputs/", id, ".yml")]]
  expect_true(any(grepl("SEX: !r study$codelists$SEX", txt, fixed = TRUE)))
  expect_false(any(grepl("SEX: study$codelists$SEX", txt, fixed = TRUE)))
})

test_that("a function that makes the whole plan (sample_dm_fn's content): no table_plan() is written beside it", {
  skip_if_not_installed("tflspec")
  .cards_scope_set(list(template = list(name = "tflspec_v1/sample_dm_fn")))
  on.exit(.cards_scope_set(NULL), add = TRUE)
  its <- list(list(fn = "normalize_ard", args = list()), list(fn = "sample_dm_table", args = list(by = "TRT01A")))
  expect_true(.content_makes_plan(its))
  # (plan_empty() makes no plan: a report with it, as the AE tables by SOC and PT, has rows of its own to write)
  expect_false(.content_makes_plan(list(list(fn = "plan_empty", args = list()), list(fn = "plan_cells", args = list()))))
  expect_false(.content_makes_plan(list(list(fn = "table_plan", args = list()), list(fn = "plan_cells", args = list()))))
  vr <- .builder_vars_rows(its, NULL)
  # (the table's key, as read from the ARD)
  tb <- data.frame(cols = "TRT01A", rows = "group = variable", label = NA_character_)
  fns <- function(its) .content_fns(.builder_items_from_rows(its, tb, vr, vr))
  expect_false("table_plan" %in% fns(its))
  # ... a table with none of its own, and no such function: written, as before
  expect_true("table_plan" %in% fns(its[1L]))
})

test_that("a column variable's levels given as R (t_pk_conc's code list) are no value: kept as R, not written", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  invisible(tfl_copy_templates(s$path, "tflspec_v1/t_pk_conc"))
  s <- suppressMessages(reload_from_spec(s, home = home))
  id <- "T-14-2-9"
  o <- tflspec::tfl_output(id, "table", label = "Concentrations",
                           template = list(name = "tflspec_v1/t_pk_conc", population = "SAF", by = "TRT01A"))
  p <- .spec_add_output(s$planner, o, label = "Concentrations")
  its <- builder_items(p, id)
  expect_s3_class(.builder_args(its, "plan_levels")$ATPT, "tfl_r")
  vr <- .builder_vars_rows(its)
  expect_identical(vr$levels[vr$variable == "ATPT"], NA_character_)
  tb <- .builder_tables_own(p, id, its)
  expect_false("plan_levels" %in% vapply(.builder_items_from_rows(its, tb, vr, vr), function(x) x$fn, ""))
  # the values put in an order by hand: those, as values
  vr$levels[vr$variable == "ATPT"] <- "Pre-Dose | 1 hr"
  w <- Filter(function(x) identical(x$fn, "plan_levels"), .builder_items_from_rows(its, tb, vr, vr))
  expect_identical(as.character(unlist(w[[1L]]$args$ATPT)), c("Pre-Dose", "1 hr"))
})
