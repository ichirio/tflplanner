# The form of a new report SPEC, every argument of its template or only those
# that differ from the defaults: the app's setting, add_output(), the Add
# dialog, the badge of a default written out, and the conversion of a report
# (canon 2026-12-17; tflplanner#1131).

rp_sample <- function(env = parent.frame(), id = "RPAR") {
  home <- local_home(env)
  s <- suppressMessages(create_sample_study(run = FALSE, home = home, study_id = id))
  invisible(tfl_copy_templates(s$path, series = test_series))
  s
}
rp_tpl <- "tflspec_v1/t_summary"
rp_args <- function(p, id) p$spec$outputs[[id]]$template$args

test_that("8-6-4 the setting: full when none is set, kept by a later setup, refused when it is neither", {
  home <- local_home()
  cfg <- tflplanner_config()
  cfg$report_params <- NULL
  .write_config(cfg)
  expect_identical(.report_params(), "full")
  suppressMessages(setup_tflplanner(report_params = "minimal"))
  suppressMessages(setup_tflplanner(port = 7471))
  expect_identical(.report_params(), "minimal")
  expect_error(setup_tflplanner(report_params = "short"), "full")
})

test_that("2-3-1-3, 3-3-9 add_output() makes a template report in the form asked, else the setting's; set_report_params() converts it", {
  p <- rp_sample()$planner
  tpl <- list(name = rp_tpl, population = "SAF", by = "TRT01A", continuous = "AGE")
  a <- add_output(p, "T-ZZ-1", "Demography", template = tpl, params = "full")
  b <- add_output(p, "T-ZZ-1", "Demography", template = tpl)
  expect_identical(a$outputs$description[a$outputs$output_id == "T-ZZ-1"], "Demography")
  expect_setequal(names(rp_args(b, "T-ZZ-1")), c("from", "population", "by", "continuous"))
  expect_true(all(c("from", "by", "continuous", "total") %in% names(rp_args(a, "T-ZZ-1"))))
  expect_true(.report_is_full(a, "T-ZZ-1"))
  expect_false(.report_is_full(b, "T-ZZ-1"))
  # one form to the other and back, the same report
  expect_setequal(names(rp_args(set_report_params(a, "T-ZZ-1", "minimal"), "T-ZZ-1")), c("from", "population", "by", "continuous"))
  expect_identical(rp_args(set_report_params(b, "T-ZZ-1", "full"), "T-ZZ-1"), rp_args(a, "T-ZZ-1"))
  res <- function(x) tflspec::tfl_resolve_output(x$spec$outputs[["T-ZZ-1"]], x$spec$study)
  expect_identical(res(a)$content, res(b)$content)
  expect_error(set_report_params(a, "T-NONE"), "No report")
  # a full report of another set is still one; its template needs a set
  expect_true(.report_is_full(set_report_population(a, "T-ZZ-1", "ENR"), "T-ZZ-1"))
  expect_error(set_report_population(a, "T-ZZ-1", NA), "needs an analysis set")
  expect_error(add_output(p, "T-ZZ-2", template = tpl, process_code = "data"), "process_code")
})

test_that("3-3-9 the conversion keeps an edit of the view that is not in the spec yet", {
  p <- rp_sample()$planner
  p <- add_output(p, "T-ZZ-1", "Demography", params = "minimal",
                  template = list(name = rp_tpl, population = "SAF", by = "TRT01A", categorical = "SEX"))
  p <- set_codelist(p, "T-ZZ-1", data.frame(variable = "SEX", value = c("F", "M"), label = c("Women", "Men")))
  said <- function(x) grepl("Women", paste(x$spec$text[[x$spec$where[["T-ZZ-1"]]]], collapse = "\n"), fixed = TRUE)
  q <- set_report_params(p, "T-ZZ-1", "full")
  expect_true(.report_is_full(q, "T-ZZ-1"))
  expect_true(said(q))
})

test_that("3-3-8 an argument written at the default has its own badge and stays under More settings", {
  st <- new_planner()$spec$study
  full <- tflspec::tfl_report_params(tflspec::tfl_output(
    "T-1", "table", template = list(name = rp_tpl, by = "TRT01A")), st)
  args <- .tpl_args_of(full$template)
  chg <- tflspec::.tpl_changed_args(full$template, st)
  expect_identical(.tpl_badge_of("total", args, NULL, chg)$kind, "same")
  expect_match(as.character(.tpl_badge_tag(list(kind = "same"), identity)), "Same as the default", fixed = TRUE)
  g <- .tpl_card_groups(.tpl_params(rp_tpl), args, chg)
  expect_true("by" %in% g$up)
  expect_false(any(vapply(.tpl_params(rp_tpl)[setdiff(g$up, "by")],
                          function(x) !isTRUE(x$required) && !.tpl_is_key(x), NA)))
})

test_that("3-1-14-3 the dialog of full reports starts with the sample values; emptied, they are not written", {
  prm <- .tpl_params("tflspec_v1/t_summary")
  expect_null(.tpl_dialog_start(prm$continuous))
  expect_identical(.tpl_dialog_start(prm$continuous, sample = TRUE), c("AGE", "HEIGHTBL"))
  raws <- list(population = "SAF", by = "TRT01A", continuous = c("AGE", "HEIGHTBL"), categorical = character())
  a <- .tpl_dialog_args(prm, raws, sample = TRUE)
  expect_identical(a$continuous, c("AGE", "HEIGHTBL"))
  expect_null(a$categorical)
  # a `!series` default is the field's start too, and no edit when it is left
  sv <- .tpl_series_values(NULL, "tflspec_v1/t_event")
  ev <- .tpl_params("tflspec_v1/t_event")
  expect_identical(.tpl_dialog_start(ev$population, series = sv), "SAF")
  expect_identical(.tpl_dialog_start(ev$missing_label %||% prm$missing_label, series = sv), sv$missing_label)
  raws$missing_label <- sv$missing_label
  expect_null(.tpl_dialog_args(prm, raws, series = sv)$missing_label)
  # a required one: its rows as the table field sends them; emptied, it is missing
  prm <- .tpl_params("tflspec_v1/t_event")
  smp <- .tpl_dialog_start(prm$events, sample = TRUE)
  expect_length(smp, 2L)
  raws <- list(population = "SAF", by = "TRT01A", from = "ADAE")
  expect_identical(attr(.tpl_dialog_args(prm, raws, sample = TRUE), "missing"), "events")
  raws$events <- .tpl_table_state(smp, prm$events)
  expect_equal(.tpl_dialog_args(prm, raws, sample = TRUE)$events, smp, ignore_attr = TRUE)
  p <- rp_sample()$planner
  for (nm in c("t_summary", "t_dm_baseline", "t_event")) {
    p <- add_output(p, paste0("T-ZZ-", nm), template = c(
      list(name = paste0("tflspec_v1/", nm), population = "SAF", by = "TRT01A"),
      if (nm == "t_event") list(from = "ADAE")), params = "full")
    o <- p$spec$outputs[[paste0("T-ZZ-", nm)]]
    said <- unlist(o$template$args[c("continuous", "categorical")])
    if (nm != "t_event") expect_identical(unname(said), c("AGE", "HEIGHTBL", "SEX", "RACE"))
    expect_s3_class(tflspec::tfl_resolve_output(o, p$spec$study), "tfl_output")
  }
})

test_that("8-6-4, 3-3-9 Add writes a full report with the samples, an edit keeps it full, and the card converts it", {
  skip_if_quick()
  rp_sample()
  suppressMessages(setup_tflplanner(report_params = "full"))
  shiny::testServer(server_for("RPAR"), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "table", modal_how = "template", modal_tpl_table = rp_tpl,
                      modal_id = "T-ZZ-5", modal_desc = "Own title", modal_section = "")
    put <- function(pre, a, v) {
      do.call(session$setInputs, stats::setNames(list(v), paste0(pre, .tpl_id_part(rp_tpl), "__", a)))
    }
    suppressMessages(session$setInputs(add_ok = 1))
    id <- "T-ZZ-5"
    # the samples of the arguments with no default, written at Add (2-4-1-7)
    expect_true("HEIGHTBL" %in% unlist(rp_args(rv$p, id)$continuous))
    expect_true("RACE" %in% unlist(rp_args(rv$p, id)$categorical))
    # (the rest put in the builder, 2-4-1)
    tpl_fill(session, output, id, list(population = "SAF", by = "TRT01A", continuous = "AGE"))
    expect_true(.report_is_full(rv$p, id))
    all <- names(rp_args(rv$p, id))
    session$setInputs(target = id, nav = "make", step = "content", content_nav = "content")
    tpl_reopen(session, id)
    expect_match(paste(as.character(output$tpl_card_ard$html), collapse = ""), "Same as the default", fixed = TRUE)
    # an edit, and taken back: still every argument
    put("tpl_", "total", TRUE)
    expect_true(rp_args(rv$p, id)$total)
    session$setInputs(tpl_revert = "total")
    expect_setequal(names(rp_args(rv$p, id)), all)
    expect_false(isTRUE(rp_args(rv$p, id)$total))
    # a field with no value says so back when it is drawn: no edit
    ver <- rv$bver
    put("tpl_", "where", "")
    expect_identical(rv$bver, ver)
    # a field emptied is its default again, written out as the others are
    was <- rp_args(rv$p, id)
    put("tpl_", "col_header_n_data", NULL)
    expect_identical(rp_args(rv$p, id), was)
    # "(none)" stays the report's own
    put("tpl_", "where__none", TRUE)
    expect_s3_class(rp_args(rv$p, id)$where, "tfl_unset")
    session$setInputs(tpl_revert = "where")
    session$setInputs(tpl_params = "minimal")
    # (categorical: its sample, written at Add, 2-4-1-7)
    expect_setequal(names(rp_args(rv$p, id)), c("from", "population", "by", "continuous", "categorical"))
    session$setInputs(tpl_params = "full")
    expect_setequal(names(rp_args(rv$p, id)), all)
    # another template that asks for its dataset: the report's is carried
    session$setInputs(tpl_switch = "tflspec_v1/l_records")
    session$setInputs(tpl_switch_ok = 1)
    expect_identical(.tpl_of(rv$p, id)$name, "tflspec_v1/l_records")
    expect_identical(rp_args(rv$p, id)$from, "ADSL")
    expect_true(.report_is_full(rv$p, id))
  })
})

test_that("a template report's set written from the report list or step 1 stays in its file; adding one makes no half view (#1203 G7)", {
  p <- rp_sample()$planner
  tpl <- list(name = rp_tpl, by = "TRT01A", continuous = "AGE", categorical = "SEX")
  # (added with the TOC's set, not the template's: no warning of a view
  # made while the report lacked it)
  expect_no_warning(a <- add_output(p, "T-ZZ-1", "Demography", template = tpl, population = "SAF"))
  expect_identical(report_population(a, "T-ZZ-1"), "SAF")
  file_of <- function(x) paste(x$spec$text[[x$spec$where[["T-ZZ-1"]]]], collapse = "\n")
  before <- a$spec$outputs[["T-ZZ-1"]]
  b <- set_report_population(a, "T-ZZ-1", "ENR")
  o <- b$spec$outputs[["T-ZZ-1"]]
  expect_identical(report_population(b, "T-ZZ-1"), "ENR")
  # its file: the template and its arguments, no data or analyses of its own
  expect_null(o$data)
  expect_null(o$analysis)
  expect_identical(setdiff(names(o), names(before)), character())
  expect_false(grepl("analysis_id", file_of(b), fixed = TRUE))
  # (a view the sheets cannot hold whole -- a template report's col_header
  # -- warns nothing: the files keep it)
  expect_no_warning(.planner_from_spec(b$spec$study, b$spec$outputs))
  # back to SAF: the report as it was added
  c2 <- set_report_population(b, "T-ZZ-1", "SAF")
  expect_identical(c2$spec$outputs[["T-ZZ-1"]]$template, before$template)
  # with a report of no template, in one call (the report list's column):
  # each written its own way
  own <- Filter(function(id) is.null(.tpl_of(c2, id)) && !is.na(report_population(c2, id)),
                intersect(c2$outputs$output_id, names(c2$spec$outputs)))
  skip_if(!length(own), "no report of its own rows in the sample")
  d <- .write_report_population(c2, c("T-ZZ-1", own[1L]), c("ENR", "ENR"))
  expect_identical(report_population(d, "T-ZZ-1"), "ENR")
  expect_null(d$spec$outputs[["T-ZZ-1"]]$analysis)
  expect_identical(report_population(d, own[1L]), "ENR")
})

test_that("2-2-2-2, 2-2-2-3 a template report copied or renamed keeps its template, col_header and set through a save (#1203 G7)", {
  s <- rp_sample()
  # (a line for the arms, one for the value and its change: a header without
  # one of the table's column variables is refused, tflspec SR1402)
  ch <- list(list(line = "1", cols = ".values", span = "TRT01A", text = "{col1} (N={n})"),
             list(line = "2", cols = "row_label", span = NA, text = "Visit"),
             list(line = "2", cols = ".values", span = "each", text = "{col}"))
  tpl <- list(name = "tflspec_v1/t_by_visit", from = "ADVS", param = "SYSBP", by = "TRT01A",
              col_header = ch)
  p <- add_output(s$planner, "T-ZZ-1", "By visit", template = tpl, population = "SAF")
  p <- copy_output(p, "T-ZZ-1", "T-ZZ-2")
  p <- rename_output(p, "T-ZZ-1", "T-ZZ-3")
  s$planner <- p
  # (the save writes every report's ARD program: a copy made from the
  # view's rows lost a call its ARD needs and stopped it)
  expect_no_warning(s <- suppressMessages(save_study(s)))
  back <- suppressMessages(open_study(s$path))$planner
  expect_false("T-ZZ-1" %in% back$outputs$output_id)
  for (id in c("T-ZZ-2", "T-ZZ-3")) {
    expect_identical(.tpl_of(back, id)$name, "tflspec_v1/t_by_visit")
    expect_identical(lapply(.tpl_of(back, id)$args$col_header, unlist), lapply(ch, unlist))
    expect_identical(report_population(back, id), "SAF")
  }
})

test_that("add_output() of a template report without a description makes it and says its title is missing", {
  p <- rp_sample(id = "RPAR2")$planner
  tpl <- list(name = rp_tpl, population = "SAF", by = "TRT01A", continuous = "AGE")
  expect_message(a <- add_output(p, "T-ZZ-3", template = tpl), "Report 'T-ZZ-3' has no title")
  expect_true("T-ZZ-3" %in% a$outputs$output_id)
  expect_no_message(add_output(p, "T-ZZ-4", "Demography", template = tpl), message = "has no title")
})
