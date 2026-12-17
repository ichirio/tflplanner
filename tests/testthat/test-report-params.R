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

test_that("8-6-4, 3-3-9 the Add dialog writes a full report, an edit keeps it full, and the card converts it", {
  skip_if_quick()
  rp_sample()
  suppressMessages(setup_tflplanner(report_params = "full"))
  shiny::testServer(server_for("RPAR"), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "table", modal_how = "template", modal_tpl_table = rp_tpl,
                      modal_id = "ZZ-5", modal_desc = "", modal_section = "")
    put <- function(pre, a, v) {
      do.call(session$setInputs, stats::setNames(list(v), paste0(pre, .tpl_id_part(rp_tpl), "__", a)))
    }
    put("mtpl_", "population", "SAF")
    put("mtpl_", "by", "TRT01A")
    put("mtpl_", "continuous", "AGE")
    suppressMessages(session$setInputs(add_ok = 1))
    id <- "T-ZZ-5"
    expect_true(.report_is_full(rv$p, id))
    all <- names(rp_args(rv$p, id))
    session$setInputs(target = id, nav = "make", step = "content", content_nav = "content")
    expect_match(paste(as.character(output$tpl_card_ard$html), collapse = ""), "Same as the default", fixed = TRUE)
    # an edit, and taken back: still every argument
    put("tpl_", "total", TRUE)
    expect_true(rp_args(rv$p, id)$total)
    session$setInputs(tpl_revert = "total")
    expect_setequal(names(rp_args(rv$p, id)), all)
    expect_false(isTRUE(rp_args(rv$p, id)$total))
    session$setInputs(tpl_params = "minimal")
    expect_setequal(names(rp_args(rv$p, id)), c("from", "population", "by", "continuous"))
    session$setInputs(tpl_params = "full")
    expect_setequal(names(rp_args(rv$p, id)), all)
  })
})
