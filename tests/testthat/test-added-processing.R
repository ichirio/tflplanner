# A report that adds processing, written in the app: tflspec's cases
# (inst/validation/added-processing/cases.yml), each by the sheet and by the
# screen's forms.  The file says what the case says, and the programs the app
# writes, run by an R of their own, have the numbers of plain R.
skip_on_cran()
skip_if_quick() # slow: programs are run (helper.R)

ap_cases <- function() {
  f <- system.file("validation", "added-processing", "cases.yml", package = "tflspec")
  skip_if(!nzchar(f), "this tflspec has no cases of added processing")
  x <- yaml::read_yaml(f)$cases
  stats::setNames(x, vapply(x, `[[`, "", "id"))
}

# (a report whose rows are its template's has no sheet: its cards only)
test_that("by the sheet: a report of a page and a style adds data rows, analyses and content", {
  cases <- ap_cases()
  cases <- cases[grepl("^[TLF]1-", names(cases))]
  local_home()
  z <- ap_app_study()
  p <- z$s$planner
  for (id in names(cases)) {
    o <- ap_output(cases[[id]])
    w <- ap_parts(o)
    p <- .spec_add_output(p, ap_base(o), label = id, population = "SAF")
    p <- ap_content(ap_sheet(p, id, w), id, w$content)
  }
  s <- z$s
  s$planner <- p
  suppressMessages(save_study(s))
  got <- ap_run(open_study(s$meta$study_id), names(cases))
  for (id in names(cases)) {
    x <- cases[[id]]
    is <- ap_read(x, got[[id]])
    want <- ap_plain(x, z$adam)
    # (`open:` a case tflspec has wrong today: right here too when it is there; `warns:` the numbers are right)
    if (is.null(x$open) || length(x$warns)) {
      expect(ap_same(is, want), sprintf("%s (%s): %s\nplain R: %s", id, x$added, ap_say(is), ap_say(want)))
    } else {
      expect(!ap_same(is, want), sprintf("%s is right now: take its `open:` line out of tflspec's cases.yml", id))
    }
  }
})

# (`open`: wrong in the app today, and the branch that mends it; right again, its line goes)
test_that("by the forms: the data step's cards of a report on a second-level template", {
  open <- c("L2-derive" = "a listing's data cards vanish after one edit (linux/data-card-derive)")
  cases <- ap_cases()[c("T2-where", "T2-derive", "F2-km-where", "L2-derive")]
  local_home()
  z <- ap_app_study()
  s <- z$s
  outs <- lapply(cases, ap_output)
  for (id in names(cases)) s$planner <- .spec_add_output(s$planner, ap_base(outs[[id]]), label = id, population = "SAF")
  s <- suppressMessages(save_study(s))
  kept <- new.env()
  shiny::testServer(server_for(s$meta$study_id), {
    for (id in names(cases)) {
      open_report(session, id, nav = "make", step = "data")
      tpl_reopen(session, id)
      for (r in ap_parts(outs[[id]])$data) ap_card_row(session, output, r)
    }
    kept$p <- session$userData$rv$p
  })
  s$planner <- kept$p
  suppressMessages(save_study(s))
  got <- ap_run(open_study(s$meta$study_id), names(cases))
  for (id in names(cases)) {
    x <- cases[[id]]
    is <- ap_read(x, got[[id]])
    want <- ap_plain(x, z$adam)
    right <- identical(kept$p$spec$outputs[[id]], outs[[id]]) && ap_same(is, want)
    if (id %in% names(open)) {
      expect(!right, sprintf("%s is right now: take it out of `open`", id))
    } else {
      expect(right, sprintf("%s (%s): %s\nplain R: %s", id, x$added, ap_say(is), ap_say(want)))
    }
  }
})

# A saved `derive:` on the data card: its table has the name and the value.
# Wrong today (linux/data-card-derive: a blank name, the whole text the value);
# the mend turns expect_false() to expect_true().
test_that("a saved derive: is shown as its name and its value", {
  r <- ap_parts(ap_output(ap_cases()[["T2-derive"]]))$data[[1L]]
  def <- .arg_def(.dcard_defs(), "derive")
  rows <- .tbl_state(.tbl_spec(def$type, def, value = r$derive), r$derive)$rows
  expect_false(length(rows) == 1L && identical(rows[[1L]][[1L]], "AGEG"))
})
