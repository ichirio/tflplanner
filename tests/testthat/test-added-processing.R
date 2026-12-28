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

test_that("by the forms: the data step's cards of a report of a layout or report template", {
  cases <- ap_cases()["T2-where"]
  local_home()
  z <- ap_app_study()
  s <- z$s
  o <- ap_output(cases[[1L]])
  s$planner <- .spec_add_output(s$planner, ap_base(o), label = "T2-where", population = "SAF")
  s <- suppressMessages(save_study(s))
  shiny::testServer(server_for(s$meta$study_id), {
    open_report(session, "T2-where", nav = "make", step = "data")
    tpl_reopen(session, "T2-where")
    for (r in ap_parts(o)$data) expect_length(ap_card_row(session, output, r), 0L)
    expect_identical(session$userData$rv$p$spec$outputs[["T2-where"]], o)
  })
})
