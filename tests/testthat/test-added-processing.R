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

ap_sheet_open <- c("L1-row" = "a listing's columns are the grid's, not a sheet of rows", "L1-derive" = "the same", "L1-then" = "the same")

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
    # (tflspec's `open:` lines name what was wrong before the mends merged here: right now is what counts;
    # a first-level listing's columns are the form's grid, not a sheet of rows: its sheet cases stop)
    if (!id %in% names(ap_sheet_open)) {
      expect(ap_same(is, want), sprintf("%s (%s): %s\nplain R: %s", id, x$added, ap_say(is), ap_say(want)))
    } else {
      expect(!ap_same(is, want), sprintf("%s is right now: take it out of ap_sheet_open", id))
    }
  }
})

# By the forms, saved with Save, the study opened again, the app's programs run (ap_drive()).  What a form has no
# field for is listed (`nofield`): the case is right only where the sheet takes that part, or not made by the form.
# `open`: wrong in the app today; right again, its line goes.
ap_form_nofield <- c("T1-then" = "adae_x: then", "T1-many-total" = "ADDED: overall",
                     "L1-derive" = "adae_x: derive", "L1-then" = "adae_x: then")
ap_form_open <- c("L1-row" = "the listing prints subjects outside the report's set (the form has no field for the set)",
                  "L1-derive" = "derive and then have no field of the listing's form",
                  "L1-then" = "derive and then have no field of the listing's form")
ap_form_check <- function(ids) {
  res <- ap_drive(ap_cases_all()[ids])
  for (id in ids) {
    r <- res[[id]]
    expect_identical(unname(r$nofield), unname(ap_form_nofield[id][!is.na(ap_form_nofield[id])]), label = paste(id, "fields the form lacks"))
    if (id %in% names(ap_form_open)) {
      expect(!r$same, sprintf("%s is right now: take it out of ap_form_open", id))
    } else {
      expect(r$same, sprintf("%s: %s\nplain R: %s", id, ap_say(r$is), ap_say(r$want)))
    }
  }
}

test_that("by the forms: a listing and a table on a second-level template, the data step's cards (about 3 min)", {
  local_home()
  ap_form_check(c("L2-derive", "L2-join", "T2-derive", "T2-event-row"))
})

# (about 30 min: every case by the forms, one study; TFLPLANNER_HEAVY=true)
test_that("by the forms: every case driven (heavy)", {
  skip_if_not(identical(Sys.getenv("TFLPLANNER_HEAVY"), "true"), "heavy: TFLPLANNER_HEAVY=true")
  local_home()
  cs <- ap_cases_all()
  ids <- names(cs)[grepl("^(T1|L1|F1)-", names(cs))]
  ids <- c(ids, "T2-where", "T2-then", "T2-event-where", "T2-hier-where", "T2-hier-then", "T2-many-heads", "T2-event-many",
           "T3-dm-where", "T3-dm-derive", "T3-ae-where", "F2-km-where", "F2-trend-where", "F2-trend-then", "L2-where")
  ap_form_check(ids)
})

# A saved `derive:` on the data card: its table has the name and the value (mended: data-card-derive)
test_that("a saved derive: is shown as its name and its value", {
  r <- ap_parts(ap_output(ap_cases()[["T2-derive"]]))$data[[1L]]
  def <- .arg_def(.dcard_defs(), "derive")
  rows <- .tbl_state(.tbl_spec(def$type, def, value = r$derive), r$derive)$rows
  expect_false(length(rows) == 1L && identical(rows[[1L]][[1L]], "AGEG"))
})
