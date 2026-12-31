# The page sheets' helpers (R/page_sheets.R): step 3's form shows each value
# with where it comes from -- the report's own rows or Standard's -- and
# writes only the report's own rows.

skip_if_quick()  # slow: not in the quick check of a PR into next (helper.R)


# The same reports with no study rows of the look, as a study's sheets hold
# them (tflspec#1078: the reports' rows only; the study's look is its copy
# of its series' standard page): a planner the bridge writes, so the Page
# form and a study can be made from it
pg_reports_planner <- function() {
  with_sample_tokens(add_output(add_output(new_planner(), "T1"), "T2"))
}

# the tokens of a report's own page
page_tokens <- function(p, id) sheet_rows(p, "tokens", id)[c("name", "value")]

test_that("a report's own line of a band, and the number its next one takes", {
  p <- pg_reports_planner()
  q <- .pgs_set_line(p, "T1", "header", "3", left = "Own only")
  d <- page_lines_from(q, "header", "T1")
  expect_identical(d$left, "Own only")
  expect_identical(d$from, "own")
  expect_identical(.page_new_line(q, "footer", "T1"), "1")
  expect_false(.page_new_line(q, "header", "T1") %in% c("3", .study_band_rows(q, "header")$line))
  expect_identical(nrow(sheet_rows(q, "header", "T2")), 0L)
})

test_that("titles and footnotes: the heading is the header's {OUTPUT_TITLE}, lines as the bands", {
  skip_on_cran()
  # (the header is the study's copy of its series' standard page,
  # tflspec#1078: the test series' prints {OUTPUT_TITLE})
  p <- .pgs_set_token(pg_reports_planner(), "T1", "OUTPUT_TITLE", "Demographics")
  h <- as.character(.page_form_ui(p, "T1", identity))
  expect_match(h, "The header prints {OUTPUT_TITLE}: Demographics", fixed = TRUE)
  expect_match(h, 'data-name="OUTPUT_TITLE"', fixed = TRUE)
  expect_match(h, 'value="Demographics"', fixed = TRUE)
  # one field: the report's information, not again with the tokens
  expect_identical(lengths(regmatches(h, gregexpr("info:OUTPUT_TITLE", h, fixed = TRUE))), 1L)
  expect_false(grepl("token:OUTPUT_TITLE", h, fixed = TRUE))
  expect_match(h, '<option value="{PROGRAM}">', fixed = TRUE)
  # a header without {OUTPUT_TITLE}: no heading -- a study whose copy's
  # standard page has no line that says it
  local_home()
  s <- new_study("PG-H", planner = pg_reports_planner())
  pg <- .style_page_get(s$path, test_series, "page_standard")
  pg$header$first <- Filter(function(l) !any(grepl("{OUTPUT_TITLE}", unlist(l), fixed = TRUE)),
                            pg$header$first)
  .style_page_set(s$path, test_series, "page_standard", pg)
  h0 <- as.character(.page_form_ui(open_study("PG-H")$planner, "T1", identity))
  expect_match(h0, 'data-name="OUTPUT_TITLE"', fixed = TRUE)
  expect_false(grepl("The header prints {OUTPUT_TITLE}", h0, fixed = TRUE))
  # a footnote of this report
  q <- .pgs_set_line(pg_reports_planner(), "T1", "footnotes", "1", left = "n (%) of the subjects")
  expect_identical(page_lines_from(q, "footnotes", "T1")$line, "1")
  code <- tflspec::tfl_report_code(.spec_object(q, report_sheets(), character()), "T1")
  expect_true(any(grepl("n (%) of the subjects", code, fixed = TRUE)))
})

test_that("a report's information: one store each, back to its default", {
  p <- add_output(new_planner(), "T1")
  p <- .set_report_info(p, "T1", "OUTPUT_TITLE", "Demographics")
  expect_identical(page_tokens(p, "T1")$value, "Demographics")
  p <- .set_report_info(p, "T1", "OUTPUT_TITLE", "")
  expect_false("OUTPUT_TITLE" %in% page_tokens(p, "T1")$name)
  # the section: the report list's; a row the TOC wrote before goes
  p <- .pgs_set_token(p, "T1", "OUTPUT_SECTION", "14.1")
  p <- .set_report_info(p, "T1", "OUTPUT_SECTION", "14.1 Demographics")
  expect_identical(p$outputs$section, "14.1 Demographics")
  expect_false("OUTPUT_SECTION" %in% page_tokens(p, "T1")$name)
  expect_error(.set_report_info(p, "T1", "PAGE", "1"), "Not a report's information")
})

test_that("a token added and removed from the form; the veil only for the user's work", {
  local_home()
  new_study("S1", planner = pg_reports_planner())
  shiny::testServer(server_for("S1"), {
    rv <- session$userData$rv
    session$setInputs(target = "T1", nav = "make", step = "page")
    session$setInputs(pg_act = list(act = "token_add", sheet = "", col = "", line = "",
                                    name = "data_cutoff", value = "2026-09-30", n = 1))
    d <- page_tokens(rv$p, "T1")
    expect_identical(d$value[d$name == "DATA_CUTOFF"], "2026-09-30")
    session$setInputs(pg_act = list(act = "token_reset", sheet = "", col = "", line = "",
                                    name = "DATA_CUTOFF", n = 2))
    expect_false("DATA_CUTOFF" %in% page_tokens(rv$p, "T1")$name)
    # a report list's name, or rtfreporter's: not a page's token
    for (nm in c("output_population", "PAGE")) {
      session$setInputs(pg_act = list(act = "token_add", sheet = "", col = "", line = "",
                                      name = nm, value = "x", n = runif(1)))
      expect_false(toupper(nm) %in% page_tokens(rv$p, "T1")$name)
    }
    session$setInputs(pg_edit = list(target = NULL, kind = "token", name = "OUTPUT_SECTION",
                                     value = "x", n = 3))
    expect_false("OUTPUT_SECTION" %in% page_tokens(rv$p, "T1")$name)
    # the title: the report's information
    session$setInputs(pg_edit = list(kind = "info", name = "OUTPUT_TITLE",
                                     value = "Demographics", n = 4))
    expect_identical(page_tokens(rv$p, "T1")$value[page_tokens(rv$p, "T1")$name == "OUTPUT_TITLE"],
                     "Demographics")
    # the report picker follows it, and the section
    rows <- session$userData$run_end$rows
    expect_identical(rows()$title[rows()$output_id == "T1"], "Demographics")
    session$setInputs(pg_edit = list(kind = "info", name = "OUTPUT_SECTION",
                                     value = "14.1 Demographics", n = 5))
    expect_identical(rows()$section[rows()$output_id == "T1"], "14.1 Demographics")
  })
  html <- as.character(app_ui())
  expect_match(html, "html.shiny-busy.rp-user-busy body::after", fixed = TRUE)
  expect_false(grepl("html.shiny-busy body::after", html, fixed = TRUE))
})

test_that("{OUTPUT_POPULATION} by default the label of the report's analysis set; a row wins", {
  p <- add_output(new_planner(), "T1")
  p$ard$populations <- .normalize_ard_sheet(data.frame(
    population_id = "SAF", dataset = "ADSL", where = 'SAFFL == "Y"'), "populations")
  p <- set_report_population(rows_planner(p), "T1", "SAF")
  q <- .with_population_tokens(p)
  expect_identical(page_tokens(q, "T1")$value, .pop_label(p, "SAF"))
  # not written to the planner's sheets
  expect_false("OUTPUT_POPULATION" %in% page_tokens(p, "T1")$name)
  # a row (the TOC's, typed) wins
  r <- .with_population_tokens(.pgs_set_token(p, "T1", "OUTPUT_POPULATION", "Safety Analysis Set"))
  expect_identical(page_tokens(r, "T1")$value, "Safety Analysis Set")
  # the report's tokens as the program has them
  p$sheets$header <- .normalize_sheet(data.frame(output_id = NA, line = "1",
                                                 center = "({OUTPUT_POPULATION})"), "header")
  tok <- tflspec::tfl_report_tokens(.spec_object_last(p, c(table_sheets(), report_sheets()),
                                                      unique(c(.study_keys$table, .study_keys$report))), "T1")
  expect_identical(tok[["OUTPUT_POPULATION"]], .pop_label(p, "SAF"))
})

test_that("{OUTPUT_SECTION} by default the report's section; a row wins", {
  p <- add_output(new_planner(), "T1", section = "14.1 Demographics")
  q <- .with_population_tokens(p)
  d <- page_tokens(q, "T1")
  expect_identical(d$value[d$name == "OUTPUT_SECTION"], "14.1 Demographics")
  r <- .with_population_tokens(.pgs_set_token(p, "T1", "OUTPUT_SECTION", "14.1"))
  d <- page_tokens(r, "T1")
  expect_identical(d$value[d$name == "OUTPUT_SECTION"], "14.1")
})
