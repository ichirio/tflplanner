# Make a report with a study that has no report: a line and the button, no step,
# till the study standard's or every row is chosen.

test_that("the page: the line and the report list's own Add for a study with no report, everything else for one with", {
  doc <- xml2::read_html(as.character(app_ui("ja")), encoding = "UTF-8")
  at <- function(x) xml2::xml_find_first(doc, sprintf("//*[@id='%s']", x))
  # (beside the list, under the chooser of a narrow window: these two and no more)
  main <- xml2::xml_children(xml2::xml_parent(at("make_none")))
  expect_match(xml2::xml_attr(main[[1L]], "class"), "rp-compact")
  expect_identical(xml2::xml_attr(main[-1L], "id"), c("make_none", "make_steps"))
  expect_identical(xml2::xml_attr(at("make_none"), "data-display-if"), "output.no_reports == 'yes'")
  expect_identical(xml2::xml_attr(at("make_steps"), "data-display-if"), "output.no_reports != 'yes'")
  expect_identical(vapply(xml2::xml_children(at("make_none")), xml2::xml_text, ""),
                   tr(c("No reports yet", "Add"), "ja"))
  expect_identical(tr("Add", "ja"), trimws(xml2::xml_text(at("add"))))
  for (i in c("step", "report_head", "tpl_head", "rp_preview")) {
    expect_length(xml2::xml_find_all(doc, sprintf("//*[@id='make_steps']//*[@id='%s']", i)), 1L)
  }
})

test_that("a study with no report opens with nothing chosen, one with reports on its first", {
  skip_on_cran()
  local_home()
  sent <- list()
  local_mocked_bindings(updateSelectInput = function(session, inputId, ..., choices = NULL, selected = NULL) {
    if (identical(inputId, "target")) sent[[length(sent) + 1L]] <<- list(choices = unlist(choices), selected = selected)
  }, .package = "shiny")
  suppressMessages(new_study("NONE-1"))
  suppressMessages(new_study("NONE-2", planner = add_output(new_planner(), "T-1", "First")))
  shiny::testServer(server_for("NONE-1"), {
    session$setInputs(nav = "make")
    expect_identical(sent[[length(sent)]]$selected, .no_rows)
    expect_setequal(sent[[length(sent)]]$choices, c(.no_rows, .default_rows, .all_rows))
    session$setInputs(target = .default_rows, studies_rows_selected = 2L, open_study = 1L)
    expect_identical(sent[[length(sent)]]$selected, "T-1")
    expect_setequal(sent[[length(sent)]]$choices, c("T-1", .default_rows, .all_rows))
    # (what was chosen in the study before is not this one's)
    session$setInputs(target = .default_rows, studies_rows_selected = 1L, open_study = 2L)
    expect_identical(sent[[length(sent)]]$selected, .no_rows)
  })
})

test_that("no report: the line; one added: the steps; it deleted: the line; another study opened: as it has reports", {
  skip_on_cran()
  local_home()
  suppressMessages(new_study("NONE-1"))
  watch_add()
  shiny::testServer(server_for("NONE-1"), {
    rv <- session$userData$rv
    expect_identical(output$no_reports, "yes")
    session$setInputs(nav = "make", target = .no_rows)
    expect_identical(output$no_reports, "yes")
    # (the study standard may be filled in before the first report)
    for (k in c(.default_rows, .all_rows)) {
      session$setInputs(target = k)
      expect_identical(output$no_reports, "")
    }
    session$setInputs(target = .no_rows)
    session$setInputs(add = 1, modal_type = "table", modal_id = "14.1.1", modal_desc = "First", modal_section = "",
                      modal_tpl_table = "tflspec_v1/page_standard")
    # (said once: the list has its two rows and no word of its own)
    list_html <- function() paste(as.character(output[["rp-list"]]$html), collapse = "")
    expect_match(list_html(), .default_rows, fixed = TRUE)
    expect_no_match(list_html(), tr("No report matches.", "en"), fixed = TRUE)
    session$setInputs(add_ok = 1)
    expect_identical(rv$p$outputs$output_id, "14.1.1")
    session$setInputs(`rp-q` = "nothing has this")
    expect_match(list_html(), tr("No report matches.", "en"), fixed = TRUE)
    session$setInputs(`rp-q` = "")
    expect_identical(output$no_reports, "")
    session$setInputs(target = .all_rows)
    expect_identical(output$no_reports, "")
    open_report(session, "14.1.1")
    session$setInputs(remove = 1)
    session$setInputs(remove_ok = 1)
    expect_identical(nrow(rv$p$outputs), 0L)
    expect_identical(output$no_reports, "yes")
  })
  suppressMessages(new_study("NONE-2", planner = add_output(new_planner(), "T-1", "First")))
  shiny::testServer(server_for("NONE-1"), {
    rv <- session$userData$rv
    opened <- function(row, n) {
      session$setInputs(studies_rows_selected = row, open_study = n)
      c(rv$study$meta$study_id, output$no_reports)
    }
    expect_identical(opened(2L, 1L), c("NONE-2", ""))
    expect_identical(opened(1L, 2L), c("NONE-1", "yes"))
  })
})
