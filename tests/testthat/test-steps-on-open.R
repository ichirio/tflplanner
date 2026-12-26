# After an edit of a template report only the open step's card is drawn: a
# step not shown keeps its card and is drawn when it is opened (#1203)

late_study <- function(home) {
  s <- suppressMessages(sample_study_copy(home))
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output(
    "T-LATE", "table", label = "AEs",
    template = list(name = "tflspec_v1/t_shift", args = list(population = "SAF", by = "TRT01A"))), "SAF")
  s$planner <- .spec_add_output(s$planner, o, label = "AEs", population = "SAF")
  suppressWarnings(suppressMessages(save_study(s, home = home)))
}
late_keep <- "<!--rp-keep--><!--rp-due-->"
late_parts <- c(content = "tpl_card", data = "tpl_card_data", ard = "tpl_card_ard", page = "tpl_card_page")
# every step drawn once, as the page asks for them, the content step open
late_open <- function(session, step = "content") {
  session$setInputs(target = "T-LATE", nav = "make", step = step, content_nav = "content")
  for (i in 1:3) session$setInputs(tpl_step_next = list(id = "T-LATE", n = i))
}

test_that("an edit draws the open step's card; another step, opened at once, shows the edit", {
  skip_on_cran()
  home <- local_home()
  s <- late_study(home)
  withr::local_options(tflplanner.steps_late = TRUE)
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    late_open(session)
    card <- function(part) paste(as.character(output[[late_parts[[part]]]]$html), collapse = "")
    # (all drawn, none waits)
    for (p in names(late_parts)) expect_false(grepl("Loading ...", card(p), fixed = TRUE))
    where <- .tpl_arg_section("tflspec_v1/t_shift", "by")
    skip_if(where == "content")
    session$setInputs(step = "content")
    # an edit: the steps not shown keep their cards
    session$setInputs(tpl_tflspec_v1_t_shift__empty_text = "None here")
    expect_identical(.tpl_of(rv$p, "T-LATE")$args$empty_text, "None here")
    # (the page step has no card of this template: nothing to keep)
    others <- c("data", "ard")
    expect_true(all(vapply(others, card, "") == late_keep))
    # another step in the same message as the edit (typed, then the tab
    # clicked): the step opened is drawn, the content's waits
    session$setInputs(tpl_tflspec_v1_t_shift__empty_text = "Then this", step = where)
    expect_identical(.tpl_of(rv$p, "T-LATE")$args$empty_text, "Then this")
    expect_match(card(where), "tpl_bound_", fixed = TRUE)
    expect_identical(card("content"), late_keep)
    # back: drawn with the edit
    session$setInputs(step = "content")
    expect_match(card("content"), 'value="Then this"', fixed = TRUE)
    # (opened again with nothing new: nothing drawn)
    session$setInputs(step = where)
    session$setInputs(step = "content")
    expect_match(card("content"), 'value="Then this"', fixed = TRUE)
  }))
})

test_that("a save with the other steps never opened writes the edit; a discard shows in a step opened after it", {
  skip_on_cran()
  home <- local_home()
  s <- late_study(home)
  withr::local_options(tflplanner.steps_late = TRUE)
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    # (no step but the open one is ever asked for)
    session$setInputs(target = "T-LATE", nav = "make", step = "content", content_nav = "content")
    card <- function(part) paste(as.character(output[[late_parts[[part]]]]$html), collapse = "")
    expect_match(card("data"), "Loading ...", fixed = TRUE)
    session$setInputs(tpl_tflspec_v1_t_shift__empty_text = "Kept")
    session$setInputs(save = 1L)
    f <- file.path(rv$study$path, "spec", "outputs", "T-LATE.yml")
    expect_true(any(grepl("Kept", readLines(f, warn = FALSE), fixed = TRUE)))
    # the other steps drawn, one more edit, then the change thrown away from
    # another step
    for (i in 1:3) session$setInputs(tpl_step_next = list(id = "T-LATE", n = i))
    session$setInputs(tpl_tflspec_v1_t_shift__empty_text = "Not kept")
    session$setInputs(step = "data")
    session$setInputs(discard = 1)
    session$setInputs(discard_ok = 1)
    expect_identical(.tpl_of(rv$p, "T-LATE")$args$empty_text, "Kept")
    expect_identical(card("content"), late_keep)
    session$setInputs(step = "content")
    expect_match(card("content"), 'value="Kept"', fixed = TRUE)
    expect_false(grepl("Not kept", card("content"), fixed = TRUE))
  }))
})

test_that("a report opened shows its card first: its table is made once that is on the page", {
  skip_on_cran()
  home <- local_home()
  s <- late_study(home)
  s$planner <- .spec_add_output(s$planner, tflspec::tfl_set_report_set(tflspec::tfl_output(
    "T-LATE2", "table", label = "AEs again",
    template = list(name = "tflspec_v1/t_shift", args = list(population = "SAF", by = "TRT01A"))), "SAF"),
    label = "AEs again", population = "SAF")
  s <- suppressWarnings(suppressMessages(save_study(s, home = home)))
  made <- character()
  # (the table made, whatever comes of it)
  local_mocked_bindings(.preview_by_content = function(...) TRUE, .table_dataset_lines = function(...) {
    made <<- c(made, "table")
    stop("no table")
  })
  withr::local_options(tflplanner.steps_late = TRUE)
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    session$setInputs(target = "T-LATE", nav = "make", step = "content", content_nav = "content")
    # (its own table, made in the flush after)
    session$flushReact()
    made <<- character()
    # (what the page has when the first draw is sent)
    at <- NULL
    session$onFlushed(function() at <<- length(made), once = TRUE)
    session$setInputs(target = "T-LATE2")
    expect_identical(at, 0L)
    # (nor is its column header read before its columns are known)
    hdr <- function() paste(output$tpl_tflspec_v1_t_shift__col_header__hdr$html, collapse = "")
    expect_match(hdr(), "Loading ...", fixed = TRUE)
    expect_match(paste(output$tpl_card$html, collapse = ""), "tpl_bound_", fixed = TRUE)
    session$flushReact()
    expect_gt(length(made), 0L)
    session$flushReact()
    expect_false(grepl("Loading ...", hdr(), fixed = TRUE))
    # the page step's picture is the table: made with it
    session$setInputs(step = "page")
    made <<- character()
    session$setInputs(target = "T-LATE")
    expect_gt(length(made), 0L)
  }))
})

# What the page says back once it has drawn a card: the value of each of its
# fields (tpl_*), as the browser sends it
card_echo <- function(html) {
  doc <- xml2::read_html(paste0("<div>", html, "</div>"))
  out <- list()
  for (n in xml2::xml_find_all(doc, ".//select[starts-with(@id, 'tpl_')]")) {
    on <- xml2::xml_find_all(n, ".//option[@selected]")
    many <- !is.na(xml2::xml_attr(n, "multiple"))
    if (!length(on) && !many) on <- utils::head(xml2::xml_find_all(n, ".//option"), 1L)
    v <- xml2::xml_attr(on, "value")
    out[xml2::xml_attr(n, "id")] <- list(if (length(v)) v)
  }
  for (n in xml2::xml_find_all(doc, ".//input[starts-with(@id, 'tpl_')]")) {
    ty <- xml2::xml_attr(n, "type")
    v <- if (identical(ty, "checkbox")) !is.na(xml2::xml_attr(n, "checked")) else
      if (ty %in% c("text", "number")) {
        x <- xml2::xml_attr(n, "value")
        if (identical(ty, "number")) as.numeric(x) else if (is.na(x)) "" else x
      } else next
    out[xml2::xml_attr(n, "id")] <- list(v)
  }
  for (n in xml2::xml_find_all(doc, ".//textarea[starts-with(@id, 'tpl_')]")) {
    out[xml2::xml_attr(n, "id")] <- list(xml2::xml_text(n))
  }
  out
}

test_that("a report only opened is not written: a table, a listing and a figure", {
  skip_on_cran()
  skip_if_not_installed("xml2")
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  add <- function(p, id, type, name, args) {
    .spec_add_output(p, tflspec::tfl_set_report_set(tflspec::tfl_output(
      id, type, label = id, template = list(name = name, args = args)), "SAF"), label = id, population = "SAF")
  }
  # (the listing with an empty list of its own: drawn as an empty field)
  s$planner <- add(s$planner, "T-OPEN", "table", "tflspec_v1/t_summary",
                   list(population = "SAF", by = "TRT01A", continuous = list("AGE"), categorical = list("SEX")))
  s$planner <- add(s$planner, "L-OPEN", "listing", "tflspec_v1/l_records",
                   list(population = "SAF", from = "ADAE", listing_cols = list("AEDECOD"), subject_vars = list()))
  s <- suppressWarnings(suppressMessages(save_study(s, home = home)))
  shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    for (id in c("T-OPEN", "L-OPEN", "F-14-2-3")) {
      suppressMessages(suppressWarnings({
        session$setInputs(target = id, nav = "make", step = "data", content_nav = "content")
        was <- rv$p
        html <- tpl_cards_html(output, c("tpl_card", "tpl_card_lf", "tpl_card_fig"))
        said <- card_echo(html)
        expect_gt(length(said), 3L)
        do.call(session$setInputs, said)
        session$setInputs(step = "content")
      }))
      expect_identical(.tpl_of(rv$p, id)$args, .tpl_of(was, id)$args, info = id)
      expect_identical(rv$p, was, info = id)
    }
  })
})
