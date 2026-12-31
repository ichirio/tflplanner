# An edit made just before a save, a switch of the report or the app's end is
# taken in, for the report it was made in (R/waiting.R)

test_that("what waits is applied once, at the pause or when taken in; a drawing's first values are no edit", {
  got <- list()
  shiny::testServer(function(input, output, session) {
    drawn <- shiny::reactiveVal(1)
    .waiting(session, shiny::reactive(list(id = shiny::req(input$id), x = input$x)), ms = 250, drawn = drawn,
             apply = function(v) got[[length(got) + 1L]] <<- v)
  }, {
    # (the app has run once before a form is drawn)
    session$flushReact()
    session$setInputs(id = "A", x = 1)
    # (drawn just now: nothing to take)
    .waiting_take(session)
    expect_length(got, 0L)
    session$elapse(300)
    expect_length(got, 1L)
    session$setInputs(x = 2)
    .waiting_take(session)
    expect_identical(got[[2L]], list(id = "A", x = 2))
    # the pause comes after it: not applied again
    session$elapse(300)
    .waiting_take(session)
    expect_length(got, 2L)
    session$setInputs(x = 3)
    session$elapse(300)
    expect_length(got, 3L)
    # drawn for another report: its first values wait for the pause
    drawn(2)
    session$setInputs(id = "B", x = 9)
    .waiting_take(session)
    expect_length(got, 3L)
    # a form not drawn says nothing
    session$setInputs(id = "")
    .waiting_take(session)
    expect_length(got, 3L)
  })
})

test_that("a listing's edit is in the save pressed at once after it, and the draft is gone", {
  skip_on_cran()
  local_home()
  p <- add_output(new_planner(), "L1", type = "listing")
  p <- set_lf_rows(p, "listings", "L1", data.frame(type = "listing", dataset = "ADSL", where = "AGE > 1"))
  suppressMessages(new_study("WT1", planner = p))
  shiny::testServer(server_for("WT1"), {
    rv <- session$userData$rv
    where <- function(p = rv$p) lf_rows(p, "listings", "L1")$where
    session$setInputs(target = "L1", nav = "make", step = "data")
    id <- function(x) paste0("lf", session$userData$lf_env$n, "_", x)
    set <- function(...) {
      v <- list(...)
      names(v) <- vapply(names(v), id, "")
      do.call(session$setInputs, v)
    }
    set(type = "listing", dataset = "ADSL", where = "AGE > 1", sort = "", max_rows = NA)
    session$elapse(1000)
    expect_identical(where(), "AGE > 1")
    set(where = "AGE > 30")
    session$setInputs(save = 1)
    expect_identical(where(), "AGE > 30")
    expect_false(session$userData$dirty())
    expect_false(file.exists(.draft_file("WT1")))
    expect_identical(where(open_study("WT1")$planner), "AGE > 30")
  })
})

test_that("a listing's edit stays when something else of the study changes before it is written", {
  skip_on_cran()
  local_home()
  p <- add_output(add_output(new_planner(), "L1", type = "listing"), "L2", type = "listing")
  p <- set_lf_rows(p, "listings", "L1", data.frame(type = "listing", dataset = "ADSL", where = "AGE > 1"))
  suppressMessages(new_study("WT2", planner = p))
  shiny::testServer(server_for("WT2"), {
    rv <- session$userData$rv
    lf <- session$userData$lf_env
    where <- function() lf_rows(rv$p, "listings", "L1")$where
    set <- function(...) {
      v <- list(...)
      names(v) <- paste0("lf", lf$n, "_", names(v))
      do.call(session$setInputs, v)
    }
    session$setInputs(target = "L1", nav = "make", step = "data")
    set(type = "listing", dataset = "ADSL", where = "AGE > 1", sort = "", max_rows = NA)
    session$elapse(1000)
    n <- lf$n
    set(where = "AGE > 30")
    session$elapse(100)
    rv$p <- .set_report_label(rv$p, rv$p$outputs$output_id[2L], "another report's")
    session$flushReact()
    session$elapse(1000)
    expect_identical(where(), "AGE > 30")
    # (the form is the one that was typed in)
    expect_identical(lf$n, n)
  })
})

test_that("a listing's preview pressed right after an edit is made with it", {
  skip_on_cran()
  local_home()
  p <- add_output(new_planner(), "L1", type = "listing")
  p <- set_lf_rows(p, "listings", "L1", data.frame(type = "listing", dataset = "ADSL", where = "AGE > 1"))
  p <- set_lf_rows(p, "listing_cols", "L1", data.frame(vars = "USUBJID", label = "Subject"))
  suppressMessages(new_study("WT4", planner = p))
  made <- NULL
  local_mocked_bindings(preview_listing = function(x, output_id, ...) {
    made <<- c(made, lf_rows(x$planner, "listings", output_id)$where)
    character()
  })
  shiny::testServer(server_for("WT4"), {
    lf <- session$userData$lf_env
    set <- function(...) {
      v <- list(...)
      names(v) <- paste0("lf", lf$n, "_", names(v))
      do.call(session$setInputs, v)
    }
    session$setInputs(target = "L1", nav = "make", step = "data")
    set(type = "listing", dataset = "ADSL", where = "AGE > 1", sort = "", max_rows = NA)
    session$elapse(1000)
    set(where = "AGE > 30")
    press_preview(session)
  })
  expect_identical(made, "AGE > 30")
})

test_that("a listing's form follows what changes elsewhere: its row, the catalog, its type, another report, Discard", {
  skip_on_cran()
  local_home()
  p <- add_output(add_output(new_planner(), "L1", type = "listing"), "L2", type = "listing")
  p <- set_lf_rows(p, "listings", "L1", data.frame(type = "listing", dataset = "ADSL", where = "AGE > 1"))
  p <- set_lf_rows(p, "listings", "L2", data.frame(type = "listing", dataset = "ADSL", where = "AGE > 2"))
  suppressMessages(new_study("WT3", planner = p))
  shiny::testServer(server_for("WT3"), {
    rv <- session$userData$rv
    lf <- session$userData$lf_env
    where <- function(id) lf_rows(rv$p, "listings", id)$where
    set <- function(..., n = lf$n) {
      v <- list(...)
      names(v) <- paste0("lf", n, "_", names(v))
      do.call(session$setInputs, v)
    }
    drawn <- function() set(type = "listing", dataset = "ADSL", where = lf$last$where, sort = "", max_rows = NA)
    session$setInputs(target = "L1", nav = "make", step = "data")
    drawn()
    session$elapse(1000)
    # an edit, then Discard: the form says what was saved
    set(where = "AGE > 30")
    session$elapse(1000)
    expect_identical(where("L1"), "AGE > 30")
    session$setInputs(discard_ok = 1)
    session$elapse(1000)
    expect_identical(lf$last$where, "AGE > 1")
    expect_identical(where("L1"), "AGE > 1")
    # the row changed in the sheet's grid (it asks for the drawing)
    drawn()
    session$elapse(1000)
    d <- lf_rows(rv$p, "listings", "L1")
    d$where <- "AGE > 5"
    rv$p <- set_lf_rows(rv$p, "listings", "L1", d[setdiff(names(d), "output_id")])
    rv$ver <- rv$ver + 1L
    session$flushReact()
    expect_identical(lf$last$where, "AGE > 5")
    # a dataset more in the catalog: offered
    n <- lf$n
    cat1 <- rv$p$ard$datasets
    cat1[nrow(cat1) + 1L, ] <- NA
    cat1$dataset[nrow(cat1)] <- "ADNEW"
    rv$p <- set_ard_rows(rv$p, "datasets", "", cat1)
    session$flushReact()
    expect_gt(lf$n, n)
    expect_match(as.character(output$lf_data_form$html), "ADNEW", fixed = TRUE)
    # another report within the pause: the edit is its own report's, asked
    # about, and what the old form still says later goes nowhere
    drawn()
    session$elapse(1000)
    old <- lf$n
    set(where = "AGE > 40")
    session$setInputs(target = "L2")
    expect_identical(where("L1"), "AGE > 40")
    expect_identical(session$userData$current(), "L1")
    session$setInputs(switch_save = 1)
    session$flushReact()
    expect_identical(session$userData$current(), "L2")
    expect_identical(lf$id, "L2")
    expect_identical(lf$last$where, "AGE > 2")
    drawn()
    session$elapse(1000)
    set(where = "AGE > 99", n = old)
    session$elapse(1000)
    expect_identical(where("L2"), "AGE > 2")
    expect_identical(where("L1"), "AGE > 40")
    # another kind of report: no listing's form
    rv$p <- .spec_set_report(rv$p, "L2", tflspec::tfl_output("L2", "table", template = list(name = .usual_styles("table", test_series))))
    session$flushReact()
    expect_error(output$lf_form, class = "shiny.silent.error")
  })
})

test_that("a save drops the draft at once: 'Save and close' leaves none", {
  skip_on_cran()
  local_home()
  two_studies()
  shiny::testServer(server_for("S1"), {
    rv <- session$userData$rv
    rv$p <- .set_report_label(rv$p, rv$p$outputs$output_id[1L], "changed")
    session$elapse(2500)
    expect_true(file.exists(.draft_file("S1")))
    rv$p <- .set_report_label(rv$p, rv$p$outputs$output_id[1L], "changed again")
    session$setInputs(save = 1)
    expect_false(file.exists(.draft_file("S1")))
  })
  expect_identical(open_study("S1")$planner$outputs$description, "changed again")
})

test_that("the open study unregistered: its last edits are in the draft offered when it is registered again", {
  skip_on_cran()
  local_home()
  two_studies()
  path <- open_study("S1")$path
  shiny::testServer(server_for("S1"), {
    rv <- session$userData$rv
    session$setInputs(studies_rows_selected = match("S1", list_studies()$study_id))
    session$setInputs(unregister = 1)
    # (the draft's pause is not over)
    rv$p <- .set_report_label(rv$p, rv$p$outputs$output_id[1L], "not saved")
    session$setInputs(unregister_ok = 1)
    expect_false(session$userData$has_study())
  })
  expect_false("S1" %in% list_studies()$study_id)
  suppressMessages(register_study(path))
  expect_identical(open_study("S1")$planner$outputs$description, "first")
  expect_identical(.read_draft("S1")$planner$outputs$description, "not saved")
})
