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

test_that("a save drops the draft at once: 'Save and close' leaves none", {
  skip_on_cran()
  local_home()
  two_studies()
  shiny::testServer(server_for("S1"), {
    rv <- session$userData$rv
    rv$p$outputs$description[1L] <- "changed"
    session$elapse(2500)
    expect_true(file.exists(.draft_file("S1")))
    rv$p$outputs$description[1L] <- "changed again"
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
    rv$p$outputs$description[1L] <- "not saved"
    session$setInputs(unregister_ok = 1)
    expect_false(session$userData$has_study())
  })
  expect_false("S1" %in% list_studies()$study_id)
  suppressMessages(register_study(path))
  expect_identical(open_study("S1")$planner$outputs$description, "first")
  expect_identical(.read_draft("S1")$planner$outputs$description, "not saved")
})
