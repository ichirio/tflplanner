# What asks for a save goes on only when it was made, and goes on after "Save
# as it is" too (do_save(then = ))

skip_on_cran()

# the notes shown, and a save that is refused while `refuse$on`
sa_notes <- function(env = parent.frame()) {
  e <- new.env()
  e$said <- character()
  local_mocked_bindings(showNotification = function(ui, ...) {
    e$said <- c(e$said, paste(as.character(ui), collapse = ""))
    "note"
  }, .package = "shiny", .env = env)
  e
}

test_that("a TOC taken in whose save is refused is not said to be taken in; saved, it is", {
  local_home()
  new_study("SA", planner = new_planner())
  f <- withr_tempdir()
  f <- file.path(f, "My TOC.csv")
  writeLines(c("No.,Kind,Title,Population,Footnotes", "T-1,Table,Demographics,Safety Population,N: subjects"), f)
  real <- .save_study
  refuse <- TRUE
  local_mocked_bindings(.save_study = function(...) if (refuse) stop("the disk is full") else real(...))
  take_in <- function(session) {
    session$setInputs(toc_new = 1)
    session$setInputs(toc1_file = data.frame(name = basename(f), datapath = f), toc1_skip = 0)
    session$setInputs(toc1_map_output_id = "No.", toc1_map_type = "Kind", toc1_map_title = "Title",
                      toc1_map_population = "Population", toc1_map_footnote = "Footnotes",
                      toc1_map_program = "", toc1_map_file = "", toc1_map_note = "")
    session$setInputs(toc1_do = 1)
  }
  notes <- sa_notes()
  at_once <- function() sum(grepl("Saved at once, with the other unsaved changes", notes$said, fixed = TRUE))
  shiny::testServer(server_for("SA"), {
    rv <- session$userData$rv
    rv$meta$title <- "Another"
    take_in(session)
    expect_identical(at_once(), 0L)
    html <- function() paste(as.character(output$toc1_result$html), collapse = "")
    expect_true(session$userData$dirty())
    expect_no_match(html(), "alert-success", fixed = TRUE)
    expect_match(html(), "not saved", fixed = TRUE)
    # taken in once: not offered again, the reports are on the screen
    expect_identical(rv$p$outputs$output_id, "T-1")
    # refused again, then saved by the Save button: the box says it no more,
    # an edit after it either
    session$setInputs(save = 1)
    expect_match(html(), "not saved", fixed = TRUE)
    refuse <<- FALSE
    session$setInputs(save = 2)
    expect_false(session$userData$dirty())
    expect_no_match(html(), "not saved", fixed = TRUE)
    expect_match(html(), "alert-success", fixed = TRUE)
    rv$p <- .set_report_label(rv$p, "T-1", "Another title")
    session$flushReact()
    expect_true(session$userData$dirty())
    expect_no_match(html(), "not saved", fixed = TRUE)
  })
  # saved at once
  new_study("SA2", planner = new_planner())
  shiny::testServer(server_for("SA2"), {
    session$userData$rv$meta$title <- "Another"
    take_in(session)
    expect_identical(at_once(), 1L)
    html <- paste(as.character(output$toc1_result$html), collapse = "")
    expect_false(session$userData$dirty())
    expect_match(html, "alert-success", fixed = TRUE)
    expect_match(html, "My TOC.csv is taken in as", fixed = TRUE)
    expect_no_match(html, "not saved", fixed = TRUE)
  })
  expect_identical(open_study("SA2")$planner$outputs$output_id, "T-1")
  # refused, then another study opened and saved: that is no save of this one
  new_study("SA3", planner = new_planner())
  refuse <- TRUE
  shiny::testServer(server_for("SA3"), {
    take_in(session)
    k <- match("SA2", list_studies()$study_id)
    session$setInputs(studies_rows_selected = k, studies_dbl = k)
    session$setInputs(open_discard = 1)
    expect_identical(session$userData$rv$study$meta$study_id, "SA2")
    refuse <<- FALSE
    session$setInputs(save = 1)
    expect_match(paste(as.character(output$toc1_result$html), collapse = ""), "not saved", fixed = TRUE)
  })
})

test_that("a company's function put to use: said only when the study was saved", {
  home <- local_home()
  dir.create(file.path(home, "standards", "ard_functions"), recursive = TRUE, showWarnings = FALSE)
  tflspec::tfl_ard_function_template(
    "ard_cv", "summary", file = file.path(home, "standards", "ard_functions", "ard_cv.R"))
  new_study("SF", planner = add_output(new_planner(), "T1", type = "table"))
  notes <- sa_notes()
  real <- .save_study
  refuse <- TRUE
  local_mocked_bindings(.save_study = function(...) if (refuse) stop("the disk is full") else real(...))
  shiny::testServer(server_for("SF"), {
    session$setInputs(nav = "make", step = "ard", target = "T1")
    session$setInputs(own_list_rows_selected = 1L)
    session$setInputs(own_use = 1)
    expect_true(session$userData$dirty())
    expect_false(any(grepl("is loaded by the study's ARD programs", notes$said, fixed = TRUE)))
    refuse <<- FALSE
    session$setInputs(own_list_rows_selected = 1L)
    session$setInputs(own_use = 2)
    expect_false(session$userData$dirty())
    expect_true(any(grepl("is loaded by the study's ARD programs", notes$said, fixed = TRUE)))
  })
})

test_that("an ARD put to use whose save is refused is not said to be used", {
  local_home()
  p <- add_output(new_planner(), "T1", type = "table")
  s <- new_study("SI", planner = p)
  f <- file.path(withr_tempdir(), "cro.rds")
  ard <- cards::ard_continuous(cards::ADSL, by = "TRT01A", variables = "AGE")
  saveRDS(ard, f)
  suppressMessages(import_ard(s, f, output_id = "T1"))
  notes <- sa_notes()
  real <- .save_study
  refuse <- TRUE
  local_mocked_bindings(.save_study = function(...) if (refuse) stop("the disk is full") else real(...))
  shiny::testServer(server_for("SI"), {
    session$setInputs(nav = "make", step = "ard", target = "T1")
    session$setInputs(imp_list_rows_selected = 1L)
    session$setInputs(imp_use = 1)
    expect_true(session$userData$dirty())
    expect_false(any(grepl("now uses|Saved at once", notes$said)))
    refuse <<- FALSE
    session$setInputs(imp_use = 2)
    for (x in c("now uses", "Saved at once")) expect_true(any(grepl(x, notes$said, fixed = TRUE)), info = x)
  })
})

test_that("an ARD taken in whose save is refused: the box says it till the study is saved", {
  local_home()
  new_study("SJ", planner = add_output(new_planner(), "T1", type = "table"))
  f <- file.path(withr_tempdir(), "cro.rds")
  saveRDS(cards::ard_continuous(cards::ADSL, by = "TRT01A", variables = "AGE"), f)
  real <- .save_study
  refuse <- TRUE
  local_mocked_bindings(.save_study = function(...) if (refuse) stop("the disk is full") else real(...))
  shiny::testServer(server_for("SJ"), {
    session$setInputs(nav = "make", step = "ard", target = "T1")
    session$setInputs(imp_new = 1)
    session$setInputs(imp1_file = data.frame(name = "cro.rds", datapath = f, stringsAsFactors = FALSE),
                      imp1_source = "CRO-A", imp1_outputs = "T1", imp1_use_it = TRUE)
    session$setInputs(imp1_do = 1)
    html <- function() paste(as.character(output$imp1_result$html), collapse = "")
    expect_match(html(), "is taken in as", fixed = TRUE)
    expect_match(html(), "not saved", fixed = TRUE)
    refuse <<- FALSE
    session$setInputs(save = 1)
    expect_false(session$userData$dirty())
    expect_match(html(), "is taken in as", fixed = TRUE)
    expect_no_match(html(), "not saved", fixed = TRUE)
  })
})

test_that("an ARD taken in, its report held back by the save: the box says it till that report is saved", {
  local_home()
  new_study("SK", planner = add_output(add_output(new_planner(), "T1", type = "table"), "T2", type = "table"))
  f <- file.path(withr_tempdir(), "cro.rds")
  saveRDS(cards::ard_continuous(cards::ADSL, by = "TRT01A", variables = "AGE"), f)
  real <- .program_code_last
  refuse <- "T1"
  local_mocked_bindings(.program_code_last = function(p, output_id, ...) {
    if (identical(output_id, refuse)) stop("the program of ", output_id, " stops") else real(p, output_id, ...)
  })
  shiny::testServer(server_for("SK"), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", step = "ard", target = "T1")
    session$setInputs(imp_new = 1)
    session$setInputs(imp1_file = data.frame(name = "cro.rds", datapath = f, stringsAsFactors = FALSE),
                      imp1_source = "CRO-A", imp1_outputs = "T1", imp1_use_it = TRUE)
    session$setInputs(imp1_do = 1)
    html <- function() paste(as.character(output$imp1_result$html), collapse = "")
    expect_true(session$userData$dirty())
    expect_match(html(), "not saved", fixed = TRUE)
    # another report held back, this one saved: its box says it no more
    refuse <<- "T2"
    rv$p <- .set_report_label(rv$p, "T2", "Another title")
    session$setInputs(save = 1)
    expect_true(session$userData$dirty())
    expect_no_match(html(), "not saved", fixed = TRUE)
  })
})

test_that("'Save as it is' goes on to what the save was asked for: the run, the study to open", {
  home <- local_home()
  suppressMessages(sample_study_copy(home))
  new_study("ZZ-2", planner = add_output(new_planner(), "A", process_code = "a <- 1"))
  s <- suppressMessages(open_study("SAMPLE-01", home = home))
  suppressMessages(save_study(s, home = home))
  ids <- Filter(function(i) !is.null(.tpl_of(s$planner, i)), s$planner$outputs$output_id)
  broken <- function(p, id) {
    p$spec$outputs[[id]]$page$rtf_header <- list(no_such_key = 1)
    p
  }
  asked <- runs <- 0L
  local_mocked_bindings(
    .save_stops_modal = function(stops, t = identity, ...) {
      asked <<- asked + 1L
      shiny::modalDialog("asked")
    },
    run_batch = function(...) {
      runs <<- runs + 1L
      NULL
    })
  shiny::testServer(server_for("SAMPLE-01"), {
    session$setInputs(target = ids[[1L]])
    rv <- session$userData$rv
    good <- rv$p
    rv$p <- broken(rv$p, ids[[1L]])
    session$setInputs(batch_parts = "tfl", batch_run = 1)
    expect_identical(asked, 1L)
    expect_identical(runs, 0L)
    session$setInputs(save_stops_ok = 1)
    expect_false(session$userData$dirty())
    expect_identical(runs, 1L)
    # answered once: a later save of its own starts no run
    rv$p <- good
    session$setInputs(save = 1)
    expect_identical(runs, 1L)
    # the question not answered, then a save asked for itself: no run
    rv$p <- broken(rv$p, ids[[2L]])
    session$setInputs(batch_run = 2)
    expect_identical(asked, 2L)
    session$setInputs(save = 2)
    session$setInputs(save_stops_ok = 2)
    expect_false(session$userData$dirty())
    expect_identical(runs, 1L)
    # another report asked for, "Save": it is opened then
    other <- setdiff(s$planner$outputs$output_id, session$userData$current())[1L]
    rv$p <- good
    session$setInputs(save = 3)
    expect_false(session$userData$dirty())
    rv$p <- broken(rv$p, ids[[1L]])
    session$flushReact()
    session$setInputs(target = other)
    session$setInputs(switch_save = 1)
    expect_false(identical(session$userData$current(), other))
    session$setInputs(save_stops_ok = 3)
    expect_identical(session$userData$current(), other)
    # "Save and open"
    rv$p <- good
    session$setInputs(save = 4)
    rv$p <- broken(rv$p, ids[[2L]])
    k <- match("ZZ-2", list_studies()$study_id)
    session$setInputs(studies_rows_selected = k, studies_dbl = k)
    session$setInputs(open_save = 1)
    expect_identical(rv$study$meta$study_id, "SAMPLE-01")
    session$setInputs(save_stops_ok = 4)
    expect_identical(rv$study$meta$study_id, "ZZ-2")
  })
})
