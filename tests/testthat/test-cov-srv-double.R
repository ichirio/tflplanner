# The branches of R/srv_double.R no other test reaches: the ARD log below
# the state table (nothing chosen, no official run, a run's log), the
# catalog's datasets with no file, a double click on a report that is not
# there, the note above a listing's form, the switch back from a step of
# one's own code, and a listing preview asked of a table.
# (One server a test: each test does several things.)

cov_dbl_study <- function(id = "DB-1") {
  p <- new_planner()
  p <- add_output(p, "DM", process_code = "x <- 1")
  p <- add_output(p, "L1", type = "listing", at = "end")
  p$ard$datasets <- data.frame(dataset = "ADSL", path = "data/adam/adsl.rds")
  p$ard$populations <- data.frame(population_id = "SAF", dataset = "ADSL",
                                  where = "SAFFL == \"Y\"")
  p$ard$analyses <- data.frame(output_id = "DM", analysis_id = "AGE",
                               method = "continuous", population_id = "SAF", by = "TRT01A",
                               variables = "AGE")
  for (sh in names(p$ard)) p$ard[[sh]] <- .normalize_ard_sheet(p$ard[[sh]], sh)
  suppressMessages(new_study(id, planner = p))
}

cov_dbl_notes <- function(env = parent.frame()) {
  got <- new.env()
  got$n <- character()
  testthat::local_mocked_bindings(
    showNotification = function(ui, ...) {
      got$n <- c(got$n, paste(as.character(ui), collapse = ""))
      invisible("id")
    }, .package = "shiny", .env = env)
  function() got$n
}

test_that("the ARD log: nothing chosen, a report with no official run, the latest run's log", {
  skip_if_quick()
  local_home()
  s <- cov_dbl_study()
  shiny::testServer(server_for("DB-1"), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", step = "ard", target = "DM")
    expect_match(output$ard_log, "Choose a row to see its log", fixed = TRUE)
    # (the state table's first row: DM, the study's first report)
    session$setInputs(ard_state_rows_selected = 1L)
    expect_match(output$ard_log, "DM has no official run yet.", fixed = TRUE)
    # an official run of the ARD with DM's log
    d <- file.path(s$path, study_layout()[["runs"]], "20261101_101500_ard", "logs", "ard")
    dir.create(d, recursive = TRUE)
    writeLines(c("> x <- 1", "done \u00e9"), file.path(d, "DM.log"))
    rv$status_ver <- (rv$status_ver %||% 0) + 1
    session$flushReact()
    expect_match(output$ard_log, "done \u00e9", fixed = TRUE)
    expect_match(output$ard_log, "20261101_101500_ard", fixed = TRUE)
  })
})

test_that("a double click on a report not there does nothing", {
  skip_if_quick()
  local_home()
  cov_dbl_study()
  shiny::testServer(server_for("DB-1"), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", step = "ard", target = "DM")
    p <- rv$p
    session$setInputs(ard_state_dbl = "NO-SUCH")
    expect_identical(rv$p, p)
    expect_false(session$isClosed())
  })
})

test_that("the note above the form says what a table and a listing are; a listing preview of a table is refused", {
  skip_if_quick()
  local_home()
  cov_dbl_study()
  notes <- cov_dbl_notes()
  shiny::testServer(server_for("DB-1"), {
    rv <- session$userData$rv
    open_report(session, "DM", nav = "make")
    expect_match(output$lf_note$html, "This is a Table", fixed = TRUE)
    session$setInputs(lf_preview = 1)
    expect_true(any(grepl("Choose a Listing report", notes(), fixed = TRUE)))
    open_report(session, "L1")
    # a listing's note is the (i) of its form's heading
    expect_null(output$lf_note)
  })
})

test_that("a step of one's own code: R program kept when asked, removed when asked", {
  skip_if_quick()
  local_home()
  cov_dbl_study()
  shiny::testServer(server_for("DB-1"), {
    rv <- session$userData$rv
    open_report(session, "DM", nav = "make")
    rv$p <- set_step_code(rv$p, "DM", "data", "adsl <- adsl")
    session$flushReact()
    expect_identical(output$data_is_code, "yes")
    # back to the definition, then kept: the code stays
    session$setInputs(data_mode = "gui")
    session$setInputs(mode_keep = 1)
    expect_true(.is_code_step(rv$p, "DM", "data"))
    expect_identical(output$data_is_code, "yes")
    # asked again and removed: the definition makes the step
    session$setInputs(data_mode = "code")
    session$setInputs(data_mode = "gui")
    session$setInputs(mode_drop = 1)
    expect_false(.is_code_step(rv$p, "DM", "data"))
    expect_identical(output$data_is_code, "no")
  })
})

test_that("the listing's row: a second edit typed before the table is drawn again is kept", {
  skip_if_quick()
  local_home()
  cov_dbl_study()
  notes <- cov_dbl_notes()
  shiny::testServer(server_for("DB-1"), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", step = "content", target = "L1")
    w <- jsonlite::fromJSON(output$hot_lf_listings, simplifyVector = FALSE)$x
    hdr <- unlist(w$colHeaders)
    data <- w$data
    edit <- function(col, value) {
      data[[1L]][[match(col, hdr)]] <<- value
      session$setInputs(hot_lf_listings = list(
        data = data, changes = list(event = "afterChange", changes = list(list(0L, col, "", value))),
        params = list(planner_key = w$planner_key, rClass = "data.frame", rColHeaders = as.list(hdr),
                      rColClasses = w$rColClasses, rDataDim = list(length(data), length(hdr)))))
    }
    edit("dataset", "ADSL")
    # (the table is drawn again; the page still shows the one before)
    expect_false(identical(jsonlite::fromJSON(output$hot_lf_listings, simplifyVector = FALSE)$x$planner_key, w$planner_key))
    edit("where", "AGE > 65")
    l <- lf_rows(rv$p, "listings", "L1")
    expect_identical(c(l$dataset, l$where), c("ADSL", "AGE > 65"))
    # (drawn again, a grid says its empty spare row as an edit: not one --
    # not drawn once more for it, and nothing said about the drawing before)
    spare <- function(w) {
      session$setInputs(hot_lf_listings = list(
        data = w$data, changes = list(event = "afterChange", changes = list(list(1L, 1L, NULL, NULL)), source = "edit"),
        params = list(planner_key = w$planner_key, rClass = "data.frame", rColHeaders = as.list(hdr),
                      rColClasses = w$rColClasses, rDataDim = list(length(w$data), length(hdr)))))
    }
    now <- jsonlite::fromJSON(output$hot_lf_listings, simplifyVector = FALSE)$x
    spare(now)
    expect_identical(jsonlite::fromJSON(output$hot_lf_listings, simplifyVector = FALSE)$x$planner_key, now$planner_key)
    spare(w)
    expect_false(any(grepl("your last change is not in it", notes(), fixed = TRUE)))
    # the columns below, drawn again with the listing's edit: a column typed
    # in the drawing before is taken, its rows being the same
    cols <- function() jsonlite::fromJSON(output$hot_lf_cols, simplifyVector = FALSE)$x
    w2 <- cols()
    edit("dataset", "ADSL")
    edit("where", "AGE > 70")
    expect_false(identical(cols()$planner_key, w2$planner_key))
    hdr2 <- unlist(w2$colHeaders)
    typed <- function(value) {
      d <- w2$data
      d[[1L]][[match("vars", hdr2)]] <- value
      session$setInputs(hot_lf_cols = list(
        data = d, changes = list(event = "afterChange", changes = list(list(0L, "vars", "", value))),
        params = list(planner_key = w2$planner_key, rClass = "data.frame", rColHeaders = as.list(hdr2),
                      rColClasses = w2$rColClasses, rDataDim = list(length(d), length(hdr2)))))
    }
    typed("SEX")
    expect_true("SEX" %in% lf_rows(rv$p, "listing_cols", "L1")$vars)
    expect_false(any(grepl("your last change is not in it", notes(), fixed = TRUE)))
  })
})

test_that("a listing's condition and order are greyed until a dataset is chosen, and what is in them is kept", {
  skip_if_quick()
  local_home()
  cov_dbl_study()
  shiny::testServer(server_for("DB-1"), {
    rv <- session$userData$rv
    told <- list()
    unlockBinding("sendCustomMessage", session)
    session$sendCustomMessage <- function(type, message) if (type == "rp-disable") told[[length(told) + 1L]] <<- message
    session$setInputs(nav = "make", step = "content", target = "L1")
    n <- session$userData$lf_env$n
    greyed <- function(html, k) grepl(sprintf("<input[^>]*id=\"lf%d_%s\"[^>]* disabled", session$userData$lf_env$n, k), html)
    expect_true(greyed(output$lf_data_form$html, "where"))
    expect_true(greyed(output$lf_form$html, "sort"))
    expect_false(greyed(output$lf_form$html, "max_rows"))
    expect_match(output$lf_data_form$html, "Greyed until a dataset is chosen.", fixed = TRUE)
    set <- function(...) {
      v <- list(...)
      names(v) <- paste0("lf", n, "_", names(v))
      do.call(session$setInputs, v)
      session$elapse(1000)
      session$flushReact()
    }
    set(type = "multiline", dataset = "", where = "", sort = "", max_rows = NA)
    # (nothing drawn again: a text in the fields stays)
    set(dataset = "ADSL")
    expect_identical(session$userData$lf_env$n, n)
    expect_identical(told, lapply(c("where", "sort"), function(k) list(id = paste0("lf", n, "_", k), on = FALSE)))
    set(where = "AGE > 65")
    expect_identical(lf_rows(rv$p, "listings", "L1")$where, "AGE > 65")
    # drawn with its dataset: open
    rv$ver <- rv$ver + 1L
    session$flushReact()
    expect_false(greyed(output$lf_data_form$html, "where"))
    expect_false(greyed(output$lf_form$html, "sort"))
  })
})
