# The branches of R/srv_study.R no other test reaches: Load from the
# definition files with nothing changed and with a file that does not read,
# Discard with nothing to discard, and what Close says with unsaved changes
# and with a preview going on.
# (One server a test: each test does several things.)

cov_st_study <- function(id = "ST-1") {
  p <- add_output(new_planner(), "T-1", type = "table", description = "one")
  p <- .pgs_set_line(p, "T-1", "titles", "1", center = "A title")
  suppressMessages(new_study(id, planner = p))
}

# what the server shows: notifications and modals, as functions that give them so far
cov_st_shown <- function(env = parent.frame()) {
  got <- new.env()
  got$n <- character()
  got$m <- character()
  testthat::local_mocked_bindings(
    showNotification = function(ui, ...) {
      got$n <- c(got$n, paste(as.character(ui), collapse = ""))
      invisible("id")
    },
    showModal = function(ui, session = NULL) got$m <- c(got$m, paste(as.character(ui), collapse = "")),
    removeModal = function(session = NULL) invisible(NULL),
    .package = "shiny", .env = env)
  list(notes = function() got$n, modals = function() got$m)
}

test_that("Load from the definition files with nothing changed says so and keeps the study as saved", {
  skip_if_quick()
  local_home()
  cov_st_study()
  shown <- cov_st_shown()
  shiny::testServer(server_for("ST-1"), {
    rv <- session$userData$rv
    session$setInputs(spec_reload = 1)
    expect_true(any(grepl("Nothing changed in the definition files.", shown$notes(), fixed = TRUE)))
    expect_identical(rv$p, rv$saved)
    expect_false(isTRUE(rv$spec$status == "invalid"))
  })
})

test_that("Load from the definition files when one does not read: the study stays, the files' problems shown", {
  skip_if_quick()
  local_home()
  s <- cov_st_study()
  shown <- cov_st_shown()
  shiny::testServer(server_for("ST-1"), {
    rv <- session$userData$rv
    before <- rv$p
    writeLines(c("id: [", "kind"), file.path(s$path, "spec", "outputs", "T-1.yml"))
    session$setInputs(spec_reload = 1)
    expect_identical(rv$spec$status, "invalid")
    expect_true(nrow(rv$spec$problems) >= 1L)
    expect_true(any(rv$spec$files$status == "changed"))
    expect_identical(rv$p, before)
    expect_true(length(shown$modals()) >= 1L)
  })
})

test_that("Discard with nothing unsaved asks nothing", {
  skip_if_quick()
  local_home()
  cov_st_study()
  shown <- cov_st_shown()
  shiny::testServer(server_for("ST-1"), {
    n <- length(shown$modals())
    session$setInputs(discard = 1)
    expect_identical(length(shown$modals()), n)
  })
})

test_that("Close with unsaved changes offers to save; with a preview going on it says the preview stops", {
  skip_if_quick()
  local_home()
  cov_st_study()
  shown <- cov_st_shown()
  shiny::testServer(server_for("ST-1"), {
    rv <- session$userData$rv
    rv$p <- .set_report_label(rv$p, rv$p$outputs$output_id[1], "changed")
    session$flushReact()
    session$setInputs(close_app = 1)
    m <- shown$modals()[length(shown$modals())]
    expect_match(m, "There are unsaved changes. Save them before tflplanner stops?", fixed = TRUE)
    expect_match(m, "close_save", fixed = TRUE)
    expect_match(m, "close_nosave", fixed = TRUE)
    # (a preview still going: all the server asks of it here, killed as the session ends)
    rv$job <- list(is_alive = function() TRUE, kill = function() invisible(TRUE))
    rv$job_kind <- "preview"
    rv$job_what <- "a preview of T-1"
    session$setInputs(close_app = 2)
    m <- shown$modals()[length(shown$modals())]
    expect_match(m, "A preview of T-1 is going on: closing stops it", fixed = TRUE)
    expect_match(m, "alert-warning", fixed = TRUE)
  })
})

test_that("a save drops the study's draft itself; the settings' sample button opens New study's sample", {
  skip_if_quick()
  local_home()
  cov_st_study()
  shown <- cov_st_shown()
  shiny::testServer(server_for("ST-1"), {
    rv <- session$userData$rv
    rv$p <- .set_report_label(rv$p, rv$p$outputs$output_id[1], "changed")
    session$flushReact()
    session$elapse(2100)
    expect_false(is.null(.read_draft("ST-1")))
    session$setInputs(save = 1)
    expect_null(.read_draft("ST-1"))
    session$setInputs(add_sample = 1)
    expect_match(shown$modals()[length(shown$modals())], 'value="sample" checked="checked"', fixed = TRUE)
    expect_identical(list_studies()$study_id, "ST-1")
  })
})

test_that("what a session keeps by report ID goes when another study is open", {
  skip_if_quick()
  local_home()
  cov_st_study()
  cov_st_study("ST-2")
  shiny::testServer(server_for("ST-1"), {
    rv <- session$userData$rv
    bf <- session$userData$bform
    session$flushReact()
    bf$added_by <- bf$off_by <- list("T-1" = "plan_compare")
    bf$cache <- list("T-1" = list())
    s <- open_study("ST-2")
    rv$p <- rv$saved <- s$planner
    rv$study <- s
    session$flushReact()
    expect_null(bf$added_by)
    expect_null(bf$off_by)
    expect_length(bf$cache, 0L)
  })
})

test_that("the report list drawn again keeps the page's choice and a report the app chose (#1064, #1469)", {
  local_home()
  s <- suppressMessages(sample_study_copy())
  shiny::testServer(server_for(s$meta$study_id), {
    rv <- session$userData$rv
    sent <- list()
    session$sendInputMessage <- function(inputId, message) {
      if (identical(inputId, "target")) sent[[length(sent) + 1L]] <<- list(type = "input", message = message)
    }
    session$sendCustomMessage <- function(type, message) {
      if (identical(type, "rp-target-choices")) sent[[length(sent) + 1L]] <<- list(type = "choices", message = message)
    }
    refill <- function() { rv$ver <- rv$ver + 1L; session$flushReact(); out <- sent; sent <<- list(); out }
    chose <- function(x) vapply(x, function(m) if (identical(m$type, "input")) as.character(m$message$value %||% NA) else NA_character_, "")
    session$setInputs(target = "T-14-2-2")
    session$flushReact()
    sent <- list()
    # the same list again: nothing sent (the page keeps its own choice)
    expect_length(refill(), 0L)
    # a pick still on its way (the server chose T-14-1-1, the page has not
    # sent it back): a refill does not put T-14-2-2 back
    shiny::updateSelectInput(session, "target", selected = "T-14-1-1")
    sent <- list()
    expect_length(refill(), 0L)
    session$setInputs(target = "T-14-1-1")
    session$flushReact()
    sent <- list()
    expect_length(refill(), 0L)
    # a list that differs (a report added): sent to the page to set, with no choice
    rv$p <- add_output(rv$p, "T-NEW-1", type = "table", description = "new")
    got <- refill()
    expect_identical(vapply(got, function(m) m$type, ""), "choices")
    expect_true("T-NEW-1" %in% unlist(lapply(got[[1L]]$message, function(g) g$values)))
    # a report the app chose (added or copied: rv$want): the choice is sent
    rv$want <- "T-NEW-1"
    rv$p <- add_output(rv$p, "T-NEW-2", type = "table", description = "new")
    expect_identical(chose(refill()), "T-NEW-1")
    session$setInputs(target = "T-NEW-1")
    session$flushReact()
    sent <- list()
    # the report chosen is no longer there: the first report is chosen
    rv$p <- remove_output(rv$p, "T-NEW-1")
    got <- refill()
    expect_identical(chose(got)[!is.na(chose(got))][1L], rv$p$outputs$output_id[1L])
  })
})
