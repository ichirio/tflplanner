# A table's kept ARD is read in an R of its own, started when the report is
# opened (R/srv_builder.R): the busy mark waits for it, a while, and nothing
# is drawn after the mark

read_study <- function() {
  s <- suppressMessages(sample_study_copy())
  s$path <- normalizePath(s$path, "/")
  suppressMessages(save_study(s))
}
# the app with the four functions of the read made up: `at` says what they do
# and is told what they were asked
# (`most`: how long the mark waits for a read, not the machine's speed's to say)
read_app <- function(at, expr, most = 600, env = parent.frame()) {
  withr::local_options(tflplanner.read_most = most, .local_envir = env)
  local_mocked_bindings(
    .fetch_ard_start = function(study, output_id, ..., make = TRUE) {
      at$asked <- c(at$asked, paste("start", output_id, make))
      if (!is.null(at$start)) at$start()
      list(id = output_id)
    },
    .fetch_ard_going = function(job) isTRUE(at$going),
    .fetch_ard_finish = function(job) {
      at$asked <- c(at$asked, paste("finish", job$id))
      if (!is.null(at$finish)) at$finish()
      invisible(list())
    },
    .fetch_ard_drop = function(job, ahead = TRUE) at$asked <- c(at$asked, paste("drop", job$id)),
    .env = env)
  s <- read_study()
  suppressWarnings(suppressMessages(shiny::testServer(function(input, output, session) {
    session$sendCustomMessage <- function(type, message) if (type == "rp-settled") at$told <- c(at$told, message$n)
    app_server(input, output, session, s)
  }, {{ expr }})))
}
# a table with no result kept for the builder
a_table <- "T-14-1-2"
another <- "T-14-1-1"

test_that("the ARD is read once, from the choice on; the busy mark waits for it, a report left drops it", {
  skip_on_cran()
  local_home()
  at <- new.env()
  at$going <- TRUE
  read_app(at, {
    session$setInputs(target = a_table, nav = "make", step = "content", content_nav = "content")
    # (what is kept only, never made)
    expect_identical(at$asked, paste("start", a_table, FALSE))
    expect_match(output$builder_preview$html, "Loading", fixed = TRUE)
    session$elapse(200)
    session$setInputs(rp_settle = 1)
    expect_null(at$told)
    # another report meanwhile: its own read, the first one's dropped
    at$asked <- NULL
    session$setInputs(target = another)
    expect_identical(at$asked, c(paste("drop", a_table), paste("start", another, FALSE)))
    at$asked <- NULL
    at$going <- FALSE
    session$elapse(200)
    expect_identical(at$asked, paste("finish", another))
    expect_identical(at$told, 1)
    # the one left is read when it is opened again; the one read is not
    at$asked <- NULL
    session$setInputs(target = a_table)
    session$elapse(200)
    session$setInputs(target = another)
    session$elapse(200)
    expect_identical(at$asked, c(paste("start", a_table, FALSE), paste("finish", a_table)))
  })
})

test_that("a read that takes long is dropped: the mark goes, and nothing is drawn afterwards", {
  skip_on_cran()
  local_home()
  at <- new.env()
  at$going <- TRUE
  read_app(at, {
    session$setInputs(target = a_table, nav = "make", step = "content", content_nav = "content")
    session$setInputs(rp_settle = 1)
    session$elapse(200)
    expect_identical(at$asked, c(paste("start", a_table, FALSE), paste("drop", a_table)))
    expect_identical(at$told, 1)
    was <- output$builder_preview$html
    expect_match(was, "Update preview draws the table")
    at$going <- FALSE
    session$elapse(1000)
    expect_length(at$asked, 2L)
    expect_identical(output$builder_preview$html, was)
  }, most = 0)
})

test_that("nothing kept: the place says what to press; a read that failed: its error", {
  skip_on_cran()
  local_home()
  at <- new.env()
  at$start <- function() stop(structure(class = c("tflplanner_no_kept_ard", "error", "condition"),
                                        list(message = "none", call = NULL)))
  read_app(at, {
    session$setInputs(target = a_table, nav = "make", step = "content", content_nav = "content")
    session$setInputs(rp_settle = 1)
    session$elapse(200)
    expect_identical(at$told, 1)
    expect_match(output$builder_preview$html, "Update preview draws the table")
    at$start <- NULL
    at$finish <- function() stop("the rework stopped")
    session$setInputs(target = another)
    session$elapse(200)
    expect_match(output$builder_preview$html, "the rework stopped", fixed = TRUE)
    at$start <- function() stop("the file is locked")
    session$setInputs(target = a_table)
    session$elapse(200)
    expect_match(output$builder_preview$html, "the file is locked", fixed = TRUE)
  })
})

test_that("a table run officially: not read when it is opened; its table looked at, from the run's ARD", {
  skip_on_cran()
  local_home()
  s <- read_study()
  r <- suppressMessages(run_batch(s, only = a_table))
  expect_true(all(r$status %in% "OK"))
  s <- open_study(s$meta$study_id)
  suppressWarnings(suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    session$setInputs(target = a_table, nav = "make", step = "content", content_nav = "content")
    session$elapse(200)
    expect_match(output$builder_preview$html, "Update preview makes its preview here", fixed = TRUE)
    session$setInputs(step = "page")
    until <- Sys.time() + 60
    while (grepl("Loading", output$builder_preview$html, fixed = TRUE) && Sys.time() < until) {
      Sys.sleep(0.05)
      session$elapse(60)
    }
    session$elapse(200)
    expect_match(output$builder_preview$html, "<table", fixed = TRUE)
    expect_identical(ard_info(s, a_table)$made, "study")
  })))
})
