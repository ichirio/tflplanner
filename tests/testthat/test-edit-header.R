# The column header's reading is kept (#1529): it must still follow the
# columns of a new ARD and a change of the study, no argument changed

test_that("new columns of the data and a change of the study reach the header", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output(
    "T-EDIT", "table", label = "Demographics",
    template = list(name = "tflspec_v1/t_dm_baseline", args = list(
      population = "SAF", by = "TRT01A", continuous = "AGE", categorical = "SEX"))), "SAF")
  s$planner <- .spec_add_output(s$planner, o, label = "Demographics", population = "SAF")
  s <- suppressWarnings(suppressMessages(save_study(s, home = home)))
  data <- new.env()
  data$cols <- c("stub", "A")
  reads <- 0L
  read <- .header_arg_read
  # (the page's preview stood in for: its columns are what the data give)
  local_mocked_bindings(
    ard_preview_state = function(...) "current",
    ard_raw = function(...) data.frame(x = 1),
    .preview_by_content = function(...) TRUE,
    .preview_records = function(...) list(),
    .preview_content_pages = function(...) {
      list(list(data = stats::setNames(as.data.frame(as.list(data$cols)), data$cols)))
    },
    .header_arg_read = function(...) {
      reads <<- reads + 1L
      read(...)
    })
  draws <- 0L
  server <- function(input, output, session) {
    orig <- session$defineOutput
    if (bindingIsLocked("defineOutput", session)) unlockBinding("defineOutput", session)
    session$defineOutput <- function(name, func, label) {
      if (is.function(func) && grepl("__col_header__hdr$", name)) {
        f <- func
        func <- function(...) {
          draws <<- draws + 1L
          f(...)
        }
      }
      orig(name, func, label)
    }
    app_server(input, output, session, s)
  }
  suppressMessages(shiny::testServer(server, {
    rv <- session$userData$rv
    settle <- function() for (i in 1:5) session$elapse(500)
    session$setInputs(target = "T-EDIT", nav = "make", step = "content", content_nav = "content")
    invisible(output$tpl_card$html)
    settle()
    expect_gt(draws, 0L)
    # a new ARD with another column: drawn, the arguments not read again
    n <- draws
    was <- reads
    data$cols <- c("stub", "A", "B")
    rv$ard_ver <- rv$ard_ver + 1L
    session$flushReact()
    settle()
    expect_gt(draws, n)
    expect_identical(reads, was)
    # a change of the study: read again
    before <- p <- rv$p
    p$spec$study$analysis_note <- "changed"
    rv$p <- p
    settle()
    expect_gt(reads, was)
    # an undo (the study as it was, put back): read again, no argument changed
    was <- reads
    rv$p <- before
    settle()
    expect_gt(reads, was)
  }))
})
