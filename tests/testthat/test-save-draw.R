# A save that gives back what the screens show draws none of them again
# (R/app_values.R, #749); one that brings something new does.

test_that("the app's values run their readers when set, and not when set quietly", {
  n <- c(p = 0L, ver = 0L)
  shiny::testServer(function(input, output, session) {
    rv <- .app_values(p = 1, study = NULL, ver = 0L)
    shiny::observe({
      rv$p
      n[["p"]] <<- n[["p"]] + 1L
    })
    shiny::observe({
      rv$ver
      n[["ver"]] <<- n[["ver"]] + 1L
    })
    session$userData$rv <- rv
  }, {
    rv <- session$userData$rv
    session$flushReact()
    expect_identical(n, c(p = 1L, ver = 1L))
    rv$p <- 2
    session$flushReact()
    expect_identical(n, c(p = 2L, ver = 1L))
    # the same again: nobody, as with reactiveValues()
    rv$p <- 2
    rv$ver <- 0L
    session$flushReact()
    expect_identical(n, c(p = 2L, ver = 1L))
    .set_quiet(rv, "p", 3)
    session$flushReact()
    expect_identical(n, c(p = 2L, ver = 1L))
    expect_identical(rv$p, 3)
    expect_null(rv$study)
    rv$study <- list(meta = list(a = 1))
    rv$study$meta$a <- 2
    expect_identical(rv[["study"]]$meta$a, 2)
    # (NULL is a value)
    rv$p <- NULL
    session$flushReact()
    expect_identical(n, c(p = 3L, ver = 1L))
    expect_null(rv$p)
    expect_error(.set_quiet(rv, "ver", 1L), "not a quiet value")
  })
})

# An app with the sample's copy open, and how often a reader of the planner
# and one of the study ran: draw_app(study, { ... })
draw_counts <- function() {
  e <- new.env()
  e$p <- e$study <- 0L
  e
}

test_that("an edit saved draws nothing that reads the planner or the study; the next save has it all", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(sample_study_copy())
  s <- suppressMessages(save_study(s))
  id <- output_ids(s$planner)[1L]
  k <- draw_counts()
  yml <- function(f) paste(readLines(file.path(s$path, f), encoding = "UTF-8", warn = FALSE), collapse = "\n")
  suppressWarnings(shiny::testServer(server_for(s$meta$study_id), {
    rv <- session$userData$rv
    shiny::observe({
      rv$p
      k$p <- k$p + 1L
    })
    shiny::observe({
      rv$study
      k$study <- k$study + 1L
    })
    session$setInputs(save = 1L)
    edit <- function(v) {
      p <- rv$p
      p$outputs$description[p$outputs$output_id == id] <- v
      rv$p <- p
      session$flushReact()
    }
    for (i in 2:3) {
      edit(paste("Title number", i))
      expect_true(session$userData$dirty())
      k$p <- k$study <- 0L
      session$setInputs(save = i)
      expect_identical(c(k$p, k$study), c(0L, 0L))
      expect_false(session$userData$dirty())
      # (the planner in the app is the saved one, its spec's records too)
      expect_identical(rv$p, rv$saved)
      expect_identical(rv$study$planner, rv$saved)
      expect_match(yml("spec/toc.yml"), paste("Title number", i), fixed = TRUE)
    }
    # a token: the same
    rv$p <- set_study_token(rv$p, "COMPANY", "Fictional Pharma")
    session$flushReact()
    k$p <- k$study <- 0L
    session$setInputs(save = 4L)
    expect_identical(c(k$p, k$study), c(0L, 0L))
    expect_false(session$userData$dirty())
    expect_match(yml("study.yml"), "Fictional Pharma", fixed = TRUE)
    expect_match(yml("spec/toc.yml"), "Title number 3", fixed = TRUE)
  }))
  back <- suppressMessages(open_study(s$path))
  expect_identical(back$planner$outputs$description[back$planner$outputs$output_id == id], "Title number 3")
  expect_identical(study_token(back$planner, "COMPANY"), "Fictional Pharma")
})

test_that("what another session saved meanwhile is drawn", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(sample_study_copy())
  s <- suppressMessages(save_study(s))
  ids <- output_ids(s$planner)[1:2]
  k <- draw_counts()
  title <- function(p, id, v) {
    p$outputs$description[p$outputs$output_id == id] <- v
    p
  }
  suppressWarnings(shiny::testServer(server_for(s$meta$study_id), {
    rv <- session$userData$rv
    shiny::observe({
      rv$p
      k$p <- k$p + 1L
    })
    session$setInputs(save = 1L)
    other <- suppressMessages(open_study(s$path))
    other$planner <- set_sheet_rows(other$planner, "titles", ids[2L], data.frame(line = "1", center = "Theirs"))
    suppressMessages(save_study(other))
    rv$p <- title(rv$p, ids[1L], "Mine")
    session$flushReact()
    k$p <- 0L
    k$p <- 0L
    session$setInputs(save = 2L)
    expect_gt(k$p, 0L)
    expect_false(session$userData$dirty())
    expect_identical(rv$p$outputs$description[match(ids[1L], rv$p$outputs$output_id)], "Mine")
    expect_identical(sheet_rows(rv$p, "titles", ids[2L])$center[1L], "Theirs")
  }))
})

test_that("a change only the spec holds is something new", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(sample_study_copy())
  s <- suppressMessages(save_study(s))
  p <- .study_spec_keys(s$planner)
  expect_true(.save_shows_nothing_new(p, p))
  # the save's stamps, its records: not seen
  q <- p
  q$spec$study$study$updated <- "2030-01-01"
  q$spec$meta$tflplanner <- "0"
  q$spec$base <- NULL
  expect_true(.save_shows_nothing_new(p, q))
  # a line in a file no sheet holds: seen (the definition's text is shown)
  q <- p
  f <- grep("outputs/", names(q$spec$text), value = TRUE)[1L]
  q$spec$text[[f]] <- c("# a note", q$spec$text[[f]])
  expect_false(.save_shows_nothing_new(p, q))
  # a report whose file the spec had not
  q <- p
  q$spec$where <- q$spec$where[-1L]
  expect_false(.save_shows_nothing_new(q, p, .spec_now(p)))
  q <- p
  q$outputs$description[1L] <- "Another"
  expect_false(.save_shows_nothing_new(p, q))
  # the study: its own fields are, the save's list of files is not
  b <- s
  b$files <- NULL
  b$meta$updated <- "2030-01-01"
  expect_true(.same_study(s, b))
  b$meta$title <- "Another title"
  expect_false(.same_study(s, b))
})
