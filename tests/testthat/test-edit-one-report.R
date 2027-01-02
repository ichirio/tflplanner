# One edit of one report: what it works out is that report's, not the study's
# (#1529).  Counted, not timed.

# the reports the step's definition check read, by their analyses' rows
checked_reports <- function(expr) {
  seen <- list()
  inside <- FALSE
  read <- .ard_spec
  check <- .ard_check
  local_mocked_bindings(
    .ard_check = function(ard, kept) {
      inside <<- TRUE
      on.exit(inside <<- FALSE)
      check(ard, kept)
    },
    .ard_spec = function(x) {
      if (inside) seen[[length(seen) + 1L]] <<- unique(stats::na.omit(x$analyses$output_id))
      read(x)
    })
  force(expr)
  seen
}

test_that("an analysis edited is checked on its report alone, with the whole study's answer", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", step = "ard")
    a <- rv$p$ard$analyses
    ids <- unique(stats::na.omit(a$output_id))
    expect_gt(length(ids), 2L)
    one <- ids[1L]
    session$setInputs(target = one)
    said <- function() paste(as.character(output$ard_check$html), collapse = " ")
    good <- said()
    label <- function(p, value) {
      a <- ard_rows(p, "analyses", "")
      a$label[which(a$output_id == one)[1L]] <- value
      set_ard_rows(p, "analyses", "", a)
    }
    seen <- checked_reports({
      rv$p <- label(rv$p, "Another label")
      session$flushReact()
    })
    expect_identical(unique(unlist(seen)), one)
    expect_identical(said(), good)
    # (a definition that does not hold: the whole study's message, as before)
    bad <- rv$p
    a <- ard_rows(bad, "analyses", "")
    a$method[which(a$output_id == one)[1L]] <- "no such method"
    bad <- set_ard_rows(bad, "analyses", "", a)
    rv$p <- bad
    session$flushReact()
    expect_match(said(), "no such method", fixed = TRUE)
    # (and mended: good again)
    rv$p <- label(s$planner, "Mended")
    session$flushReact()
    expect_identical(said(), good)
  }))
})

test_that("a shared row changed, a report removed: the check still answers as the whole study's", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  ard <- s$planner$ard
  kept <- new.env(parent = emptyenv())
  ids <- unique(stats::na.omit(ard$analyses$output_id))
  expect_null(.ard_check(ard, kept))
  # nothing changed: nothing read
  expect_length(checked_reports(.ard_check(ard, kept)), 0L)
  # a dataset every report reads taken out: said as the whole check says it
  gone <- ard
  gone$datasets <- gone$datasets[0L, , drop = FALSE]
  expect_identical(tryCatch(.ard_check(gone, kept), error = conditionMessage),
                   tryCatch(.ard_spec(gone), error = conditionMessage))
  # a report removed: the others are as they were
  less <- ard
  less$analyses <- less$analyses[!less$analyses$output_id %in% ids[1L], , drop = FALSE]
  for (s in c("analysis_data", "objects", "groups")) {
    d <- less[[s]]
    if (!is.null(d$output_id)) less[[s]] <- d[!d$output_id %in% ids[1L], , drop = FALSE]
  }
  expect_null(.ard_check(ard, kept))
  expect_length(checked_reports(.ard_check(less, kept)), 0L)
})

test_that("another report's object named as a denominator: its removal is still found", {
  skip_on_cran()
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  ard <- s$planner$ard
  a <- ard$analyses
  i <- which(a$method %in% "categorical" & is.na(a$parent) & is.na(a$denominator))[1L]
  other <- setdiff(stats::na.omit(a$output_id), a$output_id[i])[1L]
  ob <- ard$objects
  if (is.null(ob)) ob <- data.frame(output_id = character(), object_id = character(),
                                    code = character())
  n <- nrow(ob) + 1L
  ob[n, "output_id"] <- other
  ob[n, "object_id"] <- "n_elsewhere"
  ob[n, "code"] <- "86"
  with_object <- ard
  with_object$objects <- ob
  with_object$analyses$denominator[i] <- "n_elsewhere"
  kept <- new.env(parent = emptyenv())
  expect_null(suppressWarnings(.ard_check(with_object, kept)))
  gone <- with_object
  gone$objects <- ob[-n, , drop = FALSE]
  whole <- tryCatch(suppressWarnings(.ard_spec(gone)), error = conditionMessage)
  expect_type(whole, "character")
  expect_identical(tryCatch(suppressWarnings(.ard_check(gone, kept)), error = conditionMessage),
                   whole)
})
