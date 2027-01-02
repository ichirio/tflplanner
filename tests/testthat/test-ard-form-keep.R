# The analysis form (step 1-2) is drawn again, with new field ids, only when
# what it is made from changes: not for another change of the study, which
# took away the field being typed in.

an_form <- function(output) {
  h <- paste(as.character(output$ard_stat_ui$html), collapse = "")
  m <- regmatches(h, regexpr('id="st[0-9]+_', h))
  list(n = if (length(m)) as.integer(sub('id="st([0-9]+)_', "\\1", m)) else NA_integer_, html = h)
}

# the form as it stands: the one drawn (its number), or the page's own
# ("rp-keep") after the form's own write -- not a new one
still <- function(output, n) {
  x <- an_form(output)
  is.na(x$n) && grepl("rp-keep", x$html, fixed = TRUE) || identical(x$n, n)
}

test_that("an analysis's edit stays when something else of the study changes before the form is looked at again", {
  skip_on_cran()
  local_home()
  suppressMessages(sample_study_copy())
  shiny::testServer(server_for("SAMPLE-01"), {
    rv <- session$userData$rv
    label <- function() {
      a <- rv$p$ard$analyses
      a$label[a$output_id %in% "T-14-1-2" & a$analysis_id %in% "BIGN"]
    }
    session$setInputs(target = "T-14-1-2", nav = "make", step = "ard")
    session$setInputs(ard_ol_pick = "BIGN")
    session$elapse(1000)
    n <- an_form(output)$n
    expect_false(is.na(n))
    v <- list()
    v[[paste0("st", n, "_label")]] <- "Typed label"
    do.call(session$setInputs, v)
    expect_identical(label(), "Typed label")
    session$elapse(100)
    # a study token, another report's text, another report's page: none of
    # them is this form's
    rv$p <- set_study_token(rv$p, "ZZTOK", "v1")
    session$elapse(500)
    expect_true(still(output, n))
    rv$p <- .set_report_info(rv$p, "T-14-1-4", "OUTPUT_LABEL", "Another label")
    session$elapse(500)
    expect_true(still(output, n))
    rv$p <- set_page_arg(rv$p, "T-14-1-3", "rtf_page", "margin_left_in", "0.7")
    session$elapse(500)
    expect_true(still(output, n))
    # (and a second edit in the same form is written)
    v <- list()
    v[[paste0("st", n, "_label")]] <- "Second label"
    do.call(session$setInputs, v)
    expect_identical(label(), "Second label")
  })
})

test_that("the analysis form follows what is its own: another analysis, another report, a row more or less, the data, Discard, a grid change", {
  skip_on_cran()
  local_home()
  suppressMessages(sample_study_copy())
  shiny::testServer(server_for("SAMPLE-01"), {
    rv <- session$userData$rv
    session$setInputs(target = "T-14-1-2", nav = "make", step = "ard")
    session$setInputs(ard_ol_pick = "BIGN")
    session$elapse(1000)
    n <- an_form(output)$n
    # another analysis chosen
    session$setInputs(ard_ol_pick = "DISP")
    session$elapse(500)
    expect_gt(an_form(output)$n, n)
    # a row more in the report's analyses
    n <- an_form(output)$n
    a <- rv$p$ard$analyses
    r <- a[a$output_id %in% "T-14-1-2" & a$analysis_id %in% "DISP", , drop = FALSE]
    r$analysis_id <- "ZZNEW"
    rv$p <- set_ard_rows(rv$p, "analyses", "", rbind(a, r))
    session$elapse(500)
    expect_gt(an_form(output)$n, n)
    # a dataset more in the catalog (the data field's choices)
    n <- an_form(output)$n
    d <- rv$p$ard$datasets
    d[nrow(d) + 1L, ] <- NA
    d$dataset[nrow(d)] <- "ADNEW"
    rv$p <- set_ard_rows(rv$p, "datasets", "", d)
    session$elapse(500)
    expect_gt(an_form(output)$n, n)
    # the sheet's grid changed the row: the form asks to be drawn
    n <- an_form(output)$n
    rv$ver <- rv$ver + 1L
    session$elapse(500)
    expect_gt(an_form(output)$n, n)
    # Discard: the form says what was saved
    n <- an_form(output)$n
    v <- list()
    v[[paste0("st", n, "_label")]] <- "Typed label"
    do.call(session$setInputs, v)
    session$setInputs(discard_ok = 1)
    session$elapse(500)
    expect_gt(an_form(output)$n, n)
    # another report chosen
    n <- an_form(output)$n
    session$setInputs(target = "T-14-1-1")
    session$elapse(500)
    expect_true(is.na(an_form(output)$n) || an_form(output)$n != n)
  })
})

test_that(".changed_only() tells its readers only of a value that is another", {
  shiny::testServer(function(input, output, session) {
    src <- shiny::reactiveVal(list(a = 1, noise = 1))
    key <- .changed_only(function() src()$a)
    n <- 0L
    shiny::observe({
      key()
      n <<- n + 1L
    })
    session$userData$src <- src
    session$userData$n <- function() n
  }, {
    session$flushReact()
    n0 <- session$userData$n()
    session$userData$src(list(a = 1, noise = 2))
    session$flushReact()
    expect_identical(session$userData$n(), n0)
    session$userData$src(list(a = 2, noise = 2))
    session$flushReact()
    expect_identical(session$userData$n(), n0 + 1L)
  })
})

test_that("the typing keeper knows the page form's fields", {
  expect_match(.keep_typing_js, "page_form", fixed = TRUE)
  expect_match(.keep_typing_js, "data-key", fixed = TRUE)
})
