# A template report's card draws an argument the report does not give with
# the study standard's value (or the template's default).  That value coming
# back from the page is no edit: it is never written into the report's
# args, where it would stop following the standard (#751 item 2).  The card
# and the check of an edit read the same value (.tpl_drawn_value()).

test_that(".tpl_drawn_value(): the report's value, else the study's as tflspec filled it, else the default", {
  prm <- list(name = "count_cell", default = NULL, study = NULL)
  p <- list(spec = list(study = list(), outputs = list(R1 = list(id = "R1"))))
  testthat::local_mocked_bindings(.tpl_filled = function(p, output_id) {
    list(study = "count_cell", args = list(count_cell = "{n} ({p}%)"))
  })
  expect_identical(.tpl_drawn_value(p, "R1", list(), prm), "{n} ({p}%)")
  expect_identical(.tpl_drawn_value(p, "R1", list(count_cell = "{n}"), prm), "{n}")
  testthat::local_mocked_bindings(.tpl_filled = function(p, output_id) NULL)
  expect_null(.tpl_drawn_value(p, "R1", list(), prm))
  expect_identical(.tpl_drawn_value(p, "R1", list(), utils::modifyList(prm, list(default = "{n}"))), "{n}")
})

test_that("a new t_summary report: a study standard's value the card drew comes back, and is not written into args", {
  skip_if_quick()
  home <- local_home()
  suppressMessages(create_sample_study(run = FALSE, home = home, study_id = "TSTD"))
  shiny::testServer(server_for("TSTD"), {
    rv <- session$userData$rv
    nm <- "tflspec_v1/t_summary"
    session$setInputs(add = 1, modal_type = "table", modal_how = "template", modal_id = "T-SD-1",
                      modal_desc = "Own title", modal_tpl_table = nm)
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    id <- "T-SD-1"
    # (its arguments put in the builder after Add, spec 2-4-1)
    tpl_fill(session, output, id, list(by = "TRT01A", population = "SAF", continuous = "AGE"))
    args0 <- .tpl_of(rv$p, id)$args
    expect_setequal(setdiff(names(args0), c("from", "subject_from", "population")), c("by", "continuous"))
    # (the arguments the study standard fills, as tflspec says: a text one
    # of them is looked at)
    filled <- .tpl_filled(rv$p, id)$study
    prm <- .tpl_params(nm)
    txt <- Filter(function(a) identical(.tpl_type(prm[[a]]), "text"), intersect(filled, names(prm)))
    skip_if(!length(txt), "the study standard fills no text argument of t_summary")
    session$setInputs(target = id, nav = "make", step = "content")
    session$flushReact()
    h <- paste(as.character(output$tpl_card$html), collapse = "")
    # the field's value as drawn comes back from the page: no edit
    for (a in txt[1L]) {
      iid <- paste0("tpl_", .tpl_id_part(nm), "__", a)
      m <- regmatches(h, regexpr(sprintf('id="%s"[^>]*value="[^"]*"', iid), h))
      expect_length(m, 1L)
      v <- xml2::xml_text(xml2::read_html(paste0("<p>", sub('.*value="([^"]*)"$', "\\1", m), "</p>")))
      expect_true(nzchar(v))
      do.call(session$setInputs, stats::setNames(list(v), iid))
    }
    expect_identical(.tpl_of(rv$p, id)$args, args0)
    # an edit: written
    iid <- paste0("tpl_", .tpl_id_part(nm), "__", txt[1L])
    do.call(session$setInputs, stats::setNames(list("{n}"), iid))
    expect_identical(.tpl_of(rv$p, id)$args[[txt[1L]]], "{n}")
  })
})

test_that("a number field shows the value that applies, the series' too, and showing it writes nothing (3-4-2-2)", {
  skip_if_quick()
  home <- local_home()
  suppressMessages(create_sample_study(run = FALSE, home = home, study_id = "TNUM"))
  shiny::testServer(server_for("TNUM"), {
    rv <- session$userData$rv
    nm <- "tflspec_v1/t_summary"
    session$setInputs(add = 1, modal_type = "table", modal_how = "template", modal_id = "T-SD-1",
                      modal_desc = "Own title", modal_tpl_table = nm)
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    id <- "T-SD-1"
    tpl_fill(session, output, id, list(by = "TRT01A", population = "SAF", continuous = "AGE"))
    args0 <- .tpl_of(rv$p, id)$args
    expect_null(args0$max_rows)
    tpl_reopen(session, id)
    iid <- paste0("tpl_", .tpl_id_part(nm), "__max_rows")
    h <- tpl_cards_html(output)
    tag <- regmatches(h, regexpr(sprintf('<input id="%s"[^>]*>', iid), h))
    rows <- .tpl_series_values(rv$p$spec$study, nm)$max_rows_t_summary
    expect_match(tag, sprintf('value="%s"', rows), fixed = TRUE)
    say <- function(v) do.call(session$setInputs, stats::setNames(list(v), iid))
    say(rows)
    expect_identical(.tpl_of(rv$p, id)$args, args0)
    say(12)
    expect_equal(.tpl_of(rv$p, id)$args$max_rows, 12)
    # (the series' own value typed again, the card drawn and on the page: no
    # value of the report's)
    tpl_reopen(session, id)
    h <- tpl_cards_html(output)
    for (part in c("data", "ard", "content", "page")) {
      n <- regmatches(h, regexpr(sprintf('id="tpl_bound_%s"[^>]*value="[0-9]+"', part), h))
      n <- sub('.*value="([0-9]+)"$', "\\1", n)
      if (length(n)) do.call(session$setInputs, stats::setNames(list(n), paste0("tpl_bound_", part)))
    }
    say(rows)
    expect_identical(.tpl_of(rv$p, id)$args, args0)
  })
})

test_that("a number with no default says (default), grey", {
  x <- list(name = "x_min", type = "number")
  w <- as.character(field_ui("f", "x_min", x, NULL, field_ctx("template", lang = "en", label = "Start", prm = x)))
  expect_match(w, 'placeholder="(default)"', fixed = TRUE)
  w <- as.character(field_ui("f", "x_min", x, 3, field_ctx("template", lang = "en", label = "Start", prm = x)))
  expect_no_match(w, "placeholder", fixed = TRUE)
})

test_that("a report opened and looked at, no field touched, is as it was: its SPEC, the saved state, no finding", {
  skip_if_quick()
  home <- local_home()
  s <- suppressMessages(create_sample_study(run = FALSE, home = home, study_id = "TOPEN"))
  id <- Filter(function(i) !is.null(.tpl_of(s$planner, i)), s$planner$outputs$output_id)[1L]
  f <- file.path(s$path, "spec", "outputs", paste0(id, ".yml"))
  was <- readLines(f)
  hand <- function(x) sum(x$output_id %in% id & x$level %in% c("error", "hand"))
  expect_identical(hand(study_review(s)), 0L)
  shiny::testServer(server_for("TOPEN"), {
    rv <- session$userData$rv
    o <- rv$p$spec$outputs[[id]]
    session$setInputs(nav = "make", target = id)
    for (st in c("data", "ard", "content", "page")) {
      session$setInputs(step = st)
      h <- tpl_cards_html(output)
      # (what the browser sends back of a card just drawn: its numbers as shown)
      x <- regmatches(h, gregexpr('<input id="tpl_[^"]+__[^"]+" type="number"[^>]*value="[^"]+"', h))[[1L]]
      for (i in x) {
        v <- as.numeric(sub('.*value="([^"]+)"$', "\\1", i))
        do.call(session$setInputs, stats::setNames(list(v), sub('^<input id="([^"]+)".*', "\\1", i)))
      }
    }
    expect_identical(rv$p$spec$outputs[[id]], o)
    expect_false(session$userData$dirty())
    expect_identical(hand(review_problems(rv$p)), 0L)
  })
  expect_identical(readLines(f), was)
})

test_that("a new report in full writes every value that applies, and marks those as the default's", {
  home <- local_home()
  s <- suppressMessages(create_sample_study(run = FALSE, home = home, study_id = "TFULL"))
  nm <- "tflspec_v1/t_summary"
  p <- add_output(s$planner, "T-FULL", "In full", template = list(name = nm, by = "TRT01A", continuous = "AGE"),
                  params = "full")
  st <- p$spec$study
  a <- .tpl_of(p, "T-FULL")$args
  expect_equal(a$max_rows, .tpl_series_values(st, nm)$max_rows_t_summary)
  expect_true(nzchar(a$empty_text))
  chg <- tflspec::.tpl_changed_args(p$spec$outputs[["T-FULL"]]$template, st)
  expect_false(any(c("max_rows", "empty_text", "total_label") %in% chg))
  expect_identical(.tpl_badge_of("max_rows", a, NULL, chg)$kind, "same")
  expect_true("continuous" %in% chg)
})

test_that("a series default is shown as the field's value, and no edit writes it into the report", {
  skip_if_quick()
  home <- local_home()
  suppressMessages(create_sample_study(run = FALSE, home = home, study_id = "TSER"))
  shiny::testServer(server_for("TSER"), {
    rv <- session$userData$rv
    nm <- "tflspec_v1/t_event"
    session$setInputs(add = 1, modal_type = "table", modal_how = "template", modal_id = "T-SE-1",
                      modal_desc = "Own title", modal_tpl_table = nm)
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    id <- "T-SE-1"
    prm <- .tpl_params(nm)
    expect_true(nzchar(prm$population$series))
    set <- .tpl_series_value(rv$p$spec$study, nm, prm$population)
    expect_identical(set, "SAF")
    # as a file written by hand: no set in it
    p <- rv$p
    p$spec$outputs[[id]]$template$population <- NULL
    rv$p <- p
    expect_false("population" %in% names(.tpl_of(rv$p, id)$args))
    expect_identical(.tpl_drawn_value(rv$p, id, .tpl_of(rv$p, id)$args, prm$population), set)
    session$setInputs(target = id, nav = "make", step = "data")
    session$flushReact()
    # the field's own value come back: no edit
    iid <- function(a) paste0("tpl_", .tpl_id_part(nm), "__", a)
    do.call(session$setInputs, stats::setNames(list(set), iid("population")))
    expect_false("population" %in% names(.tpl_of(rv$p, id)$args))
    # another argument changed: the set stays the template's, the list has it
    do.call(session$setInputs, stats::setNames(list("TRT01A"), iid("by")))
    expect_identical(as.character(unlist(.tpl_of(rv$p, id)$args$by)), "TRT01A")
    expect_false("population" %in% names(.tpl_of(rv$p, id)$args))
    expect_identical(.o_population(rv$p$spec$outputs[[id]], rv$p$spec$study), set)
    # another set chosen: written
    other <- setdiff(as.character(rv$p$ard$populations$population_id), set)[1L]
    do.call(session$setInputs, stats::setNames(list(other), iid("population")))
    expect_identical(as.character(unlist(.tpl_of(rv$p, id)$args$population)), other)
  })
})
