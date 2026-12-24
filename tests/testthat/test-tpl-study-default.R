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
    session$setInputs(add = 1, modal_type = "table", modal_how = "template", modal_id = "SD-1",
                      modal_desc = "", modal_tpl_table = nm)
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

test_that("a series default is shown as the field's value, and no edit writes it into the report", {
  skip_if_quick()
  home <- local_home()
  suppressMessages(create_sample_study(run = FALSE, home = home, study_id = "TSER"))
  shiny::testServer(server_for("TSER"), {
    rv <- session$userData$rv
    nm <- "tflspec_v1/t_event"
    session$setInputs(add = 1, modal_type = "table", modal_how = "template", modal_id = "SE-1",
                      modal_desc = "", modal_tpl_table = nm)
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
