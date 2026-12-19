# A series template report's data card: the template's data arguments and
# `data: {population: <id>}` only, never `data:` steps (tflspec v3; #1218 item 3)

test_that("a series template's data are never the report's own steps; an old registry one's still are", {
  expect_true(.tpl_is_series("tflspec_v1/f_km"))
  expect_false(.tpl_is_series("km"))
  expect_false(.tpl_own_data(.tpl_params("tflspec_v1/f_km")))
  # (a series parameter fixed in the data step -- a company series' -- still not)
  prm <- .tpl_params("tflspec_v1/f_km")
  prm$from$hidden <- TRUE
  expect_false(.tpl_own_data(prm))
  # (a registry template's parameters: no definition, as before)
  expect_true(.tpl_own_data(list(data = list(name = "data", hidden = TRUE, step = "data"))))
  expect_identical(.tpl_data_extra(list(population = "SAF")), character())
  expect_identical(.tpl_data_extra(list(population = "SAF", steps = list())), "steps")
  expect_identical(.tpl_data_extra(list(list(id = "adsl_sub"))), character())
})

test_that("the steps move to the template's arguments, what no argument says is taken out and named", {
  prm <- .tpl_params("tflspec_v1/f_km")
  o <- list(id = "F-1", kind = "figure", template = list(name = "tflspec_v1/f_km"),
            data = list(population = "SAF", steps = .tpl_steps_from("ADTTE", NULL, "OS", "AVAL > 0")))
  mv <- .tpl_series_data_move(o, prm)
  expect_identical(mv$args, list(from = "ADTTE", param = "OS", where = "AVAL > 0"))
  expect_identical(mv$output$data, list(population = "SAF"))
  expect_length(mv$dropped, 0L)
  # (steps the fields cannot say: taken out whole, as they were)
  o$data$steps <- list(list(step = "read", dataset = "ADTTE"),
                       list(step = "derive", variable = "X", expr = "1"))
  mv <- .tpl_series_data_move(o, prm)
  expect_length(mv$args, 0L)
  expect_identical(mv$dropped$steps, o$data$steps)
  expect_identical(mv$output$data, list(population = "SAF"))
  # (no set: no data left)
  o$data$population <- NULL
  expect_null(.tpl_series_data_move(o, prm)$output$data)
})

test_that("the record filters are on top, right under the analysis set (tflspec 3-1-18, tier key)", {
  for (nm in c("tflspec_v1/t_summary", "tflspec_v1/f_km", "tflspec_v1/t_event")) {
    prm <- .tpl_params(nm)
    prm <- Filter(function(x) identical(x$step, "data"), prm)
    skip_if_not(.tpl_is_key(prm$where), "a tflspec whose where is not tier key")
    up <- .tpl_card_groups(prm, list())$up
    filt <- intersect(c("where", "subject_where"), names(prm))
    i <- match("population", up)
    if (is.na(i)) i <- 0L
    expect_identical(up[i + seq_along(filt)], filt[order(match(filt, names(prm)))], info = nm)
  }
  # (the set drawn above the step: the filters first)
  prm <- list(from = list(required = TRUE, step = "data"),
              where = list(tier = "key", step = "data", input = "condition"))
  expect_identical(.tpl_card_groups(prm, list())$up, c("where", "from"))
})

skip_if_quick()  # slow: the app's server below (helper.R)

test_that("on a series template report the data card writes no steps: a step tried is told, steps in the file are moved to the arguments, and tflspec reads and resolves the file", {
  home <- local_home()
  s <- suppressMessages(create_sample_study(run = FALSE, home = home, study_id = "SDC"))
  invisible(tfl_copy_templates(s$path, series = test_series))
  notes <- character()
  local_mocked_bindings(showNotification = function(ui, ...) {
    notes <<- c(notes, paste(as.character(ui), collapse = " "))
    invisible("id")
  }, .package = "shiny")
  shiny::testServer(server_for("SDC"), {
    rv <- session$userData$rv
    nm <- "tflspec_v1/f_km"
    part <- .tpl_id_part(nm)
    ins <- list(add = 1, modal_type = "figure", modal_how = "template", modal_tpl_figure = nm,
                modal_id = "SD-1", modal_desc = "", modal_section = "")
    ins[[sprintf("mtpl_%s__by", part)]] <- "TRT01A"
    ins[[sprintf("mtpl_%s__param", part)]] <- "TTSKIN"
    ins[[sprintf("mtpl_%s__population", part)]] <- "SAF"
    do.call(session$setInputs, ins)
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    rid <- "F-SD-1"
    session$setInputs(target = rid, nav = "make", step = "data")
    expect_identical(rv$p$spec$outputs[[rid]]$data, list(population = "SAF"))
    # (the card: the template's data arguments, no steps' fields)
    h <- paste(as.character(output$tpl_card_data$html), collapse = "")
    expect_false(grepl("tpl_data_apply", h, fixed = TRUE))
    expect_true(grepl("__from", h, fixed = TRUE))
    # a step tried (a filter): told, nothing written
    before <- rv$p$spec$outputs[[rid]]
    session$setInputs(tpl_data_ds = "ADTTE", tpl_data_param = "OS", tpl_data_pop = "SAF",
                      tpl_data_filter = "AVAL > 0", tpl_data_apply = 1)
    expect_identical(rv$p$spec$outputs[[rid]], before)
    expect_match(notes[length(notes)], "takes its data from the template's arguments", fixed = TRUE)
    # a file with steps (an old template's, switched; by hand): the card
    # says so; Move to the arguments writes them as arguments
    o <- before
    o$data$steps <- .tpl_steps_from("ADTTE", NULL, "OS", "AVAL > 0")
    # (the sheets cannot hold the steps: said, as for any report's own)
    rv$p <- suppressWarnings(.spec_set_output(rv$p, rid, o))
    session$setInputs(step = "content")
    session$setInputs(step = "data")
    h <- paste(as.character(output$tpl_card_data$html), collapse = "")
    expect_true(grepl("tpl_data_to_args", h, fixed = TRUE))
    expect_true(grepl("does not build until they are moved", h, fixed = TRUE))
    sp <- .code_spec(rv$p)
    expect_error(tflspec::tfl_resolve_output(sp$outputs[[rid]], sp$study), "population")
    session$setInputs(tpl_data_to_args = 1)
    o2 <- rv$p$spec$outputs[[rid]]
    expect_identical(o2$data, list(population = "SAF"))
    a <- .tpl_of(rv$p, rid)$args
    expect_identical(a[c("from", "param", "where")], list(from = "ADTTE", param = "OS", where = "AVAL > 0"))
    # tflspec's reader takes the file, and the report resolves
    f <- file.path(withr::local_tempdir(), paste0(rid, ".yml"))
    writeLines(rv$p$spec$text[[sprintf("spec/outputs/%s.yml", rid)]], f)
    got <- tflspec::tfl_read_output(f)
    expect_false("steps" %in% names(got$data))
    sp <- .code_spec(rv$p)
    expect_no_error(tflspec::tfl_resolve_output(sp$outputs[[rid]], sp$study))
  })
})

test_that("a registry template report's data card still writes its steps", {
  skip_if_not("listing" %in% tflspec::tfl_templates()$name)
  home <- local_home()
  s <- suppressMessages(create_sample_study(run = FALSE, home = home, study_id = "SDR"))
  invisible(tfl_copy_templates(s$path, series = test_series))
  local_mocked_bindings(showNotification = function(ui, ...) invisible("id"), .package = "shiny")
  shiny::testServer(server_for("SDR"), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "listing", modal_how = "template", modal_tpl_listing = "listing",
                      modal_id = "SR-1", modal_desc = "", modal_section = "",
                      mtpl_listing__data = "ADAE", mtpl_listing__columns = "USUBJID | Subject")
    session$setInputs(add_ok = 1)
    rid <- "L-SR-1"
    skip_if(is.null(.tpl_of(rv$p, rid)), "this study lists no registry listing template")
    session$setInputs(target = rid, nav = "make", step = "data")
    suppressWarnings(session$setInputs(tpl_data_ds = "ADAE", tpl_data_param = "", tpl_data_pop = "SAF",
                                       tpl_data_filter = "AESER == 'Y'", tpl_data_apply = 1))
    f <- .tpl_steps_fields(rv$p$spec$outputs[[rid]]$data$steps)
    expect_identical(c(f$dataset, f$filter), c("ADAE", "AESER == 'Y'"))
  })
})
