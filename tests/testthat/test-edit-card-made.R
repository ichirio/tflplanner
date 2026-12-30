# One edit of a report (#1529): a value typed makes no card at all; the card
# that would have been made differs from the one on the page in that field only

typed_study <- function(home) {
  s <- suppressMessages(sample_study_copy(home))
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output(
    "T-EDIT", "table", label = "Demographics",
    template = list(name = "tflspec_v1/t_dm_baseline", args = list(
      population = "SAF", by = "TRT01A", continuous = "AGE", categorical = "SEX"))), "SAF")
  s$planner <- .spec_add_output(s$planner, o, label = "Demographics", population = "SAF")
  suppressWarnings(suppressMessages(save_study(s, home = home)))
}

test_that("a value typed draws no field: the card is not made to say that it stays", {
  skip_on_cran()
  home <- local_home()
  s <- typed_study(home)
  made <- 0L
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    session$setInputs(target = "T-EDIT", nav = "make", step = "content", content_nav = "content")
    expect_match(output$tpl_card$html, "__total_label", fixed = TRUE)
    # (a card's fields, counted where each is drawn)
    with_mocked_bindings({
      for (v in c("All subjects", "Everyone")) {
        session$setInputs(tpl_tflspec_v1_t_dm_baseline__total_label = v)
        expect_identical(as.character(output$tpl_card$html), "<!--rp-keep-->")
        expect_identical(.tpl_of(rv$p, "T-EDIT")$args$total_label, v)
      }
      expect_identical(made, 0L)
      # a value that is no typed one: made, to see what it changes
      session$setInputs(tpl_tflspec_v1_t_dm_baseline__categorical = c("SEX", "RACE"))
      invisible(output$tpl_card)
      expect_gt(made, 0L)
    }, field_ui = function(id, ...) {
      # (the content step's own: a step not open is left as due by the page)
      arg <- sub("^tpl_tflspec_v1_t_dm_baseline__", "", id)
      if (identical(.tpl_arg_section("tflspec_v1/t_dm_baseline", arg), "content")) made <<- made + 1L
      NULL
    })
  }))
})

test_that("a typed value set back by another hand after typing is drawn", {
  skip_on_cran()
  home <- local_home()
  s <- typed_study(home)
  suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    rv <- session$userData$rv
    session$setInputs(target = "T-EDIT", nav = "make", step = "content", content_nav = "content")
    invisible(output$tpl_card)
    session$setInputs(tpl_tflspec_v1_t_dm_baseline__total_label = "All subjects")
    expect_identical(as.character(output$tpl_card$html), "<!--rp-keep-->")
    # (the value the card on the page was made with, though the field says another now)
    p <- rv$p
    p$spec$outputs[["T-EDIT"]]$template$args$total_label <- NULL
    rv$p <- p
    rv$ver <- rv$ver + 1L
    session$flushReact()
    expect_false(identical(as.character(output$tpl_card$html), "<!--rp-keep-->"))
    # typed, then a save: the card stays
    session$setInputs(tpl_tflspec_v1_t_dm_baseline__total_label = "Once more")
    rv$ver <- rv$ver + 1L
    session$flushReact()
    expect_identical(as.character(output$tpl_card$html), "<!--rp-keep-->")
  }))
})

test_that("each template of the sample study: the card kept for a value typed is the card made afresh", {
  skip_on_cran()
  local_home()
  # (the finished sample study, with its templates: the tests' own has two)
  s <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  ids <- Filter(function(i) !is.null(.tpl_of(s$planner, i)), s$planner$outputs$output_id)
  ids <- ids[!duplicated(vapply(ids, function(i) .tpl_of(s$planner, i)$name, ""))]
  # (the card is made all the same: it must stay, and send no other mark)
  same <- .tpl_form_same
  would <- FALSE
  local_mocked_bindings(.tpl_form_same = function(...) { would <<- same(...); FALSE })
  checked <- character()
  suppressWarnings(suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
    sent <- character()
    if (bindingIsLocked("sendCustomMessage", session)) unlockBinding("sendCustomMessage", session)
    session$sendCustomMessage <- function(type, message) {
      if (identical(type, "rp-tpl-marks")) sent <<- c(sent, vapply(message$marks, `[[`, "", "key"))
    }
    rv <- session$userData$rv
    for (id in ids) for (step in c("content", "ard")) {
      # (another report: the one left as saved again, or the switch asks first)
      if (step == "content") rv$p <- shiny::isolate(rv$saved)
      session$flushReact()
      session$setInputs(target = id, nav = "make", step = step, content_nav = step)
      tp <- .tpl_of(rv$p, id)
      all_prm <- .tpl_params(tp$name)
      card <- if (step == "ard") "tpl_card_ard" else
        c(table = "tpl_card", listing = "tpl_card_lf", figure = "tpl_card_fig")[[report_info(rv$p, id)$type]]
      for (a in names(.tpl_shown(all_prm))) {
        if (!identical(.tpl_arg_section(tp$name, a, all_prm), step) ||
            .tpl_type(.tpl_series_default(all_prm[[a]], rv$p$spec$study, tp$name), character()) != "text") next
        invisible(output[[card]])
        would <<- FALSE
        sent <- character()
        iid <- paste0("tpl_", .tpl_id_part(tp$name), "__", .tpl_id_part(a))
        do.call(session$setInputs, stats::setNames(list("Typed"), iid))
        h <- as.character(output[[card]]$html)
        if (!would) next
        expect_identical(h, "<!--rp-keep-->", info = paste(id, a))
        expect_true(all(sent %in% sub("^tpl_", "rpm_", iid)), info = paste(id, a))
        checked <<- c(checked, id)
        break
      }
    }
  })))
  expect_identical(setdiff(ids, checked), character())
})
