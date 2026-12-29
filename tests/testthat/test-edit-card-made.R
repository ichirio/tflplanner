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
