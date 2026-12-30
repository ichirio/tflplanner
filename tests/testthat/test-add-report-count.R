# Adding a report makes what is shown of it and nothing else: the work is
# counted, not timed.

test_that("a report is written into the spec with the ARD sheets' columns read from tflspec once a session", {
  local_home()
  s <- suppressMessages(create_sample_study(run = FALSE))
  n <- 0L
  real <- tflspec::tfl_ard_spec_template
  local_mocked_bindings(tfl_ard_spec_template = function() {
    n <<- n + 1L
    real()
  }, .package = "tflspec")
  .ard_sheets_made$cols <- NULL
  o <- .new_template_output("SP-R1", "table", list(name = "tflspec_v1/t_ae_soc_pt"), s$planner$spec$study,
                            label = "x", sample = TRUE)
  p <- .spec_add_template(s$planner, o, label = "x")
  expect_true("SP-R1" %in% p$outputs$output_id)
  expect_identical(.ard_sheets(), lapply(real(), names))
  # (the columns, and the empty definition a new planner starts from)
  expect_lte(n, 2L)
})

test_that("the list of functions is made for an open analysis only, not for a report just added", {
  id <- sample_for_add()
  watch_add()
  made <- 0L
  real <- .fn_own_dict
  local_mocked_bindings(.fn_own_dict = function(own) {
    made <<- made + 1L
    real(own)
  })
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", step = "content", target = rv$p$outputs$output_id[1L])
    session$setInputs(add = 1, modal_type = "table", modal_how = "template", modal_tpl_table = "tflspec_v1/t_ae_soc_pt",
                      modal_id = "SP-R1", modal_desc = "Added", modal_section = "")
    suppressWarnings(session$setInputs(add_ok = 1))
    session$setInputs(target = "SP-R1")
    expect_true("SP-R1" %in% rv$p$outputs$output_id)
    expect_null(output$ard_stat_ui)
    expect_null(output$ard_fn_list)
    expect_identical(made, 0L)
    # an analysis opened: its form, and the list once it is asked for
    at <- ard_rows(rv$p, "analyses", "SP-R1")$analysis_id
    session$setInputs(step = "ard", ard_ol_pick = at[length(at)])
    expect_match(output$ard_stat_ui$html, at[length(at)], fixed = TRUE)
    session$setInputs(ard_fn_opened = 1)
    expect_match(output$ard_fn_list$html, "radio", fixed = TRUE)
    expect_gt(made, 0L)
  })
})
