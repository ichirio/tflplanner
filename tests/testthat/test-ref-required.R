# The reference group is required: f_forest_hr's `ref_group` always, f_km's
# `ref_group` with hr or hr_ci in summary_stats (tflspec SR0833, SR1390,
# SR1220, SR1391).  A report written before that has none: the study still
# opens, its page opens, the card says the field is empty and offers the
# groups, picking one makes the report run, and the other reports run
# meanwhile.
skip_on_cran()
skip_if_quick()  # slow: starts the app (helper.R)

rr_report <- function(id, template_lines) {
  c(paste0("id: ", id), "kind: figure", paste("label: Written before the reference group was required", id),
    "template:", template_lines)
}

rr_study <- function(id = "REFREQ") {
  home <- local_home(parent.frame())
  s <- suppressMessages(create_sample_study(run = FALSE, home = home, study_id = id))
  invisible(tfl_copy_templates(s$path, series = test_series))
  out <- file.path(s$path, "spec", "outputs")
  writeLines(rr_report("F-98-1", c("  name: tflspec_v1/f_forest_hr", "  param: TTSKIN", "  population: SAF",
                                   "  by: TRT01A", "  subgroup_vars: [SEX]")),
             file.path(out, "F-98-1.yml"))
  writeLines(rr_report("F-98-2", c("  name: tflspec_v1/f_km", "  param: TTSKIN", "  population: SAF",
                                   "  by: TRT01A", "  summary_stats: [n, hr_ci]")),
             file.path(out, "F-98-2.yml"))
  structure(id, path = s$path)
}

test_that("SR0833 SR1390 a forest report written without ref_group opens: the field empty, marked, the groups to choose from; picking one makes it run", {
  id <- rr_study()
  shiny::testServer(server_for(as.character(id)), {
    rv <- session$userData$rv
    expect_true("F-98-1" %in% rv$p$outputs$output_id)
    session$setInputs(target = "F-98-1", nav = "make", step = "analysis", content_nav = "content")
    html <- function() paste(vapply(c("tpl_card_head", "tpl_card_data", "tpl_card_ard", "tpl_card"), function(o)
      paste(as.character(suppressWarnings(output[[o]]$html)), collapse = ""), ""), collapse = "")
    cards <- html()
    # (empty and required: said in the head with a link, marked in its field)
    expect_true("ref_group" %in% .tpl_missing_report(rv$p, "F-98-1"))
    expect_match(cards, "to check", fixed = TRUE)
    expect_match(cards, "tpl_tflspec_v1_f_forest_hr__ref_group", fixed = TRUE)
    expect_match(cards, "rp-tpl-missing", fixed = TRUE)
    # (the groups of the data to choose from)
    expect_match(cards, "Control", fixed = TRUE)
    expect_match(cards, "Drug X", fixed = TRUE)
    # until it is given only this report can not be made: the others run
    expect_error(suppressMessages(tflspec::tfl_resolve_output(rv$p$spec$outputs[["F-98-1"]], rv$p$spec$study)),
                 "needs ref_group: give the control group, one of the values of TRT01A.", fixed = TRUE)
    expect_no_error(suppressMessages(tflspec::tfl_resolve_output(rv$p$spec$outputs[["F-14-2-4"]], rv$p$spec$study)))
    # picking one: nothing is missing, the report resolves, and it is saved
    tpl_fill(session, output, "F-98-1", list(ref_group = "Control"))
    expect_identical(.tpl_of(rv$p, "F-98-1")$args$ref_group, "Control")
    expect_false("ref_group" %in% .tpl_missing_report(rv$p, "F-98-1"))
    expect_no_error(suppressMessages(tflspec::tfl_resolve_output(rv$p$spec$outputs[["F-98-1"]], rv$p$spec$study)))
    suppressWarnings(suppressMessages(session$setInputs(save = 1L)))
    expect_match(paste(readLines(file.path(attr(id, "path"), "spec", "outputs", "F-98-1.yml")), collapse = "\n"),
                 "ref_group: Control", fixed = TRUE)
  })
})

test_that("SR1220 SR1391 a KM report with hr written without ref_group opens: the card says to fill it in, the other reports run", {
  id <- rr_study("REFREQ2")
  shiny::testServer(server_for(as.character(id)), {
    rv <- session$userData$rv
    session$setInputs(target = "F-98-2", nav = "make", step = "analysis", content_nav = "content")
    cards <- paste(vapply(c("tpl_card_head", "tpl_card_data", "tpl_card_ard", "tpl_card"), function(o)
      paste(as.character(suppressWarnings(output[[o]]$html)), collapse = ""), ""), collapse = "")
    miss <- .tpl_missing_report(rv$p, "F-98-2")
    expect_true("ref_group" %in% miss)
    expect_match(cards, "tpl_tflspec_v1_f_km__ref_group", fixed = TRUE)
    expect_no_error(suppressMessages(tflspec::tfl_resolve_output(rv$p$spec$outputs[["F-14-2-3"]], rv$p$spec$study)))
    tpl_fill(session, output, "F-98-2", list(ref_group = "Control"))
    expect_identical(.tpl_of(rv$p, "F-98-2")$args$ref_group, "Control")
    expect_false("ref_group" %in% .tpl_missing_report(rv$p, "F-98-2"))
  })
})

test_that("SR0939 f_km's compare offers the groups of the data, as ref_group does; one picked is the report's", {
  id <- rr_study("REFREQ4")
  shiny::testServer(server_for(as.character(id)), {
    rv <- session$userData$rv
    session$setInputs(target = "F-98-2", nav = "make", step = "analysis", content_nav = "content")
    cards <- paste(vapply(c("tpl_card_head", "tpl_card_data", "tpl_card_ard", "tpl_card"), function(o)
      paste(as.character(suppressWarnings(output[[o]]$html)), collapse = ""), ""), collapse = "")
    at <- regexpr("tpl_tflspec_v1_f_km__compare", cards, fixed = TRUE)
    expect_gt(at, 0L)
    field <- substr(cards, at, at + 2500L)
    expect_match(field, "Control", fixed = TRUE)
    expect_match(field, "Drug X", fixed = TRUE)
    tpl_fill(session, output, "F-98-2", list(ref_group = "Control", compare = "Drug X"))
    expect_identical(as.character(unlist(.tpl_of(rv$p, "F-98-2")$args$compare)), "Drug X")
    expect_no_error(suppressMessages(tflspec::tfl_resolve_output(rv$p$spec$outputs[["F-98-2"]], rv$p$spec$study)))
  })
})

test_that("SR1220 a KM report without hr or hr_ci needs no ref_group", {
  id <- rr_study("REFREQ3")
  shiny::testServer(server_for(as.character(id)), {
    rv <- session$userData$rv
    expect_false("ref_group" %in% .tpl_missing_report(rv$p, "F-14-2-3"))
  })
})
