# Adding a figure template: its set, its group, a switch between figures (on
# the whole app, as test-srv-add-report-gaps.R).

skip_if_quick()  # slow: not in the quick check of a PR into next (helper.R)

test_that("a template figure with no group (it has no default, PRINCIPLES 1.14): its preview waits for it, its code pane says why, no R error", {
  # (emptied right after it is put in: no stale window, .tpl_stale_say())
  old_win <- options(tflplanner.tpl_stale_window = 0)
  on.exit(options(old_win), add = TRUE)
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    # (made without one: the builder says it, 2-4-1)
    session$setInputs(add = 1, modal_type = "figure", modal_how = "template", modal_tpl_figure = "tflspec_v1/f_trend",
                      modal_id = "NG-1", modal_desc = "Own title", modal_section = "")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    tpl_fill(session, output, "F-NG-1", list(from = "ADVS", param = "SYSBP", value = "AVAL", population = "SAF"))
    expect_true("by" %in% .tpl_missing_report(rv$p, "F-NG-1"))
    expect_match(add_text(output$tpl_card_head$html), "to check", fixed = TRUE)
    tpl_fill(session, output, "F-NG-1", list(by = "TRT01A"))
    rid <- "F-NG-1"
    expect_identical(as.character(unlist(add_args(rv$p, rid)$by)), "TRT01A")
    # emptied on its card: the preview waits, saying which (the result tabs
    # as the browser has them: Report result selected)
    session$setInputs(target = rid, nav = "make", step = "content", content_nav = "content",
                      fig_right = "result")
    suppressWarnings(session$setInputs(tpl_tflspec_v1_f_trend__by = ""))
    expect_null(add_args(rv$p, rid)$by)
    suppressWarnings(session$setInputs(tpl_fig_preview = 1))
    expect_match(add_text(output$tpl_fig_out$html), "Required arguments are empty (the preview waits for them): by (", fixed = TRUE)
    # (Report code: tflspec's message, not an R error)
    expect_match(add_text(output$tpl_code_expanded_fig$html), "by", fixed = TRUE)
  })
})

test_that("Create for a figure template with a shown `population`: the set on the report's data, not in common: (canon 11-15)", {
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "figure", modal_how = "template", modal_tpl_figure = "tflspec_v1/f_trend",
                      modal_id = "FP-1", modal_desc = "Own title", modal_section = "")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, .id_with_prefix("FP-1", "figure"), list(from = "ADVS", param = "SYSBP", value = "AVAL", population = "SAF", by = "TRT01A"))
    o <- rv$p$spec$outputs[["F-FP-1"]]
    expect_false(is.null(o))
    expect_identical(.o_population(o), "SAF")
    expect_null(o$common$population)
    expect_identical(.o_population(o), "SAF")
    txt <- paste(rv$p$spec$text[["spec/outputs/F-FP-1.yml"]], collapse = "\n")
    expect_false(grepl("common:", txt, fixed = TRUE))
    expect_false(grepl("join", txt, fixed = TRUE))
    toc <- Filter(function(e) identical(e$id, "F-FP-1"), rv$p$spec$study$toc$outputs)
    expect_identical(toc[[1L]]$population, "SAF")
    # (a table's set: its template's argument, never `common:` -- A2-T;
    # the toc line says it)
    session$setInputs(add = 2, modal_type = "table", modal_how = "template", modal_tpl_table = "tflspec_v1/t_summary",
                      modal_id = "FP-2", modal_desc = "Own title", modal_section = "")
    suppressMessages(session$setInputs(add_ok = 2))
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, .id_with_prefix("FP-2", "table"), list(population = "SAF", by = "TRT01A", continuous = "AGE"))
    o2 <- rv$p$spec$outputs[["T-FP-2"]]
    expect_null(o2$common$population)
    expect_identical(tflspec::tfl_report_set(o2, rv$p$spec$study), "SAF")
    toc2 <- Filter(function(e) identical(e$id, "T-FP-2"), rv$p$spec$study$toc$outputs)
    expect_identical(toc2[[1L]]$population, "SAF")
  })
})

test_that("a switch from f_km to f_forest_hr: the report's set stays on its data and is f_forest_hr's `population` argument too, its card has it (review M12)", {
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "figure", modal_how = "template", modal_tpl_figure = "tflspec_v1/f_km",
                      modal_id = "KF-1", modal_desc = "Own title", modal_section = "")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, .id_with_prefix("KF-1", "figure"), list(param = "TTSKIN", population = "SAF", by = "TRT01A"))
    rid <- "F-KF-1"
    expect_identical(.o_population(rv$p$spec$outputs[[rid]]), "SAF")
    # (f_km shows its set as an argument, as f_forest_hr does)
    expect_identical(.tpl_of(rv$p, rid)$args$population, "SAF")
    session$setInputs(target = rid, nav = "make", step = "content", content_nav = "content")
    session$setInputs(tpl_switch = "tflspec_v1/f_forest_hr")
    dlg <- add_text(add_modal(shown))
    expect_match(dlg, "Analysis set SAF: the report's, kept", fixed = TRUE)
    suppressWarnings(suppressMessages(session$setInputs(tpl_switch_ok = 1)))
    expect_identical(.tpl_of(rv$p, rid)$name, "tflspec_v1/f_forest_hr")
    o <- rv$p$spec$outputs[[rid]]
    expect_identical(.o_population(o), "SAF")
    expect_null(o$common$population)
    expect_identical(.tpl_of(rv$p, rid)$args$population, "SAF")
    toc <- Filter(function(e) identical(e$id, rid), rv$p$spec$study$toc$outputs)
    expect_identical(toc[[1L]]$population, "SAF")
  })
})

test_that("a card's `population` argument write of a figure template: the report's data, the toc line and the report list all say the new set", {
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    other <- setdiff(as.character(stats::na.omit(rv$p$ard$populations$population_id)), "SAF")[1L]
    skip_if(is.na(other), "the sample study has one population")
    session$setInputs(add = 1, modal_type = "figure", modal_how = "template", modal_tpl_figure = "tflspec_v1/f_trend",
                      modal_id = "FW-1", modal_desc = "Own title", modal_section = "")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, .id_with_prefix("FW-1", "figure"), list(from = "ADVS", param = "SYSBP", value = "AVAL", population = "SAF", by = "TRT01A"))
    toc_pop <- function() {
      Filter(function(e) identical(e$id, "F-FW-1"), rv$p$spec$study$toc$outputs)[[1L]]$population
    }
    expect_identical(toc_pop(), "SAF")
    # (the argument changed in its card: tpl_write() is reached with no `population =`, the
    # set moves on the report's data, and the toc line follows it, not stays at the old set)
    session$setInputs(target = "F-FW-1", nav = "make", step = "data")
    session$flushReact()
    suppressWarnings(suppressMessages(do.call(session$setInputs,
      stats::setNames(list(other), paste0("tpl_tflspec_v1_f_trend__", "population")))))
    o <- rv$p$spec$outputs[["F-FW-1"]]
    expect_identical(.o_population(o), other)
    expect_null(o$common$population)
    expect_identical(.o_population(o), other)
    expect_identical(toc_pop(), other)
    expect_identical(add_row(rv$p, "F-FW-1")$population, other)
  })
})

test_that("the code dialog's set control has its (?), the flags note behind it (#868)", {
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    # (the code dialog's control has its (?) too)
    session$setInputs(add = 1, modal_type = "figure", modal_tpl_figure = c("tflspec_v1/page_standard", "tflspec_v1/style_figure"))
    session$flushReact()
    code <- add_html(add_modal(shown))
    at <- regexpr('for="modal_pop"', code, fixed = TRUE)
    if (at > 0L) expect_match(substr(code, at, at + 600L), "rp-tip", fixed = TRUE)
  })
})

test_that("the dialog's argument of role population is an argument as any other: the setter writes the report's set from it (canon 12-21, review H5)", {
  # (tflspec_v1/f_forest_hr: its `population` of role population, optional)
  v1 <- "tflspec_v1/f_forest_hr"
  skip_if_not(v1 %in% .tpl_list("figure")$name)
  p1 <- .tpl_params(v1)
  expect_identical(.tpl_role_arg(p1), "population")
  expect_false(isTRUE(p1$population$required))
  c1 <- .tpl_dialog_args(p1, list(population = "SAF", param = "PFS", by = "TRT01A", ref_group = "Control"))
  expect_null(attr(c1, "missing"))
  expect_null(attr(c1, "population"))
  expect_identical(c1$population, "SAF")
  d1 <- .tpl_dialog_args(p1, list(population = "", param = "PFS", by = "TRT01A", ref_group = "Control"))
  expect_null(attr(d1, "missing"))
  expect_null(d1$population)
})

test_that("tflspec_v1's forest_hr, km_simple and f_km added, its set put in the builder: the set on the report's data, and its `population` argument where the template declares one; the report resolves on that set (review H4)", {
  skip_on_cran()
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    want <- c(`H4-1` = "tflspec_v1/f_forest_hr", `H4-2` = "tflspec_v1/f_km_fn", `H4-3` = "tflspec_v1/f_km")
    want <- want[want %in% .tpl_list("figure")$name]
    skip_if(!length(want), "this tflspec has no tflspec_v1 figure template")
    for (i in seq_along(want)) {
      nm <- want[[i]]
      ins <- list(add = i, modal_type = "figure", modal_how = "template", modal_tpl_figure = nm,
                  modal_id = names(want)[i], modal_desc = "Own title", modal_section = "")
      do.call(session$setInputs, ins)
      suppressWarnings(suppressMessages(session$setInputs(add_ok = i)))
      rid <- paste0("F-", names(want)[i])
      # (its arguments put in the builder, 2-4-1)
      tpl_fill(session, output, rid, c(list(by = "TRT01A"),
                                       if (!is.null(.tpl_params(nm)$param)) list(param = "TTSKIN"),
                                       if (nm == "tflspec_v1/f_forest_hr") list(ref_group = "Control"),
                                       list(population = "SAF")))
      o <- rv$p$spec$outputs[[rid]]
      expect_false(is.null(o), info = nm)
      # (the report's set: the data's `population:`, no common:, no join step)
      expect_identical(.o_population(o), "SAF", info = nm)
      expect_null(o$common$population, info = nm)
      txt <- paste(rv$p$spec$text[[sprintf("spec/outputs/%s.yml", rid)]], collapse = "\n")
      expect_false(grepl("common:", txt, fixed = TRUE), info = nm)
      expect_false(grepl("join", txt, fixed = TRUE), info = nm)
      # (the template's `population` argument, the same set, where it declares one)
      if (!is.null(.tpl_role_arg(.tpl_params(nm)))) {
        expect_identical(.tpl_of(rv$p, rid)$args$population, "SAF", info = nm)
      } else {
        expect_null(.tpl_of(rv$p, rid)$args$population, info = nm)
      }
      toc <- Filter(function(e) identical(e$id, rid), rv$p$spec$study$toc$outputs)
      expect_identical(toc[[1L]]$population, "SAF", info = nm)
      expect_identical(add_row(rv$p, rid)$population, "SAF", info = nm)
    }
    # the resolve is tflspec's: a tflspec whose tflspec_v1 figures declare
    # `population` (A2-2) builds them on the report's set
    skip_if_not(all(vapply(want, function(nm) !is.null(.tpl_params(nm)$population), NA)),
                "this tflspec's tflspec_v1 figures declare no `population` (tflspec A2-2): the resolve is not checked")
    pops_in <- function(x) {
      if (!is.list(x)) return(character())
      own <- if (!is.null(names(x)) && is.character(x[["population"]])) x[["population"]] else character()
      c(own, unlist(lapply(unname(x), pops_in)))
    }
    sp <- .code_spec(rv$p)
    for (i in seq_along(want)) {
      rid <- paste0("F-", names(want)[i])
      r <- tflspec::tfl_resolve_output(sp$outputs[[rid]], sp$study)
      got <- unique(pops_in(r))
      expect_true("SAF" %in% got, info = want[[i]])
      expect_identical(setdiff(got, "SAF"), character(), info = want[[i]])
    }
  })
})

test_that("f_forest_hr made in the dialog, then its set changed in step 1: its data's set and its `population` argument agree after each (review H5)", {
  id <- sample_for_add()
  shown <- watch_add()
  shiny::testServer(server_for(id), {
    rv <- session$userData$rv
    other <- setdiff(as.character(stats::na.omit(rv$p$ard$populations$population_id)), "SAF")[1L]
    skip_if(is.na(other), "the sample study has one population")
    rid <- "F-H5-1"
    agree <- function(want) {
      o <- rv$p$spec$outputs[[rid]]
      expect_false(is.null(o))
      expect_identical(.o_population(o), want)
      expect_null(o$common$population)
      expect_identical(.tpl_of(rv$p, rid)$args$population, want)
      expect_identical(add_row(rv$p, rid)$population, want)
      toc <- Filter(function(e) identical(e$id, rid), rv$p$spec$study$toc$outputs)
      expect_identical(toc[[1L]]$population, want)
    }
    # the dialog's set control: the set on the report's data, and the argument
    session$setInputs(add = 1, modal_type = "figure", modal_how = "template", modal_tpl_figure = "tflspec_v1/f_forest_hr",
                      modal_id = "H5-1", modal_desc = "Own title", modal_section = "")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    # (its arguments then put in the builder, spec 2-4-1)
    tpl_fill(session, output, rid, list(param = "TTSKIN", population = "SAF", by = "TRT01A", ref_group = "Control"))
    agree("SAF")
    # the population control (set_report_population()): both move
    session$setInputs(target = rid, nav = "make", step = "content", content_nav = "content")
    suppressWarnings(suppressMessages(session$setInputs(ard_report_pop_pick_by = list(report = rid, value = other))))
    agree(other)
  })
})

test_that("one set of labels for the same meaning in the figures: group, reference, compared, subgroup (#868)", {
  head_of <- function(nm, a) .tpl_arg_heading(.tpl_params(nm)[[a]], identity)
  ja <- function(en) tr(en, "ja")
  expect_identical(ja("Group"), "群")
  expect_identical(ja("Control group"), "対照群")
  expect_identical(ja("Groups compared"), "比べる群")
  expect_identical(ja("Subgroup variables"), "部分集団")
  expect_identical(.tpl_arg_labels[["group"]], "Group")
  expect_identical(.tpl_arg_labels[["ref_group"]], "Control group")
  expect_identical(.tpl_arg_labels[["compare"]], "Groups compared")
  expect_identical(.tpl_arg_labels[["subgroups"]], "Subgroup variables")
  expect_identical(.tpl_arg_labels[["subgroup_vars"]], "Subgroup variables")
  v1 <- "tflspec_v1/f_forest_hr"
  if (v1 %in% .tpl_list("figure")$name) {
    expect_identical(head_of(v1, "by"), "Group (by)")
    expect_identical(head_of(v1, "ref_group"), "Control group (ref_group)")
    expect_identical(head_of(v1, "compare"), "Groups compared (compare)")
    expect_identical(head_of(v1, "subgroup_vars"), "Subgroup variables (subgroup_vars)")
    # (SR1413, SR1414: the card has `compare` and `compare_layout`, a pick of three)
    expect_true(all(c("compare", "compare_layout") %in% names(.tpl_params(v1))))
    expect_identical(head_of(v1, "compare_layout"), "Layout of the comparisons (compare_layout)")
    expect_identical(ja("Layout of the comparisons"), "比較の並べ方")
  }
  # (the (?) texts say the group, not the treatment arm alone)
  expect_false(any(grepl("投与群", ja("The reference arm; empty for the first in the code list."))))
})

test_that("a figure of several pages: each page a plot, all of them in the preview, one under the other", {
  g <- ggplot2::ggplot()
  expect_length(.fig_page_list(g), 1L)
  expect_length(.fig_page_list(list(a = g, b = g)), 2L)
  id <- sample_for_add()
  watch_add()
  shiny::testServer(server_for(id), {
    session$setInputs(add = 1, modal_type = "figure", modal_how = "template", modal_tpl_figure = "tflspec_v1/f_trend",
                      modal_id = "PG-1", modal_desc = "", modal_section = "")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    tpl_fill(session, output, "F-PG-1", list(from = "ADVS", param = "SYSBP", value = "AVAL", population = "SAF",
                                             by = "TRT01A"))
    session$setInputs(target = "F-PG-1", nav = "make", step = "content", content_nav = "content",
                      fig_right = "result")
    imgs <- function() lengths(regmatches(output$tpl_fig_out$html, gregexpr("<img ", output$tpl_fig_out$html)))
    testthat::with_mocked_bindings(
      suppressWarnings(session$setInputs(tpl_fig_preview = 1)),
      tfl_content_run = function(...) list(ggplot2::ggplot(), ggplot2::ggplot()), .package = "tflspec")
    expect_identical(imgs(), 2L)
    expect_match(add_text(output$tpl_fig_out$html), "Page 1 of 2.*Page 2 of 2")
    # (one figure: as before, no page said)
    testthat::with_mocked_bindings(
      suppressWarnings(session$setInputs(tpl_fig_preview = 2)),
      tfl_content_run = function(...) ggplot2::ggplot(), .package = "tflspec")
    expect_identical(imgs(), 1L)
    expect_false(grepl("Page 1", output$tpl_fig_out$html, fixed = TRUE))
  })
})
