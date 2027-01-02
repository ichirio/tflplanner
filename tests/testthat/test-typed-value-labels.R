# Value labels typed by hand in a template card: {F: Woman, M: Man} in the R
# column of t_dm_baseline's field, a row a code in t_by_visit's -- stored as
# maps, saved, read again and printed; a row that names a code list stays.

skip_on_cran()

tvl_study <- function(home, id) {
  skip_if_not_installed("cards")
  d <- file.path(studies_root(home), id)
  adam <- study_layout()[["adam"]]
  dir.create(file.path(d, adam), recursive = TRUE)
  for (x in c("adsl", "advs")) {
    saveRDS(getExportedValue("tflspec", x), file.path(d, adam, paste0(x, ".rds")))
  }
  invisible(tfl_ai_study_init(d, adam = adam, study_id = id))
  invisible(tfl_copy_templates(d, series = test_series))
  f <- file.path(d, "spec", "defaults.yml")
  writeLines(c(readLines(f), "codelists:", paste0("  PARAMCD: [{value: SYSBP, label: Systolic Blood Pressure}, ",
                                                  "{value: WEIGHT, label: Weight (kg)}]")), f)
  s <- suppressMessages(open_study(d, home = home))
  o <- function(id, name, args) tflspec::tfl_output(id, "table", template = list(name = name, args = args))
  s$planner <- suppressWarnings(.spec_add_output(s$planner, o(
    "T-DM", "tflspec_v1/t_dm_baseline",
    list(population = "SAF", by = "TRT01A", continuous = "AGE", categorical = c("SEX", "AGEGR1")))))
  s$planner <- suppressWarnings(.spec_add_output(s$planner, o(
    "T-VS", "tflspec_v1/t_by_visit",
    list(population = "SAF", from = "ADVS", param = c("SYSBP", "WEIGHT"), by = "TRT01A"))))
  suppressMessages(save_study(s, home = home))
}

# the field's rows as the page has them, changed, as the page sends them
tvl_send <- function(rv, id, template, change) {
  x <- .tpl_params(template)$value_labels
  st <- .tpl_table_state(.tpl_drawn_value(rv$p, id, .tpl_of(rv$p, id)$args, x), x)
  st$rows <- change(st$rows)
  as.character(jsonlite::toJSON(st, auto_unbox = TRUE))
}
tvl_set <- function(key, value) {
  function(rows) {
    k <- vapply(rows, `[[`, "", 1L)
    rows[[if (key %in% k) match(key, k) else length(rows) + 1L]] <- c(key, value)
    rows
  }
}

test_that("a map typed in an R cell is a map, each entry a text; anything else is R", {
  expect_identical(.tbl_r_value("{F: Woman, M: Man}"), list(F = "Woman", M = "Man"))
  # (codes YAML would read as TRUE, FALSE or a number stay as typed)
  expect_identical(.tbl_r_value(" {N: No, Y: Yes, 1: 01, NA: Not done} "),
                   list(N = "No", Y = "Yes", `1` = "01", `NA` = "Not done"))
  for (r in c("study$codelists$SEX", "c(F = \"Woman\")", "{ x <- 1; x }", "{F: Woman", "{F: {a: b}}")) {
    expect_identical(.tbl_r_value(r), tflspec::tfl_r(r))
  }
  # shown again as typed
  for (m in list(list(F = "Woman", M = "Man"), list(N = "No", `1` = "a, b", `>=65` = "It's: x"))) {
    expect_identical(.tbl_r_value(.tbl_r_text(m)), m)
  }
})

test_that("t_dm_baseline: labels typed for one and two variables, a code list beside them, one back to the default; saved and read again", {
  home <- local_home()
  s <- tvl_study(home, "TVL1")
  tpl <- "tflspec_v1/t_dm_baseline"
  fid <- "tpl_tflspec_v1_t_dm_baseline__value_labels"
  sex <- list(F = "Woman", M = "Man")
  age <- list(`<65` = "Under 65", `>=65` = "65 or more")
  saved <- function() {
    x <- suppressMessages(open_study("TVL1", home = home))
    .tpl_of(x$planner, "T-DM")$args$value_labels
  }
  n <- 0L
  shiny::testServer(server_for("TVL1"), {
    rv <- session$userData$rv
    session$setInputs(target = "T-DM", nav = "make", step = "content", content_nav = "content")
    tpl_cards_html(output)
    edit <- function(key, value) {
      expect_no_warning(do.call(session$setInputs, stats::setNames(list(tvl_send(rv, "T-DM", tpl, tvl_set(key, value))), fid)))
      n <<- n + 1L
      session$setInputs(save = n)
      saved()
    }
    v <- edit("SEX", "{F: Woman, M: Man}")
    expect_identical(v$SEX, sex)
    expect_identical(v$RACE, tflspec::tfl_r("study$codelists$RACE"))
    v <- edit("AGEGR1", "{<65: Under 65, '>=65': 65 or more}")
    expect_identical(v[c("SEX", "AGEGR1")], list(SEX = sex, AGEGR1 = age))
    # (one back to the default: the other stays)
    v <- edit("SEX", "study$codelists$SEX")
    expect_identical(v[c("SEX", "AGEGR1")], list(SEX = tflspec::tfl_r("study$codelists$SEX"), AGEGR1 = age))
    # (all back: the template's default, nothing written)
    expect_null(edit("AGEGR1", "study$codelists$AGEGR1"))
  })
})

test_that("t_by_visit: the default's code list is a row, and stays when a label is typed beside it", {
  home <- local_home()
  s <- tvl_study(home, "TVL2")
  tpl <- "tflspec_v1/t_by_visit"
  x <- .tpl_params(tpl)$value_labels
  ref <- tflspec::tfl_r("study$codelists$PARAMCD")
  st <- .tpl_table_state(x$default, x)
  expect_identical(st$rows, list(c("PARAMCD", "", "study$codelists$PARAMCD")))
  expect_identical(.tbl_read(st), list(PARAMCD = ref))
  # (a label whose code is not typed yet is no value)
  st$rows[[2L]] <- c("AVISIT", "", "Start")
  expect_identical(.tbl_read(st), list(PARAMCD = ref))
  saved <- function() {
    y <- suppressMessages(open_study("TVL2", home = home))
    .tpl_of(y$planner, "T-VS")$args$value_labels
  }
  shiny::testServer(server_for("TVL2"), {
    rv <- session$userData$rv
    session$setInputs(target = "T-VS", nav = "make", step = "content", content_nav = "content")
    tpl_cards_html(output)
    send <- function(change) {
      session$setInputs(`tpl_tflspec_v1_t_by_visit__value_labels` = tvl_send(rv, "T-VS", tpl, change))
    }
    expect_no_warning(send(function(r) c(r, list(c("AVISIT", "Baseline", "Start")))))
    session$setInputs(save = 1L)
    expect_identical(saved(), list(PARAMCD = ref, AVISIT = list(Baseline = "Start")))
    expect_no_warning(send(function(r) c(list(c("PARAMCD", "SYSBP", "Systolic")), r[2L])))
    session$setInputs(save = 2L)
    expect_identical(saved(), list(PARAMCD = list(SYSBP = "Systolic"), AVISIT = list(Baseline = "Start")))
    # (one parameter's label typed beside the list: the others keep theirs,
    # and the rows are shown as they were typed)
    rows <- list(c("PARAMCD", "", "study$codelists$PARAMCD"), c("PARAMCD", "SYSBP", "Systolic"),
                 c("PARAMCD", "WEIGHT", "Body \"weight\""))
    expect_no_warning(send(function(r) rows[1:2]))
    session$setInputs(save = 4L)
    expect_identical(saved(),
                     list(PARAMCD = tflspec::tfl_r("replace(study$codelists$PARAMCD, \"SYSBP\", \"Systolic\")")))
    for (n in 1:3) {
      st$rows <- rows[1:n]
      expect_identical(.tpl_table_state(.tbl_read(st), x)$rows, rows[1:n])
    }
    # (the default again: nothing written)
    send(function(r) list(c("PARAMCD", "", "study$codelists$PARAMCD")))
    session$setInputs(save = 3L)
    expect_null(saved())
  })
})

test_that("typed value labels print in the finished tables", {
  skip_if_not_installed("rtfreporter")
  home <- local_home()
  withr::local_envvar(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  s <- tvl_study(home, "TVL3")
  set <- function(id, tpl, change) {
    x <- .tpl_params(tpl)$value_labels
    st <- .tpl_table_state(x$default, x)
    st$rows <- change(st$rows)
    .tpl_set_arg(.tpl_of(s$planner, id)$args, x, .tbl_read(st))
  }
  # (as a card's edit does: the report's file has them after the save)
  s$planner <- .spec_set_output(s$planner, "T-DM", .tpl_output(
    s$planner, "T-DM", set("T-DM", "tflspec_v1/t_dm_baseline", tvl_set("SEX", "{F: Woman, M: Man}"))))
  s$planner <- .spec_set_output(s$planner, "T-VS", .tpl_output(
    s$planner, "T-VS", set("T-VS", "tflspec_v1/t_by_visit", function(r) {
      c(r, list(c("PARAMCD", "SYSBP", "Systolic typed"), c("AVISIT", "BASELINE", "Start typed")))
    })))
  s <- suppressMessages(save_study(s, home = home))
  r <- run_batch(s, c("ard", "tfl"), wait = TRUE)
  rtf <- function(id) {
    f <- list.files(s$path, paste0("^", id, "[.]rtf$"), recursive = TRUE, full.names = TRUE)
    if (!length(f)) fail(paste(c(paste(id, "made no table"), utils::tail(r$output, 20L)), collapse = "\n"))
    paste(unlist(lapply(f[1L], readLines, warn = FALSE)), collapse = "\n")
  }
  dm <- rtf("T-DM")
  for (w in c("Woman", "Man")) expect_match(dm, w, fixed = TRUE)
  expect_no_match(dm, "Female", fixed = TRUE)
  vs <- rtf("T-VS")
  # (the parameter not typed keeps the code list's label)
  for (w in c("Systolic typed", "Weight (kg)", "Start typed")) expect_match(vs, w, fixed = TRUE)
})
