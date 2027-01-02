# Every table field of every template's card, edited as the browser sends it
# (what it walks and how: helper-card-table-edit.R; the night's part:
# test-card-table-edit-heavy-1.R to -3.R)

test_that("every table field of every template takes every edit: the report keeps what the table says", {
  tabs <- .ctt_tables()
  expect_gt(length(tabs), 0L)
  fails <- character()
  for (tb in tabs) {
    n <- tb$tpl; a <- tb$arg
    prm <- .tpl_params(n)[[a]]
    args <- .ctt_base_args(n)
    st <- .tpl_table_state(prm$default, prm)
    if (is.null(st)) { fails <- c(fails, sprintf("%s / %s: no table state", n, a)); next }
    for (step in names(.ctt_steps())) {
      st <- .ctt_steps()[[step]](st)
      sent <- .ctt_json(st)
      shown <- args[[a]] %||% prm$default
      r <- tryCatch({
        new <- .ctt_pure(n, prm, args, sent, shown)
        want <- .ctt_want(sent, prm)
        got <- .tpl_table_key(new[[a]] %||% prm$default, prm)
        if (!identical(got, want)) sprintf("the report says %s, the table %s", got, want)
        else if (!.ctt_kept(new, args, a)) "another argument changed"
        else { args <- new; NULL }
      }, error = function(e) paste("error:", conditionMessage(e)))
      if (!is.null(r)) { fails <- c(fails, sprintf("%s / %s / %s: %s", n, a, step, r)); break }
    }
  }
  expect_identical(fails, character())
})

test_that("a table field edited as the page sends it: the session lives and the report keeps the edit", {
  skip_on_cran()
  # (a table of rows, one edit: the sessions of #1326 and #1342 ended on it)
  tabs <- .ctt_server_tabs(.ctt_tables(), only_shape = "rows")
  expect_length(tabs, 1L)
  expect_identical(.ctt_server_walk(tabs, "edit_cell"), character())
})

test_that("the value labels of t_dm_baseline and t_by_visit as the page sends them: a code list, a typed map, replace(...)", {
  skip_if_quick()
  skip_on_cran()
  tabs <- Filter(function(z) identical(z$arg, "value_labels") &&
                   z$tpl %in% c("tflspec_v1/t_dm_baseline", "tflspec_v1/t_by_visit"), .ctt_tables())
  expect_length(tabs, 2L)
  expect_identical(.ctt_server_walk(tabs, c("label_beside", "typed_map", "empty_cell")), character())
})
