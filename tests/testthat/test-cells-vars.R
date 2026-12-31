# plan_cells() by variable: a variable's own template and its conditions,
# the decimals in them, the company standard copied into the study's (#454)

cells_sample <- function(env = parent.frame()) {
  home <- withr_tempdir(env)
  old <- options(tflplanner.home = home)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = env)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  suppressMessages(sample_study_copy(home))
}

files_changed <- function(a, b) {
  k <- union(names(a), names(b))
  k[!vapply(k, function(x) identical(a[x], b[x]), NA)]
}

test_that("a condition reads as its three fields and is written back as !r", {
  c1 <- .cells_cond_parse(tflspec::tfl_r("estimate < 0.5 ~ \"<0.5\""))
  expect_true(c1$ok)
  expect_identical(c1[c("col", "op", "value", "tpl")],
                   list(col = "estimate", op = "<", value = "0.5", tpl = "<0.5"))
  c2 <- .cells_cond_parse(tflspec::tfl_r("TRT01A == \"Drug X\" ~ \"{n}\""))
  expect_identical(c2$value, "Drug X")
  expect_identical(.cells_cond_parse(tflspec::tfl_r("x >= -1 ~ \"a\""))$value, "-1")
  # what the fields cannot say: R, read only (its template still known)
  c3 <- .cells_cond_parse(tflspec::tfl_r("is.na(estimate) ~ \"NE\""))
  expect_false(c3$ok)
  expect_identical(c3$tpl, "NE")
  expect_false(.cells_cond_parse(tflspec::tfl_r("a + "))$ok)
  # numbers as numbers, text quoted
  r <- .cells_cond_r("estimate", "<", "0.5", "<0.5")
  expect_s3_class(r, "tfl_r")
  expect_identical(as.character(unclass(r)), "estimate < 0.5 ~ \"<0.5\"")
  expect_identical(as.character(unclass(.cells_cond_r("TRT01A", "!=", "Drug X", "{n}"))),
                   "TRT01A != \"Drug X\" ~ \"{n}\"")
  back <- .cells_cond_parse(.cells_cond_r("conf.high", ">=", "10", "{estimate:.1f}"))
  expect_identical(back[c("col", "op", "value", "tpl")],
                   list(col = "conf.high", op = ">=", value = "10", tpl = "{estimate:.1f}"))
  expect_error(.cells_cond_r("a", "%in%", "1", "x"), "operator")
})

test_that("a variable's entry reads and builds back unchanged (T-14-2-2's prob, time)", {
  skip_on_cran()
  s <- cells_sample()
  pc <- .builder_args(builder_items(s$planner, "T-14-2-2"), "plan_cells")
  e <- .cells_entry_parse(pc$prob)
  expect_identical(e$type, "single")
  expect_length(e$conds, 3L)
  expect_false(e$conds[[1L]]$ok)
  expect_identical(e$fallback, "{estimate:.0f} ({conf.low:.0f}, {conf.high:.0f})")
  expect_identical(.cells_entry_build(e), pc$prob)
  expect_identical(.cells_entry_build(.cells_entry_parse(pc$time)), pc$time)
  rows <- list(n = "{N}", `Mean (SD)` = "{mean:.1f} ({sd:.2f})")
  expect_identical(.cells_entry_parse(rows)$type, "rows")
  expect_identical(.cells_entry_build(.cells_entry_parse(rows)), rows)
  expect_identical(.cells_entry_parse(list(n = list(1)))$type, "r")
  # a condition not said yet (no value): not written
  e <- .cells_entry_parse(pc$time)
  e$conds <- list(list(col = "estimate", op = "==", value = "", tpl = "x", raw = NULL, ok = TRUE))
  expect_identical(.cells_entry_build(e), pc$time)
  e$conds[[1L]]$value <- "1"
  expect_identical(as.character(unclass(.cells_entry_build(e)[[1L]])), "estimate == 1 ~ \"x\"")
  # a continuous variable's rows with a condition: cell_rows(), read back
  r <- .cells_entry_parse(rows)
  u <- .cells_entry_part(r, "r:Mean (SD)")
  u$conds <- list(list(col = "N", op = "<", value = "3", tpl = "NE", raw = NULL, ok = TRUE))
  r <- .cells_entry_part_set(r, "r:Mean (SD)", u)
  b <- .cells_entry_build(r)
  expect_s3_class(b, "tfl_call")
  expect_identical(b$fn, "cell_rows")
  expect_identical(b$args$n, "{N}")
  expect_length(b$args[["Mean (SD)"]], 2L)
  r2 <- .cells_entry_parse(b)
  expect_identical(r2$type, "rows")
  expect_identical(.cells_entry_build(r2), b)
  expect_identical(r2$rows[["Mean (SD)"]]$conds[[1L]]$value, "3")
  expect_identical(.cells_var_names(pc), c("prob", "time"))
  expect_identical(.cells_vars_summary(pc), "Per variable: prob (4), time")
  expect_identical(.cells_vars_summary(list(default = "{n}")), "Per variable: none")
  # the table's rows: the ARD's variables, then those only the plan names
  meta <- list(variables = data.frame(variable = c("prob", "AVAL"),
                                      kind = c("continuous", "categorical"),
                                      stats = c("estimate | conf.low | conf.high", "n | N | p"),
                                      stringsAsFactors = FALSE))
  r <- .cells_vars_rows(pc, meta)
  expect_identical(r$variable, c("prob", "AVAL", "time"))
  expect_identical(r$in_ard, c(TRUE, TRUE, FALSE))
  expect_identical(r$own, c(TRUE, FALSE, TRUE))
  expect_identical(r$kind, c("continuous", "categorical", "continuous"))
  expect_identical(.cells_chip_text("mean", c(mean = 1L)), "{mean:.1f}")
  expect_identical(.cells_chip_text("p", pct = 1), "{p:.1f%}")
  expect_identical(.cells_chip_text("estimate"), "{estimate}")
})

test_that("a variable's own entry is written into plan_cells() only; the same writes nothing", {
  skip_on_cran()
  s <- cells_sample()
  p <- s$planner
  id <- "T-14-2-2"
  pc <- .builder_args(builder_items(p, id), "plan_cells")
  expect_identical(.cells_var_put(p, id, "time", pc$time), p)
  e <- .cells_entry_parse(pc$prob)
  e$conds <- c(e$conds, list(list(col = "estimate", op = "<", value = "1", tpl = "<1")))
  q <- .cells_var_put(p, id, "prob", .cells_entry_build(e))
  expect_identical(files_changed(p$spec$text, q$spec$text), "spec/outputs/T-14-2-2.yml")
  got <- .builder_args(builder_items(q, id), "plan_cells")$prob
  expect_length(got, 5L)
  expect_identical(as.character(unclass(got[[4L]])), "estimate < 1 ~ \"<1\"")
  # read back: the new condition in its fields
  e2 <- .cells_entry_parse(got)
  expect_true(e2$conds[[4L]]$ok)
  # taken away: the common template again
  q2 <- .cells_var_put(q, id, "time", NULL)
  expect_null(.builder_args(builder_items(q2, id), "plan_cells")$time)
})

test_that("changing the decimals rewrites a variable's own rows and conditions, dropping none", {
  skip_on_cran()
  # (the decimals once took a variable's conditions away)
  x <- list(tflspec::tfl_r("is.na(sd) ~ \"{mean:.1f} (NE)\""), "{mean:.1f} ({sd:.2f})")
  y <- .cells_redigit(x, c(mean = 2L))
  expect_length(y, 2L)
  expect_s3_class(y[[1L]], "tfl_r")
  expect_identical(as.character(unclass(y[[1L]])), "is.na(sd) ~ \"{mean:.2f} (NE)\"")
  expect_identical(y[[2L]], "{mean:.2f} ({sd:.2f})")
  expect_identical(.cells_redigit(x, integer()), x)
  expect_identical(.cells_digits_changed(c(mean = 2L, sd = 2L), c(mean = 1L, sd = 2L)),
                   c(mean = 2L))

  s <- cells_sample()
  p <- s$planner
  id <- "T-14-1-1"
  cells <- function(q) .builder_args(builder_items(q, id), "plan_cells")
  own <- list(tflspec::tfl_r("is.na(sd) ~ \"{mean:.1f}\""), "{mean:.1f} ({sd:.2f})")
  p <- .cells_var_put(p, id, "AGE", own)
  # a continuous row of conditions too
  pc <- cells(p)
  pc$continuous[["Mean (SD)"]] <- list(tflspec::tfl_r("N < 3 ~ \"{mean:.1f}\""),
                                       pc$continuous[["Mean (SD)"]])
  p <- .builder_item_write(p, id, "plan_cells", pc)
  st <- builder_read(p, id)
  st1 <- st
  st1$digits[["mean"]] <- 2L
  q <- builder_write(p, id, st1, was = st)
  got <- cells(q)
  expect_length(got$AGE, 2L)
  expect_identical(as.character(unclass(got$AGE[[1L]])), "is.na(sd) ~ \"{mean:.2f}\"")
  expect_identical(got$AGE[[2L]], "{mean:.2f} ({sd:.2f})")
  ms <- got$continuous[["Mean (SD)"]]
  expect_length(ms, 2L)
  expect_identical(as.character(unclass(ms[[1L]])), "N < 3 ~ \"{mean:.2f}\"")
  expect_identical(ms[[2L]], "{mean:.2f} ({sd:.2f})")
  # a continuous variable's own rows with a condition: cell_rows() in the code
  e <- .cells_entry_parse(.cells_common_entry(cells(p), st, "continuous"))
  u <- .cells_entry_part(e, "r:n")
  u$conds <- list(list(col = "N", op = "<", value = "3", tpl = "few", raw = NULL, ok = TRUE))
  q2 <- .cells_var_put(p, id, "AGE", .cells_entry_build(.cells_entry_part_set(e, "r:n", u)))
  code <- paste(program_code(q2, id), collapse = " ")
  expect_match(code, "cell_rows(", fixed = TRUE)
  expect_match(code, "N < 3 ~ \"few\"", fixed = TRUE)
  # with no ARD to edit against: read only
  h <- as.character(.cells_vars_ro(cells(q2)))
  expect_match(h, "AGE", fixed = TRUE)
  # the sd unchanged: its decimals stay
  expect_identical(got$continuous[["n"]], cells(p)$continuous[["n"]])
})

test_that("the company standard is copied into the study's, the chosen items only", {
  skip_on_cran()
  s <- cells_sample()
  p <- s$planner
  # (the sample standard's categorical count: the zero guard, then the template)
  zero_default <- list(tflspec::tfl_r("n == 0 ~ '0'"), "{n} ({p:.1f%})")
  # (the company standard's cells are text: the entry as .cells_entry_text() shows it)
  co <- list(categorical = "n == 0 ~ '0'; {n} ({p:.1f%})",
             continuous = list(n = "{N:.0f}", `Mean (SD)` = "{mean:.1f} ({sd:.2f})"))
  d <- .cells_company_diff(p, co)
  # the sample's study standard (its copy of the series' style_table.yml)
  # has the same categorical count, no continuous rows:
  # the company's rows are one item
  expect_identical(d$key, "continuous")
  expect_true(is.na(d$study))
  expect_false(d$differs)
  q <- .spec_set_study_cells(p, .cells_company_apply(.cells_study(p), "continuous", co))
  # (the study standard is its copy of the series' style_table.yml)
  expect_identical(files_changed(p$spec$text, q$spec$text),
                   "spec/series/tflspec_v1/templates/style_table.yml")
  expect_identical(.cells_study(q)$continuous, co$continuous)
  expect_identical(nrow(.cells_company_diff(q, co)), 0L)
  # rows of its own: a row an item, the ticked one only copied
  sc <- .cells_study(p)
  sc$continuous <- list(n = "{N}")
  p1 <- .spec_set_study_cells(p, sc)
  d <- .cells_company_diff(p1, co)
  expect_identical(d$key, c("continuous:n", "continuous:Mean (SD)"))
  expect_identical(d$differs, c(TRUE, FALSE))
  q <- .spec_set_study_cells(p1, .cells_company_apply(.cells_study(p1), "continuous:Mean (SD)", co))
  got <- .cells_study(q)
  expect_identical(got$categorical, zero_default)
  expect_identical(got$continuous, list(n = "{N}", `Mean (SD)` = "{mean:.1f} ({sd:.2f})"))
  expect_identical(.cells_company_diff(q, co)$key, "continuous:n")
  # a value of its own: differs
  sc2 <- .cells_study(q)
  sc2$categorical <- "{n}"
  q2 <- .spec_set_study_cells(q, sc2)
  d2 <- .cells_company_diff(q2, co)
  expect_true(d2$differs[d2$key == "categorical"])
  expect_identical(.cells_company_apply(.cells_study(q2), "categorical", co)$categorical, co$categorical)
  # the company standards' own
  cc <- .cells_company()
  expect_type(cc$continuous, "list")
  expect_true(length(cc$continuous) > 0L)
})

test_that("copying a company item writes the plan_cells card only: the rest of the style file is as it was", {
  skip_on_cran()
  p <- cells_sample()$planner
  old <- .study_table_style(p)$text
  # (the sample's series copy has the count's cell as `!series count_cell`, in flow style)
  expect_true(any(grepl("!series count_cell", old, fixed = TRUE)))
  co <- list(default = "{n:.0f} ({p:.1f%})")
  q <- .spec_set_study_cells(p, .cells_company_apply(.cells_study(p), "default", co))
  new <- .study_table_style(q)$text
  expect_identical(.cells_study(q)$default, co$default)
  # every line outside the card is the same, byte for byte
  out <- function(x) { cd <- .cells_card_lines(x); x[-(cd$from:cd$to)] }
  expect_identical(out(new), out(old))
  # the item the copy did not touch keeps its `!series`
  expect_true(any(grepl("!series count_cell", new, fixed = TRUE)))
  expect_identical(.cells_study(q)$categorical, .cells_study(p)$categorical)
  expect_false(identical(new, old))
  # the copy undone: the old file
  r <- .spec_set_study_cells(q, .cells_study(p))
  expect_identical(.study_table_style(r)$text, old)
  # a second item after the first, then both undone
  q2 <- .spec_set_study_cells(q, utils::modifyList(.cells_study(q), list(na = "n/a")))
  expect_identical(out(.study_table_style(q2)$text), out(old))
  expect_identical(.cells_study(q2)$na, "n/a")
  expect_identical(.cells_study(q2)$default, co$default)
  expect_identical(.study_table_style(.spec_set_study_cells(q2, .cells_study(p)))$text, old)
})

test_that("a spec file with CRLF keeps it when the spec is written", {
  root <- withr_tempdir(environment())
  rel <- "spec/series/tflspec_v1/templates/style_table.yml"
  other <- "spec/outputs/T-1.yml"
  dir.create(file.path(root, dirname(rel)), recursive = TRUE)
  dir.create(file.path(root, dirname(other)), recursive = TRUE)
  writeBin(charToRaw("name: style_table\r\ncontent: []\r\n"), file.path(root, rel))
  writeBin(charToRaw("id: T-1\r\n"), file.path(root, other))
  p <- list(spec = list(text = stats::setNames(list(c("name: style_table", "content: [a]"), c("id: T-2")), c(rel, other))))
  .spec_write(p, root)
  expect_identical(readBin(file.path(root, rel), "raw", 100L), charToRaw("name: style_table\r\ncontent: [a]\r\n"))
  # (a report's file keeps its own line end too: CRLF here; a file with LF stays LF)
  expect_identical(readBin(file.path(root, other), "raw", 100L), charToRaw("id: T-2\r\n"))
})

test_that("the plan_cells card of a style file: no arguments, a flow content, the file's own indent, a comment", {
  skip_on_cran()
  p0 <- cells_sample()$planner
  with_text <- function(lines) {
    p <- .spec_ensure(p0)
    p$spec$text[[.study_table_style(p)$rel]] <- lines
    p
  }
  text_of <- function(p) .study_table_style(p)$text
  old <- text_of(p0)
  # no arguments: the card is out of the file (as before), the rest as it was,
  # and the arguments back give the old lines
  q <- .spec_set_study_cells(p0, list())
  expect_false(any(grepl("plan_cells", text_of(q), fixed = TRUE)))
  expect_length(.cells_study(q), 0L)
  cd <- .cells_card_lines(old)
  expect_identical(text_of(q), old[-(cd$from:cd$to)])
  expect_identical(text_of(.spec_set_study_cells(q, .cells_study(p0))), old)
  # content: in flow form (no line of a card): written as before, the other card kept
  flow <- c("name: style_table", "label: Standard table look",
            "content: [{id: cells, plan_cells: {categorical: ['{n} ({p:.1f%})'], na: '-'}}, {id: stub, plan_stub: {name: row_label, heading: '', before: true}}]")
  pf <- with_text(flow)
  expect_identical(.cells_study(pf)$na, "-")
  qf <- .spec_set_study_cells(pf, utils::modifyList(.cells_study(pf), list(na = "n/a")))
  expect_identical(.cells_study(qf)$na, "n/a")
  expect_true(any(grepl("plan_stub", text_of(qf), fixed = TRUE)))
  # the cards at the file's own indent, a new card beside them
  four <- c("name: style_table", "label: Standard table look", "content:",
            "    - id: stub", "      plan_stub: {name: row_label, heading: '', before: true}",
            "    # plan_cells: only a comment")
  p4 <- with_text(four)
  expect_length(.cells_study(p4), 0L)
  q4 <- .spec_set_study_cells(p4, list(na = "-"))
  expect_identical(.cells_study(q4)$na, "-")
  expect_identical(text_of(q4)[1:5], four[1:5])
  expect_true(any(grepl("^    - id: cells$", text_of(q4))))
  # (the comment is not the card)
  expect_null(.cells_card_lines(four))
})

test_that("a cell's condition stays when the format after it is changed", {
  skip_on_cran()
  p <- cells_sample()$planner
  id <- "T-14-1-1"
  zero <- tflspec::tfl_r("n == 0 ~ '0'")
  cat_of <- function(q) .builder_args(builder_items(q, id), "plan_cells")$categorical
  # (the study standard's own: the condition, then the format)
  expect_identical(cat_of(p), list(zero, "{n} ({p:.1f%})"))
  st <- builder_read(p, id)
  # the format after the condition is the one the form shows
  expect_identical(st[c("cat_format", "cat_own")], list(cat_format = "own", cat_own = "{n} ({p:.1f%})"))
  # untouched: as it was
  expect_identical(cat_of(builder_write(p, id, st, was = st)), cat_of(p))
  own <- st
  own$cat_format <- "own"
  own$cat_own <- "{n} / {N}"
  q <- builder_write(p, id, own, was = st)
  expect_identical(cat_of(q), list(zero, "{n} / {N}"))
  back <- builder_read(q, id)
  expect_identical(back$cat_own, "{n} / {N}")
  # one of the formats offered; one's own left blank: nothing is written
  own$cat_format <- "n"
  expect_identical(cat_of(builder_write(p, id, own, was = st)), list(zero, "{n:.0f}"))
  own$cat_format <- "own"
  own$cat_own <- NA_character_
  expect_identical(cat_of(builder_write(p, id, own, was = st)), cat_of(p))
})

test_that("conditions of a cell are all kept, with a format after them or none", {
  skip_on_cran()
  p0 <- cells_sample()$planner
  id <- "T-14-1-1"
  zero <- tflspec::tfl_r("n == 0 ~ '0'")
  few <- tflspec::tfl_r("n < 5 ~ '<5'")
  cat_of <- function(q) .builder_args(builder_items(q, id), "plan_cells")$categorical
  with_cells <- function(x) {
    pc <- .builder_args(builder_items(p0, id), "plan_cells")
    pc$categorical <- x
    .builder_item_write(p0, id, "plan_cells", pc)
  }
  pick <- function(p, format, own = NA_character_) {
    was <- st <- builder_read(p, id)
    st$cat_format <- format
    st$cat_own <- own
    cat_of(builder_write(p, id, st, was = was))
  }
  # two conditions before the format
  two <- with_cells(list(zero, few, "{n:.0f} ({p:.1f%})"))
  expect_identical(builder_read(two, id)$cat_format, "npct")
  expect_identical(pick(two, "n"), list(zero, few, "{n:.0f}"))
  expect_identical(pick(two, "own", "{n} / {N}"), list(zero, few, "{n} / {N}"))
  # conditions alone: a format chosen comes after them; none chosen, none written
  for (x in list(list(zero, few), list(zero))) {
    p <- with_cells(x)
    st <- builder_read(p, id)
    expect_identical(st$cat_format, "own")
    expect_true(is.na(st$cat_own))
    expect_equal(pick(p, "own"), cat_of(p))
    expect_identical(pick(p, "nNpct"), c(x, "{n:.0f}/{N:.0f} ({p:.1f%})"))
    expect_identical(pick(p, "own", "{n}"), c(x, "{n}"))
  }
  # (one condition, not in a list)
  p <- with_cells(zero)
  expect_identical(pick(p, "own", "{n}"), list(zero, "{n}"))
  # (a condition that calls a function by its package: shown as R)
  near <- tflspec::tfl_r("dplyr::near(n, 0) ~ '0'")
  p <- with_cells(list(near, "{n:.0f}"))
  expect_identical(pick(p, "own", "{n}"), list(near, "{n}"))
  expect_identical(.cat_conds_text(.cat_chain(list(categorical = near))), "dplyr::near(n, 0) ~ '0'")
  # the study's format chosen again: it stands as before, never `!unset`
  st <- builder_read(p0, id)
  chg <- st
  chg$cat_format <- "own"
  chg$cat_own <- "{n} / {N}"
  p <- builder_write(p0, id, chg, was = st)
  expect_false(identical(cat_of(p), cat_of(p0)))
  p <- builder_write(p, id, st, was = chg)
  expect_equal(cat_of(p), cat_of(p0))
  # (`!unset` is no condition)
  expect_null(.cat_chain(list(categorical = tflspec::tfl_unset())))
  # what the card says
  expect_identical(.cat_conds_text(.cat_chain(list(categorical = list(zero, few)))),
                   "n == 0 \u2192 0; n < 5 \u2192 <5")
})
