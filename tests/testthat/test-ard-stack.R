stack_planner <- function() {
  x <- add_output(new_planner(), "T1")
  a <- data.frame(
    analysis_id = c("BIGN", "CONT", "CAT", "PVAL", "AE"),
    label = NA_character_,
    method = c("categorical", "continuous", "categorical", "ttest", "categorical"),
    dataset = c("ADSL", "ADSL", "ADSL", "ADSL", "ADSL"),
    population_id = "SAF",
    where = c(NA, NA, NA, NA, "SEX == \"F\""),
    by = c(NA, "TRT01A", "TRT01A", "TRT01A", "TRT01A"),
    variables = c("TRT01A", "AGE | BMIBL", "SEX | AGEGR1", "AGE", "RACE"),
    stringsAsFactors = FALSE)
  x <- set_ard_rows(x, "datasets", "", data.frame(dataset = "ADSL", level = "adam",
                                                   path = "data/adam/adsl.rds"))
  x <- set_ard_rows(x, "populations", "", data.frame(population_id = "SAF", dataset = "ADSL",
                                                      where = "SAFFL == \"Y\""))
  set_ard_rows(x, "analyses", "T1", a)
}

stack_remove_groupn <- function(x) {
  a <- ard_rows(x, "analyses", "T1")
  a$output_id <- NULL
  set_ard_rows(x, "analyses", "T1", a[a$analysis_id != "BIGN", ])
}

test_that("the outline puts the analyses inside a stack under it", {
  a <- data.frame(analysis_id = c("CAT", "S", "CONT", "X"),
                  parent = c("S", NA, "S", NA), stringsAsFactors = FALSE)
  o <- .an_outline(a)
  expect_identical(o$analysis_id, c("S", "CAT", "CONT", "X"))
  expect_identical(o$depth, c(0L, 1L, 1L, 0L))
  # a parent the report has not got: at the top
  a$parent[4] <- "NOPE"
  expect_identical(.an_outline(a)$depth[4], 0L)
})

test_that("analyses are grouped into a stack, and the ones that cannot say why", {
  x <- stack_planner()
  cand <- stack_candidates(x, "T1", "CONT")
  r <- stats::setNames(cand$reason, cand$analysis_id)
  expect_true(is.na(r[["CONT"]]))
  expect_true(is.na(r[["CAT"]]))
  # BIGN counts the subjects per group: the stack can do it itself
  expect_identical(r[["BIGN"]], "group_n")
  expect_identical(r[["PVAL"]], "variable")
  expect_identical(r[["AE"]], "where")
  y <- stack_group(x, "T1", c("CONT", "CAT"), label = "Demographics")
  a <- ard_rows(y, "analyses", "T1")
  expect_identical(a$analysis_id, c("BIGN", "STACK", "CONT", "CAT", "PVAL", "AE"))
  s <- a[a$analysis_id == "STACK", ]
  expect_identical(s$method, "cards::ard_stack")
  expect_identical(c(s$dataset, s$population_id, s$by), c("ADSL", "SAF", "TRT01A"))
  # BIGN counts the subjects per group already: the stack does not again
  expect_identical(s$args, ".by_stats = FALSE")
  inside <- a[a$analysis_id %in% c("CONT", "CAT"), ]
  expect_identical(inside$parent, c("STACK", "STACK"))
  expect_true(all(is.na(inside$dataset)) && all(is.na(inside$by)))
  # tflspec takes it, and writes one call
  spec <- structure(y$ard, class = "tfl_ard_spec")
  code <- paste(tflspec::tfl_ard_code(spec, part = "body"), collapse = "\n")
  expect_match(code, "ard_stack(", fixed = TRUE)
  expect_error(stack_group(x, "T1", c("CONT", "AE")), "cannot run with")
})

test_that("ungrouping gives the data back and keeps the column headers' N", {
  x <- stack_planner()
  y <- stack_group(x, "T1", c("CONT", "CAT"))
  a <- ard_rows(y, "analyses", "T1")
  a$args[a$analysis_id == "STACK"] <- ".total_n = TRUE"
  a$output_id <- NULL
  y <- set_ard_rows(y, "analyses", "T1", a)
  z <- stack_ungroup(y, "T1", "STACK")
  b <- ard_rows(z, "analyses", "T1")
  expect_false("STACK" %in% b$analysis_id)
  expect_identical(b$by[b$analysis_id == "CONT"], "TRT01A")
  expect_identical(b$dataset[b$analysis_id == "CAT"], "ADSL")
  # BIGN was there already: not made again; the total N is TOTAL
  expect_false("BIGN2" %in% b$analysis_id)
  expect_true("TOTAL" %in% b$analysis_id)
  expect_identical(b$method[b$analysis_id == "TOTAL"], "cards::ard_total_n")
  # a report with no BIGN gets one
  w <- stack_ungroup(stack_group(stack_remove_groupn(stack_planner()), "T1", c("CONT", "CAT")),
                     "T1", "STACK")
  wb <- ard_rows(w, "analyses", "T1")
  expect_identical(wb$variables[wb$analysis_id == "BIGN"], "TRT01A")
  # without them
  z2 <- stack_ungroup(y, "T1", "STACK", keep_n = FALSE)
  expect_false(any(c("BIGN2", "TOTAL") %in% ard_rows(z2, "analyses", "T1")$analysis_id))
})

test_that("one analysis taken out; the last one out takes the stack away", {
  x <- stack_group(stack_planner(), "T1", c("CONT", "CAT"))
  y <- stack_take_out(x, "T1", "CAT")
  a <- ard_rows(y, "analyses", "T1")
  expect_true(is.na(a$parent[a$analysis_id == "CAT"]))
  expect_identical(a$by[a$analysis_id == "CAT"], "TRT01A")
  expect_true("STACK" %in% a$analysis_id)
  z <- stack_take_out(y, "T1", "CONT", keep_n = FALSE)
  expect_false("STACK" %in% ard_rows(z, "analyses", "T1")$analysis_id)
})

test_that("inside a stack: an analysis added, moved; a parent renamed or removed", {
  x <- stack_group(stack_planner(), "T1", c("CONT", "CAT"))
  y <- stack_add_inside(x, "T1", "STACK", id = "MISS", method = "missing",
                        variables = "HEIGHTBL")
  a <- ard_rows(y, "analyses", "T1")
  expect_identical(.an_outline(a)$analysis_id[2:5], c("STACK", "CONT", "CAT", "MISS"))
  y <- stack_move(y, "T1", "MISS", -1L)
  expect_identical(.an_outline(ard_rows(y, "analyses", "T1"))$analysis_id[3:5],
                   c("CONT", "MISS", "CAT"))
  # the first one cannot go up
  expect_identical(stack_move(y, "T1", "CONT", -1L), y)
  r <- stack_rename(y, "T1", "STACK", "DEMO")
  expect_identical(unique(stats::na.omit(ard_rows(r, "analyses", "T1")$parent)), "DEMO")
  gone <- stack_remove(y, "T1", "STACK", how = "all")
  expect_false(any(c("STACK", "CONT", "CAT", "MISS") %in% ard_rows(gone, "analyses", "T1")$analysis_id))
})

test_that("ard_stack()'s switches: read from args, written only when not cards' default", {
  f <- .stack_flags_of(".total_n = TRUE, .shuffle = TRUE, .missing = FALSE, foo = 1")
  expect_true(f$flags[[".total_n"]])
  expect_true(f$flags[[".by_stats"]])
  expect_identical(f$other, "foo = 1")
  expect_identical(.stack_args(f$flags, f$other), ".total_n = TRUE, foo = 1")
  expect_true(is.na(.stack_args(c(.by_stats = TRUE))))
  expect_identical(.stack_args(c(.by_stats = FALSE)), ".by_stats = FALSE")
})

test_that("the subjects per group counted twice are found; ungrouping does not count them again", {
  x <- stack_group(stack_planner(), "T1", c("CONT", "CAT"))
  a <- ard_rows(x, "analyses", "T1")
  expect_identical(nrow(stack_n_twice(a)), 0L)
  # the stack made to count them too (BIGN does already)
  a$args[a$analysis_id == "STACK"] <- NA
  tw <- stack_n_twice(a)
  expect_setequal(tw$analysis_id, c("BIGN", "STACK"))
  expect_identical(tw$with[tw$analysis_id == "STACK"], "BIGN")
  a$output_id <- NULL
  y <- set_ard_rows(x, "analyses", "T1", a)
  # ungrouping: BIGN is there, no second one
  z <- stack_ungroup(y, "T1", "STACK")
  expect_false("BIGN2" %in% ard_rows(z, "analyses", "T1")$analysis_id)
  expect_identical(nrow(stack_n_twice(ard_rows(z, "analyses", "T1"))), 0L)
})

test_that("every key of an analysis has its answer in a stack", {
  sheet <- names(ard_rows(stack_planner(), "analyses", "T1"))
  expect_setequal(names(.stack_key_rule), sheet)
  expect_setequal(names(.stack_key_rule), names(tflspec::tfl_ard_spec_template()$analyses))
  expect_true(all(.stack_key_rule %in% c("parent", "same", "own", "alone")))
})

test_that("3-7-3-2: no key of an analysis is lost in a stack: the parent's, inside, or it stays out", {
  code <- function(x) paste(tflspec::tfl_ard_code(.ard_spec(x$ard), part = "body"), collapse = "\n")
  given <- function(cn, v, ids = c("CONT", "CAT")) {
    x <- stack_planner()
    x <- set_ard_rows(x, "analysis_data", "T1", data.frame(data_id = "adsl_saf", from = "ADSL", population_id = "SAF"))
    x <- set_ard_rows(x, "records", "", data.frame(record_id = "REC", dataset = "ADSL", where = "AGE > 2"))
    a <- ard_rows(x, "analyses", "T1")
    a$output_id <- NULL
    i <- a$analysis_id %in% ids
    a[[cn]][i] <- v
    if (cn %in% c("data", "records")) a$dataset[i] <- NA
    if (cn == "data") a$population_id[i] <- NA
    set_ard_rows(x, "analyses", "T1", a)
  }
  # the stack's: a definition that holds, the key on the parent alone, and back again
  vals <- c(data = "adsl_saf", dataset = "ADSL", records = "REC", population_id = "SAF", where = "AGE > 1",
            by = "TRT01A", overall = "TRUE", strata = "SEX")
  expect_setequal(names(vals), .stack_own)
  for (cn in names(vals)) {
    x <- given(cn, vals[[cn]])
    if (cn == "strata") x <- given(cn, NA)   # (no analysis of these takes one)
    y <- stack_group(x, "T1", c("CONT", "CAT"))
    expect_no_error(code(y))
    a <- ard_rows(y, "analyses", "T1")
    expect_true(all(is.na(a[a$parent %in% "STACK", cn])), label = cn)
    if (cn != "strata") expect_identical(a[a$analysis_id == "STACK", cn], vals[[cn]])
    expect_identical(ard_rows(stack_ungroup(y, "T1", "STACK", keep_n = FALSE), "analyses", "T1"),
                     ard_rows(x, "analyses", "T1"), ignore_attr = TRUE, label = cn)
  }
  # ... and different ones do not go together
  for (cn in c("data", "records", "where", "by", "overall")) {
    cand <- stack_candidates(given(cn, if (cn == "by") "SEX" else vals[[cn]], "CONT"), "T1", "CONT")
    expect_false(is.na(cand$reason[cand$analysis_id == "CAT"]), label = cn)
  }
  # its own: what it changes in the analysis's call it changes inside too
  own <- list(optional = "TRUE", statistics = "mean", formats = "mean=xx.xxxx", args = 'stat_label = ~ list(mean = "KEY")')
  plain <- given("label", NA)
  tog <- function(x) code(stack_group(x, "T1", c("CONT", "CAT")))
  for (cn in names(own)) {
    x <- given(cn, own[[cn]], "CONT")
    if (!identical(code(x), code(plain))) expect_false(identical(tog(x), tog(plain)), label = cn)
  }
  # nothing the one call can do: said, for the first one too
  for (cn in names(.stack_key_rule)[.stack_key_rule == "alone"]) {
    x <- given(cn, "KEY", "CAT")
    cand <- stack_candidates(x, "T1", "CONT")
    expect_identical(cand$reason[cand$analysis_id == "CAT"], "alone", label = cn)
    expect_identical(cand$keys[cand$analysis_id == "CAT"], cn)
    expect_error(stack_group(x, "T1", c("CONT", "CAT")), cn, fixed = TRUE)
    expect_error(stack_group(x, "T1", c("CAT", "CONT")), cn, fixed = TRUE)
  }
  # ... and in a study that has them together already, the check says it (A18)
  y <- stack_group(plain, "T1", c("CONT", "CAT"))
  # (the report is on the list since its analyses were written)
  expect_identical(y$outputs$output_id, "T1")
  a18 <- function(x) {
    r <- review_problems(x, lang = "en")
    r[r$rule == "A18", ]
  }
  expect_identical(nrow(a18(y)), 0L)
  a <- ard_rows(y, "analyses", "T1")
  a$output_id <- NULL
  a$post[a$analysis_id == "CAT"] <- "dplyr::mutate(stat = 1)"
  a$derive[a$analysis_id == "CONT"] <- "X = 1"
  r <- a18(set_ard_rows(y, "analyses", "T1", a))
  expect_setequal(paste(r$output_id, r$row, r$field), c("T1 CAT post", "T1 CONT derive"))
  expect_identical(unique(r$level), "check")
  expect_match(r$message[r$row == "CAT"], "CAT runs together with others in STACK, and its setting `post`", fixed = TRUE)
  expect_identical(.stack_alone(data.frame(args = "denominator = data")), "args")
})

test_that("analyses that name their data run together: the study opens again, every report's program is written", {
  local_home()
  s <- suppressMessages(.create_sample01(run = FALSE, study_id = "STACK-01"))
  id <- s$planner$outputs$output_id[vapply(s$planner$outputs$output_id, function(i) {
    a <- ard_rows(s$planner, "analyses", i)
    sum(!is.na(a$data)) >= 3L && any(a$analysis_id == "CONT") && is.null(.tpl_of(s$planner, i))
  }, NA)][1L]
  prog <- function(i) file.path(s$path, "programs", "ard", paste0(i, ".R"))
  other <- setdiff(s$planner$outputs$output_id[file.exists(prog(s$planner$outputs$output_id))], id)[1L]
  s$planner <- stack_group(s$planner, id, c("CONT", "CAT"))
  a <- ard_rows(s$planner, "analyses", other)
  a$label[1L] <- "Changed as well"
  a$output_id <- NULL
  s$planner <- set_ard_rows(s$planner, "analyses", other, a)
  s <- suppressMessages(save_study(s))
  expect_null(s$ard_problem)
  expect_match(paste(readLines(prog(id)), collapse = "\n"), "ard_stack(", fixed = TRUE)
  expect_match(paste(readLines(prog(other)), collapse = "\n"), "Changed as well", fixed = TRUE)
  b <- ard_rows(open_study("STACK-01")$planner, "analyses", id)
  expect_identical(b$data[b$analysis_id == "STACK"], "adsl_saf")
  expect_true(all(is.na(b$data[b$parent %in% "STACK"])))
})
