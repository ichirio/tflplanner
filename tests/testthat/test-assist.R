dm_ard <- function() {
  adsl <- cards::ADSL
  cards::ard_stack(
    adsl, .by = TRT01A,
    cards::ard_continuous(variables = AGE),
    cards::ard_categorical(variables = c(AGEGR1, SEX)),
    .total_n = TRUE)
}

ae_data <- function() {
  adsl <- cards::ADSL
  adsl$TRTA <- adsl$TRT01A
  adae <- cards::ADAE[cards::ADAE$TRTEMFL == "Y", ]
  ard <- cards::ard_stack_hierarchical(
    adae, variables = c(AEBODSYS, AEDECOD), by = TRTA,
    denominator = adsl, id = USUBJID, over_variables = TRUE)
  rtfreporter::normalize_ard(ard, hierarchy = c("AEBODSYS", "AEDECOD"),
                             overall = "Any TEAE")
}

test_that("ard_meta() reads keys, variables, levels and statistics", {
  m <- ard_meta(dm_ard())
  expect_equal(names(m$keys), "TRT01A")
  expect_setequal(m$keys$TRT01A,
                  c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose"))
  expect_equal(m$by, "TRT01A")
  expect_equal(m$variables$variable, c("AGE", "AGEGR1", "SEX"))
  expect_equal(m$variables$kind, c("continuous", "categorical",
                                   "categorical"))
  expect_equal(m$variables$levels[3], "F | M")
  expect_true(all(c("N", "mean", "sd", "n", "p") %in% m$stats))

  # the raw ARD alone gives the same keys and variables
  r <- ard_meta(dm_ard(), data = NULL)
  expect_equal(r$variables$variable, m$variables$variable)
})

test_that("ard_meta() reads the rework, and a hierarchy", {
  d <- rtfreporter::normalize_ard(dm_ard())
  d$variable_level[d$variable == "SEX"] <-
    ifelse(d$variable_level[d$variable == "SEX"] == "F", "Female", "Male")
  m <- ard_meta(data = d)
  expect_equal(m$variables$levels[m$variables$variable == "SEX"],
               "Female | Male")

  a <- ard_meta(data = ae_data())
  expect_equal(a$by, "TRTA")
  expect_equal(a$hierarchy, c("AEBODSYS", "AEDECOD"))
  expect_false("Any TEAE" %in% a$keys$AEBODSYS)
  expect_equal(nrow(a$variables), 0)
})

test_that("fill_variables() fills from the metadata", {
  skip_on_cran()
  m <- ard_meta(dm_ard())
  p <- add_output(new_planner(), "DM")
  p <- fill_variables(p, "DM", m)
  expect_equal(attr(p, "changed"), 4L)
  v <- sheet_rows(p, "variables", "DM")
  expect_setequal(v$variable, c("TRT01A", "AGE", "AGEGR1", "SEX"))
  expect_equal(v$order[match(c("TRT01A", "AGE", "AGEGR1", "SEX"), v$variable)], c(NA, "1", "2", "3"))
  expect_equal(v$levels[v$variable == "SEX"], "F | M")

  # rows already there keep what they say; only blanks are filled
  lv <- .builder_args(builder_items(p, "DM", m), "plan_levels")
  lv$SEX <- list("M", "F")
  p <- .builder_item_write(p, "DM", "plan_levels", lv)
  p <- fill_variables(p, "DM", m)
  expect_equal(attr(p, "changed"), 0L)
  v <- sheet_rows(p, "variables", "DM")
  expect_equal(v$levels[v$variable == "SEX"], "M | F")

  a <- ard_meta(data = ae_data())
  q <- add_output(new_planner(), "AE")
  q <- fill_variables(q, "AE", a)
  expect_equal(sheet_rows(q, "variables", "AE")$variable, "TRTA")
})

test_that("a preset changes only its own part of the header and of rows with conditions", {
  p <- add_output(new_planner(), "DM")
  item <- function(p, fn) Filter(function(it) identical(it$fn, fn), .spec_output(p, "DM")$content)[[1L]]$args
  p <- .builder_item_write(p, "DM", "plan_col_header",
                           list(values = list(n = "SAF"), header_sep = "__", col_header_align = "center"))
  p <- add_preset(p, "DM", "Arm (N=n) n (%)")
  h <- item(p, "plan_col_header")
  expect_identical(h[c("values", "header_sep", "col_header_align")],
                   list(values = list(n = "SAF"), header_sep = "__", col_header_align = "center"))
  expect_length(h$header, 2L)

  p <- .builder_item_write(p, "DM", "plan_cells", list(continuous = tflspec::tfl_call(
    "cell_rows", list(n = "{N}", "Mean (SD)" = "{mean} ({sd})"))))
  p <- add_preset(p, "DM", "Continuous: n / Mean (SD) / Median / Min, Max")
  ct <- item(p, "plan_cells")$continuous
  expect_s3_class(ct, "tfl_call")
  expect_identical(ct$fn, "cell_rows")
  expect_setequal(names(ct$args), c("n", "Mean (SD)", "Median", "Min, Max"))
})

test_that("a preset's rows don't take the place of a format with no row name", {
  p <- add_output(new_planner(), "DM")
  p <- .builder_item_write(p, "DM", "plan_cells", list(continuous = "{mean} ({sd})"))
  expect_error(add_preset(p, "DM", "Continuous: n / Mean (SD) / Median / Min, Max"),
               "^continuous has a format without a row name")
})

test_that("fill_variables() leaves a heading written as an argument of its own", {
  skip_on_cran()
  m <- ard_meta(dm_ard())
  m$variables$label[m$variables$variable == "AGE"] <- "Age"
  p <- add_output(new_planner(), "DM")
  p <- .builder_item_write(p, "DM", "plan_labels", list(AGE = "Age (years)"))
  p <- fill_variables(p, "DM", m)
  v <- builder_read(p, "DM")$variables
  expect_identical(v$label[v$variable == "AGE"], "Age (years)")
})

test_that("presets add cells and replace the column header", {
  p <- add_output(new_planner(), "DM")
  p <- add_preset(p, "DM", "Continuous: n / Mean (SD) / Median / Min, Max")
  p <- add_preset(p, "DM", "Categorical: n (%)", variable = "SEX")
  pc <- function(p) Filter(function(it) identical(it$fn, "plan_cells"), .spec_output(p, "DM")$content)[[1L]]$args
  expect_equal(names(pc(p)$continuous), c("n", "Mean (SD)", "Median", "Min, Max"))
  # a preset with no row names: the variable's one template, as the builder writes it
  expect_identical(pc(p)$SEX, "{n:.0f} ({p:.1f%})")
  # the same preset twice does not duplicate its rows
  p <- add_preset(p, "DM", "Continuous: n / Mean (SD) / Median / Min, Max")
  expect_equal(length(pc(p)$continuous), 4L)

  # a header preset replaces the report's header whole
  p <- add_preset(p, "DM", "Arm / (N=n)")
  p <- add_preset(p, "DM", "Arm (N=n) n (%)")
  ch <- Filter(function(it) identical(it$fn, "plan_col_header"), .spec_output(p, "DM")$content)
  expect_length(ch[[1L]]$args$header, 2L)
  expect_error(add_preset(p, "DM", "nope"), "No preset")

  expect_equal(.missing_stats("{median} ({p25}, {p75})", c("median")),
               c("p25", "p75"))
})

test_that("a report inherits the defaults it has no row for", {
  local_home()
  s <- new_study("INH", planner = add_output(new_planner(), "DM", type = "table"))
  pg <- .style_page_get(s$path, test_series, "page_standard")
  pg$header <- list(first = list(list(left = "Sponsor"), list(left = "Protocol")))
  .style_page_set(s$path, test_series, "page_standard", pg)
  p <- open_study("INH")$planner
  expect_identical(inherited_rows(p, "header", "DM")$left, c("Sponsor", "Protocol"))
  p <- .pgs_set_line(p, "DM", "header", "first:2", left = "DM protocol")
  expect_identical(inherited_rows(p, "header", "DM")$left, "Sponsor")
})

test_that("fetch_ard() runs the data part from the study folder", {
  skip_on_cran()
  home <- withr_tempdir()
  old <- options(tflplanner.home = home)
  on.exit(options(old), add = TRUE)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "ws")))
  p <- add_output(new_planner(), "DM",
    process_code = paste(
      "data <- normalize_ard(ard)",
      "data$variable_level[data$variable == \"SEX\"] <- \"Any\"",
      sep = "\n"))
  p <- set_step_code(p, "DM", "data", paste(
    "adsl <- readRDS(\"data/adam/adsl.rds\")",
    "ard <- cards::ard_stack(adsl, .by = TRT01A,",
    "  cards::ard_categorical(variables = SEX))", sep = "\n"))
  s <- new_study("S1", planner = p)
  saveRDS(cards::ADSL, file.path(s$path, "data", "adam", "adsl.rds"))
  m <- fetch_ard(s, "DM")
  expect_equal(m$source, "data")
  expect_equal(m$variables$levels, "Any")          # after the rework
  expect_identical(ard_info(open_study("S1"), "DM")$variables,
                   m$variables)

  # the source data order the levels and label the variables
  adsl <- cards::ADSL
  adsl$SEX <- factor(adsl$SEX, levels = c("M", "F"))
  attr(adsl$SEX, "label") <- "Sex at birth"
  saveRDS(adsl, file.path(s$path, "data", "adam", "adsl.rds"))
  s$planner <- set_report_process_code(s$planner, "DM", NA)
  s$planner <- set_step_code(s$planner, "DM", "data", paste(
    "adsl <- readRDS(\"data/adam/adsl.rds\")",
    "ard <- cards::ard_stack(adsl, .by = TRT01A,",
    "  cards::ard_categorical(variables = SEX))", sep = "
"))
  m <- fetch_ard(s, "DM")
  expect_equal(m$keys$TRT01A, c("Placebo", "Xanomeline Low Dose",
                                "Xanomeline High Dose"))   # by TRT01AN
  expect_equal(m$variables$levels, "M | F")                # the factor
  expect_equal(m$variables$label, "Sex at birth")

  s$planner <- set_report_process_code(s$planner, "DM", "data <- stop('rework failed')")
  m <- fetch_ard(s, "DM")
  expect_equal(m$source, "ard")
  expect_match(m$error, "rework failed")
  expect_equal(m$variables$variable, "SEX")
  # a Rework that leaves no `data` is the error, as the program says it
  s$planner <- set_report_process_code(s$planner, "DM", "ard <- ard")
  m <- fetch_ard(s, "DM")
  expect_match(m$error, "the data.steps leave no `data`", fixed = TRUE)
  expect_match(m$error, "tflplanner: the definition of DM does not hold: ", fixed = TRUE)
  # (the builder's preview shows that, not "No data to show yet")
  expect_null(ard_data(s, "DM"))
  expect_match(ard_data_error(s, "DM"), "the data.steps leave no `data`", fixed = TRUE)

  s$planner <- set_step_code(s$planner, "DM", "data", "stop('no data')")
  expect_error(fetch_ard(s, "DM"), "no data")
})

test_that("the column header presets offered fit the table, named after its columns", {
  hp <- .header_preset_choices(FALSE, "Actual Treatment")
  expect_false(any(grepl("SOC / PT", unname(hp), fixed = TRUE)))
  expect_true(length(hp) >= 1L)
  expect_true(all(startsWith(names(hp), "Actual Treatment")))
  expect_true(all(unname(hp) %in% names(header_presets())))
  nested <- .header_preset_choices(TRUE, "TRTA")
  expect_true(all(grepl("SOC / PT", unname(nested), fixed = TRUE)))
  expect_identical(.key_label(list(labels = list(TRTA = "Actual Treatment")), "TRTA"),
                   "Actual Treatment")
  expect_identical(.key_label(list(labels = list()), "TRTA"), "TRTA")
  # (labels as .with_source() keeps them: a named character vector)
  expect_identical(.key_label(list(labels = c(SEX = "Sex")), "TRT01A"), "TRT01A")
})

test_that("the Japanese app says Listing, as the report types (no second word)", {
  st <- .strings()
  expect_false(any(grepl("\u4e00\u89a7\u8868", st$ja)))
})

test_that("a statistic is missed only for a variable whose cells are its kind's", {
  st <- list(variables = data.frame(variable = c("AGE", "OS_HR"), kind = "continuous"),
             templates = c(Mean = "{mean:.1f}"), cat_format = "n_pct", pct_decimals = 1L)
  expect_identical(unname(.kind_templates(st, "OS_HR")), "{mean:.1f}")
  # (every variable has cells of its own -- plan_cells(OS_HR = ): the kind's print nothing)
  expect_null(.kind_templates(st, c("AGE", "OS_HR")))
  expect_identical(.missing_stats(.kind_templates(st), "estimate"), "mean")
  # (a model's facts, as cards names them, are no rows of a kind)
  st$variables$variable[1L] <- "OS_..ard_survival_survfit.."
  expect_null(.kind_templates(st, "OS_HR"))
})
