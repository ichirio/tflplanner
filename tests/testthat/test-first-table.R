# (slow: its tests write study folders or start the app -- run on CI
# and locally with NOT_CRAN=true, not in CRAN's check)
skip_on_cran()
skip_if_quick()  # slow: not in the quick check of a PR into next (helper.R)

test_that("data files go into the data catalog once, with name and level", {
  p <- new_planner()
  files <- data.frame(folder = c("data/adam", "data/adam", "data/sdtm", "data/other"),
                      file = c("adsl.rds", "notes.txt", "dm.xpt", "x.rds"),
                      stringsAsFactors = FALSE)
  p2 <- catalog_add_files(p, files)
  # the other folder's files too (no level)
  expect_identical(attr(p2, "added"), c("ADSL", "DM", "X"))
  ds <- ard_rows(p2, "datasets")
  expect_identical(ds$level, c("ADaM", "SDTM", NA))
  expect_identical(ds$path, c("data/adam/adsl.rds", "data/sdtm/dm.xpt", "data/other/x.rds"))
  # again: nothing more
  expect_length(attr(catalog_add_files(p2, files), "added"), 0L)
})

test_that("one name in several formats or folders: the format read first gets the row, the rest are said", {
  files <- data.frame(folder = c("data/adam", "data/adam", "data/other", "data/adam"),
                      file = c("adsl.xpt", "adsl.rds", "adsl.csv", "x/adae.rds"),
                      stringsAsFactors = FALSE)
  p <- catalog_add_files(new_planner(), files)
  ds <- ard_rows(p, "datasets")
  expect_identical(ds$dataset, c("ADSL", "ADAE"))
  expect_identical(ds$path, c("data/adam/adsl.rds", "data/adam/x/adae.rds"))
  cl <- catalog_name_clashes(p, files)
  expect_identical(cl$dataset, rep("ADSL", 3L))
  expect_setequal(cl$path, c("data/adam/adsl.xpt", "data/adam/adsl.rds", "data/other/adsl.csv"))
  expect_true(all(cl$used == "data/adam/adsl.rds"))
})

test_that("a catalog row is shown under its file's folder, a row with no file under its level", {
  expect_identical(
    .dataset_pill(c("data/adam/adsl.rds", "data/sdtm/x/dm.xpt", "data/other/a.csv", "elsewhere/b.rds", NA, NA, NA),
                  c("ADaM", NA, NA, NA, "ADaM", "SDTM", NA)),
    c("adam", "sdtm", "other", "other", "adam", "sdtm", "other"))
  full <- data.frame(dataset = c("A", "B", "C"), level = c("ADaM", "SDTM", "ADaM"),
                     path = c("data/adam/a.rds", "data/sdtm/b.rds", "data/adam/c.rds"),
                     derive = NA_character_, stringsAsFactors = FALSE)
  # the ADaM rows edited (one gone, one added): the SDTM row stays where it was
  now <- data.frame(dataset = c("A", "N", "M"), level = "ADaM", path = c("data/adam/a.rds", NA, NA),
                    derive = NA_character_, stringsAsFactors = FALSE)
  out <- .datasets_put_back(full, now, "adam")
  expect_identical(out$dataset, c("A", "B", "N", "M"))
})

test_that("first_table() writes every sheet a summary table needs", {
  d <- data.frame(SAFFL = c("Y", "Y"), TRT01A = c("B", "A"), TRT01AN = c(1, 2),
                  AGE = c(50, 60),
                  SEX = c("F", "M"), TRTSDT = as.Date(c("2020-01-01", "2020-01-02")),
                  stringsAsFactors = FALSE)
  attr(d$AGE, "label") <- "Age"
  p <- first_table(new_planner(), "T-DM", "data/adam/adsl.rds", d,
                   population = "SAFFL", group = "TRT01A",
                   variables = c("AGE", "SEX"), description = "Demographics",
                   stack = FALSE)
  expect_true("T-DM" %in% p$outputs$output_id)
  expect_identical(report_info(p, "T-DM")$type, "table")
  expect_identical(ard_rows(p, "datasets")$dataset, "ADSL")
  po <- ard_rows(p, "populations")
  expect_identical(po$population_id, "SAF")
  expect_identical(po$where, "SAFFL == \"Y\"")
  an <- ard_rows(p, "analyses", "T-DM")
  # the N per group first (column headers), then one analysis per call:
  # the numbers together, the counts together
  expect_identical(an$analysis_id, c("BIGN", "CONT", "CAT"))
  # written as the cards functions (the same analyses as the keywords)
  expect_identical(an$method, c("cards::ard_tabulate", "cards::ard_summary",
                                "cards::ard_tabulate"))
  expect_identical(an$by, c(NA, "TRT01A", "TRT01A"))
  expect_identical(an$variables, c("TRT01A", "AGE", "SEX"))
  expect_identical(an$population_id, c("SAF", "SAF", "SAF"))
  tb <- sheet_rows(p, "tables", "T-DM")
  expect_identical(tb$cols, "TRT01A")
  expect_identical(tb$rows, "group = variable")
  vr <- sheet_rows(p, "variables", "T-DM")
  # the groups in the order of TRT01AN, then the rows with the data's labels
  expect_identical(vr$variable, c("TRT01A", "AGE", "SEX"))
  expect_identical(vr$levels[1], "B | A")
  expect_identical(vr$order, c(NA, "1", "2"))
  expect_identical(vr$label, c(NA, "Age", NA))
  # a second table on the same data reuses the dataset and the analysis set
  p <- first_table(p, "T-2", "data/adam/adsl.rds", d, "SAFFL", "TRT01A", "AGE")
  expect_identical(nrow(ard_rows(p, "populations")), 1L)
  expect_identical(nrow(ard_rows(p, "datasets")), 1L)
  expect_error(first_table(p, "T-2", "data/adam/adsl.rds", d, "SAFFL", "TRT01A", "AGE"),
               "has analyses already")
  expect_error(first_table(p, "T-3", "data/adam/adsl.rds", d, "SAFFL", "TRT01A", "TRTSDT"),
               "Dates")
})

test_that("dates, times and their flags are not offered as rows or groups", {
  cols <- list(AGE = c(1, 2), RFSTDTC = c("2014-01-02", "2014-02-03"),
               TRTSDT = as.Date("2014-01-01"), TRTSTMF = c("H", "M"),
               SEX = c("F", "M"), TRT01A = c("A", "B"), TRTETMF = c("H", NA))
  attr(cols$AGE, "label") <- "Age"
  r <- .row_choices(cols)
  expect_identical(unname(r), c("AGE", "SEX", "TRT01A"))
  expect_identical(names(r)[1], "AGE — Age (numbers)")
  expect_identical(unname(.group_choices(cols)), "TRT01A")
  # no columns read: no choices, not an error
  expect_length(.group_choices(list()), 0L)
  expect_length(.labelled(NULL, list()), 0L)
})

test_that("read_data_head() keeps the columns' labels", {
  f <- tempfile(fileext = ".rds")
  d <- data.frame(AGE = 1:3)
  attr(d$AGE, "label") <- "Age"
  saveRDS(d, f)
  expect_identical(attr(read_data_head(f, 2L)$AGE, "label"), "Age")
})

test_that("a row of the analyses grid is edited as a form", {
  local_home()
  s <- new_study("AF")
  dir.create(file.path(s$path, "data/adam"), recursive = TRUE, showWarnings = FALSE)
  adsl <- cards::ADSL
  attr(adsl$AGE, "label") <- "Age"
  saveRDS(adsl, file.path(s$path, "data/adam/adsl.rds"))
  s$planner <- first_table(s$planner, "T1", "data/adam/adsl.rds", adsl,
                           "SAFFL", "TRT01A", c("AGE", "SEX"), stack = FALSE)
  save_study(s)
  shiny::testServer(server_for("AF"), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", step = "ard", target = "T1")
    # only the list until a row is clicked (no empty form below it); a
    # click opens it below
    expect_null(output$ard_stat_ui)
    session$setInputs(ard_ol_pick = "BIGN")
    expect_match(output$ard_stat_ui$html, "Analysis BIGN")
    expect_match(output$ard_stat_ui$html, "What to compute", fixed = TRUE)
    # a click on the grid's second row: CONT (AGE)
    session$setInputs(hot_ard_analyses_select = list(select = list(r = 2L)))
    h <- output$ard_stat_ui$html
    expect_match(h, "Analysis CONT")
    st_env <- session$userData$st_env
    id <- function(x) paste0("st", st_env$n, "_", x)
    v <- output$ard_an_vars$html
    expect_match(v, "AGE \u2014 Age")
    # a continuous analysis offers numbers only as its variables
    vars_part <- sub("_strata-label.*", "", sub(".*_vars-label", "", v))
    expect_false(grepl('value="SEX"', vars_part))
    expect_true(grepl('value="HEIGHTBL"', vars_part))
    inp <- list()
    inp[[id("id")]] <- "CONT"
    inp[[id("label")]] <- "Age (years)"
    inp[[id("fn_pick")]] <- "continuous"
    # the data: one choice of dataset x analysis set, named as the program
    # names it
    expect_match(h, "ADSL × SAF (adsl_sub: ", fixed = TRUE)
    expect_false(grepl("(the population's", h, fixed = TRUE))
    # the wizard wrote the dataset out: the same data as the analysis set's
    expect_match(h, 'value="ADSL|SAF" selected', fixed = TRUE)
    expect_false(grepl('value="|SAF"', h, fixed = TRUE))
    inp[[id("data")]] <- "|SAF"
    inp[[id("by")]] <- "TRT01A"
    inp[[id("vars")]] <- c("AGE", "HEIGHTBL")
    inp[[id("where")]] <- "AGE >= 18"
    inp[[id("pick")]] <- c("N", "mean", "sd")
    inp[[id("strata")]] <- "SEX"
    inp[[id("den")]] <- ""
    do.call(session$setInputs, inp)
    a <- ard_rows(rv$p, "analyses", "T1")
    r <- a[a$analysis_id == "CONT", ]
    expect_identical(r$label, "Age (years)")
    expect_true(is.na(r$dataset))
    expect_identical(r$population_id, "SAF")
    # strata and the denominator are the row's columns (blank: none)
    expect_identical(r$strata, "SEX")
    expect_true(is.na(r$denominator))
    expect_identical(r$variables, "AGE | HEIGHTBL")
    expect_identical(r$where, "AGE >= 18")
    expect_identical(r$statistics, "N | mean | sd")
    # a subset that is not R is refused
    inp2 <- list(); inp2[[id("where")]] <- "AGE >="
    do.call(session$setInputs, inp2)
    expect_match(output$ard_stat_problem$html, "not an R condition", fixed = TRUE)
    a <- ard_rows(rv$p, "analyses", "T1")
    expect_identical(a$where[a$analysis_id == "CONT"], "AGE >= 18")
    # a new analysis
    session$setInputs(ard_an_new = 1)
    expect_true("A1" %in% ard_rows(rv$p, "analyses", "T1")$analysis_id)
  })
})

test_that("a study made without the company defaults can take them, missing ones only", {
  local_home()
  p <- new_planner()
  p <- set_ard_rows(p, "populations", "", data.frame(
    population_id = "SAF", dataset = "ADSL", where = "MYFL == \"Y\""))
  p2 <- add_standard_defaults(p, "X1")
  expect_true(all(c("tokens", "populations", "datasets") %in% attr(p2, "added")))
  # (the sheets hold reports only, tflspec#1078: the company's look is no
  # study row -- a study's look is its copy of its series)
  expect_false(any(c("layout", "col_header", "columns", "font") %in% attr(p2, "added")))
  expect_identical(nrow(sheet_rows(p2, "col_header", NA)), 0L)
  # the study's own analysis set stays as it was
  po <- ard_rows(p2, "populations")
  expect_identical(po$where[po$population_id == "SAF"], "MYFL == \"Y\"")
  # again: nothing to add
  expect_length(attr(add_standard_defaults(p2, "X1"), "added"), 0L)
})

test_that("after the company defaults, a report without decimals of its own prints and shows the company's", {
  # A study made without the company's defaults and then given them, saved
  # and opened again.  `study_rows`: with the company's decimals also as rows
  # of the study, which is what the button added before (no file of the
  # study's holds such rows).
  decimals_of <- function(study_rows) {
    local_home()
    home <- tflplanner_home()
    s <- suppressMessages(create_study("SD3", series = "tflspec_v1", planner = new_planner(), home = home))
    p <- add_standard_defaults(suppressMessages(open_study("SD3", home = home))$planner, "SD3")
    if (study_rows) {
      d <- company_standards()$default_digits
      p <- set_sheet_rows(p, "digits", NA, d[intersect(c("variable", "statistic", "digits"), names(d))])
      expect_gt(nrow(sheet_rows(p, "digits", NA)), 0L)
    }
    p <- add_output(p, "T-1", type = "table")
    p <- set_ard_rows(p, "analyses", "T-1", data.frame(analysis_id = "AGE", method = "continuous",
      dataset = "ADSL", variables = "AGE", population_id = "SAF"))
    p <- set_sheet_rows(p, "tables", "T-1", data.frame(cols = "TRT01A", rows = "group = variable"))
    p <- set_sheet_rows(p, "cells", "T-1", data.frame(variable = "continuous", row = "Mean (SD)",
                                                     template = "{mean} ({sd})"))
    s$planner <- p
    suppressMessages(save_study(s, home = home))
    p <- suppressMessages(open_study("SD3", home = home))$planner
    code <- program_code(p, "T-1")
    list(form = .report_digits(p, "T-1"), program = code[!grepl("Generated", code)],
         file = readLines(file.path(s$path, "spec", "outputs", "T-1.yml"), encoding = "UTF-8"))
  }
  without <- decimals_of(FALSE)
  with <- decimals_of(TRUE)
  company <- .std_digits()
  expect_identical(without$form[names(company)], company)
  expect_identical(without$form, with$form)
  expect_identical(without$program, with$program)
  expect_identical(without$file, with$file)
})

test_that("blank statistics show the method's defaults", {
  expect_identical(.method_default_stats("continuous")[1:3], c("N", "mean", "sd"))
  expect_identical(.method_default_stats("result"), character())
})

test_that("another study with unsaved changes asks: save and open, or open without saving", {
  local_home()
  two_studies()
  shiny::testServer(server_for("S1"), {
    rv <- session$userData$rv
    rv$p$outputs$description[1] <- "changed"
    session$setInputs(studies_dbl = match("S2", list_studies()$study_id))
    session$setInputs(open_discard = 1)
    expect_identical(rv$study$meta$study_id, "S2")
    # the changes were kept as S1's draft
    expect_false(is.null(.read_draft("S1")))
  })
})

test_that("first_listing() writes the listing and its columns from the data", {
  d <- data.frame(TRTA = "A", USUBJID = "1", AEDECOD = "X", ASTDT = as.Date("2020-01-01"),
                  stringsAsFactors = FALSE)
  attr(d$AEDECOD, "label") <- "Preferred Term"
  p <- first_listing(new_planner(), "L-AE", "data/adam/adae.rds", d,
                     columns = c("USUBJID", "AEDECOD", "ASTDT"), group = "TRTA")
  expect_identical(report_info(p, "L-AE")$type, "listing")
  l <- lf_rows(p, "listings", "L-AE")
  expect_identical(l$dataset, "ADAE")
  expect_identical(l$sort, "TRTA | USUBJID | ASTDT")
  lc <- lf_rows(p, "listing_cols", "L-AE")
  expect_identical(lc$vars, c("TRTA", "USUBJID", "AEDECOD", "ASTDT"))
  expect_identical(lc$label[3], "Preferred Term")
  # widths from the data and the header's longest word
  expect_identical(lc$width[3], "9")
  expect_error(first_listing(p, "L-AE", "data/adam/adae.rds", d, "USUBJID"),
               "has columns already")
})

test_that("a listing's columns are a field of their own: the data's, in order, each its heading and width", {
  prm <- list(columns = .cols_prm())
  expect_true(.tpl_is_columns(prm$columns))
  expect_identical(.tpl_type(prm$columns), "columns")
  # the field says the list field's lines: read back as the template's columns
  v <- .tpl_value("USUBJID | Subject\nAEDECOD | Preferred term | 30 | TRUE", "columns", prm$columns)
  expect_identical(v[[2L]], list(vars = "AEDECOD", label = "Preferred term", width = 30L, collapse_repeats = TRUE))
  # drawn: the dataset's columns with their labels, the rows as they start
  d <- list(ADAE = data.frame(USUBJID = "1", AEDECOD = "Headache"))
  attr(d$ADAE$AEDECOD, "label") <- "Dictionary-Derived Term"
  h <- as.character(.tpl_columns_widget("mtpl_tflspec_v1_l_records__columns", "Columns", v, d,
                                        data_id = "mtpl_tflspec_v1_l_records__data", dataset = "ADAE"))
  expect_match(h, "data-src=\"mtpl_tflspec_v1_l_records__data\"", fixed = TRUE)
  expect_match(h, "Dictionary-Derived Term", fixed = TRUE)
  expect_match(h, "Preferred term", fixed = TRUE)
  expect_match(h, "rpLcolsStart('mtpl_tflspec_v1_l_records__columns')", fixed = TRUE)
})

test_that("Add > Listing: the template listing, its columns from the field (no start from the data)", {
  skip_on_cran()
  local_home()
  s <- new_study("L1")
  local_cols_listing()
  dir.create(file.path(s$path, "data/adam"), recursive = TRUE, showWarnings = FALSE)
  saveRDS(cards::ADAE, file.path(s$path, "data/adam/adae.rds"))
  shiny::testServer(server_for("L1"), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "listing", modal_how = "template", modal_tpl_listing = "tflspec_v1/l_records",
                      modal_id = "L-AE", modal_desc = "AEs")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    # (its arguments put in the builder after Add, spec 2-4-1)
    session$setInputs(target = "L-AE", nav = "make", step = "content", content_nav = "content")
    invisible(suppressWarnings(suppressMessages(c(output$tpl_card_data$html, output$tpl_card_lf$html))))
    suppressWarnings(session$setInputs(tpl_tflspec_v1_l_records__from = "ADAE"))
    suppressWarnings(session$setInputs(tpl_tflspec_v1_l_records__columns = "USUBJID | Subject\nAEDECOD | Preferred term | 30"))
    tp <- .tpl_of(rv$p, "L-AE")
    expect_identical(tp$name, "tflspec_v1/l_records")
    expect_identical(tp$args$from, "ADAE")
    expect_identical(vapply(tp$args$columns, function(x) x$vars, ""), c("USUBJID", "AEDECOD"))
    expect_identical(tp$args$columns[[2L]]$width, 30L)
  })
})

test_that("the columns field says its rows from the start only where the server has not got them (the dialog)", {
  v <- .tpl_value("USUBJID | Subject", "columns", .cols_prm())
  d <- list(ADSL = data.frame(USUBJID = "1"))
  card <- as.character(.tpl_columns_widget("tpl_tflspec_v1_l_records__columns", "Columns", v, d, data_id = "tpl_tflspec_v1_l_records__data"))
  dlg <- as.character(.tpl_columns_widget("mtpl_tflspec_v1_l_records__columns", "Columns", v, d,
                                          data_id = "mtpl_tflspec_v1_l_records__data", say_first = TRUE))
  expect_false(grepl("data-say0", card, fixed = TRUE))
  expect_match(dlg, "data-say0=\"1\"", fixed = TRUE)
  # (the page: the first draw is quiet unless it says so; a later change says, as an event)
  expect_match(.tpl_columns_js, "draw(!box.dataset.say0)", fixed = TRUE)
  expect_match(.tpl_columns_js, "{priority: 'event'}", fixed = TRUE)
  expect_match(.tpl_js, "rp-keep", fixed = TRUE)
})

test_that("an edit in a listing's columns field does not draw the template card again; one that changes it does", {
  skip_on_cran()
  # (the field is emptied right after it is put in the builder: no window in
  # which an empty field is read as a card's old say-back, .tpl_stale_say())
  old_win <- options(tflplanner.tpl_stale_window = 0)
  on.exit(options(old_win), add = TRUE)
  local_home()
  s <- new_study("L2")
  local_cols_listing()
  dir.create(file.path(s$path, "data/adam"), recursive = TRUE, showWarnings = FALSE)
  saveRDS(cards::ADAE, file.path(s$path, "data/adam/adae.rds"))
  shiny::testServer(server_for("L2"), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "listing", modal_how = "template", modal_tpl_listing = "tflspec_v1/l_records",
                      modal_id = "L-AE", modal_desc = "AEs")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    # (its arguments put in the builder after Add, spec 2-4-1)
    session$setInputs(target = "L-AE", nav = "make", step = "content", content_nav = "content")
    invisible(suppressWarnings(suppressMessages(c(output$tpl_card_data$html, output$tpl_card_lf$html))))
    suppressWarnings(session$setInputs(tpl_tflspec_v1_l_records__from = "ADAE"))
    suppressWarnings(session$setInputs(tpl_tflspec_v1_l_records__columns = "USUBJID | Subject\nAEDECOD | Term"))
    # a heading changed: written, the card left as it is (the page shows it)
    session$setInputs(tpl_tflspec_v1_l_records__columns = "USUBJID | Subject 1\nAEDECOD | Term")
    expect_identical(.tpl_of(rv$p, "L-AE")$args$columns[[1L]]$label, "Subject 1")
    expect_match(output$tpl_card_lf$html, "rp-keep", fixed = TRUE)
    # the field emptied: the required argument is missing now, the card says so
    suppressWarnings(session$setInputs(tpl_tflspec_v1_l_records__columns = ""))
    expect_null(.tpl_of(rv$p, "L-AE")$args$columns)
    expect_false(grepl("rp-keep", output$tpl_card_lf$html, fixed = TRUE))
    expect_match(output$tpl_card_lf$html, "Required arguments are empty (the preview waits for them):", fixed = TRUE)
    expect_match(output$tpl_card_lf$html, ">columns (", fixed = TRUE)
  })
})

test_that(".tpl_stale_say: a value a write replaced a moment ago, not the current one", {
  past <- data.frame(v = c("a", "b"), t = c(100, 110))
  expect_true(.tpl_stale_say("a", past, now = 112))
  expect_true(.tpl_stale_say("b", past, now = 112))
  # (too long ago, or never held)
  expect_false(.tpl_stale_say("a", past, now = 200))
  expect_false(.tpl_stale_say("c", past, now = 112))
  expect_false(.tpl_stale_say("a", NULL, now = 112))
  expect_false(.tpl_stale_say("a", past[0L, ], now = 112))
  expect_false(.tpl_stale_say("a", past, now = 112, window = 5))
})

test_that("a field saying the value a write just replaced is not an edit; the card is drawn again for it", {
  skip_on_cran()
  old_win <- options(tflplanner.tpl_stale_window = 3600)
  on.exit(options(old_win), add = TRUE)
  local_home()
  s <- new_study("L3")
  local_cols_listing()
  dir.create(file.path(s$path, "data/adam"), recursive = TRUE, showWarnings = FALSE)
  saveRDS(cards::ADAE, file.path(s$path, "data/adam/adae.rds"))
  shiny::testServer(server_for("L3"), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "listing", modal_how = "template", modal_tpl_listing = "tflspec_v1/l_records",
                      modal_id = "L-AE", modal_desc = "AEs")
    suppressWarnings(suppressMessages(session$setInputs(add_ok = 1)))
    # (its arguments put in the builder after Add, spec 2-4-1)
    session$setInputs(target = "L-AE", nav = "make", step = "content", content_nav = "content")
    invisible(suppressWarnings(suppressMessages(c(output$tpl_card_data$html, output$tpl_card_lf$html))))
    suppressWarnings(session$setInputs(tpl_tflspec_v1_l_records__from = "ADAE"))
    suppressWarnings(session$setInputs(tpl_tflspec_v1_l_records__columns = "USUBJID | Subject\nAEDECOD | Term"))
    session$setInputs(target = "L-AE", nav = "make", step = "content", content_nav = "content")
    session$setInputs(tpl_tflspec_v1_l_records__columns = "USUBJID | Subject 1\nAEDECOD | Term")
    expect_match(output$tpl_card_lf$html, "rp-keep", fixed = TRUE)
    # a card drawn before that write says the old lines: no write, the card drawn
    session$setInputs(tpl_tflspec_v1_l_records__columns = "USUBJID | Subject\nAEDECOD | Term")
    expect_identical(.tpl_of(rv$p, "L-AE")$args$columns[[1L]]$label, "Subject 1")
    expect_false(grepl("rp-keep", output$tpl_card_lf$html, fixed = TRUE))
    expect_match(output$tpl_card_lf$html, "Subject 1", fixed = TRUE)
    # and what it says now is the report's: nothing more happens
    session$setInputs(tpl_tflspec_v1_l_records__columns = "USUBJID | Subject 1\nAEDECOD | Term")
    expect_identical(.tpl_of(rv$p, "L-AE")$args$columns[[1L]]$label, "Subject 1")
  })
})

test_that("a figure whose content is its code shows the code", {
  skip_on_cran()
  local_home()
  s <- new_study("G2")
  s$planner <- add_output(s$planner, "F-E", type = "figure")
  s$planner <- add_output(s$planner, "F-U", type = "figure")
  s$planner <- set_step_code(s$planner, "F-U", "content",
    "content <- ggplot2::ggplot(adsl, ggplot2::aes(AGE)) + ggplot2::geom_histogram()")
  save_study(s)
  shiny::testServer(server_for("G2"), {
    session$setInputs(target = "F-U", nav = "make", step = "content", content_nav = "content")
    expect_identical(output$content_is_code, "yes")
    session$setInputs(target = "F-E")
    expect_identical(output$content_is_code, "no")
  })
})

test_that("a report's ARD can be given the subjects per group", {
  p <- set_ard_rows(new_planner(), "analyses", "T1", data.frame(
    analysis_id = "AGE", method = "continuous", dataset = "ADSL",
    population_id = "SAF", by = "TRT01A", variables = "AGE"))
  expect_false(.has_group_n(p, "T1", "TRT01A"))
  p <- add_group_n(p, "T1", "TRT01A")
  a <- ard_rows(p, "analyses", "T1")
  expect_identical(a$analysis_id, c("BIGN", "AGE"))
  expect_identical(a$variables[1], "TRT01A")
  expect_true(is.na(a$by[1]))
  expect_identical(a$population_id[1], "SAF")
  expect_true(.has_group_n(p, "T1", "TRT01A"))
  # counted already: left as it is
  expect_identical(add_group_n(p, "T1", "TRT01A"), p)
  # a BIGN of something else: the header would not read it
  expect_error(add_group_n(p, "T1", "SEX"), "has a BIGN that does not count SEX")
  # a stack by the group: it does not count them again
  ps <- stack_group(set_ard_rows(new_planner(), "analyses", "T2", data.frame(
    analysis_id = c("AGE", "SEX"), method = c("continuous", "categorical"),
    dataset = "ADSL", population_id = "SAF", by = "TRT01A",
    variables = c("AGE", "SEX"))), "T2", c("AGE", "SEX"))
  expect_false(.has_group_n(ps, "T2", "TRT01A"))
  ps <- add_group_n(ps, "T2", "TRT01A")
  a <- ard_rows(ps, "analyses", "T2")
  expect_identical(a$analysis_id[1], "BIGN")
  expect_identical(a$args[a$method %in% "cards::ard_stack"], ".by_stats = FALSE")
  expect_identical(nrow(stack_n_twice(a)), 0L)
  # a hierarchy of records: the subjects are its denominator
  ph <- set_ard_rows(new_planner(), "analyses", "T3", data.frame(
    analysis_id = "AE", method = "hierarchical", data = "adae_saf", by = "TRT01A",
    variables = "AEBODSYS | AEDECOD", denominator = "adsl_saf"))
  expect_false(.has_group_n(ph, "T3", "TRT01A"))
  a <- ard_rows(add_group_n(ph, "T3", "TRT01A"), "analyses", "T3")
  expect_identical(c(a$analysis_id[1], a$data[1]), c("BIGN", "adsl_saf"))
})

test_that("set_total_column() switches a Total column on and off in both halves (#212)", {
  skip_if(!"total" %in% names(tflspec::tfl_table_spec()$tables), "tflspec has no tables$total")
  p <- set_ard_rows(new_planner(), "analyses", "T1", data.frame(
    analysis_id = c("BIGN", "AGE", "SEX", "DEMO", "RACE", "OWN", "AEBY"),
    parent = c(NA, NA, NA, NA, "DEMO", NA, NA),
    method = c("categorical", "continuous", "categorical", "cards::ard_stack",
               "categorical", "custom", "categorical"),
    dataset = c("ADSL", "ADSL", "ADSL", "ADSL", NA, "ADSL", "ADSL"),
    population_id = c("SAF", "SAF", "SAF", "SAF", NA, "SAF", "SAF"),
    by = c(NA, "TRT01A", "TRT01A", "TRT01A", NA, "TRT01A", "SEX"),
    variables = c("TRT01A", "AGE", "SEX", NA, "RACE", NA, "RACE"),
    code = c(NA, NA, NA, NA, NA, "cards::ard_tabulate(data, variables = SEX)", NA)))
  # no column variable yet
  expect_error(set_total_column(p, "T1"), "no column variable")
  p <- set_sheet_rows(p, "tables", "T1", data.frame(cols = "TRT01A"))
  p <- set_total_column(p, "T1")
  tb <- sheet_rows(p, "tables", "T1")
  expect_identical(tb$total, "Total")
  expect_true(is.na(tb$total_position))
  a <- ard_rows(p, "analyses", "T1")
  # the rows by the column variable: the stack's own row, not the one
  # inside it; not BIGN (no by), not custom, not a row by something else
  expect_identical(a$overall, c(NA, "TRUE", "TRUE", "TRUE", NA, NA, NA))
  # first, under another heading
  p <- set_total_column(p, "T1", "All", "first")
  tb <- sheet_rows(p, "tables", "T1")
  expect_identical(c(tb$total, tb$total_position), c("All", "first"))
  # the programs say it
  code <- .program_code(p, "T1")
  expect_true(any(grepl('plan_total(label = "All", position = "first")', code, fixed = TRUE)))
  # off: both halves cleared, nothing else touched
  p <- set_total_column(p, "T1", NULL)
  tb <- sheet_rows(p, "tables", "T1")
  expect_true(is.na(tb$total) && is.na(tb$total_position))
  expect_identical(tb$cols, "TRT01A")
  a <- ard_rows(p, "analyses", "T1")
  expect_true(all(is.na(a$overall)))
  expect_identical(a$analysis_id, c("BIGN", "AGE", "SEX", "DEMO", "RACE", "OWN", "AEBY"))
  # the column variable inherited from the study defaults counts too
  p2 <- set_sheet_rows(p, "tables", "T1", data.frame(cols = NA_character_))
  p2 <- set_sheet_rows(p2, "tables", NA, data.frame(cols = "TRT01A"))
  p2 <- set_total_column(p2, "T1")
  expect_identical(sheet_rows(p2, "tables", "T1")$total, "Total")
  expect_identical(ard_rows(p2, "analyses", "T1")$overall[2], "TRUE")
})

test_that("the data of an analysis is one choice of dataset and analysis set", {
  po <- data.frame(population_id = c("SAF", "ITT"), dataset = c("ADSL", "ADSL"))
  w <- list(with = "%s x %s (%s)", alone = "%s alone (%s)", none = "(none)")
  ch <- .an_data_choices(c("ADSL", "ADAE"), po, "|SAF", w)
  expect_identical(unname(ch), c("|SAF", "ADAE|SAF", "|ITT", "ADAE|ITT",
                                 "ADSL|", "ADAE|"))
  expect_identical(names(ch)[1:2], c("ADSL x SAF (adsl_sub)", "ADAE x SAF (adae_sub)"))
  expect_identical(names(ch)[5], "ADSL alone (adsl)")
  # a choice the analysis has that is none of these is kept
  ch2 <- .an_data_choices("ADSL", po, "ADVS|SAF", w)
  expect_true("ADVS|SAF" %in% ch2)
  expect_identical(.an_data_choices("ADSL", po, "|", w)[[1]], "|")
  # the analysis set's dataset written out takes the place of the blank one
  ch3 <- .an_data_choices(c("ADSL", "ADAE"), po, "ADSL|SAF", w)
  expect_identical(unname(ch3)[1], "ADSL|SAF")
  expect_false("|SAF" %in% ch3)
  expect_identical(.an_data_split("ADAE|SAF"), list(dataset = "ADAE", pop = "SAF", data = NA_character_))
  expect_identical(.an_data_split("|SAF"), list(dataset = NA_character_, pop = "SAF", data = NA_character_))
  expect_identical(.an_data_value(NA, "SAF"), "|SAF")
})

test_that("the wizard puts the numbers in one analysis and the counts in another", {
  d <- data.frame(SAFFL = "Y", TRT01A = c("A", "B"), AGE = c(50, 60),
                  SEX = c("F", "M"), BMIBL = c(20.1, 25.3), RACE = c("X", "Y"))
  p <- first_table(new_planner(), "T-M", "data/adam/adsl.rds", d, "SAFFL",
                   "TRT01A", c("AGE", "SEX", "BMIBL", "RACE"), stack = FALSE)
  an <- ard_rows(p, "analyses", "T-M")
  expect_identical(an$analysis_id, c("BIGN", "CONT", "CAT"))
  expect_identical(an$variables, c("TRT01A", "AGE | BMIBL", "SEX | RACE"))
  # the rows keep the order they were chosen in
  vr <- sheet_rows(p, "variables", "T-M")
  expect_identical(vr$order[match(c("AGE", "SEX", "BMIBL", "RACE"), vr$variable)],
                   c("1", "2", "3", "4"))
  # only counts: no CONT
  p2 <- first_table(new_planner(), "T-C", "data/adam/adsl.rds", d, "SAFFL",
                    "TRT01A", c("SEX", "RACE"), stack = FALSE)
  expect_identical(ard_rows(p2, "analyses", "T-C")$analysis_id, c("BIGN", "CAT"))
})

test_that("the wizard runs the analyses together (ard_stack), unless a subject has no group", {
  d <- data.frame(SAFFL = "Y", TRT01A = c("A", "B"), AGE = c(50, 60),
                  SEX = c("F", "M"), RACE = c("X", "Y"))
  p <- first_table(new_planner(), "T-S", "data/adam/adsl.rds", d, "SAFFL",
                   "TRT01A", c("AGE", "SEX", "RACE"), description = "Demographics")
  an <- ard_rows(p, "analyses", "T-S")
  expect_identical(an$analysis_id, c("STACK", "CONT", "CAT"))
  expect_identical(an$parent, c(NA, "STACK", "STACK"))
  expect_identical(an$method[1], "cards::ard_stack")
  expect_identical(an$label[1], "Demographics")
  expect_identical(c(an$dataset[1], an$population_id[1], an$by[1]), c("ADSL", "SAF", "TRT01A"))
  expect_true(all(is.na(an$dataset[2:3])) && all(is.na(an$by[2:3])))
  expect_identical(an$args[1], ".total_n = TRUE")
  expect_identical(attr(p, "group_missing"), 0L)
  # no header that prints N: no BIGN, and the stack's own counts are not
  # the column headers' N (tflspec#969)
  expect_false(.has_group_n(p, "T-S", "TRT01A"))
  # a header that prints N (the study's): BIGN first, the stack not
  # counting the subjects per group again
  p0 <- set_sheet_rows(new_planner(), "col_header", NA, data.frame(
    line = "1", cols = ".values", span = "each", text = "(N={n})"))
  pn <- first_table(p0, "T-S", "data/adam/adsl.rds", d, "SAFFL",
                    "TRT01A", c("AGE", "SEX", "RACE"))
  an <- ard_rows(pn, "analyses", "T-S")
  expect_identical(an$analysis_id, c("BIGN", "STACK", "CONT", "CAT"))
  expect_identical(an$parent, c(NA, NA, "STACK", "STACK"))
  expect_identical(an$method[1], "cards::ard_tabulate")
  expect_identical(c(an$dataset[1], an$population_id[1], an$variables[1]),
                   c("ADSL", "SAF", "TRT01A"))
  expect_true(is.na(an$by[1]))
  expect_identical(an$args[2], ".by_stats = FALSE, .total_n = TRUE")
  expect_true(.has_group_n(pn, "T-S", "TRT01A"))
  expect_identical(nrow(stack_n_twice(an)), 0L)
  # a subject of the analysis set with no group: one by one
  d$TRT01A[2] <- NA
  p2 <- first_table(new_planner(), "T-S", "data/adam/adsl.rds", d, "SAFFL",
                    "TRT01A", c("AGE", "SEX"))
  expect_identical(ard_rows(p2, "analyses", "T-S")$analysis_id, c("BIGN", "CONT", "CAT"))
  expect_identical(attr(p2, "group_missing"), 1L)
})
