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
  expect_true(all(c("digits", "tokens", "populations", "datasets") %in% attr(p2, "added")))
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

test_that("a template says whether the study's data can draw it", {
  expect_true(.fig_data_ok("ADTTE", c("ADSL", "ADTTE")))
  expect_false(.fig_data_ok("ADTR + ADRS", c("ADSL", "ADRS")))
  expect_true(.fig_data_ok("ADLB / ADVS + ADSL", c("adsl", "advs")))
  expect_false(.fig_data_ok("ADLB / ADVS + ADSL", c("ADSL", "ADAE")))
  expect_true(.fig_data_ok("(your estimates)", character()))
  expect_true(.fig_data_ok(NA, character()))
  expect_identical(.fig_first_data("ADLB / ADVS + ADSL", c("ADSL", "ADVS")), "ADVS")
  tp <- data.frame(template = c("km", "ae"), kind = c("km", "ae_dot"),
                   label = c("KM", "AE dots"), category = c("Efficacy", "Safety"),
                   data = c("ADTTE", "ADAE + ADSL"), stringsAsFactors = FALSE)
  w <- list(label = identity, missing = "no data", other = "Other", empty = "Empty")
  tc <- .fig_template_choices(tp, c("ADSL", "ADAE"), w)
  expect_identical(names(tc$choices), c("Efficacy", "Safety", "Other"))
  expect_identical(tc$off, "km")
  expect_identical(tc$first, "ae")
  # of the drawable ones, the one using most of the study's data
  tp3 <- rbind(tp, data.frame(template = "sw", kind = "swimmer", label = "Swimmer",
                              category = "Efficacy", data = "ADSL"))
  tp3 <- tp3[c(3, 1, 2), ]
  expect_identical(.fig_template_choices(tp3, c("ADSL", "ADAE"), w)$first, "ae")
  # a design's own template is chosen first, when the data can draw it (#865)
  expect_identical(.fig_template_choices(tp3, c("ADSL", "ADAE"), w, current = "sw")$first, "sw")
  expect_identical(.fig_template_choices(tp3, c("ADSL", "ADAE"), w, current = "km")$first, "ae")
  expect_identical(.fig_template_choices(tp3, c("ADSL", "ADAE"), w, current = "gone")$first, "ae")
  # the headings in the app's language (#864)
  wj <- w
  wj$label <- function(x) tr(x, "ja")
  tp4 <- tp
  tp4$category <- c("Efficacy: time to event", "Safety")
  expect_identical(names(.fig_template_choices(tp4, c("ADSL", "ADAE"), wj)$choices)[1:2],
                   tr(c("Efficacy: time to event", "Safety"), "ja"))
  expect_false(identical(tr("Efficacy: time to event", "ja"), "Efficacy: time to event"))
  # a template's line: the new report's dialog's for the same name (a series
  # template's label), else its own label (#864)
  ser <- data.frame(name = c("s1/forest_hr", "s1/demog"), kind = c("figure", "table"),
                    label = c("Forest plot, hazard ratio by subgroup", "Demog"))
  lab <- .fig_template_label(c("forest_hr", "mean_se", "demog", "zz"),
                             c("Forest: own", "Mean SE", "Demog own", "ZZ"), ser)
  # (a figure's line: the series' figure templates only -- "demog" is a table)
  expect_identical(lab, c("Forest plot, hazard ratio by subgroup", "Mean SE", "Demog own", "ZZ"))
  expect_false(identical(tr(lab[1L], "ja"), lab[1L]))
  # a tflspec without the columns: grouped by kind, nothing greyed
  tc2 <- .fig_template_choices(tp[c("template", "kind", "label")], character(), w)
  expect_identical(names(tc2$choices)[1:2], c("km", "ae_dot"))
  expect_length(tc2$off, 0L)
  # no columns read: no choices, not an error
  expect_length(.group_choices(list()), 0L)
  expect_length(.labelled(NULL, list()), 0L)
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
    session$setInputs(mtpl_tflspec_v1_l_records__from = "ADAE",
                      mtpl_tflspec_v1_l_records__columns = "USUBJID | Subject\nAEDECOD | Preferred term | 30")
    session$setInputs(add_ok = 1)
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
  local_home()
  s <- new_study("L2")
  local_cols_listing()
  dir.create(file.path(s$path, "data/adam"), recursive = TRUE, showWarnings = FALSE)
  saveRDS(cards::ADAE, file.path(s$path, "data/adam/adae.rds"))
  shiny::testServer(server_for("L2"), {
    rv <- session$userData$rv
    session$setInputs(add = 1, modal_type = "listing", modal_how = "template", modal_tpl_listing = "tflspec_v1/l_records",
                      modal_id = "L-AE", modal_desc = "AEs")
    session$setInputs(mtpl_tflspec_v1_l_records__from = "ADAE", mtpl_tflspec_v1_l_records__columns = "USUBJID | Subject\nAEDECOD | Term")
    session$setInputs(add_ok = 1)
    session$setInputs(target = "L-AE", nav = "make", step = "content", content_nav = "content")
    expect_false(grepl("rp-keep", output$tpl_card_lf$html, fixed = TRUE))
    # a heading changed: written, the card left as it is (the page shows it)
    session$setInputs(tpl_tflspec_v1_l_records__columns = "USUBJID | Subject 1\nAEDECOD | Term")
    expect_identical(.tpl_of(rv$p, "L-AE")$args$columns[[1L]]$label, "Subject 1")
    expect_match(output$tpl_card_lf$html, "rp-keep", fixed = TRUE)
    # the field emptied: the required argument is missing now, the card says so
    suppressWarnings(session$setInputs(tpl_tflspec_v1_l_records__columns = ""))
    expect_null(.tpl_of(rv$p, "L-AE")$args$columns)
    expect_false(grepl("rp-keep", output$tpl_card_lf$html, fixed = TRUE))
    expect_match(output$tpl_card_lf$html, "Required arguments are empty: columns", fixed = TRUE)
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
    session$setInputs(mtpl_tflspec_v1_l_records__from = "ADAE", mtpl_tflspec_v1_l_records__columns = "USUBJID | Subject\nAEDECOD | Term")
    session$setInputs(add_ok = 1)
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

test_that("a new figure starts from a template the study's data can draw", {
  skip_on_cran()
  skip_if_not("data" %in% names(tflspec::tfl_fig_templates()))
  local_home()
  s <- new_study("G1")
  dir.create(file.path(s$path, "data/adam"), recursive = TRUE, showWarnings = FALSE)
  saveRDS(cards::ADSL, file.path(s$path, "data/adam/adsl.rds"))
  saveRDS(cards::ADAE, file.path(s$path, "data/adam/adae.rds"))
  s$planner <- add_output(s$planner, "F-AGE", type = "figure")
  save_study(s)
  shiny::testServer(server_for("G1"), {
    session$setInputs(target = "F-AGE", nav = "make", step = "content", content_nav = "content")
    h <- output$pd_body$html
    # ADTTE templates are listed but cannot be chosen, and say why
    expect_match(h, "needs data this study has not got")
    expect_match(h, 'value="km_risk_table" disabled')
    # the Dataset starts on the data of the template chosen first, drawn
    # with it (the template's observer does not fire for the template
    # chosen last time)
    expect_match(h, '<option value="ADAE" selected>', fixed = TRUE)
    # the first step: a template or empty, both the designer's layers
    expect_match(h, "First step")
    expect_match(h, "pd_empty")
    # the note of a new figure (its own code: R program at the top)
    expect_match(output$pd_note$html, "A new figure")
    expect_match(output$pd_note$html, "R program", fixed = TRUE)
    # a drawable template's form: no R error
    session$setInputs(pd_from = "template", pd_tpl = "ae_dot_incidence",
                      pd_tpl_data = "ADAE")
    expect_false(grepl("attempt to set", output$pd_tpl_more$html))
    # applied: the designer, its Spec named, and no user code
    session$setInputs(pd_start = 1)
    d <- fig_design(session$userData$rv$p, "F-AGE")
    expect_true(length(d$layers) > 0L)
    h <- output$pd_body$html
    expect_match(h, "spec/outputs/F-AGE.yml", fixed = TRUE)
    expect_match(h, "Spec (YAML)", fixed = TRUE)
    expect_match(h, "pd_retpl")
    # the figure keeps a level order and an ARD source outside its design
    rv <- session$userData$rv
    rv$p <- set_codelist(rv$p, "F-AGE", data.frame(variable = "TRT01A", value = c("A", "B")))
    rv$p <- set_fig_ard_source(rv$p, "F-AGE", "own")
    expect_length(.fig_replace_items(rv$p, "F-AGE"), 2L)
    # a template again: asked first, then the design is replaced
    session$setInputs(pd_retpl = 1)
    session$setInputs(pd_tpl = "", pd_retpl_ok = 1)
    # ... and the replace clears them: the report keeps what is its own
    expect_length(.fig_replace_items(rv$p, "F-AGE"), 0L)
    expect_identical(.fig_ard_source(rv$p, "F-AGE")$kind, "none")
    expect_true("F-AGE" %in% output_ids(rv$p))
    expect_length(fig_design(session$userData$rv$p, "F-AGE")$layers, 0L)
  })
})

test_that("a figure starts empty; one whose content is its code shows the code", {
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
    session$setInputs(pd_empty = 1)
    d <- fig_design(session$userData$rv$p, "F-E")
    expect_identical(d$data[[1L]]$step, "read")
    expect_length(d$layers, 0L)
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

test_that("a forest's blank comparison is left to the template: every other arm", {
  skip_on_cran()
  local_home()
  s <- new_study("G2")
  dir.create(file.path(s$path, "data/adam"), recursive = TRUE, showWarnings = FALSE)
  saveRDS(cards::ADSL, file.path(s$path, "data/adam/adsl.rds"))
  saveRDS(cards::ADTTE, file.path(s$path, "data/adam/adtte.rds"))
  s$planner <- add_output(s$planner, "F-HR", type = "figure")
  save_study(s)
  shiny::testServer(server_for("G2"), {
    session$setInputs(target = "F-HR", nav = "make", step = "content", content_nav = "content")
    session$setInputs(pd_from = "template", pd_tpl = "forest_hr", pd_tpl_data = "ADTTE",
                      pd_tpl_param = cards::ADTTE$PARAMCD[1L], pd_tpl_group = "TRT01P",
                      pd_tpl_ref = "Placebo", pd_tpl_comparison = "")
    # the comparison box says what blank means
    expect_match(output$pd_tpl_more$html, "every other arm", fixed = TRUE)
    # each field "meaning (argument)", as the new report's dialog heads it (#861)
    for (h in c("Parameter (param)", "Group (group)", "Subgroup variables (subgroups)",
                "Reference treatment group (ref)", "Group compared with reference (comparison)")) {
      expect_match(output$pd_tpl_more$html, h, fixed = TRUE)
    }
    code <- function() {
      session$setInputs(pd_start = 1)
      paste(unlist(fig_design(session$userData$rv$p, "F-HR")$data), collapse = "
")
    }
    # blank: no comparison is written, so the template keeps every other arm
    expect_false(grepl("`comparison`", code(), fixed = TRUE))
    # one arm chosen: the figure is narrowed to it
    session$setInputs(pd_tpl_comparison = "Xanomeline High Dose")
    expect_match(code(), "`comparison` (Xanomeline High Dose)", fixed = TRUE)
  })
})

test_that("a figure template's group has no default: the study's treatment grey, not written; empty, one item to check", {
  # (PRINCIPLES 1.14: group / by have no default; 1.15: the suggestion is
  # the study's settings.treatment; 1.16: grey in the field, written only
  # when picked)
  skip_on_cran()
  local_home()
  s <- new_study("G6")
  dir.create(file.path(s$path, "data/adam"), recursive = TRUE, showWarnings = FALSE)
  saveRDS(cards::ADSL, file.path(s$path, "data/adam/adsl.rds"))
  saveRDS(cards::ADTTE, file.path(s$path, "data/adam/adtte.rds"))
  s$planner <- add_output(s$planner, "F-HR", type = "figure")
  s$planner <- add_output(s$planner, "F-KM", type = "figure")
  save_study(s)
  shiny::testServer(server_for("G6"), {
    rv <- session$userData$rv
    p <- rv$p
    p$spec$study$study$settings$treatment <- "TRT01A"
    rv$p <- p
    n <- 0L
    for (case in list(c("F-HR", "forest_hr", "Group (group)"),
                      c("F-KM", "km_simple", "Group (group)"))) {
      # (the first figure's design is not saved: the app asks before it
      # opens the second, and the test keeps it -- open_report())
      open_report(session, case[1L], nav = "make", step = "content", content_nav = "content")
      expect_identical(shiny::isolate(session$userData$current()), case[1L])
      session$setInputs(pd_from = "template", pd_tpl = case[2L], pd_tpl_data = "ADTTE",
                        pd_tpl_param = cards::ADTTE$PARAMCD[1L], pd_tpl_group = "")
      h <- output$pd_tpl_more$html
      # the study's treatment, grey in the group's field: not its value
      expect_match(h, "Suggested: TRT01A", fixed = TRUE, info = case[2L])
      expect_false(grepl('<option value="TRT01A" selected', h, fixed = TRUE), info = case[2L])
      # applied with the group empty: nothing written, one item to check
      # naming the argument by its heading
      n <- n + 1L
      session$setInputs(pd_start = n)
      expect_null(fig_design(rv$p, case[1L]))
      for (o in list(output$pd_overlay$html, output$pd_checks$html)) {
        expect_match(o, "to check", fixed = TRUE, info = case[2L])
        expect_match(o, case[3L], fixed = TRUE, info = case[2L])
      }
      # a group chosen: written
      n <- n + 1L
      session$setInputs(pd_tpl_group = "TRT01A", pd_start = n)
      d <- fig_design(rv$p, case[1L])
      expect_false(is.null(d), info = case[2L])
      expect_true("TRT01A" %in% unlist(d), info = case[2L])
    }
  })
})

test_that("a KM figure's time unit: the template's choices, its help behind the ? (#862)", {
  skip_on_cran()
  # (the form's field: the series' figure templates' time_unit, .fig_tpl_args())
  km <- .fig_tpl_args("km_simple", "km")$time_unit
  expect_false(is.null(km$choices))
  local_home()
  s <- new_study("G4")
  dir.create(file.path(s$path, "data/adam"), recursive = TRUE, showWarnings = FALSE)
  saveRDS(cards::ADSL, file.path(s$path, "data/adam/adsl.rds"))
  saveRDS(cards::ADTTE, file.path(s$path, "data/adam/adtte.rds"))
  s$planner <- add_output(s$planner, "F-KM", type = "figure")
  save_study(s)
  shiny::testServer(server_for("G4"), {
    session$setInputs(target = "F-KM", nav = "make", step = "content", content_nav = "content")
    session$setInputs(pd_from = "template", pd_tpl = "km_simple", pd_tpl_data = "ADTTE")
    h <- output$pd_tpl_more$html
    # the label is the meaning and the argument; the note is the tip's
    expect_match(h, "Time unit (time_unit)", fixed = TRUE)
    expect_false(grepl("Time shown in", h, fixed = TRUE))
    # (the help: the argument's shared text, M10 -- the designer's KM template
    # describes it nowhere else now)
    expect_match(h, htmltools::htmlEscape(.tpl_arg_help("km_simple", "km", "time_unit")), fixed = TRUE)
    expect_match(h, "rp-tip", fixed = TRUE)
    # the choices and the default: the series' time_unit
    for (u in km$choices) expect_match(h, sprintf('<option value="%s"', u), fixed = TRUE)
    if (length(km$default)) expect_match(h, sprintf('<option value="%s" selected>', km$default), fixed = TRUE)
  })
})

test_that("a template argument's help is the template's own description, else the argument's shared text (M10)", {
  # a template's own description, as a doc is shown
  doc <- list(name = "time_unit", doc = "Its own words.")
  testthat::local_mocked_bindings(.fig_tpl_own_arg = function(tp, kind, arg) if (identical(tp, "own")) doc)
  expect_identical(.tpl_arg_help("own", "km", "time_unit"), .tpl_doc_shown(doc))
  ja <- function(x) tr(x, "ja")
  # a template that does not describe it (km_simple, swimmer, spider): the
  # argument's shared text -- never another template's doc (KM's AVALU)
  shared <- .tpl_arg_shared_help[["time_unit"]]
  for (tk in list(c("km_simple", "km"), c("swimmer_bar", "swimmer"), c("individual_spider", "individual"))) {
    if (!is.null(.tpl_params(tk[1L])$time_unit) || !is.null(.tpl_params(tk[2L])$time_unit)) next
    expect_identical(.tpl_arg_help(tk[1L], tk[2L], "time_unit"), shared)
    expect_identical(.tpl_arg_help(tk[1L], tk[2L], "time_unit", ja, "ja"), ja(shared))
  }
  expect_false(grepl("AVALU", shared, fixed = TRUE))
  expect_false(identical(ja(shared), shared))
  # an argument with neither: no help
  expect_identical(.tpl_arg_help("swimmer_bar", "swimmer", "no_such_argument"), "")
})

test_that("a template figure has no population flag: a forest's analysis data is the report's set", {
  skip_on_cran()
  local_home()
  s <- new_study("G3")
  dir.create(file.path(s$path, "data/adam"), recursive = TRUE, showWarnings = FALSE)
  saveRDS(cards::ADSL, file.path(s$path, "data/adam/adsl.rds"))
  saveRDS(cards::ADTTE, file.path(s$path, "data/adam/adtte.rds"))
  s$planner <- add_output(s$planner, "F-HR", type = "figure")
  s$planner$ard$populations <- .normalize_ard_sheet(data.frame(
    population_id = "ITT", dataset = "ADSL", where = "ITTFL == \"Y\""), "populations")
  save_study(s)
  shiny::testServer(server_for("G3"), {
    session$setInputs(target = "F-HR", nav = "make", step = "content", content_nav = "content")
    session$setInputs(pd_from = "template", pd_tpl = "forest_hr", pd_tpl_data = "ADTTE",
                      pd_tpl_param = cards::ADTTE$PARAMCD[1L], pd_tpl_group = "TRT01P")
    # (the figure's subjects are its report's analysis set: no flag to choose)
    expect_false(grepl("pd_tpl_pop", output$pd_tpl_more$html, fixed = TRUE))
    # the line under the Dataset says so: none yet, in the warning colour,
    # and the step that sets it (#863)
    pop_line <- function() output$pd_tpl_pop$html
    expect_match(pop_line(), sprintf("analysis set: none (choose it in step %s)", .step_no("data")),
                 fixed = TRUE)
    expect_match(pop_line(), "text-warning", fixed = TRUE)
    expect_match(pop_line(), "rp-tip", fixed = TRUE)
    rv <- session$userData$rv
    tte <- function() {
      ad <- ard_rows(rv$p, "analysis_data", "F-HR")
      ad[!is.na(ad$from) & ad$from == "ADTTE", c("data_id", "population_id")]
    }
    # no set on the report: the design, but no analyses (a template's
    # default is a flag, not a set of the study)
    session$setInputs(pd_start = 1)
    expect_true(length(fig_design(rv$p, "F-HR")$layers) > 0L)
    expect_false(any(ard_rows(rv$p, "analysis_data", "F-HR")$from %in% "ADTTE"))
    # the code view says whose subjects the code gets (#873)
    expect_match(output$pd_code, "^# Subjects: all -- the report has no analysis set")
    # the design reads an ARD that no step can give: ONE check says it (not
    # the step 2 sentence), with the way to step 1
    d0 <- fig_design(rv$p, "F-HR")
    expect_true(.fig_no_set(rv$p, "F-HR", d0))
    r0 <- list(problems = data.frame(part = "ard", field = "ard_source", problem = "step 2",
                                     stringsAsFactors = FALSE), ard_problems = NULL)
    pr0 <- .fig_problems_now(r0, list(planner = rv$p), "F-HR", d0)
    expect_identical(pr0$field, "population")
    expect_identical(nrow(pr0), 1L)
    expect_match(pr0$problem, "analysis set|解析対象集団")
    expect_match(pr0$problem, "1")
    # "apply the template again" only for a design from a template; one
    # built by hand is told the step that has the set alone (M9)
    d1 <- d0
    d1$template <- NULL
    no_tpl <- "This report has no analysis set. Choose one in step %s, 'This report's analysis set'."
    expect_identical(pr0$problem, .fig_no_set_text(d0))
    expect_identical(.fig_no_set_text(d1), sprintf(tr(no_tpl), .step_no("data")))
    expect_false(identical(.fig_no_set_text(d0), .fig_no_set_text(d1)))
    expect_false(grepl("\u30c6\u30f3\u30d7\u30ec\u30fc\u30c8", tr(no_tpl, "ja"), fixed = TRUE))
    expect_match(tr(no_tpl, "ja"), "\u9078\u3093\u3067\u304f\u3060\u3055\u3044", fixed = TRUE)
    # ... and the checks list it to check, with the way to step 1, whether
    # or not the figure could be drawn (only the picture needs a drawing)
    session$setInputs(pd_redraw = 1)
    for (h in list(output$pd_overlay$html, output$pd_checks$html)) {
      expect_match(h, "pd_goto_data", fixed = TRUE)
      expect_match(h, "to check", fixed = TRUE)
      expect_match(h, sprintf("Go to step %s", .step_no("data")), fixed = TRUE)
    }
    # the report's set, chosen in the figure's step 1 as a table's: the
    # analysis data's, and its name
    expect_match(output$fig_report_pop$html, "fig_report_pop_pick", fixed = TRUE)
    session$setInputs(fig_report_pop_pick_by = list(report = "F-HR", value = "ITT"))
    expect_identical(report_population(rv$p, "F-HR"), "ITT")
    # (the line follows the set chosen in step 1, the form not opened again)
    expect_match(pop_line(), "analysis set: ITT", fixed = TRUE)
    expect_false(grepl("text-warning", pop_line(), fixed = TRUE))
    expect_match(pop_line(), "text-muted", fixed = TRUE)
    session$setInputs(pd_start = 2)
    itt <- tte()[grepl("_itt_", tte()$data_id, fixed = TRUE), ]
    expect_identical(itt$population_id, "ITT")
    expect_match(output$pd_code, "^# Subjects: the report's analysis set ITT ")
    # ... and the lines that keep them, as the report's program writes them
    # (one writer): the subjects made, the records joined to them
    expect_match(output$pd_code, "inner_join", fixed = TRUE)
    expect_false(.fig_no_set(rv$p, "F-HR", fig_design(rv$p, "F-HR")))
    # a set the study's populations have not: said so (its subjects are all)
    p2 <- rv$p
    p2$ard$populations <- p2$ard$populations[0L, , drop = FALSE]
    expect_match(.fig_subjects_line(p2, "F-HR"), "ITT is not one of the study's populations", fixed = TRUE)
    # "kept by the lines below" only when the lines keep them: lines that
    # make no subjects (none could be made, or no dataset is read) get no
    # such line
    expect_null(.fig_subjects_line(rv$p, "F-HR", c("plot <- ggplot()", "tfl_check(plot)")))
    # (the view's line only: not the design's code, which the program saves)
    d <- fig_design(rv$p, "F-HR")
    expect_false(any(grepl("# Subjects:", .fig_design_lines(rv$p, "F-HR", d), fixed = TRUE)))
  })
})

test_that("the template form's analysis-set line in Japanese, and the form's new texts' rows (#861-#863)", {
  ja <- function(x) tr(x, "ja")
  expect_match(as.character(.fig_pop_line("SAF", ja)), "この帳票の解析対象集団: SAF", fixed = TRUE)
  none <- as.character(.fig_pop_line(NULL, ja))
  expect_match(none, sprintf("この帳票の解析対象集団: なし（手順 %s で選びます）", .step_no("data")),
               fixed = TRUE)
  expect_match(none, "text-warning", fixed = TRUE)
  expect_match(as.character(.fig_pop_line(NA_character_)), "none (choose it in step", fixed = TRUE)
  # every text the change added: its Japanese, with as many %s
  s <- .strings()
  new <- c("Variable on the x axis", "Variable on the y axis", "Duration in days", "Visit shown",
           "The unit the time axis is shown in; the data's days are converted to it.",
           "This report's analysis set: %s", "This report's analysis set: none (choose it in step %s)",
           "A figure's subjects are the report's analysis set (the data's `population:`). Change it in step %s, in This report's population.")
  expect_identical(setdiff(new, s$en), character())
  jp <- s$ja[match(new, s$en)]
  expect_true(all(nzchar(jp) & jp != new))
  n_s <- function(x) lengths(regmatches(x, gregexpr("%s", x, fixed = TRUE)))
  expect_identical(n_s(jp), n_s(new))
})

test_that("the no-analysis-set sentence is the checks list's, not a toast (#867)", {
  s <- .strings()
  # the toast's row is gone; the check's sentence has its Japanese
  expect_false(any(grepl("so the analyses its figure needs are not written", s$en, fixed = TRUE)))
  chk <- "This report has no analysis set. Choose one in step %s, 'This report's analysis set', then apply the template again."
  expect_true(chk %in% s$en)
  expect_true(nzchar(s$ja[match(chk, s$en)]))
})
