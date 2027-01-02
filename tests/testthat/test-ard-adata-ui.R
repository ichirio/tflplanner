# The ARD tab's analysis data (tflspec's sheet analysis_data): 1. the data a
# report reads, made, changed, named; 2. an analysis reads one

# (slow: its tests write study folders or start the app -- run on CI
# and locally with NOT_CRAN=true, not in CRAN's check)
skip_on_cran()
skip_if_quick()  # slow: not in the quick check of a PR into next (helper.R)

adata_planner <- function() {
  p <- add_output(new_planner(), "DM")
  p <- set_ard_rows(p, "datasets", "", data.frame(dataset = "ADSL", path = "data/adam/adsl.rds"))
  p <- set_ard_rows(p, "populations", "", data.frame(population_id = "SAF", dataset = "ADSL",
                                                     where = "SAFFL == \"Y\""))
  set_ard_rows(p, "analyses", "DM", data.frame(
    output_id = c("DM", "DM"), analysis_id = c("BIGN", "AGE"),
    method = c("cards::ard_tabulate", "cards::ard_summary"),
    population_id = "SAF", where = c(NA, "AGE >= 18"),
    by = c(NA, "TRT01A"), variables = c("TRT01A", "AGE")))
}

test_that("analysis data are added, renamed, named from a report and removed", {
  p <- adata_planner()
  expect_identical(.adata_suggest(p, "DM", "ADSL", "SAF"), "adsl_saf")
  # a report's data given a name: its analyses read it; a condition all of
  # them have (here only AGE's: BIGN has none) stays with the analyses
  q <- name_analysis_data(p, "DM", NA, "SAF", "adsl_saf")
  a <- q$ard$analyses
  expect_identical(a$data, c("adsl_saf", "adsl_saf"))
  expect_true(all(is.na(a$population_id)))
  expect_identical(a$where, c(NA, "AGE >= 18"))
  ad <- .adata_rows(q, "DM")
  expect_identical(ad$from, "ADSL")
  expect_identical(ad$population_id, "SAF")
  expect_identical(.adata_of_report(q, "DM"), "adsl_saf")
  # the same data under a new name: the analyses follow
  q <- set_analysis_data(q, "DM", "adsl_safety", from = "ADSL", population_id = "SAF",
                         old = "adsl_saf")
  expect_identical(q$ard$analyses$data, c("adsl_safety", "adsl_safety"))
  # a data made from it; used ones are not removed
  q <- set_analysis_data(q, "DM", "adsl_old", from = "adsl_safety", where = "AGE >= 65")
  expect_identical(.adata_pop(.adata_rows(q, "DM"), "adsl_old"), "SAF")
  expect_identical(.adata_dataset(.adata_rows(q, "DM"), "adsl_old"), "ADSL")
  expect_error(remove_analysis_data(q, "DM", "adsl_safety"), "is used")
  q <- remove_analysis_data(q, "DM", "adsl_old")
  expect_identical(.adata_rows(q, "DM")$data_id, "adsl_safety")
  expect_error(set_analysis_data(q, "DM", "adsl_safety", from = "ADSL"), "already")
  # the engine takes it
  expect_silent(suppressWarnings(.ard_spec(q$ard)))
})

test_that("the form's data choice: an analysis data first, written as `data`", {
  p <- name_analysis_data(adata_planner(), "DM", NA, "SAF", "adsl_saf")
  ad <- .adata_rows(p, "DM")
  r <- p$ard$analyses[2L, ]
  expect_identical(.an_data_value_row(r), "@adsl_saf")
  ch <- .an_data_choices(p$ard$datasets$dataset, p$ard$populations,
                         now = "@adsl_saf",
                         words = list(with = "%s x %s (%s)", alone = "%s (%s)",
                                      none = "(none)"),
                         adata = ad, first = "adsl_saf")
  expect_identical(unname(ch[1L]), "@adsl_saf")
  expect_match(names(ch)[1L], "adsl_saf", fixed = TRUE)
  expect_match(names(ch)[1L], "ADSL × SAF", fixed = TRUE)
  sp <- .an_data_split("@adsl_saf", ad)
  expect_identical(sp, list(dataset = "ADSL", pop = "SAF", data = "adsl_saf"))
  a <- .an_data_write(p$ard$analyses, 2L, .an_data_split("ADSL|SAF", ad))
  expect_true(is.na(a$data[2L]))
  expect_identical(a$population_id[2L], "SAF")
  a <- .an_data_write(a, 2L, sp)
  expect_identical(a$data[2L], "adsl_saf")
  expect_true(is.na(a$population_id[2L]))
})

test_that("the ARD tab shows a report's analysis data and makes one", {
  local_home()
  s <- new_study("AD", planner = adata_planner())
  saveRDS(cards::ADSL, file.path(s$path, "data", "adam", "adsl.rds"))
  shiny::testServer(server_for("AD"), {
    session$setInputs(nav = "make", step = "ard", target = "DM")
    h <- output$ard_adata$html
    # no named data yet: the analysis set's own data, to be named
    expect_match(h, "adsl_sub", fixed = TRUE)
    expect_match(h, "ard_adata_name", fixed = TRUE)
    session$setInputs(ard_adata_name = "|SAF")
    # chosen as the others: its mark, and its settings below
    expect_match(output$ard_adata$html, "aria-selected=\"true\"", fixed = TRUE)
    expect_match(output$adata_detail$html, "adata_id", fixed = TRUE)
    session$setInputs(adata_from = "ADSL", adata_pop = "SAF", adata_subj = "",
                      adata_add = NULL, adata_derive = "", adata_distinct = NULL,
                      adata_id = "adsl_saf")
    session$setInputs(adata_preview = 1)
    expect_match(output$adata_preview_out$html, "subjects", fixed = TRUE)
    rv <- session$userData$rv
    expect_identical(rv$p$ard$analyses$data, c("adsl_saf", "adsl_saf"))
    h <- output$ard_adata$html
    expect_match(h, "Read by BIGN, AGE", fixed = TRUE)
    expect_match(h, "254 subjects", fixed = TRUE)
  })
})

test_that("a suggested name is not the program's own; the choices come in groups", {
  p <- adata_planner()
  p <- set_ard_rows(p, "datasets", "", data.frame(
    dataset = c("ADSL", "ADVS"), path = c("a.rds", "b.rds")))
  # the program names ADVS x SAF advs_sub (tflspec#459): advs_saf is free;
  # the program's own names are never suggested
  expect_identical(.adata_suggest(p, "DM", "ADVS", "SAF"), "advs_saf")
  expect_true(all(c("advs_sub", "advs_sub2") %in% .adata_taken_names(p, "DM")))
  # (the visit is the label's, not the name's)
  expect_identical(.adata_suggest(p, "DM", "ADVS", "SAF", "AVISIT == \"Week 24\""), "advs_saf")
  q <- name_analysis_data(p, "DM", NA, "SAF", "adsl_saf")
  ad <- .adata_rows(q, "DM")
  w <- list(with = "%s x %s (%s)", alone = "%s (%s)", none = "(none)",
            groups = c("mine", "others", "rest"))
  ch <- .an_data_choices(q$ard$datasets$dataset, q$ard$populations, now = "@adsl_saf",
                         words = w, adata = ad, first = "adsl_saf")
  expect_identical(names(ch), c("mine", "rest"))
  expect_identical(unname(ch$mine), "@adsl_saf")
  expect_false("|" %in% ch$rest)
  # counts: one row a subject is said
  cw <- list(records = "%d records, %d subjects", one_row = "%d subjects, one row")
  expect_identical(.adata_count_words(data.frame(USUBJID = c("a", "b")), cw), "2 subjects, one row")
  expect_identical(.adata_count_words(data.frame(USUBJID = c("a", "a")), cw), "2 records, 1 subjects")
  # the preview: the columns the data names first
  d <- data.frame(STUDYID = 1, AVAL = 2, USUBJID = "a", AVISIT = "W", TRT01A = "A")
  expect_identical(.adata_preview_cols(d, list(add = "TRT01A", where = "AVISIT == \"W\"")),
                   c("USUBJID", "TRT01A", "AVISIT", "STUDYID", "AVAL"))
})

test_that("1-1: a data kept to the subjects of another", {
  p <- adata_planner()
  p <- set_ard_rows(p, "datasets", "", data.frame(
    dataset = c("ADSL", "ADAE"), path = c("data/adam/adsl.rds", "data/adam/adae.rds")))
  p <- set_analysis_data(p, "DM", "adsl_old", from = "ADSL", population_id = "SAF",
                         where = "AGE >= 65")
  p <- set_analysis_data(p, "DM", "adae_old", from = "ADAE", subjects_in = "adsl_old",
                         where = "TRTEMFL == \"Y\"", add = "TRT01A", keep = "TRT01A | AEDECOD")
  ad <- .adata_rows(p, "DM")
  expect_identical(.adata_pop(ad, "adae_old"), "SAF")
  expect_identical(.adata_subjects_of(ad, "adae_old"), "adsl_old")
  # the subjects data is used by the data kept to it: not deleted
  expect_error(remove_analysis_data(p, "DM", "adsl_old"), "is used")
  # a new name is followed by the data that keep its subjects
  q <- set_analysis_data(p, "DM", "adsl_65", from = "ADSL", population_id = "SAF",
                         where = "AGE >= 65", old = "adsl_old")
  expect_identical(.adata_rows(q, "DM")$subjects_in[2L], "adsl_65")
  expect_silent(suppressWarnings(.ard_spec(q$ard)))
})

test_that("a data row's columns the form has no field for stay; a joined data's new name is followed", {
  skip_if_not("join" %in% names(tflspec::tfl_ard_spec_template()$analysis_data))
  p <- adata_planner()
  p <- set_analysis_data(p, "DM", "base_age", from = "ADSL", population_id = "SAF")
  p <- set_analysis_data(p, "DM", "adsl_old", from = "ADSL", population_id = "SAF", where = "AGE >= 65")
  k <- match("adsl_old", p$ard$analysis_data$data_id)
  d <- ard_rows(p, "analysis_data", "")
  d$join[k] <- "join(base_age, AGE0 = AGE)"
  d$levels[k] <- "SEX = c(\"M\", \"F\")"
  d$then[k] <- "head(10)"
  p <- set_ard_rows(p, "analysis_data", "", d)
  # the form's save: another condition
  q <- set_analysis_data(p, "DM", "adsl_old", from = "ADSL", population_id = "SAF", where = "AGE >= 75",
                         old = "adsl_old")
  ad <- .adata_rows(q, "DM")
  r <- ad[ad$data_id == "adsl_old", ]
  expect_identical(c(r$where, r$join, r$levels, r$then),
                   c("AGE >= 75", "join(base_age, AGE0 = AGE)", "SEX = c(\"M\", \"F\")", "head(10)"))
  # the joined data is used: not deleted, and its new name is followed
  expect_error(remove_analysis_data(q, "DM", "base_age"), "is used")
  q <- set_analysis_data(q, "DM", "age_base", from = "ADSL", population_id = "SAF", old = "base_age")
  ad <- .adata_rows(q, "DM")
  expect_identical(ad$join[ad$data_id == "adsl_old"], "join(age_base, AGE0 = AGE)")
  # R that makes the whole data: none of them
  q <- set_analysis_data(q, "DM", "adsl_old", from = "ADSL", code = "adsl[adsl$AGE > 70, ]", old = "adsl_old")
  ad <- .adata_rows(q, "DM")
  expect_true(all(is.na(ad[ad$data_id == "adsl_old", c("join", "levels", "then")])))
})

test_that("a data of one row a subject made later: the others are kept to it, above them", {
  p <- adata_planner()
  p <- set_ard_rows(p, "datasets", "", data.frame(
    dataset = c("ADSL", "ADAE", "ADLB"), path = c("a.rds", "b.rds", "c.rds")))
  p <- set_analysis_data(p, "DM", "adae_teae", from = "ADAE", where = "TRTEMFL == \"Y\"")
  p <- set_analysis_data(p, "DM", "adlb_alt", from = "ADLB", population_id = "SAF")
  p <- set_analysis_data(p, "DM", "adae_ser", from = "adae_teae", where = "AESER == \"Y\"")
  p <- set_analysis_data(p, "DM", "adsl_saf", from = "ADSL", where = "SAFFL == \"Y\"")
  expect_identical(.adata_subject_level(p, "DM"), "adsl_saf")
  q <- .adata_keep_to(p, "DM", "adsl_saf", c("adae_teae", "adlb_alt", "adae_ser"))
  # adlb_alt has its analysis set; adae_ser follows adae_teae (made from it)
  expect_identical(attr(q, "kept"), "adae_teae")
  ad <- .adata_rows(q, "DM")
  expect_identical(ad$data_id, c("adsl_saf", "adae_teae", "adlb_alt", "adae_ser"))
  expect_identical(ad$subjects_in[2L], "adsl_saf")
  expect_identical(.adata_subjects_of(ad, "adae_ser"), "adsl_saf")
  expect_silent(suppressWarnings(.ard_spec(q$ard)))
  expect_identical(.adata_subject_key(q), "USUBJID")
})

test_that("1-1: one list, a new analysis data, kept to another's subjects", {
  local_home()
  p <- adata_planner()
  p <- set_ard_rows(p, "analyses", "DM", ard_rows(p, "analyses", "DM")[0L, ])
  s <- new_study("AN", planner = p)
  saveRDS(cards::ADSL, file.path(s$path, "data", "adam", "adsl.rds"))
  shiny::testServer(server_for("AN"), {
    session$setInputs(nav = "make", step = "ard", target = "DM")
    h <- output$ard_adata$html
    expect_match(h, "ard_adata_new", fixed = TRUE)
    expect_match(h, "None yet", fixed = TRUE)
    # a new analysis data: the name first; an analysis set's condition put in
    session$setInputs(ard_adata_new = 1)
    f <- output$adata_detail$html
    # the name first (the program assigns to it), then what it is made
    # from and its analysis set
    expect_lt(regexpr("adata_id", f), regexpr("adata_from", f))
    expect_lt(regexpr("adata_from", f), regexpr("adata_pop", f))
    expect_match(f, "adata_cond", fixed = TRUE)
    # the words: a filter; the condition as R, the whole data as R
    expect_match(f, "Filter (a condition)", fixed = TRUE)
    expect_match(f, "Write this analysis data whole as R (code)", fixed = TRUE)
    expect_false(grepl("Rows kept", f, fixed = TRUE))
    # columns added from the subjects' data: not while it is made from the
    # analysis set's own data (ADSL), and said what they do
    expect_match(f, "indexOf(input.adata_from) &lt; 0", fixed = TRUE)
    expect_match(f, "[&quot;ADSL&quot;]", fixed = TRUE)
    expect_match(f, "Nothing chosen: nothing added", fixed = TRUE)
    session$setInputs(adata_from = "ADSL", adata_add = NULL,
                      adata_derive = "", adata_keep = NULL, adata_distinct = NULL)
    # the condition (as the builder gives it): the name after it
    cond <- session$userData$adata_cond
    cond$value("SAFFL == \"Y\"")
    cond$key(shiny::isolate(cond$key()) + 1L)
    session$flushReact()
    session$setInputs(adata_id = "adsl_saf")
    rv <- session$userData$rv
    ad <- .adata_rows(rv$p, "DM")
    expect_identical(ad$data_id, "adsl_saf")
    # the analysis set's condition as it is: its population_id
    expect_identical(ad$population_id, "SAF")
    expect_true(is.na(ad$where))
    # another kept to its subjects
    session$setInputs(ard_adata_new = 2)
    session$setInputs(adata_id = "adsl_old", adata_from = "ADSL",
                      adata_subj_on = TRUE, adata_add = NULL,
                      adata_derive = "", adata_keep = NULL, adata_distinct = NULL)
    ad <- .adata_rows(rv$p, "DM")
    expect_identical(ad$subjects_in[ad$data_id == "adsl_old"], "adsl_saf")
    # made, it is the one marked, and the buttons name it
    h <- output$ard_adata$html
    expect_match(h, "Copy adsl_old", fixed = TRUE)
    expect_match(h, "aria-selected=\"true\"", fixed = TRUE)
    # a first analysis is added at once (no question about subjects)
    session$setInputs(ard_an_new = 1)
    a <- rv$p$ard$analyses
    expect_identical(sum(a$output_id == "DM"), 1L)
  })
})

test_that("1-1's sheet: the report's rows replaced as a whole; a `from` the form has no choice for is kept", {
  # a report's rows replaced as a whole, in their place in the sheet
  ad <- data.frame(output_id = c("A", "B", "B", "C"), data_id = c("a", "b", "c", "d"), from = "ADSL")
  p <- Reduce(add_output, c("A", "B", "C", "D"), new_planner())
  p <- set_ard_rows(p, "datasets", "", data.frame(dataset = c("ADSL", "ADAE", "ADLB")))
  p <- set_ard_rows(p, "analysis_data", "", ad)
  d <- data.frame(data_id = c("b", "x"), from = c("ADAE", "ADLB"))
  out <- .adata_rows(.adata_set_rows(p, "B", d))
  expect_identical(out$data_id, c("a", "b", "x", "d"))
  expect_identical(out$output_id, c("A", "B", "B", "C"))
  expect_identical(out$from, c("ADSL", "ADAE", "ADLB", "ADSL"))
  # a report with none yet: at the end
  out2 <- .adata_rows(.adata_set_rows(p, "D", d[1L, ]))
  expect_identical(out2$output_id, c("A", "B", "B", "C", "D"))
  local_home()
  p <- adata_planner()
  p <- set_analysis_data(p, "DM", "adsl_saf", from = "ADSL", where = "SAFFL == \"Y\"")
  a <- ard_rows(p, "analyses", "")
  a$data <- "adsl_saf"
  a$population_id <- NA
  p <- set_ard_rows(p, "analyses", "", a)
  # written in the sheet by hand: a dataset the catalog does not have
  d <- ard_rows(p, "analysis_data", "")
  d$from <- "ADSL2"
  p <- set_ard_rows(p, "analysis_data", "", d)
  s <- new_study("SH", planner = p)
  saveRDS(cards::ADSL, file.path(s$path, "data", "adam", "adsl.rds"))
  shiny::testServer(server_for("SH"), {
    session$setInputs(nav = "make", step = "data", target = "DM")
    expect_false(is.null(output$hot_adata_report))
    session$setInputs(ard_adata_pick = "adsl_saf")
    f <- output$adata_detail$html
    expect_match(f, "ADSL2 (as written in the sheet", fixed = TRUE)
    expect_match(f, "<option value=\"ADSL2\" selected>", fixed = TRUE)
    # the analysis data's rows and preview are the first step's own pane
    # (adata_right); the ARD step's right pane stays 1-2's
    expect_match(as.character(app_ui()), "hot_adata_report", fixed = TRUE)
    expect_match(output$ard_spec_pane$html, "hot_ard_analyses", fixed = TRUE)
    # (a second click on it closes it: the form has no Close of its own)
    session$setInputs(ard_adata_pick = "none")
    session$setInputs(ard_adata_pick = "adsl_saf")
    expect_false(grepl("adata_id", paste(output$adata_detail$html, collapse = ""), fixed = TRUE))
    expect_match(output$ard_spec_pane$html, "hot_ard_analyses", fixed = TRUE)
    expect_match(output$ard_result_pane$html, "ard_table", fixed = TRUE)
  })
})

test_that("a data written as R: the code the program has as a start; saved, the fields left blank", {
  p <- adata_planner()
  p <- set_ard_rows(p, "datasets", "", data.frame(
    dataset = c("ADSL", "ADAE"), path = c("data/adam/adsl.rds", "data/adam/adae.rds")))
  p <- set_analysis_data(p, "DM", "adsl_saf", from = "ADSL", where = "SAFFL == \"Y\"")
  p <- set_analysis_data(p, "DM", "adae_teae", from = "ADAE", subjects_in = "adsl_saf",
                         where = "TRTEMFL == \"Y\"")
  v <- .adata_code_start(p, "DM", "adae_teae")
  # (tflspec's pipe: the subjects by inner_join() on the id, one row per subject
  # asserted, the condition after it)
  expect_match(v, paste0("^adae_teae <- adae \\|>\n  inner_join\\(\n    select\\(adsl_saf, USUBJID\\),\n",
                         "    by = \"USUBJID\",\n    relationship = \"many-to-one\"\n  \\) \\|>\n",
                         "  filter\\(TRTEMFL == \"Y\"\\)\nadae_teae$"))
  q <- set_analysis_data(p, "DM", "adae_teae", from = "ADAE", code = v, old = "adae_teae")
  ad <- .adata_rows(q, "DM")
  expect_identical(ad$code[2L], v)
  expect_silent(suppressWarnings(.ard_spec(q$ard)))
  local_home()
  s <- new_study("CO", planner = p)
  saveRDS(cards::ADSL, file.path(s$path, "data", "adam", "adsl.rds"))
  saveRDS(cards::ADAE, file.path(s$path, "data", "adam", "adae.rds"))
  shiny::testServer(server_for("CO"), {
    session$setInputs(nav = "make", step = "ard", target = "DM")
    session$setInputs(ard_adata_pick = "adae_teae")
    expect_match(output$adata_detail$html, "adata_code", fixed = TRUE)
    session$setInputs(adata_id = "adae_teae", adata_from = "ADAE", adata_add = NULL,
                      adata_derive = "", adata_keep = NULL, adata_distinct = NULL,
                      adata_code = "dplyr::filter(adae, AESER == \"Y\")")
    rv <- session$userData$rv
    ad <- .adata_rows(rv$p, "DM")
    r <- ad[ad$data_id == "adae_teae", ]
    expect_identical(r$code, "dplyr::filter(adae, AESER == \"Y\")")
    # written as R: the fields that make a data are not used
    expect_true(is.na(r$subjects_in))
    expect_true(is.na(r$where))
    # made by it
    d <- .adata_make(rv$p, s$path, "DM", "adae_teae")
    expect_true(all(d$AESER == "Y"))
  })
})

test_that("the counts of a report's analysis data: one run makes them all, and none when it is opened again", {
  local_home()
  p <- adata_planner()
  p <- set_analysis_data(p, "DM", "adsl_old", from = "ADSL", population_id = "SAF", where = "AGE >= 65")
  p <- set_analysis_data(p, "DM", "adsl_men", from = "adsl_old", where = "SEX == \"M\"")
  p <- add_output(p, "D2")
  s <- new_study("CT", planner = p)
  saveRDS(cards::ADSL, file.path(s$path, "data", "adam", "adsl.rds"))
  ids <- c("adsl_old", "adsl_men")
  all <- .adata_make_all(s$planner, s$path, "DM", ids)
  expect_identical(all, stats::setNames(lapply(ids, .adata_make, x = s$planner, path = s$path, output_id = "DM"), ids))
  expect_gt(nrow(all$adsl_men), 0L)
  # one that cannot be made does not take the others with it
  bad <- set_analysis_data(s$planner, "DM", "adsl_bad", from = "ADSL", where = "NOVAR == 1")
  got <- .adata_make_all(bad, s$path, "DM", c(ids, "adsl_bad"))
  expect_identical(got[ids], all)
  expect_match(attr(got$adsl_bad, "error"), "NOVAR")
  runs <- character()
  real <- .adata_run
  local_mocked_bindings(.adata_run = function(x, path, output_id, ids) {
    runs <<- c(runs, output_id)
    real(x, path, output_id, ids)
  })
  shiny::testServer(server_for("CT"), {
    session$setInputs(nav = "make", step = "ard", target = "DM")
    expect_match(output$ard_adata$html, "records|subjects")
    for (id in c("D2", "DM", "D2", "DM")) open_report(session, id)
    expect_match(output$ard_adata$html, "records|subjects")
  })
  expect_lte(sum(runs == "DM"), 1L)
})

test_that("1-2: an analysis written as code (custom) from what its fields make", {
  local_home()
  p <- adata_planner()
  s <- new_study("AC", planner = p)
  saveRDS(cards::ADSL, file.path(s$path, "data", "adam", "adsl.rds"))
  shiny::testServer(server_for("AC"), {
    session$setInputs(nav = "make", step = "ard", target = "DM")
    session$setInputs(ard_ol_pick = "AGE")
    expect_match(output$ard_stat_ui$html, "ard_an_as_code", fixed = TRUE)
    session$setInputs(ard_an_as_code = 1)
    session$setInputs(ard_an_as_code_ok = 1)
    rv <- session$userData$rv
    a <- rv$p$ard$analyses
    r <- a[a$analysis_id == "AGE", ]
    expect_identical(r$method, "custom")
    expect_match(r$code, "cards::ard_summary(data", fixed = TRUE)
    # the definition takes it, and the form shows its code now
    expect_silent(suppressWarnings(.ard_spec(rv$p$ard)))
    session$setInputs(ard_ol_pick = "AGE")
    # (a second click closes the form: nothing, now -- no empty frame)
    expect_false(isTRUE(grepl("ard_an_as_code\"", output$ard_stat_ui$html, fixed = TRUE)))
  })
})

test_that("step 1 says the report's analyses and the study's; the Data tab explains its sheets", {
  local_home()
  p <- adata_planner()
  p <- add_output(p, "OTHER")
  p <- set_ard_rows(p, "analyses", "OTHER", transform(ard_rows(p, "analyses", "DM")[1L, ], output_id = "OTHER"))
  s <- new_study("RV", planner = p)
  saveRDS(cards::ADSL, file.path(s$path, "data", "adam", "adsl.rds"))
  shiny::testServer(server_for("RV"), {
    session$setInputs(nav = "make", step = "ard", target = "DM")
    expect_match(output$ard_check$html, "This report's analyses: 2 (the study's: 3)", fixed = TRUE)
    expect_match(output$ard_2_2_head$html, "Analyses", fixed = TRUE)
    for (sh in c("datasets", "populations")) {
      expect_false(is.null(output[[paste0("help_ard_", sh)]]))
    }
    # the analysis data are each report's (1-1): the Data tab has no grid of them
    expect_error(output$hot_ard_analysis_data)
  })
})

test_that("a data's name from what it is made from and its condition", {
  po <- data.frame(population_id = c("SAF", "ITT"), where = c("SAFFL == \"Y\"", "ITTFL == \"Y\""))
  expect_identical(.adata_name_from("ADSL", "SAFFL == \"Y\"", po), "adsl_saf")
  expect_identical(.adata_name_from("ADSL", "EFFFL %in% \"Y\""), "adsl_eff")
  expect_identical(.adata_name_from("ADAE", "TRTEMFL == \"Y\""), "adae_trtem")
  expect_true(is.na(.adata_name_from("ADSL", "AGE >= 65", po)))
  expect_true(is.na(.adata_name_from("ADSL", NA, po)))
})

test_that("the names tflplanner gives: <dataset>_<population>[_<PARAMCD>], one rule", {
  expect_identical(.adata_default_name("ADTTE", "SAF", 'PARAMCD == "TTDE"'), "adtte_saf_ttde")
  # only the parameter of a condition is in the name (the visit is the label's)
  expect_identical(.adata_default_name("ADVS", "SAF", 'PARAMCD == "SYSBP" & AVISIT == "Week 24"'),
                   "advs_saf_sysbp")
  expect_identical(.adata_default_name("ADVS", "SAF", 'AVISIT == "Week 24"'), "advs_saf")
  expect_identical(.adata_default_name("ADSL"), "adsl")
  expect_identical(.adata_name_from("ADTTE", 'PARAMCD %in% "OS"', pop = "FAS"), "adtte_fas_os")
  p <- adata_planner()
  expect_identical(.adata_suggest(p, "DM", "ADVS", "SAF", 'PARAMCD == "SYSBP"'), "advs_saf_sysbp")
  # (a condition's other value is not taken for the name any more)
  expect_identical(.adata_suggest(p, "DM", "ADAE", NA, 'AESER == "Y"'), "adae")
})

test_that("1-1's analysis set: the Population field, the study's sets only; the data's flags told (codex review 9)", {
  expect_identical(.population_id_for("PPROTFL"), "PPS")
  # (tflspec's table of population flags: the AI setup's ids too)
  expect_identical(.population_id_for("ENRLFL"), "ENRL")
  expect_identical(.population_id_for("PPSFL", "PPS"), "PPS2")
  expect_identical(.population_id_for("SAFFL", "SAF"), "SAF2")
  expect_identical(.adata_name_from("ADAE", NA, pop = "SAF"), "adae_saf")
  local_home()
  p <- adata_planner()
  s <- new_study("PO", planner = p)
  d <- cards::ADSL
  d$PPROTFL <- ifelse(d$SAFFL == "Y", "Y", "N")
  saveRDS(d, file.path(s$path, "data", "adam", "adsl.rds"))
  shiny::testServer(server_for("PO"), {
    session$setInputs(nav = "make", step = "ard", target = "DM")
    session$setInputs(ard_adata_new = 1)
    f <- output$adata_detail$html
    # a new data: the study's first analysis set, in the Population field
    # only -- the filter field does not repeat its condition
    expect_match(f, "<option value=\"pop:SAF\" selected>", fixed = TRUE)
    cond <- session$userData$adata_cond
    expect_true(is.na(shiny::isolate(cond$value())))
    # the data's flags that are no analysis set: not offered, told (a flag
    # that is an analysis set is registered as a study population first)
    expect_false(grepl("value=\"flag:", f, fixed = TRUE))
    session$setInputs(adata_from = "ADSL")
    note <- output$adata_flag_note$html
    expect_match(note, "PPROTFL", fixed = TRUE)
    expect_match(note, "spec/data.yml populations", fixed = TRUE)
    expect_false(grepl("SAFFL", note, fixed = TRUE))
    # a condition on such a flag: the filter's, as any condition
    session$setInputs(adata_pop = ".none")
    cond$value('PPROTFL == "Y"')
    cond$key(shiny::isolate(cond$key()) + 1L)
    # saved: the condition, no population_id
    session$setInputs(adata_id = "adsl_pp", adata_subj = "", adata_add = NULL,
                      adata_derive = "", adata_keep = NULL, adata_distinct = NULL, adata_code = "")
    session$flushReact()
    ad <- .adata_rows(session$userData$rv$p, "DM")
    r <- ad[ad$data_id == "adsl_pp", ]
    expect_identical(r$where, 'PPROTFL == "Y"')
    expect_true(is.na(r$population_id))
    # an analysis set's row as it is, and another: population_id, and where
    # the other; the same data again is said to be there already
    session$setInputs(ard_adata_new = 2)
    session$setInputs(adata_from = "ADSL", adata_pop = "pop:SAF")
    cond$value('SAFFL == "Y" & AGE >= 65')
    cond$key(shiny::isolate(cond$key()) + 1L)
    session$setInputs(adata_id = "adsl_65", adata_subj = "", adata_add = NULL,
                      adata_derive = "", adata_keep = NULL, adata_distinct = NULL, adata_code = "")
    session$flushReact()
    r <- .adata_rows(session$userData$rv$p, "DM")
    r <- r[r$data_id == "adsl_65", ]
    expect_identical(r$population_id, "SAF")
    expect_identical(r$where, "AGE >= 65")
    session$setInputs(ard_adata_new = 3)
    session$setInputs(adata_from = "ADSL", adata_pop = "pop:SAF")
    cond$value('SAFFL == "Y" & AGE >= 65')
    cond$key(shiny::isolate(cond$key()) + 1L)
    session$setInputs(adata_id = "adsl_65_1", adata_add = NULL, adata_derive = "",
                      adata_keep = NULL, adata_distinct = NULL, adata_code = "")
    session$flushReact()
    expect_match(output$adata_same$html, "adsl_65, already there", fixed = TRUE)
    # no analysis set, and the flag's other value: a condition like the
    # others, no population_id
    session$setInputs(adata_pop = ".none")
    cond$value('SAFFL != "Y"')
    cond$key(shiny::isolate(cond$key()) + 1L)
    session$setInputs(adata_id = "adsl_notsaf")
    session$flushReact()
    r <- .adata_rows(session$userData$rv$p, "DM")
    r <- r[r$data_id == "adsl_notsaf", ]
    expect_match(r$where, "SAFFL", fixed = TRUE)
    expect_true(is.na(r$population_id))
  })
})

test_that("an analysis set's condition taken out of a condition, and put in", {
  po <- data.frame(population_id = c("SAF", "ITT"), where = c('SAFFL == "Y"', 'ITTFL == "Y"'))
  expect_identical(.cond_take_pop('SAFFL == "Y"', po, "SAF"), list(pop = "SAF", where = NA_character_))
  expect_identical(.cond_take_pop('SAFFL == "Y" & AGE >= 65', po, "SAF"),
                   list(pop = "SAF", where = "AGE >= 65"))
  # changed, or not first: a condition as it is
  expect_identical(.cond_take_pop('SAFFL == "N"', po, "SAF"), list(pop = NA_character_, where = 'SAFFL == "N"'))
  expect_identical(.cond_take_pop('AGE >= 65 & SAFFL == "Y"', po, "SAF")$pop, NA_character_)
  expect_identical(.cond_take_pop('SAFFL == "Y"', po, NA)$pop, NA_character_)
  expect_identical(.cond_take_pop("not R (", po, "SAF")$where, "not R (")
  expect_identical(.cond_put_pop("AGE >= 65", 'SAFFL == "Y"'), 'SAFFL == "Y" & AGE >= 65')
  expect_identical(.cond_put_pop(NA, 'SAFFL == "Y"'), 'SAFFL == "Y"')
  expect_true(is.na(.cond_put_pop("not R (", 'SAFFL == "Y"')))
  expect_true(is.na(.cond_put_pop("AGE >= 65", NA)))
  # the filter field without the set's rows, and the whole condition again
  expect_true(.cond_leads('SAFFL == "Y" & AGE >= 65', 'SAFFL == "Y"'))
  expect_false(.cond_leads('AGE >= 65 & SAFFL == "Y"', 'SAFFL == "Y"'))
  expect_false(.cond_leads(NA, 'SAFFL == "Y"'))
  expect_identical(.cond_drop_lead('SAFFL == "Y" & AGE >= 65', 'SAFFL == "Y"'), "AGE >= 65")
  expect_true(is.na(.cond_drop_lead('SAFFL == "Y"', 'SAFFL == "Y"')))
  expect_identical(.cond_drop_lead("AGE >= 65", 'SAFFL == "Y"'), "AGE >= 65")
  expect_identical(.cond_with_pop("AGE >= 65", 'SAFFL == "Y"'), 'SAFFL == "Y" & AGE >= 65')
  expect_identical(.cond_with_pop(NA, 'SAFFL == "Y"'), 'SAFFL == "Y"')
  # (the set's row written in the filter too: not twice)
  expect_identical(.cond_with_pop('SAFFL == "Y" & AGE >= 65', 'SAFFL == "Y"'), 'SAFFL == "Y" & AGE >= 65')
  expect_identical(.cond_with_pop("AGE >= 65", NA), "AGE >= 65")
  expect_identical(.cond_with_pop("not R (", 'SAFFL == "Y"'), 'SAFFL == "Y" & (not R ()')
  ad <- data.frame(data_id = c("adsl_saf", "adsl_x"), from = "ADSL", population_id = c("SAF", "SAF"),
                   subjects_in = NA, where = c(NA, "AGE>=65"), add = c(NA, "TRT01A"))
  expect_identical(.adata_same_as(ad, "ADSL", "SAF", NA, NA), "adsl_saf")
  expect_identical(.adata_same_as(ad, "ADSL", "SAF", NA, NA, but = "adsl_saf"), NA_character_)
  # one with more (add) is not the same
  expect_identical(.adata_same_as(ad, "ADSL", "SAF", NA, "AGE >= 65"), NA_character_)
  expect_identical(.adata_same_as(ad, "ADAE", "SAF", NA, NA), NA_character_)
})

test_that("1-1: a population_id the sheet has is the condition's first row", {
  local_home()
  p <- adata_planner()
  p <- set_analysis_data(p, "DM", "adsl_old", from = "ADSL", population_id = "SAF", where = "AGE >= 65")
  s <- new_study("PL", planner = p)
  saveRDS(cards::ADSL, file.path(s$path, "data", "adam", "adsl.rds"))
  shiny::testServer(server_for("PL"), {
    session$setInputs(nav = "make", step = "ard", target = "DM")
    session$setInputs(ard_adata_pick = "adsl_old")
    expect_false(grepl("Also kept to the population", output$adata_detail$html, fixed = TRUE))
    # (the set's condition is the Population field's: the filter has the rest)
    expect_identical(shiny::isolate(session$userData$adata_cond$value()), "AGE >= 65")
    session$setInputs(adata_id = "adsl_old", adata_from = "ADSL", adata_subj = "",
                      adata_add = NULL, adata_derive = "", adata_keep = NULL, adata_distinct = NULL,
                      adata_code = "")
    ad <- .adata_rows(session$userData$rv$p, "DM")
    expect_identical(ad$population_id[ad$data_id == "adsl_old"], "SAF")
    expect_identical(ad$where[ad$data_id == "adsl_old"], "AGE >= 65")
  })
})


test_that("1-1 lists only the analysis data the report's analyses read (every sample report)", {
  home <- local_home()
  s <- suppressMessages(sample_study_copy())
  p <- s$planner
  ad <- .adata_rows(p)$data_id
  tabs <- unique(p$ard$analyses$output_id)
  shiny::testServer(server_for(s$meta$study_id), {
    session$setInputs(nav = "make", step = "ard")
    for (id in tabs) {
      session$setInputs(target = id)
      h <- output$ard_adata$html
      # (a row's click names it: Shiny.setInputValue('ard_adata_pick', "<id>"))
      shown <- ad[vapply(ad, function(d)
        grepl(paste0("ard_adata_pick&#39;, &quot;", d, "&quot;"), h, fixed = TRUE), NA)]
      expect_setequal(shown, .adata_of_report(p, id))
    }
    # the demographics table reads the safety set only
    session$setInputs(target = "T-14-1-1")
    expect_identical(.adata_of_report(p, "T-14-1-1"), "adsl_saf")
  })
  # every table reads analysis data of its analysis set: the safety set,
  # the screen failures' (T-14-1-4), the enrolled subjects' (T-14-1-5 and
  # T-14-1-6, race), none for the study information (T-14-0-1)
  pops <- vapply(tabs, function(id) report_population(p, id), "")
  own <- c("T-14-0-1", "T-14-1-4", "T-14-1-5", "T-14-1-6")
  expect_identical(unname(pops[own]), c(NA_character_, "SCRF", "ENR", "ENR"))
  expect_true(all(pops[setdiff(tabs, own)] %in% "SAF"))
})

test_that("a dataset x population that a plain analysis data is too is not listed twice", {
  po <- data.frame(population_id = c("SAF", "ITT"), dataset = "ADSL",
                   where = c("SAFFL == \"Y\"", "ITTFL == \"Y\""), stringsAsFactors = FALSE)
  ad <- data.frame(data_id = "adsl_saf", from = "ADSL", population_id = "SAF",
                   subjects_in = NA_character_, where = NA_character_, add = NA_character_,
                   derive = NA_character_, keep = NA_character_, distinct = NA_character_,
                   code = NA_character_, stringsAsFactors = FALSE)
  words <- list(with = "%s x %s (%s)", alone = "%s, no population (%s)", none = "(none)",
                count = "%s: %s", added = "+ %s", per = "one row per %s",
                subj = "%s's subjects", named = "%s (%s)",
                groups = c("report", "study", "pairs"))
  ch <- .an_data_choices(c("ADSL", "ADAE"), po, now = "|", words = words, adata = ad, first = "adsl_saf")
  expect_true(any(c("|SAF", "ADSL|SAF") %in% ch$pairs))
  out <- .an_data_drop_same(ch, "|", ad, po, "pairs")
  expect_false(any(c("|SAF", "ADSL|SAF") %in% out$pairs))
  # the other set and the other dataset stay; so does the one an analysis reads now
  expect_true("|ITT" %in% out$pairs)
  expect_true("ADAE|SAF" %in% out$pairs)
  expect_true("|SAF" %in% .an_data_drop_same(ch, "|SAF", ad, po, "pairs")$pairs)
})

test_that("an analysis data form does not stay open on another report", {
  local_home()
  p <- add_output(adata_planner(), "AE")
  s <- new_study("AD2", planner = p)
  saveRDS(cards::ADSL, file.path(s$path, "data", "adam", "adsl.rds"))
  shiny::testServer(server_for("AD2"), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", step = "ard", target = "DM")
    session$setInputs(ard_adata_name = "|SAF")
    expect_match(output$adata_detail$html, "adata_id", fixed = TRUE)
    # another report is open: the form of the one before is gone, and its
    # fields (values left on the page) write nothing
    session$setInputs(target = "AE")
    expect_false(grepl("adata_id", paste(output$adata_detail$html, collapse = ""), fixed = TRUE))
    before <- rv$p$ard
    session$setInputs(adata_id = "adsl_saf", adata_from = "ADSL", adata_pop = "SAF")
    expect_identical(rv$p$ard, before)
    # (back on the first: a form of its own opens again)
    session$setInputs(target = "DM")
    session$setInputs(ard_adata_name = "|SAF")
    expect_match(output$adata_detail$html, "adata_id", fixed = TRUE)
  })
})

test_that("step 1 of the sample's T-14-1-1: the set once, the name first, its code shown", {
  home <- local_home()
  s <- suppressMessages(sample_study_copy())
  shiny::testServer(server_for(s$meta$study_id), {
    session$setInputs(nav = "make", step = "ard", target = "T-14-1-1")
    session$setInputs(ard_adata_pick = "adsl_saf")
    f <- output$adata_detail$html
    expect_lt(regexpr("adata_id", f), regexpr("adata_from", f))
    # the analysis set SAF in the Population field; the filter has no
    # SAFFL == "Y" of its own
    expect_match(f, "<option value=\"pop:SAF\" selected>", fixed = TRUE)
    expect_true(is.na(shiny::isolate(session$userData$adata_cond$value())))
    session$setInputs(adata_id = "adsl_saf", adata_from = "ADSL", adata_subj = "",
                      adata_add = NULL, adata_derive = "", adata_keep = NULL,
                      adata_distinct = NULL, adata_code = "")
    code <- output$adata_code_view
    expect_match(code, "adsl_saf <- ", fixed = TRUE)
    # the report's own id, not the placeholder the program is written with
    expect_match(code, "^report_id <- \"T-14-1-1\"")
    expect_no_match(code, ".try", fixed = TRUE)
    # saved as it was: the set, no condition
    ad <- .adata_rows(session$userData$rv$p, "T-14-1-1")
    expect_identical(ad$population_id[ad$data_id == "adsl_saf"], "SAF")
    expect_true(is.na(ad$where[ad$data_id == "adsl_saf"]))
  })
})

test_that("one Save: the data form applies its edits at once, Undo, and another report asks first", {
  local_home()
  p <- add_output(adata_planner(), "AE")
  p <- set_analysis_data(p, "DM", "adsl_old", from = "ADSL", population_id = "SAF", where = "AGE >= 65")
  s <- new_study("OS", planner = p)
  saveRDS(cards::ADSL, file.path(s$path, "data", "adam", "adsl.rds"))
  shiny::testServer(server_for("OS"), {
    rv <- session$userData$rv
    dirty <- session$userData$dirty
    session$setInputs(nav = "make", step = "ard", target = "DM")
    session$setInputs(ard_adata_pick = "adsl_old")
    f <- output$adata_detail$html
    # no Save or Close of its own: Undo only
    expect_false(grepl("adata_save", f, fixed = TRUE))
    expect_false(grepl("adata_close", f, fixed = TRUE))
    expect_match(f, "adata_revert", fixed = TRUE)
    # opened (the fields come back as drawn): nothing written
    session$setInputs(adata_id = "adsl_old", adata_from = "ADSL", adata_subj = "",
                      adata_add = NULL, adata_keep = NULL, adata_distinct = NULL,
                      adata_code = "")
    expect_false(shiny::isolate(dirty()))
    # an edit: in the study at once, unsaved
    session$setInputs(adata_keep = c("USUBJID", "AGE"))
    ad <- .adata_rows(rv$p, "DM")
    expect_identical(ad$keep[ad$data_id == "adsl_old"], "USUBJID | AGE")
    expect_true(shiny::isolate(dirty()))
    # a value that cannot be: said in the form, not applied
    session$setInputs(adata_id = "")
    expect_match(output$adata_problem$html, "alert", fixed = TRUE)
    expect_true("adsl_old" %in% .adata_rows(rv$p, "DM")$data_id)
    # Undo: as it was when opened
    session$setInputs(adata_revert = 1)
    expect_true(is.na(.adata_rows(rv$p, "DM")$keep[1L]))
    expect_false(shiny::isolate(dirty()))
    # another report with unsaved changes: asked; Cancel stays
    session$setInputs(adata_id = "adsl_old", adata_keep = "USUBJID")
    expect_true(shiny::isolate(dirty()))
    session$setInputs(target = "AE")
    expect_identical(shiny::isolate(session$userData$current()), "DM")
    # (the list marks the report still shown, not the one clicked, #1204)
    expect_identical(shiny::isolate(session$userData$current()), "DM")
    session$setInputs(switch_cancel = 1)
    session$setInputs(target = "DM")
    expect_identical(shiny::isolate(session$userData$current()), "DM")
    expect_true(shiny::isolate(dirty()))
    # Discard: every unsaved change goes, the other report opens
    session$setInputs(target = "AE")
    session$setInputs(switch_discard = 1)
    expect_identical(shiny::isolate(session$userData$current()), "AE")
    expect_identical(shiny::isolate(session$userData$current()), "AE")
    expect_false(shiny::isolate(dirty()))
    expect_true(is.na(.adata_rows(rv$p, "DM")$keep[1L]))
  })
})

test_that("one Save: the analysis form applies its edits at once and has Undo", {
  local_home()
  s <- new_study("OA", planner = adata_planner())
  saveRDS(cards::ADSL, file.path(s$path, "data", "adam", "adsl.rds"))
  shiny::testServer(server_for("OA"), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", step = "ard", target = "DM")
    session$setInputs(ard_ol_pick = "AGE")
    h <- output$ard_stat_ui$html
    expect_false(grepl("ard_stat_apply", h, fixed = TRUE))
    expect_match(h, "ard_an_revert", fixed = TRUE)
    n <- session$userData$st_env$n
    do.call(session$setInputs, stats::setNames(list("Age"), paste0("st", n, "_label")))
    a <- ard_rows(rv$p, "analyses", "DM")
    expect_identical(a$label[a$analysis_id == "AGE"], "Age")
    # the form is not drawn again for its own edit
    expect_identical(session$userData$st_env$n, n)
    # a subset that is not R: said, not applied
    do.call(session$setInputs, stats::setNames(list("AGE >="), paste0("st", n, "_where")))
    expect_match(output$ard_stat_problem$html, "not an R condition", fixed = TRUE)
    a <- ard_rows(rv$p, "analyses", "DM")
    expect_identical(a$where[a$analysis_id == "AGE"], "AGE >= 18")
    session$setInputs(ard_an_revert = 1)
    a <- ard_rows(rv$p, "analyses", "DM")
    expect_true(is.na(a$label[a$analysis_id == "AGE"]))
    expect_false(shiny::isolate(session$userData$dirty()))
  })
})

test_that("Undo in the analysis form takes back its own edit alone, whichever was made first", {
  local_home()
  suppressMessages(.create_sample01(run = FALSE))
  id <- "T-14-1-1"
  b <- "T-14-1-3"
  for (first in c("form", "elsewhere")) {
    shiny::testServer(server_for("SAMPLE-01"), {
      rv <- session$userData$rv
      dirty <- function() shiny::isolate(session$userData$dirty())
      session$setInputs(nav = "make", step = "ard", target = id)
      session$setInputs(ard_ol_pick = "CONT")
      label_of <- function() {
        a <- ard_rows(rv$p, "analyses", id)
        a$label[a$analysis_id == "CONT"]
      }
      mine <- function() {
        do.call(session$setInputs, stats::setNames(list("Mine"), paste0("st", session$userData$st_env$n, "_label")))
      }
      # (B: another report's data, not this form's)
      other <- function() {
        rv$p <- set_analysis_data(rv$p, b, "adsl_b", from = "ADSL")
        session$flushReact()
      }
      was <- label_of()
      expect_false(dirty(), label = first)
      if (first == "form") mine() else other()
      if (first == "form") other() else mine()
      expect_identical(label_of(), "Mine", label = first)
      session$setInputs(ard_an_revert = 1)
      expect_identical(label_of(), was, label = first)
      expect_true("adsl_b" %in% .adata_rows(rv$p, b)$data_id, label = first)
      # B is still unsaved; without it nothing is
      expect_true(dirty(), label = first)
      rv$p <- remove_analysis_data(rv$p, b, "adsl_b")
      session$flushReact()
      expect_false(dirty(), label = first)
    })
  }
})

test_that("one Save: behind the question about unsaved changes the page stays on its report, and Cancel keeps Undo", {
  local_home()
  s <- new_study("OC", planner = add_output(adata_planner(), "AE"))
  saveRDS(cards::ADSL, file.path(s$path, "data", "adam", "adsl.rds"))
  shiny::testServer(server_for("OC"), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", step = "ard", target = "DM")
    session$setInputs(ard_ol_pick = "AGE")
    n <- session$userData$st_env$n
    do.call(session$setInputs, stats::setNames(list("Age"), paste0("st", n, "_label")))
    expect_true(shiny::isolate(session$userData$dirty()))
    code <- output$ard_code
    expect_false(grepl("AE has no analyses", code, fixed = TRUE))
    # another report chosen: asked, and the page behind the question is
    # still DM's (its code, its analysis form)
    session$setInputs(target = "AE")
    expect_identical(shiny::isolate(session$userData$current()), "DM")
    expect_identical(output$ard_code, code)
    # Cancel: the form as it was, its Undo too
    session$setInputs(switch_cancel = 1)
    session$setInputs(target = "DM")
    expect_identical(session$userData$st_env$n, n)
    session$setInputs(ard_an_revert = 1)
    a <- ard_rows(rv$p, "analyses", "DM")
    expect_true(is.na(a$label[a$analysis_id == "AGE"]))
    expect_false(shiny::isolate(session$userData$dirty()))
  })
})

test_that("one Save: after a discard or a save, the analysis form's Undo goes back to the study as it is then", {
  local_home()
  s <- new_study("OD", planner = adata_planner())
  saveRDS(cards::ADSL, file.path(s$path, "data", "adam", "adsl.rds"))
  shiny::testServer(server_for("OD"), {
    rv <- session$userData$rv
    lab <- function() {
      a <- ard_rows(rv$p, "analyses", "DM")
      a$label[a$analysis_id == "AGE"]
    }
    set_in <- function(...) {
      v <- list(...)
      n <- session$userData$st_env$n
      do.call(session$setInputs, stats::setNames(v, paste0("st", n, "_", names(v))))
    }
    session$setInputs(nav = "make", step = "ard", target = "DM")
    session$setInputs(ard_ol_pick = "AGE")
    set_in(label = "Age")
    # opened again with the change unsaved, then discarded: Undo does not
    # bring the discarded value back
    session$setInputs(ard_ol_pick = "BIGN")
    session$setInputs(ard_ol_pick = "AGE")
    session$setInputs(discard = 1)
    session$setInputs(discard_ok = 1)
    expect_true(is.na(lab()))
    set_in(label = "Years")
    expect_identical(lab(), "Years")
    session$setInputs(ard_an_revert = 1)
    expect_true(is.na(lab()))
    # saved: Undo goes back to what was saved
    set_in(label = "Age")
    session$setInputs(save = 1)
    expect_false(shiny::isolate(session$userData$dirty()))
    set_in(label = "Years")
    expect_identical(lab(), "Years")
    session$setInputs(ard_an_revert = 1)
    expect_identical(lab(), "Age")
    # a format that is not one: said with the value typed, the field marked
    n <- session$userData$st_env$n
    set_in(pick = "mean", f_mean = "abc")
    h <- output$ard_stat_problem$html
    expect_match(h, "mean: the format \"abc\" is not one (e.g. xx.x)", fixed = TRUE)
    expect_match(h, sprintf("[id=\"st%d_f_mean\"]", n), fixed = TRUE)
    a <- ard_rows(rv$p, "analyses", "DM")
    expect_false(isTRUE(grepl("abc", a$formats[a$analysis_id == "AGE"], fixed = TRUE)))
  })
  k <- "%s: the format \"%s\" is not one (e.g. xx.x)"
  expect_identical(sprintf(tr(k, "ja"), "mean", "abc"),
                   "mean の書式 \"abc\" は使えません（例: xx.x）")
})

test_that("one Save: the data form keeps its Undo through a cancelled switch, starts it again after a discard, and says a bad name in the app's words", {
  local_home()
  p <- add_output(adata_planner(), "AE")
  p <- set_analysis_data(p, "DM", "adsl_old", from = "ADSL", population_id = "SAF", where = "AGE >= 65")
  s <- new_study("OE", planner = p)
  saveRDS(cards::ADSL, file.path(s$path, "data", "adam", "adsl.rds"))
  shiny::testServer(server_for("OE"), {
    rv <- session$userData$rv
    keep <- function() .adata_rows(rv$p, "DM")$keep[1L]
    session$setInputs(nav = "make", step = "ard", target = "DM")
    session$setInputs(ard_adata_pick = "adsl_old")
    # (the title: the name is the field right under it)
    expect_false(grepl("Analysis data adsl_old", output$adata_detail$html, fixed = TRUE))
    session$setInputs(adata_id = "adsl_old", adata_from = "ADSL", adata_subj = "",
                      adata_add = NULL, adata_keep = NULL, adata_distinct = NULL,
                      adata_code = "")
    session$setInputs(adata_keep = c("USUBJID", "AGE"))
    expect_identical(keep(), "USUBJID | AGE")
    # another report chosen: asked, the form stays open behind the question
    session$setInputs(target = "AE")
    expect_match(output$adata_detail$html, "adata_revert", fixed = TRUE)
    session$setInputs(switch_cancel = 1)
    session$setInputs(target = "DM")
    session$setInputs(adata_revert = 1)
    expect_true(is.na(keep()))
    # opened again with a change unsaved, then discarded: Undo goes back to
    # the study as saved, not to the discarded value
    session$setInputs(adata_keep = "USUBJID")
    expect_identical(keep(), "USUBJID")
    session$setInputs(ard_adata_pick = "adsl_old")
    session$setInputs(ard_adata_pick = "adsl_old")
    session$setInputs(discard = 1)
    session$setInputs(discard_ok = 1)
    expect_true(is.na(keep()))
    session$setInputs(adata_keep = "AGE")
    expect_identical(keep(), "AGE")
    session$setInputs(adata_revert = 1)
    expect_true(is.na(keep()))
    # a name the definition refuses: said in the app's words, not applied
    session$setInputs(adata_id = "Adsl old")
    expect_match(output$adata_problem$html, "starts with a lower-case letter", fixed = TRUE)
    expect_identical(.adata_rows(rv$p, "DM")$data_id, "adsl_old")
    session$setInputs(adata_id = "adsl")
    expect_match(output$adata_problem$html, "another object of the ARD program", fixed = TRUE)
    expect_identical(.adata_rows(rv$p, "DM")$data_id, "adsl_old")
  })
})

test_that("a data's name is checked by the definition's own rule, in words the app translates", {
  p <- set_analysis_data(adata_planner(), "DM", "adsl_old", from = "ADSL", population_id = "SAF")
  chk <- function(id, old = NULL) .adata_name_problem(p, "DM", id, old)
  expect_null(chk("adsl_saf.2"))
  expect_null(chk("adsl_old", old = "adsl_old"))
  expect_identical(chk(""), "Give the analysis data a name.")
  for (id in c("Adsl_saf", "adsl saf", "_x", "1x", "adsl-saf")) expect_match(chk(id), "lower-case letter", info = id)
  expect_match(chk("if"), "keeps for itself")
  for (id in c("adsl", "pop_saf", "data", "ard")) expect_match(chk(id), "another object", info = id)
  expect_match(chk("adsl_old"), "already")
  # the definition agrees: a name passed holds, one refused is refused
  holds <- function(id) !inherits(try(suppressWarnings(.ard_spec(
    set_analysis_data(p, "DM", id, from = "ADSL", population_id = "SAF")$ard)), silent = TRUE), "try-error")
  expect_true(holds("adsl_saf.2"))
  for (id in c("Adsl_saf", "if", "adsl", "pop_saf")) expect_false(holds(id), info = id)
  # each in Japanese
  ks <- c("Give the analysis data a name.",
          "%s: a name starts with a lower-case letter and holds only lower-case letters, digits, _ and .",
          "%s is a word R keeps for itself: give another name.",
          "%s is the name of another object of the ARD program (a dataset, pop_<population>, data, population, ard ...): give another name.",
          "%s: this report has an analysis data of that name already.")
  for (k in ks) expect_false(identical(tr(k, "ja"), k), info = k)
  expect_match(sprintf(tr(ks[2L], "ja"), "Adsl"), "英小文字で始め", fixed = TRUE)
})

test_that("the forms' labels name their SPEC column", {
  local_home()
  p <- set_analysis_data(adata_planner(), "DM", "adsl_old", from = "ADSL", population_id = "SAF")
  s <- new_study("OL", planner = p)
  saveRDS(cards::ADSL, file.path(s$path, "data", "adam", "adsl.rds"))
  shiny::testServer(server_for("OL"), {
    session$setInputs(nav = "make", step = "ard", target = "DM")
    session$setInputs(ard_ol_pick = "AGE")
    h <- output$ard_stat_ui$html
    for (x in c("(analysis_id)", "(label)", "(data)")) expect_match(h, x, fixed = TRUE)
    session$setInputs(ard_adata_pick = "adsl_old")
    expect_match(output$adata_detail$html, "(population_id)", fixed = TRUE)
  })
})
