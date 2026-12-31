# The report's code lists, one card at the top of its data step, for every
# kind of report (R/srv_codelists.R)

# what rhandsontable sends for one cell changed (test-codelist-inline.R's)
.cl_edit <- function(session, output, id, row, col, value) {
  w <- jsonlite::fromJSON(output[[id]], simplifyVector = FALSE)$x
  hdr <- unlist(w$colHeaders)
  j <- match(col, hdr)
  data <- w$data
  old <- data[[row]][[j]]
  data[[row]][[j]] <- value
  v <- list(list(
    data = data,
    changes = list(event = "afterChange",
                   changes = list(list(row - 1L, col, old, value))),
    params = list(planner_key = w$planner_key, rClass = "data.frame",
                  rColHeaders = as.list(hdr), rColClasses = w$rColClasses,
                  rDataDim = list(length(data), length(hdr)))))
  names(v) <- id
  do.call(session$setInputs, v)
}

# a study of a template report (T1), a listing (L1) and a code table (T2);
# T1's and T2's lists
card_study <- function(id) {
  p <- add_output(new_planner(), "T1", type = "table")
  p <- add_output(p, "L1", type = "listing")
  p <- add_output(p, "T2", type = "table")
  p$ard$datasets <- data.frame(dataset = "ADSL", path = "data/adam/adsl.rds")
  p$ard$populations <- data.frame(population_id = "SAF", dataset = "ADSL",
                                  where = "SAFFL == \"Y\"")
  for (sh in names(p$ard)) p$ard[[sh]] <- .normalize_ard_sheet(p$ard[[sh]], sh)
  p <- set_analysis_data(p, "T2", "adsl_saf", from = "ADSL", population_id = "SAF")
  p <- set_codelist(p, "T2", data.frame(variable = "SEX", value = "F", label = "Female"))
  p <- set_lf_rows(p, "listings", "L1", data.frame(type = "multiline", dataset = "ADSL"))
  s <- new_study(id, planner = p)
  dir.create(file.path(s$path, "data", "adam"), recursive = TRUE, showWarnings = FALSE)
  saveRDS(data.frame(USUBJID = c("1", "2", "3"), SEX = c("F", "M", "U"), RACE = c("WHITE", "ASIAN", "OTHER"),
                     SAFFL = c("Y", "Y", "N")),
          file.path(s$path, "data", "adam", "adsl.rds"))
  save_study(s)
  writeLines(c("id: T1", "kind: table", "template:", "  name: tflspec_v1/t_dm_baseline",
               "  by: TRT01A", "  categorical: RACE", "label: Fictional table", "data:", "- id: adsl_sub", "  from: ADSL",
               "  population: SAF", "codelists:", "  RACE:", "  - {value: WHITE, label: White}",
               "  COUNTRY:", "  - {value: JPN, label: Japan}"),
             file.path(s$path, "spec", "outputs", "T1.yml"))
  s <- reload_from_spec(s)
  s
}

spec_files <- function(path) {
  f <- list.files(file.path(path, "spec"), recursive = TRUE, full.names = TRUE)
  stats::setNames(unname(tools::md5sum(f)), substring(f, nchar(path) + 2L))
}

test_that("a template report's card: its file's lists, an edit in its file alone", {
  skip_on_cran()
  local_home()
  s <- card_study("CARD1")
  shiny::testServer(server_for("CARD1"), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", step = "data", target = "T1")
    h <- output$rep_cl$html
    expect_match(h, "WHITE \u2192 White", fixed = TRUE)
    # (a list of a column its data has not)
    expect_match(h, "JPN \u2192 Japan", fixed = TRUE)
    # the values of the rows its data step keeps (OTHER is not in SAF)
    expect_match(h, "would stop): ASIAN<", fixed = TRUE)
    # a list for another column of its data
    expect_match(h, "rep_cl_new", fixed = TRUE)
    expect_match(h, "value=\"SEX\"", fixed = TRUE)
    session$flushReact()
    expect_false(shiny::isolate(session$userData$dirty()))
    session$setInputs(rep_cl_pick = "RACE")
    expect_match(output$rep_cl_detail$html, "Code list of RACE", fixed = TRUE)
    expect_false(shiny::isolate(session$userData$dirty()))
    .cl_edit(session, output, "rep_cl_hot", 1L, "label", "Caucasian")
    expect_true(shiny::isolate(session$userData$dirty()))
    # (saved once first: what the hand-written fixture leaves to a save)
    st <- rv$study
    st$planner <- rv$p
    st <- save_study(st)
    was <- spec_files(st$path)
    .cl_edit(session, output, "rep_cl_hot", 1L, "label", "Caucasoid")
    st$planner <- rv$p
    save_study(st)
    now <- spec_files(st$path)
    expect_identical(names(now)[now != was[names(now)]], "spec/outputs/T1.yml")
    expect_match(paste(readLines(file.path(st$path, "spec", "outputs", "T1.yml")), collapse = "\n"),
                 "Caucasoid", fixed = TRUE)
  })
})

test_that("a listing and a code table: the card, no box where the data was made", {
  skip_on_cran()
  local_home()
  s <- card_study("CARD2")
  shiny::testServer(server_for("CARD2"), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", step = "data", target = "L1")
    expect_match(output$rep_cl$html, "No code list yet", fixed = TRUE)
    expect_false(grepl("_cl", output$lf_form$html, fixed = TRUE))
    session$setInputs(target = "T2")
    session$setInputs(ard_adata_pick = "adsl_saf")
    session$setInputs(adata_id = "adsl_saf", adata_from = "ADSL", adata_add = NULL, adata_keep = NULL)
    expect_match(output$rep_cl$html, "F \u2192 Female", fixed = TRUE)
    expect_match(output$rep_cl$html, "would stop): M<", fixed = TRUE)
    expect_false(grepl("_cl", output$adata_detail$html, fixed = TRUE))
    # a step of its own R: no data step of the definition, no card
    rv$p <- set_step_code(rv$p, "T2", "data", "data <- adsl")
    session$flushReact()
    expect_error(output$rep_cl)
  })
})

test_that("the page has the card once, above the data step's panels", {
  ui <- paste(as.character(app_ui("en")), collapse = "")
  expect_identical(length(gregexpr("id=\"rep_cl\"", ui, fixed = TRUE)[[1L]]), 1L)
  expect_lt(regexpr("id=\"rep_cl\"", ui, fixed = TRUE), regexpr("id=\"tpl_card_data\"", ui, fixed = TRUE))
})

test_that("a template report's rows: its datasets, and what each keeps", {
  rows <- list(
    list(id = "adsl_sub", from = "ADSL", population = "SAF"),
    list(id = "rec_sub", from = "ADAE", subjects_in = "adsl_sub", where = "AESER == \"Y\""),
    list(id = "rec_top", from = "rec_sub", where = "AESEV == \"SEVERE\""))
  d <- list(ADSL = data.frame(USUBJID = c("1", "2"), SAFFL = c("Y", "N")),
            ADAE = data.frame(USUBJID = c("1", "1", "2"), AESER = c("Y", "N", "Y"),
                              AESEV = c("SEVERE", "MILD", "MILD")))
  expect_identical(.tpl_row_datasets(rows), c("ADSL", "ADAE"))
  k <- .tpl_kept_data(rows, data.frame(population_id = "SAF", where = "SAFFL == \"Y\""),
                      function(x) d[[x]])
  expect_identical(k[[1L]]$USUBJID, "1")
  expect_identical(k[[2L]]$AESEV, "SEVERE")
  # (not the row another is made from: the program puts no list on it)
  expect_length(k, 2L)
  # the values of them all, once
  cl <- data.frame(variable = c("AESEV", "USUBJID"), value = c("MILD", "1"))
  expect_identical(.codelist_missing(cl, k), list(AESEV = "SEVERE"))
  # a column a row makes, or gives its own levels: not the dataset's values
  rows[[length(rows)]]$derive <- list(AESEV = "toupper(AESEV)")
  k <- .tpl_kept_data(rows, NULL, function(x) d[[x]])
  expect_false(any(vapply(k, function(x) "AESEV" %in% names(x), NA)))
})

test_that("the study's own list of a column the report reads holds, shown until the report writes its own (SR1546)", {
  skip_on_cran()
  local_home()
  s <- card_study("CARD2")
  writeLines(c("codelists:", "  SEX:", "    - {value: M, label: Study Male}", "    - {value: F, label: Study Female}"),
             file.path(s$path, "spec", "defaults.yml"))
  writeLines(c("id: T1", "kind: table", "template:", "  name: tflspec_v1/t_dm_baseline",
               "  by: TRT01A", "  categorical: SEX", "label: Fictional table", "data:", "- id: adsl_sub", "  from: ADSL",
               "  population: SAF"), file.path(s$path, "spec", "outputs", "T1.yml"))
  s <- reload_from_spec(s)
  held <- .codelist_held_lines(s$planner, "T1")
  skip_if(!"SEX" %in% names(held), "this report reads no SEX column here")
  expect_identical(held$SEX$text, "M → Study Male, F → Study Female")
  expect_identical(held$SEX$rows$value, c("M", "F"))
  shiny::testServer(server_for("CARD2"), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", step = "data", target = "T1")
    h <- output$rep_cl$html
    expect_match(h, "Study Male", fixed = TRUE)
    expect_match(h, "rep_cl_own", fixed = TRUE)
    # (writing it: the report's own list, the study's no longer held here)
    session$setInputs(rep_cl_own = "SEX")
    cl <- sheet_rows(shiny::isolate(rv$p), "codelists", "T1")
    expect_identical(cl$value[cl$variable == "SEX"], c("M", "F"))
    expect_identical(cl$label[cl$variable == "SEX"], c("Study Male", "Study Female"))
    # (and in the report's object, where the list lives: the sheet is its view)
    o <- .spec_output(shiny::isolate(rv$p), "T1")$codelists$SEX
    expect_identical(vapply(o, function(r) r$value, ""), c("M", "F"))
    expect_identical(vapply(o, function(r) r$label, ""), c("Study Male", "Study Female"))
    expect_length(.codelist_held_lines(shiny::isolate(rv$p), "T1"), 0L)
    expect_false(grepl("rep_cl_own", output$rep_cl$html, fixed = TRUE))
  })
})
