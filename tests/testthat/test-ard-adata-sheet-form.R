# 1-1's sheet edited while the form of one of its data is open below: the
# form follows its row (its next edit writes every field of it)

skip_on_cran()

# a cell of the report's sheet changed by hand, as its widget says it
asf_cell <- function(session, output, row, col, value) {
  w <- jsonlite::fromJSON(output$hot_adata_report, simplifyVector = FALSE)$x
  hdr <- unlist(w$colHeaders)
  data <- w$data
  at <- match(col, hdr)
  old <- data[[row]][[at]]
  data[[row]][[at]] <- value
  session$setInputs(hot_adata_report = list(
    data = data,
    changes = list(event = "afterChange", changes = list(list(row - 1L, col, old, value))),
    params = list(planner_key = w$planner_key, rClass = "data.frame",
                  rColHeaders = as.list(hdr), rColClasses = w$rColClasses,
                  rDataDim = list(length(data), length(hdr)))))
}
asf_study <- function() {
  p <- add_output(new_planner(), "DM")
  p$ard$datasets <- data.frame(dataset = "ADSL", path = "data/adam/adsl.rds")
  p$ard$populations <- data.frame(population_id = "SAF", dataset = "ADSL", where = "SAFFL == \"Y\"")
  for (s in names(p$ard)) p$ard[[s]] <- .normalize_ard_sheet(p$ard[[s]], s)
  p <- set_analysis_data(p, "DM", "adsl_old", from = "ADSL", where = "AGE >= 65")
  p <- set_analysis_data(p, "DM", "adsl_sex", from = "ADSL", where = "SEX == \"F\"")
  s <- new_study("SF", planner = p)
  saveRDS(cards::ADSL, file.path(s$path, "data", "adam", "adsl.rds"))
}
asf_row <- function(rv, id) {
  ad <- .adata_rows(rv$p, "DM")
  as.list(ad[match(id, ad$data_id), ])
}

test_that("a condition written in the sheet stays when the open form of its data is edited after it", {
  local_home()
  asf_study()
  shiny::testServer(server_for("SF"), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", step = "data", target = "DM")
    session$setInputs(ard_adata_pick = "adsl_sex")
    session$setInputs(adata_id = "adsl_sex", adata_from = "ADSL", adata_subj = "", adata_add = NULL,
                      adata_keep = NULL, adata_distinct = NULL, adata_code = "")
    asf_cell(session, output, 2L, "where", "SEX == \"M\"")
    expect_identical(asf_row(rv, "adsl_sex")$where, "SEX == \"M\"")
    # the form shows it, and its next edit writes it
    expect_identical(shiny::isolate(session$userData$adata_cond$value()), "SEX == \"M\"")
    session$setInputs(adata_keep = c("USUBJID", "SEX"))
    expect_identical(asf_row(rv, "adsl_sex")$keep, "USUBJID | SEX")
    expect_identical(asf_row(rv, "adsl_sex")$where, "SEX == \"M\"")
  })
})

test_that("the open form follows every column of its row, and its row's new name; not another data's row", {
  local_home()
  asf_study()
  shiny::testServer(server_for("SF"), {
    rv <- session$userData$rv
    session$setInputs(nav = "make", step = "data", target = "DM")
    session$setInputs(ard_adata_pick = "adsl_old")
    session$setInputs(adata_id = "adsl_old", adata_from = "ADSL", adata_subj = "", adata_add = NULL,
                      adata_keep = NULL, adata_distinct = NULL, adata_code = "")
    key <- shiny::isolate(session$userData$adata_cond$key())
    # another data's row: the form is left as it is
    asf_cell(session, output, 2L, "where", "SEX == \"M\"")
    expect_identical(shiny::isolate(session$userData$adata_cond$key()), key)
    asf_cell(session, output, 1L, "distinct", "USUBJID")
    expect_gt(shiny::isolate(session$userData$adata_cond$key()), key)
    expect_match(output$adata_detail$html, "<option value=\"USUBJID\" selected>", fixed = TRUE)
    # named another in the sheet: the form is that row's
    session$setInputs(adata_distinct = "USUBJID")
    asf_cell(session, output, 1L, "data_id", "adsl_new")
    expect_match(output$adata_detail$html, "value=\"adsl_new\"", fixed = TRUE)
    session$setInputs(adata_id = "adsl_new", adata_keep = "USUBJID")
    expect_identical(.adata_rows(rv$p, "DM")$data_id, c("adsl_new", "adsl_sex"))
    expect_identical(asf_row(rv, "adsl_new")$keep, "USUBJID")
    expect_identical(asf_row(rv, "adsl_new")$where, "AGE >= 65")
  })
})

test_that("an edit made just after a data's form was opened is written when the form is left at once; what the drawing says is not", {
  local_home()
  asf_study()
  shiny::testServer(server_for("SF"), {
    rv <- session$userData$rv
    # (the form not ready for the whole test: what it is for a moment)
    session$userData$form_settle <- 60
    says <- function(id, keep = NULL) {
      session$setInputs(adata_id = id, adata_from = "ADSL", adata_subj = "", adata_add = NULL,
                        adata_keep = keep, adata_distinct = NULL, adata_code = "")
    }
    session$setInputs(nav = "make", step = "data", target = "DM")
    before <- rv$p
    # opened, its fields back, edited, and another opened
    session$setInputs(ard_adata_pick = "adsl_sex")
    says("adsl_sex")
    session$setInputs(adata_keep = c("USUBJID", "SEX"))
    session$setInputs(ard_adata_pick = "adsl_old")
    expect_identical(asf_row(rv, "adsl_sex")$keep, "USUBJID | SEX")
    # another data opened while the fields still say the last one's: nothing written
    p <- rv$p
    session$setInputs(ard_adata_pick = "adsl_sex")
    expect_identical(rv$p$ard, p$ard)
    session$setInputs(ard_adata_pick = "adsl_old")
    expect_identical(rv$p$ard, p$ard)
    # edited, and another data opened
    says("adsl_old")
    session$setInputs(adata_distinct = "USUBJID")
    session$setInputs(ard_adata_pick = "adsl_sex")
    expect_identical(asf_row(rv, "adsl_old")$distinct, "USUBJID")
    expect_identical(asf_row(rv, "adsl_old")$where, "AGE >= 65")
    # edited, and the study saved
    says("adsl_sex", c("USUBJID", "SEX"))
    session$setInputs(adata_keep = "USUBJID")
    session$setInputs(save = 1L)
    expect_identical(asf_row(rv, "adsl_sex")$keep, "USUBJID")
  })
})
