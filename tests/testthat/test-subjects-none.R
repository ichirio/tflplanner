# Whose subjects an analysis data keeps (`subjects_in`): the form's box says
# what the program does -- a records data that says nothing keeps to the
# report's subjects data adsl_sub -- and unticked it writes `none`

skip_on_cran()

sn_rows <- function(subjects_in = NA, subj = "adsl_sub") {
  .normalize_ard_sheet(data.frame(
    output_id = "T-14-1-1", data_id = c(subj, "adae_sub"), from = c("ADSL", "ADAE"),
    population_id = c("SAF", NA), subjects_in = c(NA, subjects_in), where = c(NA, "AESER == \"Y\"")), "analysis_data")
}
# the study with those rows, and its program's lines of the records data
sn_planner <- function(p, ..., subj = "adsl_sub") {
  # (the report's analyses read its subjects data by its name)
  a <- p$ard$analyses
  a$data[a$output_id %in% "T-14-1-1" & a$data %in% "adsl_saf"] <- subj
  p <- set_ard_rows(p, "analyses", "", a)
  .adata_set_rows(p, "T-14-1-1", sn_rows(..., subj = subj))
}
sn_lines <- function(p, id = "adae_sub") {
  code <- .adata_body_code(p, "T-14-1-1", id)
  paste(code[startsWith(code, paste0(id, " <- "))], collapse = "\n")
}

test_that("whose subjects a row keeps is read as the program makes it", {
  expect_identical(.adata_subjects(sn_rows()), c(NA, "adsl_sub"))
  expect_identical(.adata_subjects(sn_rows("none")), c(NA_character_, NA))
  expect_identical(.adata_subjects(sn_rows(subj = "adsl_saf")), c(NA_character_, NA))
  expect_identical(.adata_subjects(sn_rows("adsl_saf", subj = "adsl_saf")), c(NA, "adsl_saf"))
  expect_identical(.adata_subjects(sn_rows()[0L, ]), character())
  local_home()
  st <- suppressMessages(.create_sample01(run = FALSE))
  p <- st$planner
  for (s in list(NA, "none", "adsl_sub")) {
    q <- sn_planner(p, s)
    kept <- !is.na(.adata_subjects(.adata_rows(q, "T-14-1-1"))[2L])
    expect_identical(grepl("adsl_sub", sn_lines(q), fixed = TRUE), kept, label = paste("program,", s))
    # who uses the subjects data, its words, its analysis set
    expect_identical("adae_sub" %in% .adata_uses(q, "T-14-1-1", "adsl_sub")$data, kept)
    expect_identical(.adata_pop(.adata_rows(q, "T-14-1-1"), "adae_sub"), if (kept) "SAF" else NA_character_)
    expect_false(grepl("none's", .adata_words(.adata_rows(q, "T-14-1-1"), "adae_sub"), fixed = TRUE))
    # saved and read back: the cell as it was
    st$planner <- q
    suppressMessages(save_study(st))
    expect_identical(.adata_rows(open_study("SAMPLE-01")$planner, "T-14-1-1")$subjects_in[2L], as.character(s))
  }
})

test_that("a rename or a copy keeps each data to the subjects it had, also where the cell is blank", {
  local_home()
  p <- suppressMessages(.create_sample01(run = FALSE))$planner
  own <- function(q, id = "T-14-1-1") {
    ad <- .adata_rows(q, id)
    stats::setNames(.adata_subjects(ad), ad$data_id)
  }
  ren <- function(q, old, new) {
    set_analysis_data(q, "T-14-1-1", new, from = "ADSL", population_id = "SAF", old = old)
  }
  expect_identical(own(ren(sn_planner(p), "adsl_sub", "adsl_safety"))[["adae_sub"]], "adsl_safety")
  # (every subject before: not kept because the other row is now adsl_sub)
  q <- ren(sn_planner(p, subj = "adsl_saf"), "adsl_saf", "adsl_sub")
  expect_identical(own(q)[["adae_sub"]], NA_character_)
  expect_identical(.adata_rows(q, "T-14-1-1")$subjects_in[2L], "none")
  # copied into a report that has an adsl_sub of its own
  q <- import_analysis_data(sn_planner(p), "T-14-1-1", "T-14-1-1C", "adae_sub")
  new <- attr(q, "copied")
  expect_length(new, 2L)
  expect_identical(own(q, "T-14-1-1C")[[grep("adae", new, value = TRUE)]], grep("adsl", new, value = TRUE))
  # one of every subject, into a report whose adsl_sub would take it
  q <- .adata_set_rows(sn_planner(p, subj = "adsl_saf"), "T-14-1-1C",
                       transform(sn_rows()[1L, ], output_id = "T-14-1-1C"))
  q <- import_analysis_data(q, "T-14-1-1", "T-14-1-1C", "adae_sub")
  expect_length(attr(q, "copied"), 1L)
  expect_identical(own(q, "T-14-1-1C")[[attr(q, "copied")]], NA_character_)
  expect_identical(.adata_rows(q, "T-14-1-1C")$subjects_in, c(NA, "none"))
  # a new subjects data takes those that say nothing, not one that says none
  q <- sn_planner(p, "none", subj = "adsl_saf")
  expect_length(attr(.adata_keep_to(q, "T-14-1-1", "adsl_saf", "adae_sub"), "kept"), 0L)
  q <- sn_planner(p, subj = "adsl_saf")
  expect_identical(attr(.adata_keep_to(q, "T-14-1-1", "adsl_saf", "adae_sub"), "kept"), "adae_sub")
})

test_that("the form's box: ticked for a blank cell the program keeps, none when it is unticked", {
  local_home()
  s <- suppressMessages(.create_sample01(run = FALSE))
  s$planner <- sn_planner(s$planner)
  suppressMessages(save_study(s))
  ticked <- function(h) grepl("id=\"adata_subj_on\"[^>]*checked", h)
  suppressMessages(suppressWarnings(shiny::testServer(server_for("SAMPLE-01"), {
    rv <- session$userData$rv
    cell <- function() {
      ad <- .adata_rows(rv$p, "T-14-1-1")
      ad$subjects_in[ad$data_id == "adae_sub"]
    }
    fields <- function(on, where = "AESER == \"Y\"") {
      cond <- session$userData$adata_cond
      session$setInputs(adata_id = "adae_sub", adata_from = "ADAE", adata_pop = ".none", adata_subj_on = on,
                        adata_add = NULL, adata_keep = NULL, adata_distinct = NULL, adata_code = "")
      cond$value(where)
      cond$key(shiny::isolate(cond$key()) + 1L)
      session$flushReact()
    }
    session$setInputs(nav = "make", step = "ard", target = "T-14-1-1")
    session$setInputs(ard_adata_pick = "adae_sub")
    h <- as.character(output$adata_detail$html)
    expect_true(ticked(h))
    expect_match(h, "Keep to the subjects of adsl_sub", fixed = TRUE)
    # another field changed: the cell stays blank
    fields(TRUE, "AESER == \"N\"")
    expect_identical(.adata_rows(rv$p, "T-14-1-1")$where[2L], "AESER == \"N\"")
    expect_identical(cell(), NA_character_)
    # unticked, and ticked again
    fields(FALSE)
    expect_identical(cell(), "none")
    session$setInputs(ard_adata_pick = "adsl_sub")
    session$setInputs(ard_adata_pick = "adae_sub")
    expect_false(ticked(as.character(output$adata_detail$html)))
    fields(TRUE)
    expect_identical(cell(), "adsl_sub")
  })))
})
