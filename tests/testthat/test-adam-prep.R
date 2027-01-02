# [Data] -> ADaM pre-processing (1-11-2): its three steps, and the data as the
# programs have it where the app reads a dataset.
# Checked for size and speed: 2027-01-02

# The sample study with its data, and `then` of ADSL
prep_study <- function(then = NULL, home) {
  s <- suppressMessages(sample_study_copy(home))
  if (!is.null(then)) s$planner <- .dataset_then_set(s$planner, "ADSL", then)
  s
}
prep_error <- function(p, ds, text) tryCatch({
  .dataset_then_set(p, ds, text)
  ""
}, error = conditionMessage)

test_that("SR1568: a dataset's R is set and taken away; what is wrong is said, and nothing changes", {
  p <- prep_study(home = local_home())$planner
  q <- .dataset_then_set(p, "ADSL", "dplyr::filter(SAFFL == \"Y\")\n")
  expect_identical(.dataset_then(q), data.frame(dataset = "ADSL", then = "dplyr::filter(SAFFL == \"Y\")"))
  expect_identical(.study_rows(.dataset_then_set(q, "ADSL", " "), "datasets"), .study_rows(p, "datasets"))
  expect_match(prep_error(p, "ADSL", "dplyr::filter(\n  SAFFL == ,\n)) x"), "does not read as R (line 2)", fixed = TRUE)
  expect_match(prep_error(p, "ADSL", "dplyr::filter(SAFFL"), "ends too early", fixed = TRUE)
  expect_match(prep_error(p, "ADSL", "head()\ntail()"), "Write one R expression", fixed = TRUE)
  expect_match(prep_error(p, "ADSL", "dplyr::semi_join(study$adam$ADNONE)"), "no dataset ADNONE", fixed = TRUE)
  expect_match(prep_error(p, "ADSL", "dplyr::semi_join(study$adam$ADSL)"), "ADSL is the data itself", fixed = TRUE)
  q <- .dataset_then_set(p, "ADAE", "dplyr::semi_join(study$adam$ADSL, by = \"USUBJID\")")
  expect_match(prep_error(q, "ADSL", "dplyr::semi_join(study$adam$ADAE, by = \"USUBJID\")"), "ADAE reads ADSL again", fixed = TRUE)
})

test_that("SR1568: the columns, values, counts and the review's facts are the data's after its R", {
  home <- local_home()
  s <- prep_study("dplyr::filter(SAFFL == \"Y\", SEX == \"F\") |> dplyr::mutate(NEWGRP = \"A\")", home)
  d <- .dataset_made(s$path, s$planner, "ADSL")
  expect_true("NEWGRP" %in% names(d))
  expect_identical(unique(as.character(d$SEX)), "F")
  expect_null(.dataset_made(s$path, s$planner, "ADAE"))
  f <- review_facts(s, home = home)
  expect_true("NEWGRP" %in% f$datasets$ADSL$columns$name)
  expect_identical(f$datasets$ADSL$n, nrow(d))
  expect_identical(.scl_data_values(s$planner, s$path, "NEWGRP", function(ds) if (ds == "ADSL") names(d)), "A")
  expect_match(.an_data_counts(s)[[.an_data_value("ADSL", NA)]], paste0("^", nrow(d), " "))
  # one that fails is not known, and is not the file's
  s$planner <- .dataset_then_set(s$planner, "ADSL", "dplyr::filter(NOSUCH == 1)")
  expect_null(review_facts(s, home = home)$datasets$ADSL)
})

test_that("SR1568: the R of a dataset writes again the ARD programs of the reports that read it, and no report's program", {
  skip_if_quick()
  s <- suppressMessages(save_study(prep_study(home = local_home())))
  s$planner <- .dataset_then_set(s$planner, "ADAE", "dplyr::mutate(NEW = 1)")
  n <- 0L
  orig <- program_code
  local_mocked_bindings(program_code = function(...) {
    n <<- n + 1L
    orig(...)
  })
  s <- suppressMessages(save_study(s))
  expect_identical(n, 0L)
  done <- basename(s$files$file[s$files$status != "unchanged" & basename(dirname(s$files$file)) == "ard"])
  ad <- .ard_spec(s$planner$ard)$analysis_data
  reads <- intersect(.ard_report_ids(s$planner), ad$output_id[ad$from %in% "ADAE"])
  expect_setequal(done, .ard_prog_name(reads))
})

test_that("SR1568: the datasets list, which shows no R, keeps it with its row", {
  was <- data.frame(dataset = c("A", "B", "C"), path = c("a", "b", "c"), then = c("x()", NA, "z()"))
  now <- was[c(3, 1, 2), c("dataset", "path")]
  expect_identical(.datasets_then(was, now), c("z()", "x()", NA))
  now$dataset[2] <- "A2"
  expect_identical(.datasets_then(was, rbind(now, data.frame(dataset = "N", path = NA))), c("z()", "x()", NA, NA))
  expect_identical(.datasets_then(was, now[c(2, 3), ]), c("x()", NA))
})

test_that("1-11-2-5: a define is ticked, read, changed and read again; a file that is none is refused and kept", {
  skip_if_quick()
  skip_if_no_define_levels()
  f <- system.file("extdata", "define", "define.xml", package = "tflspec")
  skip_if_not(nzchar(f))
  s <- prep_study(home = local_home())
  s$planner <- .adam_levels_clear(s$planner, s$path)
  s <- suppressMessages(save_study(s))
  adam <- file.path(s$path, study_layout()[["adam"]])
  unlink(list.files(adam, "[.](xml|xlsx?)$", full.names = TRUE))
  file.copy(f, file.path(adam, "define.xml"))
  shiny::testServer(server_for(s$meta$study_id), {
    rv <- session$userData$rv
    session$setInputs(nav = "study_data", data_nav = "adam_levels")
    expect_false(grepl("adp_file", output$adp_levels$html, fixed = TRUE))
    # the one file there is
    session$setInputs(adp_levels_press = 1)
    expect_identical(.study_adam_levels(rv$p), "define_xml")
    expect_match(output$adp_levels$html, "ADSL: [0-9]+ variables")
    expect_false(grepl("adp_reread", output$adp_levels$html, fixed = TRUE))
    was <- rv$p
    writeLines("none", file.path(adam, "other.xml"))
    session$setInputs(adp_file = "data/adam/other.xml")
    expect_identical(rv$p, was)
    expect_match(output$adp_levels$html, "The file could not be read", fixed = TRUE)
    session$setInputs(adp_file = "data/adam/define.xml")
    expect_false(grepl("could not be read", output$adp_levels$html, fixed = TRUE))
    # changed: said when the page is looked at again, read only by the button
    cat("<!-- changed -->\n", file = file.path(adam, "define.xml"), append = TRUE)
    session$setInputs(data_nav = "datasets")
    session$setInputs(data_nav = "adam_levels")
    expect_match(output$adp_levels$html, "changed after it was read", fixed = TRUE)
    expect_identical(rv$p, was)
    session$setInputs(adp_reread = 1L)
    expect_false(grepl("changed after it was read", output$adp_levels$html, fixed = TRUE))
    session$setInputs(adp_levels_press = 2)
    expect_identical(.study_adam_levels(rv$p), "none")
    expect_false(grepl("adp_file", output$adp_levels$html, fixed = TRUE))
  })
})

test_that("1-11-2-1, 1-11-2-6: code is added, taken, refused and kept, and deleted when that is the answer", {
  skip_if_quick()
  s <- prep_study(home = local_home())
  shiny::testServer(server_for(s$meta$study_id), {
    rv <- session$userData$rv
    edit <- function(ds, text) session$setInputs(adp_edit = list(dataset = ds, text = text))
    session$setInputs(nav = "study_data", data_nav = "adam_levels")
    expect_false(grepl("adp_add", output$adp_then$html, fixed = TRUE))
    session$setInputs(adp_then_press = 1)
    expect_match(output$adp_then$html, "adp_add", fixed = TRUE)
    session$setInputs(adp_add = "ADSL")
    expect_match(output$adp_then$html, "data-adp=\"ADSL\"", fixed = TRUE)
    drawn <- output$adp_then$html
    edit("ADSL", "head(50)\r\n")
    expect_identical(.dataset_then(rv$p)$then, "head(50)")
    # (not drawn under the hand)
    expect_identical(output$adp_then$html, drawn)
    # refused: the code before it stays, what was typed too, and it is asked about
    edit("ADSL", "head(50")
    expect_identical(.dataset_then(rv$p)$then, "head(50)")
    session$setInputs(adp_add = "ADAE")
    expect_match(output$adp_then$html, "head(50</textarea>", fixed = TRUE)
    expect_match(output$adp_then$html, "is-invalid", fixed = TRUE)
    expect_match(session$userData$adp_unfinished(), "The R code of ADSL", fixed = TRUE)
    # the row being added goes at once, one with code is asked about
    session$setInputs(adp_do = list(dataset = "ADAE", do = "del"))
    expect_false(grepl("data-adp=\"ADAE\"", output$adp_then$html, fixed = TRUE))
    edit("ADSL", "head(40)")
    expect_null(session$userData$adp_unfinished())
    session$setInputs(adp_then_press = 2)
    expect_identical(.dataset_then(rv$p)$then, "head(40)")
    session$setInputs(adp_gone = 1L)
    expect_identical(nrow(.dataset_then(rv$p)), 0L)
    expect_false(grepl("adp_add", output$adp_then$html, fixed = TRUE))
  })
})

test_that("1-11-2-2: a try runs the code as the study's setup does, and says the rows and columns, or why it stopped", {
  skip_if_quick()
  s <- prep_study("dplyr::filter(SEX == \"F\") |> dplyr::mutate(NEWGRP = \"A\")", local_home())
  wait <- function(s) {
    job <- .dataset_then_try(s, "ADSL")
    while (.rscript_going(job$w)) Sys.sleep(0.1)
    .report_data_glance_end(job)
  }
  r <- wait(s)
  expect_null(r$error)
  d <- .dataset_made(s$path, s$planner, "ADSL")
  expect_identical(c(r$objects$adam$rows, r$objects$adam$columns), dim(d))
  expect_identical(r$objects$org$columns, ncol(d) - 1L)
  expect_gt(r$objects$org$rows, nrow(d))
  s$planner <- .dataset_then_set(s$planner, "ADSL", "dplyr::filter(NOSUCH == 1)")
  expect_match(wait(s)$error, "^ADSL: its `then:` in [^:]+: .*NOSUCH")
})

test_that("1-11-2-2: what a try said goes when its own code, or that of a dataset it reads, changes", {
  skip_if_quick()
  s <- prep_study(home = local_home())
  shiny::testServer(server_for(s$meta$study_id), {
    said <- list()
    session$sendCustomMessage <- function(type, message) if (type == "adp-said") said[[length(said) + 1L]] <<- message
    edit <- function(ds, text) {
      said <<- list()
      session$setInputs(adp_edit = list(dataset = ds, text = text))
      vapply(said, `[[`, "", "dataset")
    }
    session$setInputs(nav = "study_data", data_nav = "adam_levels", adp_then_press = 1)
    for (ds in c("ADSL", "ADAE", "ADLB")) session$setInputs(adp_add = ds)
    edit("ADAE", "dplyr::semi_join(study$adam$ADSL, by = \"USUBJID\")")
    edit("ADLB", "head(5)")
    expect_setequal(edit("ADSL", "head(50)"), c("ADSL", "ADAE"))
    # (the code refused is not run: ADAE's data is as it was)
    expect_identical(edit("ADSL", "head(50"), "ADSL")
  })
})
