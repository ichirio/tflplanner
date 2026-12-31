# The forms applied as they are edited (.form_live()): a field emptied is
# written so, one not drawn keeps its value; Undo takes back the form's own
# edits and no others.

fl_study <- function(id) {
  p <- add_output(new_planner(), "DM")
  p$ard$datasets <- data.frame(dataset = "ADSL", path = "data/adam/adsl.rds")
  p$ard$populations <- data.frame(population_id = "SAF", dataset = "ADSL", where = "SAFFL == \"Y\"")
  p$ard$analyses <- data.frame(
    output_id = c("DM", "DM"), analysis_id = c("BIGN", "AGE"),
    method = c("cards::ard_tabulate", "cards::ard_summary"),
    population_id = "SAF", where = c(NA, "AGE >= 18"),
    by = c(NA, "TRT01A"), variables = c("TRT01A", "AGE"))
  for (s in names(p$ard)) p$ard[[s]] <- .normalize_ard_sheet(p$ard[[s]], s)
  s <- suppressMessages(new_study(id, planner = p))
  dir.create(file.path(s$path, "data", "adam"), recursive = TRUE, showWarnings = FALSE)
  saveRDS(cards::ADSL, file.path(s$path, "data", "adam", "adsl.rds"))
  s
}

test_that("a field of the analysis form emptied is written so, saved and read back; one not drawn keeps its value", {
  skip_on_cran()
  skip_if_not_installed("cards")
  local_home()
  s <- fl_study("FL1")
  shiny::testServer(server_for("FL1"), {
    rv <- session$userData$rv
    row <- function(p = rv$p) {
      a <- ard_rows(p, "analyses", "DM")
      a[a$analysis_id == "AGE", ]
    }
    set <- function(...) {
      v <- list(...)
      names(v) <- paste0("st", session$userData$st_env$n, "_", names(v))
      do.call(session$setInputs, v)
    }
    session$setInputs(nav = "make", step = "ard", target = "DM")
    session$setInputs(ard_ol_pick = "AGE")
    # (the fields the page has drawn say their values; the others -- the
    # variables here -- nothing yet, as a multiple select that is empty)
    set(id = "AGE", label = "Age", where = "AGE >= 18", by = "TRT01A", overall = FALSE, vars = NULL)
    expect_identical(row()$variables, "AGE")
    set(vars = "AGE")
    # each kind of field given, then emptied
    set(pick = c("mean", "sd"), strata = "SEX", den = "ADSL", overall = TRUE)
    r <- row()
    expect_identical(c(r$statistics, r$strata, r$by, r$denominator), c("mean | sd", "SEX", "TRT01A", "ADSL"))
    set(pick = NULL)
    expect_true(is.na(row()$statistics))
    set(strata = NULL)
    expect_true(is.na(row()$strata))
    set(by = NULL)
    expect_true(is.na(row()$by))
    set(where = "")
    expect_true(is.na(row()$where))
    set(label = "")
    expect_true(is.na(row()$label))
    set(den = "")
    expect_true(is.na(row()$denominator))
    set(overall = FALSE)
    expect_true(is.na(row()$overall))
    # (nothing else went with them)
    expect_identical(row()$variables, "AGE")
    expect_identical(row()$method, "cards::ard_summary")
    session$setInputs(save = 1)
    r <- row(open_study("FL1")$planner)
    expect_true(all(is.na(unlist(r[c("statistics", "strata", "by", "where", "label", "denominator")]))))
    expect_identical(r$variables, "AGE")
  })
})

test_that("Undo in the analysis form leaves what was edited elsewhere meanwhile", {
  skip_on_cran()
  skip_if_not_installed("cards")
  local_home()
  s <- fl_study("FL2")
  shiny::testServer(server_for("FL2"), {
    rv <- session$userData$rv
    row <- function(id) {
      a <- ard_rows(rv$p, "analyses", "DM")
      a[a$analysis_id == id, ]
    }
    set <- function(...) {
      v <- list(...)
      names(v) <- paste0("st", session$userData$st_env$n, "_", names(v))
      do.call(session$setInputs, v)
    }
    session$setInputs(nav = "make", step = "ard", target = "DM")
    session$setInputs(ard_ol_pick = "AGE")
    set(id = "AGE", label = "", where = "AGE >= 18", by = "TRT01A", vars = "AGE", overall = FALSE)
    set(label = "Age (years)")
    # another analysis in the grid, and the form once more
    d <- ard_rows(rv$p, "analyses", "DM")
    d$output_id <- NULL
    d$where[d$analysis_id == "BIGN"] <- "AGE < 65"
    rv$p <- set_ard_rows(rv$p, "analyses", "DM", d)
    session$flushReact()
    set(where = "AGE >= 20")
    expect_identical(c(row("AGE")$label, row("AGE")$where), c("Age (years)", "AGE >= 20"))
    session$setInputs(ard_an_revert = 1)
    expect_true(is.na(row("AGE")$label))
    expect_identical(row("AGE")$where, "AGE >= 18")
    expect_identical(row("BIGN")$where, "AGE < 65")
  })
})

test_that("a sheet's rows put back: changed, added, taken away, edited again since", {
  x0 <- data.frame(output_id = "T", analysis_id = c("A", "B", "C"), v = c(1, 2, 3))
  chg <- function(d, id, v) {
    d$v[d$analysis_id == id] <- v
    d
  }
  x1 <- chg(x0, "B", 20)
  expect_equal(.form_rows_back(chg(x1, "C", 30), x0, x1), chg(x0, "C", 30))
  # the form's row edited elsewhere since: found by its ID
  expect_equal(.form_rows_back(chg(x1, "B", 21), x0, x1), x0)
  # a row the form added, and one it took away
  x2 <- rbind(x0, data.frame(output_id = "T", analysis_id = "D", v = 4))
  expect_equal(.form_rows_back(chg(x2, "A", 10), x0, x2), chg(x0, "A", 10))
  x3 <- x0[x0$analysis_id != "B", ]
  expect_equal(.form_rows_back(chg(x3, "C", 30), x0, x3), chg(x0, "C", 30), ignore_attr = "row.names")
  # a column the form was the first to write
  x4 <- chg(x0, "B", 20)
  x4$overall <- NA_character_
  expect_equal(.form_rows_back(chg(x4, "C", 30), x0, x4)$v, c(1, 2, 30))
  # what is no sheet: as it was
  expect_identical(.form_rows_back("now", "was", "wrote"), "was")
})

test_that("an edit made as soon as the analysis form is drawn is taken in; what the drawing says first is not one", {
  skip_on_cran()
  skip_if_not_installed("cards")
  local_home()
  s <- fl_study("FL3")
  shiny::testServer(function(input, output, session) {
    # (the settling time as in the app)
    session$userData$form_settle <- 60
    app_server(input, output, session, open_study("FL3"))
  }, {
    rv <- session$userData$rv
    set <- function(...) {
      v <- list(...)
      names(v) <- paste0("st", session$userData$st_env$n, "_", names(v))
      do.call(session$setInputs, v)
    }
    session$setInputs(nav = "make", step = "ard", target = "DM")
    session$setInputs(ard_ol_pick = "AGE")
    set(id = "AGE", label = "", where = "AGE >= 18", by = "TRT01A", vars = "AGE", overall = FALSE)
    expect_false(session$userData$dirty())
    set(label = "Age (years)")
    session$setInputs(save = 1)
    a <- ard_rows(open_study("FL3")$planner, "analyses", "DM")
    expect_identical(a$label[a$analysis_id == "AGE"], "Age (years)")
  })
})

test_that("a value picked in an empty field right after the drawing is taken in once the form is ready", {
  skip_on_cran()
  skip_if_not_installed("cards")
  local_home()
  s <- fl_study("FL4")
  shiny::testServer(function(input, output, session) {
    session$userData$form_settle <- 1
    app_server(input, output, session, open_study("FL4"))
  }, {
    rv <- session$userData$rv
    set <- function(...) {
      v <- list(...)
      names(v) <- paste0("st", session$userData$st_env$n, "_", names(v))
      do.call(session$setInputs, v)
    }
    session$setInputs(nav = "make", step = "ard", target = "DM")
    session$setInputs(ard_ol_pick = "AGE")
    set(id = "AGE", label = "", where = "AGE >= 18", by = "TRT01A", vars = "AGE", overall = FALSE, strata = NULL)
    set(strata = "SEX")
    # (the form's own clock is the real one)
    Sys.sleep(1.1)
    session$elapse(1100)
    a <- ard_rows(rv$p, "analyses", "DM")
    expect_identical(a$strata[a$analysis_id == "AGE"], "SEX")
  })
})

test_that("Undo in the analysis form: nothing else changed, the study is as before and saved", {
  skip_on_cran()
  skip_if_not_installed("cards")
  local_home()
  s <- fl_study("FL5")
  shiny::testServer(server_for("FL5"), {
    rv <- session$userData$rv
    set <- function(...) {
      v <- list(...)
      names(v) <- paste0("st", session$userData$st_env$n, "_", names(v))
      do.call(session$setInputs, v)
    }
    session$setInputs(nav = "make", step = "ard", target = "DM")
    session$setInputs(ard_ol_pick = "AGE")
    set(id = "AGE", label = "", where = "AGE >= 18", by = "TRT01A", vars = "AGE", overall = FALSE)
    before <- rv$p
    set(label = "Age (years)")
    expect_true(session$userData$dirty())
    session$setInputs(ard_an_revert = 1)
    expect_identical(rv$p, before)
    expect_false(session$userData$dirty())
  })
})

test_that("Undo of a form: the same analysis and report changed elsewhere keep what the form did not write", {
  local_home()
  suppressMessages(.create_sample01(run = FALSE))
  p <- open_study("SAMPLE-01")$planner
  id <- "T-14-1-1"
  change <- function(x, k, v) {
    a <- ard_rows(x, "analyses", id)
    a$output_id <- NULL
    a[1L, k] <- v
    set_ard_rows(x, "analyses", id, a)
  }
  mine <- change(p, "label", "The form's label")
  now <- change(mine, "where", "AGE >= 65")
  now <- add_output(now, "T-14-9-9", "A report made meanwhile")
  now <- .spec_in_step(now)
  back <- .form_restore(now, p, mine)
  a <- ard_rows(back, "analyses", id)
  expect_identical(a$label[1L], ard_rows(p, "analyses", id)$label[1L])
  expect_identical(a$where[1L], "AGE >= 65")
  expect_true("T-14-9-9" %in% output_ids(back))
  expect_identical(.planner_body(back), back$spec$base)
})

test_that("Undo of a form: an analysis that took the ID the form gave up stays", {
  item <- function(id, label) list(id = id, label = label)
  x0 <- list(item("AGE", "Age"), item("SEX", "Sex"))
  x1 <- list(item("AGE2", "Age"), item("SEX", "Sex"))
  now <- list(item("AGE2", "Age"), item("AGE", "Sex"))
  expect_identical(.form_object_back(now, x0, x1), now)
})

test_that("Undo of a form keeps a dataset added to the study's catalogue meanwhile", {
  ds <- function(name, label) list(dataset = name, label = label)
  x0 <- list(ds("ADSL", "Subjects"))
  x1 <- list(ds("ADSL", "Subject level"))
  now <- c(x1, list(ds("ADAE", "Events")))
  expect_identical(.form_object_back(now, x0, x1), list(ds("ADSL", "Subjects"), ds("ADAE", "Events")))
})

test_that("Undo in the analysis form has the steps of the report shown, not those of a report or study before", {
  skip_on_cran()
  skip_if_not_installed("cards")
  local_home()
  s <- fl_study("FL6")
  shiny::testServer(server_for("FL6"), {
    rv <- session$userData$rv
    set <- function(...) {
      v <- list(...)
      names(v) <- paste0("st", session$userData$st_env$n, "_", names(v))
      do.call(session$setInputs, v)
    }
    label <- function(id) {
      a <- ard_rows(rv$p, "analyses", id)
      a$label[a$analysis_id == "AGE"]
    }
    session$setInputs(nav = "make", step = "ard", target = "DM")
    session$setInputs(ard_ol_pick = "AGE")
    set(id = "AGE", label = "", where = "AGE >= 18", by = "TRT01A", vars = "AGE", overall = FALSE)
    set(label = "Age (years)")
    # a copy of the report, with the same analysis: its form has nothing to undo
    session$setInputs(modal_id = "DM2", copy_ok = 1)
    session$setInputs(target = "DM2")
    session$setInputs(ard_ol_pick = "AGE")
    expect_identical(label("DM2"), "Age (years)")
    session$setInputs(ard_an_revert = 1)
    expect_identical(label("DM"), "Age (years)")
    expect_identical(label("DM2"), "Age (years)")
    # another study with the same report and analysis
    set(label = "Age, changed")
    other <- rv$study
    other$path <- paste0(other$path, "-2")
    rv$study <- other
    rv$ver <- rv$ver + 1L
    session$flushReact()
    session$setInputs(ard_an_revert = 2)
    expect_identical(label("DM2"), "Age, changed")
  })
})
