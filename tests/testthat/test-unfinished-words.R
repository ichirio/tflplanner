# Words typed on the screen and not added yet: a column being made is asked
# about before its form is left, and a save says that it is not in it; a report
# renamed: the save names the files left under the old ID.

# what the server showed, instead of the screen: the notes and the dialogs
# (a dialog's title and body as text)
watch_screen <- function(env = parent.frame()) {
  shown <- new.env()
  shown$notes <- list()
  shown$modals <- list()
  shown$removed <- 0L
  local_mocked_bindings(
    showNotification = function(ui, ..., type = "default") {
      shown$notes[[length(shown$notes) + 1L]] <- list(text = paste(as.character(ui), collapse = " "),
                                                      type = type)
      invisible("id")
    },
    showModal = function(ui, session = NULL) {
      shown$modals[[length(shown$modals) + 1L]] <- as.character(ui)
      invisible()
    },
    removeModal = function(session = NULL) {
      shown$removed <- shown$removed + 1L
      invisible()
    },
    .package = "shiny", .env = env)
  shown
}

note_texts <- function(shown) vapply(shown$notes, function(n) n$text, "")
last_modal <- function(shown) shown$modals[[length(shown$modals)]]

uw_study <- function(id) {
  p <- add_output(add_output(new_planner(), "DM"), "AE")
  p$ard$datasets <- data.frame(dataset = "ADSL", path = "data/adam/adsl.rds")
  p$ard$populations <- data.frame(population_id = "SAF", dataset = "ADSL", where = "SAFFL == \"Y\"")
  p$ard$analyses <- data.frame(output_id = "DM", analysis_id = "AGE", method = "cards::ard_summary",
                               population_id = "SAF", by = "TRT01A", variables = "AGE")
  for (s in names(p$ard)) p$ard[[s]] <- .normalize_ard_sheet(p$ard[[s]], s)
  p <- set_analysis_data(p, "DM", "adsl_old", from = "ADSL", population_id = "SAF", where = "AGE >= 65")
  p <- set_analysis_data(p, "DM", "adsl_two", from = "ADSL", population_id = "SAF")
  s <- new_study(id, planner = p)
  saveRDS(cards::ADSL, file.path(s$path, "data", "adam", "adsl.rds"))
  s
}
line <- "The column ZQ is not added yet. If you go on, what you typed there is gone."

test_that("8-4-2-1: a column being made is asked about before another report or another data: Cancel keeps it, going on drops it", {
  local_home()
  uw_study("UW1")
  shown <- watch_screen()
  shiny::testServer(server_for("UW1"), {
    dirty <- session$userData$dirty
    cur <- function() shiny::isolate(session$userData$current())
    asked <- function() length(shown$modals)
    fid <- function(x) shiny::isolate(session$userData$drv$fid(x))
    put <- function(x, v) do.call(session$setInputs, stats::setNames(list(v), fid(x)))
    form <- function(id) {
      session$setInputs(ard_adata_pick = id)
      session$setInputs(adata_id = id, adata_from = "ADSL", adata_subj = "", adata_add = NULL,
                        adata_keep = NULL, adata_distinct = NULL, adata_code = "")
    }
    make <- function(k) {
      session$setInputs(drv_new = k)
      put("kind", "r")
    }
    session$setInputs(nav = "make", step = "ard", target = "DM")
    form("adsl_old")
    # opened and nothing typed, or typed and emptied: nothing is asked
    make(1)
    put("name", "ZQ")
    put("name", " ")
    session$setInputs(target = "AE")
    expect_identical(cur(), "AE")
    expect_identical(asked(), 0L)
    session$setInputs(target = "DM")
    form("adsl_old")

    # a name typed: asked, with no change of the study
    make(2)
    put("name", "ZQ")
    expect_false(shiny::isolate(dirty()))
    session$setInputs(target = "AE")
    expect_identical(cur(), "DM")
    expect_match(last_modal(shown), line, fixed = TRUE)
    expect_match(last_modal(shown), "switch_leave", fixed = TRUE)
    expect_no_match(last_modal(shown), "switch_save", fixed = TRUE)
    session$setInputs(switch_cancel = 1)
    session$setInputs(target = "DM")
    expect_match(output$drv_editor$html, "drv_ok", fixed = TRUE)
    # a rule alone, without a name
    put("name", "")
    put("expr", "AGE * 2")
    session$setInputs(target = "AE")
    expect_identical(cur(), "DM")
    expect_match(last_modal(shown), "The column being made is not added yet.", fixed = TRUE)
    session$setInputs(switch_leave = 1)
    expect_identical(cur(), "AE")
    # gone, and not asked about again
    n <- asked()
    session$setInputs(target = "DM")
    expect_identical(asked(), n)

    # another data picked, a new one, a copy: the same question
    form("adsl_old")
    ways <- list(list(ard_adata_pick = "adsl_two"), list(ard_adata_new = 1), list(ard_adata_copy = 1),
                 list(ard_ol_pick = "AGE"))
    for (k in seq_along(ways)) {
      make(10 + k)
      put("name", "ZQ")
      n <- asked()
      do.call(session$setInputs, ways[[k]])
      expect_identical(asked(), n + 1L)
      expect_match(last_modal(shown), line, fixed = TRUE)
      expect_match(output$adata_detail$html, 'value="adsl_old"', fixed = TRUE)
      expect_match(output$drv_editor$html, "drv_ok", fixed = TRUE)
      session$setInputs(drv_cancel = k)
    }
    make(20)
    put("name", "ZQ")
    session$setInputs(ard_adata_pick = "adsl_two")
    session$setInputs(leave_go = 1)
    expect_match(output$adata_detail$html, 'value="adsl_two"', fixed = TRUE)
    expect_null(output$drv_editor)
    expect_false(shiny::isolate(dirty()))
  })
})

test_that("8-4-2-1: a column being made and unsaved changes: one question says both; a save says the column is not in it", {
  local_home()
  s <- uw_study("UW2")
  shown <- watch_screen()
  shiny::testServer(server_for("UW2"), {
    rv <- session$userData$rv
    cur <- function() shiny::isolate(session$userData$current())
    fid <- function(x) shiny::isolate(session$userData$drv$fid(x))
    put <- function(x, v) do.call(session$setInputs, stats::setNames(list(v), fid(x)))
    session$setInputs(nav = "make", step = "ard", target = "DM")
    session$setInputs(ard_adata_pick = "adsl_old")
    session$setInputs(adata_id = "adsl_old", adata_from = "ADSL", adata_subj = "", adata_add = NULL,
                      adata_keep = NULL, adata_distinct = NULL, adata_code = "")
    session$setInputs(adata_keep = c("USUBJID", "AGE"))
    session$setInputs(drv_new = 1)
    put("kind", "r")
    put("name", "ZQ")
    # the save keeps the column open, and says that it is not in it
    session$setInputs(save = 1)
    expect_false(shiny::isolate(session$userData$dirty()))
    expect_true("The column ZQ is not added yet. It is not in what was saved." %in% note_texts(shown))
    expect_match(output$drv_editor$html, "drv_ok", fixed = TRUE)
    # Close, another study's places
    session$setInputs(close_app = 1)
    expect_match(last_modal(shown), line, fixed = TRUE)
    session$setInputs(reg_path = "x", reg_ok = 1)
    expect_true("The column ZQ is not added yet. Finish it or cancel it first." %in% note_texts(shown))
    # a report copied, renamed or removed would close the form: stopped
    n <- length(shown$modals)
    session$setInputs(copy = 1, rename = 1, remove = 1)
    expect_length(shown$modals, n)
    # the data changed around it draws the rule's fields again: with what is
    # typed in them
    put("expr", "AGE * 3")
    session$setInputs(adata_add = "SEX")
    expect_match(output$drv_kind_ui$html, 'value="AGE * 3"', fixed = TRUE)
    put("kind", "cut")
    put("breaks", "65, 70")
    session$setInputs(adata_add = "RACE")
    expect_match(output$drv_kind_ui$html, 'value="65, 70"', fixed = TRUE)
    session$setInputs(adata_add = NULL)
    # with an unsaved change: the usual question, its three answers, one line more
    session$setInputs(adata_keep = "USUBJID")
    n <- length(shown$modals)
    session$setInputs(target = "AE")
    expect_length(shown$modals, n + 1L)
    for (x in c("The column ZQ is not added yet. Even if you save, what you typed there is gone when you go on.", "Save them before opening AE", "switch_save", "switch_discard")) {
      expect_match(last_modal(shown), x, fixed = TRUE)
    }
    session$setInputs(switch_save = 1)
    expect_identical(cur(), "AE")
    expect_identical(.adata_rows(rv$p, "DM")$keep[1L], "USUBJID")
    session$setInputs(target = "DM")
    expect_identical(cur(), "DM")
    expect_length(shown$modals, n + 1L)
  })
  expect_false(any(grepl("ZQ", unlist(lapply(list.files(file.path(s$path, "spec"), recursive = TRUE, full.names = TRUE),
                                             readLines, warn = FALSE)))))
})

test_that("8-4-2-1: a made column opened to change it: asked only when something of it is changed", {
  local_home()
  uw_study("UW3")
  shown <- watch_screen()
  shiny::testServer(server_for("UW3"), {
    cur <- function() shiny::isolate(session$userData$current())
    fid <- function(x) shiny::isolate(session$userData$drv$fid(x))
    put <- function(x, v) do.call(session$setInputs, stats::setNames(list(v), fid(x)))
    open <- function() {
      session$setInputs(ard_adata_pick = "adsl_old")
      session$setInputs(adata_id = "adsl_old", adata_from = "ADSL", adata_subj = "", adata_add = NULL,
                        adata_keep = NULL, adata_distinct = NULL, adata_code = "")
    }
    session$setInputs(nav = "make", step = "ard", target = "DM")
    open()
    session$setInputs(drv_new = 1)
    put("kind", "cut")
    put("name", "AGEG")
    put("var", "AGE")
    put("breaks", "65, 75")
    put("labels", "")
    session$setInputs(drv_ok = 1)
    session$setInputs(save = 1)
    expect_no_match(paste(note_texts(shown), collapse = " "), "not added yet", fixed = TRUE)
    session$setInputs(drv_edit = 1)
    session$setInputs(target = "AE")
    expect_identical(cur(), "AE")
    session$setInputs(target = "DM")
    open()
    session$setInputs(drv_edit = 1)
    put("breaks", "65, 80")
    session$setInputs(target = "AE")
    expect_identical(cur(), "DM")
    expect_match(last_modal(shown), "The change of the column AGEG is not applied yet.", fixed = TRUE)
  })
})

test_that("2-2-2-7: a report renamed: the save names the files left under the old ID, once, and only those there", {
  local_home()
  s <- uw_study("UW4")
  put <- function(f) {
    f <- file.path(s$path, f)
    dir.create(dirname(f), FALSE, TRUE)
    writeLines("x", f)
  }
  shown <- watch_screen()
  shiny::testServer(server_for("UW4"), {
    rv <- session$userData$rv
    left <- function() grep("old ID", note_texts(shown), value = TRUE)
    session$setInputs(nav = "outputs", target = "DM", save = 1)
    files <- .report_files(rv$p, "DM")
    expect_length(files, 4L)
    for (f in files) put(f)
    # discarded: the files are the report's own again
    session$setInputs(rename = 1)
    session$setInputs(modal_id = "DMX", rename_ok = 1)
    expect_length(left(), 0L)
    session$setInputs(discard_ok = 1)
    session$setInputs(save = 2)
    expect_length(left(), 0L)
    # saved: named; no file is touched by it
    session$setInputs(target = "DM", rename = 2)
    session$setInputs(modal_id = "DM2", rename_ok = 2)
    session$setInputs(save = 3)
    there <- files[file.exists(file.path(s$path, files))]
    expect_true(length(there) > 0L)
    expect_identical(left(), sprintf("Files of the old ID are still in the folder: %s. Delete them if you do not need them.",
                                     paste(there, collapse = ", ")))
    session$setInputs(save = 4)
    expect_length(left(), 1L)
    # nothing there: nothing said
    session$setInputs(target = "AE", rename = 3)
    unlink(file.path(s$path, .report_files(rv$p, "AE")))
    session$setInputs(modal_id = "AE2", rename_ok = 3)
    session$setInputs(save = 5)
    expect_length(left(), 1L)
  })
})

test_that("8-4-2-1: the data form's Undo takes back what was applied; a column being typed stays, and is still unfinished", {
  local_home()
  uw_study("UW9")
  shown <- watch_screen()
  shiny::testServer(server_for("UW9"), {
    rv <- session$userData$rv
    fid <- function(x) shiny::isolate(session$userData$drv$fid(x))
    put <- function(x, v) do.call(session$setInputs, stats::setNames(list(v), fid(x)))
    session$setInputs(nav = "make", step = "ard", target = "DM")
    session$setInputs(ard_adata_pick = "adsl_old")
    session$setInputs(adata_id = "adsl_old", adata_from = "ADSL", adata_subj = "", adata_add = NULL,
                      adata_keep = NULL, adata_distinct = NULL, adata_code = "")
    session$setInputs(drv_new = 1)
    put("name", "ZQ")
    put("kind", "r")
    put("expr", "AGE * 2")
    session$setInputs(adata_keep = c("USUBJID", "AGE"))
    session$setInputs(adata_revert = 1)
    expect_true(is.na(.adata_rows(rv$p, "DM")$keep[1L]))
    expect_match(output$drv_editor$html, 'value="ZQ"', fixed = TRUE)
    expect_match(output$drv_kind_ui$html, "AGE * 2", fixed = TRUE)
    session$setInputs(ard_adata_pick = "adsl_two")
    expect_match(last_modal(shown), line, fixed = TRUE)
    session$setInputs(leave_cancel = 1)
    # opened and nothing typed: Undo closes it, as before
    session$setInputs(drv_cancel = 1)
    session$setInputs(drv_new = 2)
    session$setInputs(adata_id = "adsl_old", adata_keep = "USUBJID")
    session$setInputs(adata_revert = 2)
    expect_null(output$drv_editor)
  })
})
