# Opening a study from the Studies tab: a study with the old
# spec/codelists.yml says so on screen.
skip_on_cran()

# The modal and notification messages a mock session is sent, kept in `log`
record_session <- function(session, log) {
  session$sendModal <- function(type, message) log$modal <- c(log$modal, type)
  session$sendNotification <- function(type, message) {
    if (identical(type, "show")) log$note <- c(log$note, paste(message$type, message$html))
  }
  invisible(session)
}

test_that("opening a study notes the old codelists.yml, once", {
  home <- local_home()
  two_studies()
  s2 <- file.path(home, "ws", "S2")
  dir.create(file.path(s2, "spec"), recursive = TRUE, showWarnings = FALSE)
  writeLines("codelists: []", file.path(s2, "spec", "codelists.yml"))
  log <- new.env()
  log$modal <- character()
  log$note <- character()
  suppressWarnings(shiny::testServer(server_for("S1"), {
    record_session(session, log)
    session$setInputs(studies_rows_selected = 2L, open_study = 1L)
    expect_equal(session$userData$rv$study$meta$study_id, "S2")
  }))
  # (opening removes no dialog itself: `open_discard` has removed its own, and
  # a second removal during the fade leaves the page unable to scroll)
  expect_false("remove" %in% log$modal)
  expect_equal(sum(grepl("warning.*spec/codelists.yml is not read", log$note)), 1L)
})

test_that("opening a study without the old file says nothing about it", {
  local_home()
  two_studies()
  log <- new.env()
  log$modal <- character()
  log$note <- character()
  suppressWarnings(shiny::testServer(server_for("S1"), {
    record_session(session, log)
    session$setInputs(studies_rows_selected = 2L, open_study = 1L)
  }))
  expect_false(any(grepl("codelists.yml", log$note)))
})

test_that("the top bar: the study's id whole in an item of its own, its title apart (#1186)", {
  local_home()
  two_studies()
  suppressWarnings(shiny::testServer(server_for("S1"), {
    rv <- session$userData$rv
    rv$meta$title <- "A long title of a study that a narrow window cuts"
    id <- output$open_study_id$html
    expect_match(id, "badge text-bg-light border\">S1<", fixed = TRUE)
    # (its text: the id; the title is only in its hover)
    expect_no_match(gsub(" title=\"[^\"]*\"", "", id), "A long title", fixed = TRUE)
    expect_match(output$open_study_bar$html, "A long title of a study", fixed = TRUE)
    expect_match(output$open_study_bar$html, "text-truncate", fixed = TRUE)
  }))
  expect_match(as.character(app_ui()), "open_study_id", fixed = TRUE)
})
