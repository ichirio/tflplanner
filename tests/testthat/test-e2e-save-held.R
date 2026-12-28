# A report whose program cannot be written, in the browser, by the mouse: asked
# before the study is left ("Save and open", "Save and close"); going back keeps
# what was typed, going on saves the other reports and leaves this one's file as it was.
# And [Save] with files that do not read.  Only when asked: TFLPLANNER_E2E=true
# (e2e_spec_app(), helper-e2e-app.R).

held_id <- "T-14-1-3"
other_id <- "F-14-2-3"
held_title <- "Not everything was saved"

# the app's R: the program of `held_id` stops as edited here, not as its file has it
held_code <- sprintf(paste(
  "local({ ns <- asNamespace('tflplanner'); real <- ns$.program_code_last;",
  "unlockBinding('.program_code_last', ns);",
  "assign('.program_code_last', function(p, output_id, ...) if (identical(output_id, '%1$s') &&",
  "grepl(' HELD', p$outputs$description[match(output_id, p$outputs$output_id)], fixed = TRUE))",
  "stop('the program of %1$s stops') else real(p, output_id, ...), ns) });"), held_id)

# a second study to open; the sample study is the one the app starts on
held_two <- function(path) {
  suppressMessages(create_study("S2", series = "tflspec_v1", title = "Another"))
  suppressMessages(open_study(basename(path)))
}
held_file <- function(e, id) file.path(e$path, "spec", "outputs", paste0(id, ".yml"))
held_label <- function(e, id) tflspec::tfl_read_output(held_file(e, id))$label

# the page Make a report, its list of reports in sight (folded on a narrow screen)
held_make <- function(e) {
  e$press("#nav a[data-value=make]")
  e$idle()
  if (e$js("$('.bslib-sidebar-layout:has(.rp-picker)').hasClass('sidebar-collapsed')"))
    e$press(".bslib-sidebar-layout:has(.rp-picker) > .collapse-toggle")
  expect_true(e$wait_for("$('.rp-picker .rp-item').length > 3"))
  e$idle()
}
# a report pressed in the list.  The review, made in the background, draws the
# list again when it ends: a press at that moment falls on a row no longer
# there.  Made once more, and told, until the list keeps its rows when the review ends
held_pick <- function(e, id) {
  for (i in 1:2) {
    e$press(sprintf(".rp-picker .rp-item[data-id=\"%s\"]", id))
    if (e$heard("rp-pick")) return(invisible())
    if (i == 1L) message("a second press was needed on the list's row ", id)
  }
}
# a report chosen, its title's end typed at; `answers`: the buttons of the
# dialogs that choosing it brings
held_type <- function(e, id, text, answers = character()) {
  held_pick(e, id)
  for (a in answers) {
    expect_true(e$wait_for(sprintf("$('.modal.show #%s').length", a)))
    e$press(paste0("#", a))
  }
  # (else what is typed next would go to the report still open)
  if (!e$wait_for(sprintf("rpForm.subject().report.endsWith('|%s')", id)))
    stop(id, " was pressed, open is ", e$js("rpForm.subject().report"))
  e$idle()
  e$press("#step a[data-value=page]")
  e$idle()
  e$press("#description")
  js <- "(() => { const x = document.getElementById('description'); x.setSelectionRange(x.value.length, x.value.length); return document.activeElement === x; })()"
  expect_true(e$js(js))
  e$b$Input$insertText(text = text)
  e$idle()
}
# the held report's text as the server has it: the report opened (the study's
# other edits are saved: no question comes but the one of the report held back)
held_shown <- function(e) {
  held_make(e)
  held_pick(e, held_id)
  e$idle()
  for (a in c("switch_save", "held_go")) if (isTRUE(e$open_dialogs() > 0L)) {
    e$press(paste0("#", a))
    e$idle()
  }
  expect_true(e$wait_for(sprintf("rpForm.subject().report.endsWith('|%s')", held_id)))
  e$idle()
  expect_match(e$js("document.getElementById('description').value"), " HELD", fixed = TRUE)
}

# both reports edited: the one held back typed in first, then the other
held_edits <- function(e) {
  e$idle()
  held_make(e)
  held_type(e, held_id, " HELD")
  # (leaving the report asks too: gone on with, its change stays)
  held_type(e, other_id, " OTHER", c("switch_save", "held_go"))
}
# the dialog of a save that held the report back, and what is on file then
held_asked <- function(e, was, go = "Open anyway") {
  expect_true(e$dialog_ready(held_title))
  expect_match(e$js("$('.modal.show').text()"), sprintf("the program of %s stops", held_id), fixed = TRUE)
  expect_match(e$js("$('.modal.show').text()"), sprintf("Report %s can't be saved: ", held_id), fixed = TRUE)
  expect_match(e$js("$('#held_go').text()"), go, fixed = TRUE)
  expect_true(all(e$bound(c("held_back", "held_go"))))
  # going back is the button at hand, and no busy mark stays over the question
  expect_true(e$wait_for("document.activeElement.id === 'held_back'"))
  expect_true(e$wait_for("!document.documentElement.classList.contains('rp-ring')"))
  expect_match(held_label(e, other_id), " OTHER", fixed = TRUE)
  expect_identical(readLines(held_file(e, held_id)), was)
}
held_back <- function(e) {
  e$press("#held_back")
  expect_true(e$heard("held_back"))
  expect_true(e$wait_for("document.querySelectorAll('.modal.show').length === 0"))
  e$idle()
  expect_match(e$js("$('#open_study_id_go').text()"), basename(e$path), fixed = TRUE)
  held_shown(e)
}

test_that("another study opened with a report that cannot be saved: Go back keeps the text, going on opens it", {
  e <- e2e_spec_app(held_two, held_code)
  was <- readLines(held_file(e, held_id))
  held_edits(e)
  open_other <- function(id) {
    e$press("#nav a[data-value=study]")
    expect_true(e$wait_for("$('#studies tbody tr').length > 1"))
    e$js(sprintf("$('#studies tbody tr').removeAttr('data-e2e').filter((i, r) => $(r).text().includes('%s')).attr('data-e2e', 1); true", id))
    e$press("#studies tbody tr[data-e2e] td:first-child")
    e$idle()
    e$press("#open_study")
    e$idle()
  }
  save_and_open <- function() {
    open_other("S2")
    expect_true(e$dialog_ready(paste(basename(e$path), "has changes that are not saved")))
    e$press("#open_save")
    held_asked(e, was)
  }
  save_and_open()
  held_back(e)
  save_and_open()
  e$press("#held_go")
  expect_true(e$wait_for("$('#open_study_id_go').text().includes('S2')"))
  expect_identical(readLines(held_file(e, held_id)), was)
  # opened again: what was typed is offered back
  open_other(basename(e$path))
  expect_true(e$wait_for("$('.modal.show #draft_restore').length"))
  e$press("#draft_restore")
  e$idle()
  held_shown(e)
  expect_identical(e$twice(), 0L)
})

test_that("tflplanner closed with a report that cannot be saved: Go back keeps the text, going on closes it", {
  e <- e2e_spec_app(held_two, held_code)
  was <- readLines(held_file(e, held_id))
  held_edits(e)
  save_and_close <- function() {
    e$press("#close_app")
    expect_true(e$dialog_ready("Close tflplanner"))
    e$press("#close_save")
    held_asked(e, was, "Close anyway")
  }
  save_and_close()
  held_back(e)
  save_and_close()
  e$press("#held_go")
  for (i in 1:300) if (e$app$is_alive()) Sys.sleep(0.1)
  expect_false(e$app$is_alive())
  expect_identical(readLines(held_file(e, held_id)), was)
  expect_match(held_label(e, other_id), " OTHER", fixed = TRUE)
  # what was typed waits as the draft
  expect_match(.read_draft(basename(e$path))$planner$spec$outputs[[held_id]]$label, " HELD", fixed = TRUE)
})

# the study as an older version saved it, `other_id` with an argument its
# template no longer takes: no file changed since
held_unread <- function(path) {
  rel <- paste0("spec/outputs/", other_id, ".yml")
  y <- readLines(file.path(path, rel), encoding = "UTF-8")
  y <- append(y, "  gone_arg: yes", grep("^  name: ", y)[1L])
  writeLines(y, file.path(path, rel), useBytes = TRUE)
  f <- .state_file(basename(path))
  st <- jsonlite::fromJSON(f, simplifyVector = FALSE)
  st$made_by$tflspec <- "0.0.1"
  st$files[[rel]] <- as.list(.spec_fingerprints(path)[[rel]])
  if (!is.null(st$text[[rel]])) st$text[[rel]] <- as.list(y)
  writeLines(enc2utf8(.json(st)), f, useBytes = TRUE)
}

test_that("[Save] of a study whose files do not read says so, keeps the text, and saves once they are mended", {
  e <- e2e_spec_app(held_unread)
  title <- "The definition files do not read"
  close <- function() {
    e$press(".modal.show .modal-footer button[data-bs-dismiss='modal']")
    expect_true(e$wait_for("document.querySelectorAll('.modal.show').length === 0"))
    e$idle()
  }
  # (said when the study is opened)
  expect_true(e$dialog_ready(title))
  close()
  held_make(e)
  held_type(e, held_id, " TYPED")
  files <- function() tools::md5sum(list.files(file.path(e$path, "spec"), all.files = TRUE, recursive = TRUE, full.names = TRUE))
  was <- files()
  e$press("#save")
  expect_true(e$dialog_ready(title))
  expect_match(e$js("$('.modal.show').text()"), "gone_arg", fixed = TRUE)
  expect_true(e$bound("spec_reload_m"))
  expect_identical(files(), was)
  close()
  expect_match(e$js("document.getElementById('description').value"), " TYPED", fixed = TRUE)
  # the line taken out by hand, the files read again from the dialog
  e$press("#save")
  expect_true(e$dialog_ready(title))
  y <- readLines(held_file(e, other_id), encoding = "UTF-8")
  writeLines(y[!grepl("gone_arg", y, fixed = TRUE)], held_file(e, other_id), useBytes = TRUE)
  e$press("#spec_reload_m")
  expect_true(e$wait_for("document.querySelectorAll('.modal.show').length === 0"))
  e$idle()
  expect_match(e$js("document.getElementById('description').value"), " TYPED", fixed = TRUE)
  e$press("#save")
  for (i in 1:300) if (!grepl(" TYPED", held_label(e, held_id), fixed = TRUE)) Sys.sleep(0.2)
  expect_match(held_label(e, held_id), " TYPED", fixed = TRUE)
  expect_identical(e$twice(), 0L)
})
