# The app and the definition files changed outside it (#274 phase 2)

# (slow: its tests write study folders or start the app -- run on CI
# and locally with NOT_CRAN=true, not in CRAN's check)
skip_on_cran()
skip_if_quick()  # slow: not in the quick check of a PR into next (helper.R)

spec_app_study <- function() {
  p <- add_output(new_planner(), "T-1", type = "table", description = "one")
  p <- add_output(p, "T-2", type = "table", description = "two")
  p <- set_sheet_rows(p, "titles", "T-1", data.frame(line = "1", center = "Old title"))
  suppressMessages(new_study("SA-1", planner = p))
}

# an edit of T-1's file (spec/outputs/T-1.yml) in a text editor: its title
t1_file <- function(path) file.path(path, "spec", "outputs", "T-1.yml")
set_title <- function(path, value) {
  f <- t1_file(path)
  o <- tflspec::tfl_read_output(f)
  o$page$titles[["1"]]$center <- value
  tflspec::tfl_write_output(o, f)
}

test_that("files that do not read: the card, no save, write back", {
  local_home()
  s <- spec_app_study()
  writeLines(c("id: [", "kind"), t1_file(s$path))
  shiny::testServer(server_for("SA-1"), {
    rv <- session$userData$rv
    expect_identical(rv$spec$status, "invalid")
    session$setInputs(nav = "study")
    h <- output$spec_card$html
    expect_match(h, "spec/outputs/T-1.yml", fixed = TRUE)
    expect_match(h, "spec_writeback", fixed = TRUE)
    # a save stops: nothing written, the fingerprints as they were
    before <- .read_state("SA-1")$files
    rv$p$outputs$description[1] <- "changed"
    session$setInputs(save = 1)
    expect_identical(.read_state("SA-1")$files, before)
    # written back from the last save: the study reads, the change unsaved
    session$setInputs(spec_writeback = 1)
    expect_identical(rv$spec$status, "same")
    expect_true(all(spec_status("SA-1")$status == "same"))
    expect_identical(rv$p$outputs$description[1], "changed")
    expect_length(list.files(file.path(s$path, "spec", ".rejected")), 1L)
  })
})

test_that("written back with unsaved changes, then saved: what another session saved in between stays", {
  local_home()
  s <- spec_app_study()
  shiny::testServer(server_for("SA-1"), {
    rv <- session$userData$rv
    row <- sheet_rows(rv$p, "titles", "T-1")
    row$output_id <- NULL
    row$center <- "mine"
    rv$p <- set_sheet_rows(rv$p, "titles", "T-1", row)
    # another session: T-2's description, and a report of its own
    b <- suppressMessages(open_study("SA-1"))
    base <- b
    b$planner$outputs$description[2] <- "theirs"
    b$planner <- add_output(b$planner, "T-3", type = "table", description = "their own")
    suppressMessages(save_study(b, base = base))
    # a file changed in an editor stops the save; written back from the last save
    set_title(s$path, "From the file")
    session$setInputs(save = 1)
    title <- function(p) sheet_rows(p, "titles", "T-1")$center
    expect_identical(title(.study_from_state(.read_state("SA-1"))$planner), "Old title")
    session$setInputs(spec_writeback = 1)
    expect_identical(title(rv$p), "mine")
    session$setInputs(save = 2)
    p <- suppressMessages(open_study("SA-1"))$planner
    expect_identical(title(p), "mine")
    now <- p$outputs
    expect_identical(now$description[match(c("T-1", "T-2", "T-3"), now$output_id)], c("one", "theirs", "their own"))
    expect_identical(rv$p$outputs$output_id, now$output_id)

    # the same thing changed by both: the save stops, theirs stays
    rv$p$outputs$description[1] <- "mine again"
    b <- base <- suppressMessages(open_study("SA-1"))
    b$planner$outputs$description[1] <- "theirs again"
    suppressMessages(save_study(b, base = base))
    set_title(s$path, "From the file again")
    session$setInputs(save = 3)
    session$setInputs(spec_writeback = 2)
    session$setInputs(save = 4)
    expect_identical(suppressMessages(open_study("SA-1"))$planner$outputs$description[1], "theirs again")
    expect_identical(rv$p$outputs$description[1], "mine again")
  })
})

test_that("Reading the definition files again takes them in, unsaved changes merged", {
  local_home()
  s <- spec_app_study()
  shiny::testServer(server_for("SA-1"), {
    rv <- session$userData$rv
    expect_identical(rv$spec$status, "same")
    # an unsaved change of another part, then an edit of the file
    rv$p$outputs$description[2] <- "mine"
    set_title(s$path, "From the file")
    session$setInputs(spec_reload = 1)
    expect_identical(rv$spec$status, "adopted")
    expect_identical(sheet_rows(rv$p, "titles", "T-1")$center, "From the file")
    expect_identical(rv$p$outputs$description[2], "mine")
    # saved: both
    session$setInputs(save = 1)
    o <- open_study("SA-1")
    expect_identical(sheet_rows(o$planner, "titles", "T-1")$center, "From the file")
    expect_identical(o$planner$outputs$description[2], "mine")
  })
})

test_that("a save after an outside edit asks to load first; the same part changed: keep which", {
  local_home()
  s <- spec_app_study()
  shiny::testServer(server_for("SA-1"), {
    rv <- session$userData$rv
    rv$p <- set_sheet_rows(rv$p, "titles", "T-1",
                           data.frame(line = "1", center = "Mine"))
    set_title(s$path, "Theirs")
    session$setInputs(save = 1)
    # not saved: the file keeps the outside edit
    st <- spec_status("SA-1")
    expect_identical(st$status[st$file == "spec/outputs/T-1.yml"], "changed")
    session$setInputs(spec_reload_m = 1)
    expect_false(is.null(rv$spec_merge))
    session$setInputs(merge_mine = 1)
    expect_identical(sheet_rows(rv$p, "titles", "T-1")$center, "Mine")
    expect_null(rv$spec_merge)
  })
})

test_that("keeping my changes in a conflict keeps a template report's template", {
  home <- local_home()
  s0 <- suppressMessages(sample_study_copy(home))
  o <- tflspec::tfl_set_report_set(tflspec::tfl_output("T-TPL", "table", label = "Demographics",
                           template = list(name = "tflspec_v1/t_dm_baseline",
                                         args = list(by = "TRT01A", continuous = "AGE", categorical = "SEX"))), "SAF")
  s0$planner <- .spec_add_output(s0$planner, o, label = "Demographics", population = "SAF")
  s <- suppressMessages(save_study(s0, home = home))
  f <- file.path(s$path, "spec", "outputs", "T-TPL.yml")
  shiny::testServer(server_for(s$meta$study_id), {
    rv <- session$userData$rv
    rv$p <- .spec_set_output(rv$p, "T-TPL", .tpl_output(
      rv$p, "T-TPL", list(population = "SAF", by = "TRT01A", continuous = "AGE")))
    rv$p <- set_sheet_rows(rv$p, "titles", "T-TPL", data.frame(line = "1", center = "Mine"))
    x <- tflspec::tfl_read_output(f)
    x$page$titles[["1"]]$center <- "Theirs"
    x$template$args$continuous <- "WEIGHT"
    tflspec::tfl_write_output(x, f)
    session$setInputs(spec_reload = 1)
    expect_false(is.null(rv$spec_merge))
    session$setInputs(merge_mine = 1)
    session$setInputs(save = 1)
    r <- tflspec::tfl_read_output(f)
    expect_identical(r$template$name, "tflspec_v1/t_dm_baseline")
    expect_identical(r$template$args$continuous, "AGE")
  })
})

test_that("a draft made before the files changed is merged on open", {
  home <- local_home()
  s <- spec_app_study()
  d <- open_study("SA-1")
  d$planner$outputs$description[2] <- "drafted"
  .write_draft(d)
  set_title(s$path, "Edited while closed")
  shiny::testServer(server_for("SA-1"), {
    rv <- session$userData$rv
    expect_identical(rv$spec$status, "adopted")
    # asked first (never silently); all parts taken in, then the draft offered
    expect_null(rv$draft)
    session$setInputs(adopt_parts = rv$spec$parts, adopt_ok = 1)
    # offered back: the draft over the files' version
    expect_false(is.null(rv$draft))
    session$setInputs(draft_restore = 1)
    expect_identical(rv$p$outputs$description[2], "drafted")
    expect_identical(sheet_rows(rv$p, "titles", "T-1")$center, "Edited while closed")
  })
})

test_that("Import in the app: the parts shown, the ones checked taken in, a broken copy refused", {
  home <- local_home()
  s <- spec_app_study()
  out <- file.path(home, "copy")
  export_spec_files("SA-1", out)
  g <- t1_file(out)
  set_title(out, "From the copy")
  up <- function(f) data.frame(name = basename(f), size = file.size(f),
                               type = "", datapath = f, stringsAsFactors = FALSE)
  shiny::testServer(server_for("SA-1"), {
    rv <- session$userData$rv
    session$setInputs(spec_import = up(g))
    expect_true(rv$import$preview$ok)
    expect_identical(rv$import$preview$parts, "spec/outputs/T-1.yml")
    session$setInputs(import_parts = "spec/outputs/T-1.yml", import_ok = 1)
    expect_identical(sheet_rows(rv$p, "titles", "T-1")$center, "From the copy")
    # what was taken in stays on the Study tab
    expect_identical(rv$spec$status, "imported")
    expect_match(rv$spec$backup, "^spec/[.]backup/")
    expect_identical(open_study("SA-1")$spec$status, "same")
    expect_true(dir.exists(file.path(s$path, "spec", ".backup")))
    # a copy that does not read: nothing changes
    bad <- file.path(home, "T-1.yml")
    writeLines(c("id: [", "kind"), bad)
    rec <- .read_state("SA-1")$files
    session$setInputs(spec_import = up(bad))
    expect_false(rv$import$preview$ok)
    expect_identical(.read_state("SA-1")$files, rec)
  })
})

test_that("Import definition files: a workbook is refused in one sentence; the app's own zip comes back", {
  skip_if(.xlsx_import, "the import from Excel is on")
  home <- local_home()
  s <- spec_app_study()
  z <- file.path(home, "copy.zip")
  export_spec_files("SA-1", z)
  out <- file.path(home, "copy")
  utils::unzip(z, exdir = out)
  expect_false(file.exists(file.path(out, .flat_xlsx)))
  set_title(out, "From the zip")
  z2 <- file.path(home, "edited.zip")
  zip::zip(z2, list.files(out, recursive = TRUE), root = out)
  book <- file.path(home, "rows.xlsx")
  writexl::write_xlsx(list(toc = data.frame(id = "T-1")), book)
  up <- function(f) data.frame(name = basename(f), size = file.size(f),
                               type = "", datapath = f, stringsAsFactors = FALSE)
  shiny::testServer(server_for("SA-1"), {
    rv <- session$userData$rv
    # a workbook: refused before anything is read
    session$setInputs(spec_import = up(book))
    expect_null(rv$import)
    # the zip of YAML files: taken in
    session$setInputs(spec_import = up(z2))
    expect_true(rv$import$preview$ok)
    expect_identical(rv$import$preview$parts, "spec/outputs/T-1.yml")
    session$setInputs(import_parts = "spec/outputs/T-1.yml", import_ok = 1)
    expect_identical(sheet_rows(rv$p, "titles", "T-1")$center, "From the zip")
  })
})

test_that("a change made outside the app is asked about on open: leave it, or take parts in", {
  local_home()
  s <- spec_app_study()
  set_title(s$path, "Outside")
  shiny::testServer(server_for("SA-1"), {
    rv <- session$userData$rv
    expect_identical(rv$spec$status, "adopted")
    # nothing decided yet: the dialog is up, the files untouched
    expect_length(list.files(file.path(s$path, "spec", ".backup")), 0L)
    # leave the study as it was: the title is the old one again, and the
    # changed file is kept in spec/.backup
    session$setInputs(adopt_leave = 1)
    expect_identical(sheet_rows(rv$p, "titles", "T-1")$center, "Old title")
    expect_identical(rv$spec$status, "imported")
    expect_length(list.files(file.path(s$path, "spec", ".backup")), 1L)
    expect_true(all(spec_status("SA-1")$status == "same"))
  })
  expect_identical(sheet_rows(open_study("SA-1")$planner, "titles", "T-1")$center,
                   "Old title")
})

test_that("Restore from a backup: listed, shown, the study as it is now kept first", {
  home <- local_home()
  s <- spec_app_study()
  out <- file.path(home, "copy")
  export_spec_files("SA-1", out)
  set_title(out, "Second")
  import_spec_files("SA-1", out)
  expect_identical(nrow(list_spec_backups("SA-1")), 1L)
  b <- list_spec_backups("SA-1")$name
  shiny::testServer(server_for("SA-1"), {
    rv <- session$userData$rv
    expect_identical(sheet_rows(rv$p, "titles", "T-1")$center, "Second")
    session$setInputs(restore_open = 1)
    session$setInputs(restore_pick = b, restore_show = 1)
    expect_identical(rv$import$backup, b)
    expect_identical(rv$import$preview$parts, "spec/outputs/T-1.yml")
    session$setInputs(import_parts = "spec/outputs/T-1.yml", import_ok = 1)
    expect_identical(sheet_rows(rv$p, "titles", "T-1")$center, "Old title")
    # the study before the restore is kept too
    expect_identical(nrow(list_spec_backups("SA-1")), 2L)
  })
})

test_that("a file with comments saved from the app: the one before is kept, and said once; a file without them says nothing", {
  local_home()
  s <- spec_app_study()
  f <- t1_file(s$path)
  x <- c("# checked with the statistician", readLines(f, encoding = "UTF-8"))
  writeLines(x, f)
  notes <- character()
  local_mocked_bindings(showNotification = function(ui, ...) notes <<- c(notes, paste(as.character(ui), collapse = " ")),
                        .package = "shiny")
  kept <- function() list.files(file.path(s$path, "spec", ".backup"), recursive = TRUE, pattern = "yml$")
  said <- function() sum(grepl("comments (# ...) in spec/outputs/T-1.yml", notes, fixed = TRUE))
  title <- function(p, id, value) {
    row <- sheet_rows(p, "titles", id)
    row$output_id <- NULL
    if (!nrow(row)) row <- data.frame(line = "1", center = NA_character_)
    row$center <- value
    set_sheet_rows(p, "titles", id, row)
  }
  shiny::testServer(server_for("SA-1"), {
    rv <- session$userData$rv
    # another report's edit: the file stays as it is
    rv$p <- title(rv$p, "T-2", "two")
    session$setInputs(save = 1)
    expect_identical(readLines(f, encoding = "UTF-8"), x)
    expect_identical(said(), 0L)
    n <- length(kept())
    rv$p <- title(rv$p, "T-1", "mine")
    session$setInputs(save = 2)
    expect_false(session$userData$dirty())
    expect_false(any(grepl("#", readLines(f, encoding = "UTF-8"), fixed = TRUE)))
    expect_identical(said(), 1L)
    k <- grep("^comments-.*/outputs/T-1[.]yml$", kept(), value = TRUE)
    expect_length(k, 1L)
    expect_identical(readLines(file.path(s$path, "spec", ".backup", k), encoding = "UTF-8"), x)
    # no comments any more: nothing kept, nothing said
    rv$p <- title(rv$p, "T-1", "mine again")
    session$setInputs(save = 3)
    expect_identical(said(), 1L)
    expect_length(kept(), n + 1L)
  })
  # (one file is no backup of the study)
  expect_false(any(grepl("comments", list_spec_backups("SA-1")$name)))
})

test_that("a comment the app wrote itself, or that goes to another file, keeps no copy and says nothing", {
  root <- withr::local_tempdir()
  put <- function(rel, x) {
    dir.create(dirname(file.path(root, rel)), recursive = TRUE, showWarnings = FALSE)
    writeLines(x, file.path(root, rel))
  }
  kept <- function() basename(list.files(file.path(root, "spec", ".backup"), recursive = TRUE))
  put("spec/adam_meta/define_xml.yml", c("# md5: 0a", "# read from the define.xml", "codelists: {}"))
  put("spec/defaults.yml", c("a: 1", "# read from the define.xml", "b: 2"))
  put("spec/data.yml", c("# a person's", "datasets: []"))
  new <- list("spec/adam_meta/define_xml.yml" = c("# md5: 1b", "# read from the define.xml", "codelists: {A: 1}"),
              "spec/defaults.yml" = "a: 1", "spec/data.yml" = c("# a person's", "datasets: [ADSL]"))
  .keep_commented(root, new)
  expect_identical(kept(), character())
  expect_length(.take_save_notes(root), 0L)
  new[["spec/data.yml"]] <- "datasets: [ADSL]"
  .keep_commented(root, new)
  expect_identical(kept(), "data.yml")
  expect_length(.take_save_notes(root), 1L)
})

test_that("a comment that also stands in another file, or whose file goes with the save, is kept in a copy", {
  root <- withr::local_tempdir()
  put <- function(rel, x) {
    dir.create(dirname(file.path(root, rel)), recursive = TRUE, showWarnings = FALSE)
    writeLines(x, file.path(root, rel))
  }
  kept <- function() sort(basename(list.files(file.path(root, "spec", ".backup"), recursive = TRUE)))
  put("spec/outputs/T-1.yml", c("id: T-1", "# to confirm"))
  put("spec/outputs/T-2.yml", c("id: T-2", "# to confirm"))
  put("spec/outputs/T-3.yml", c("id: T-3", "# mine"))
  t2 <- c("id: T-2", "# to confirm")
  # renamed only: the comment goes along
  .keep_commented(root, list("spec/outputs/T-1.yml" = c("id: T-1", "# to confirm"), "spec/outputs/T-2.yml" = t2,
                             "spec/outputs/T-9.yml" = c("id: T-9", "# mine")), own = function(rel) TRUE)
  expect_identical(kept(), character())
  # T-1 edited, T-3 renamed and edited: written without their comments
  .keep_commented(root, list("spec/outputs/T-1.yml" = c("id: T-1", "a: 1"), "spec/outputs/T-2.yml" = t2,
                             "spec/outputs/T-9.yml" = c("id: T-9", "a: 1")), own = function(rel) TRUE)
  expect_identical(kept(), c("T-1.yml", "T-3.yml"))
  expect_length(.take_save_notes(root), 2L)
  # a file the save leaves where it is keeps its comments itself
  unlink(file.path(root, "spec", ".backup"), recursive = TRUE)
  .keep_commented(root, list("spec/outputs/T-1.yml" = c("id: T-1", "# to confirm"), "spec/outputs/T-2.yml" = t2))
  expect_identical(kept(), character())
})

test_that("two backups in one second are two folders", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "spec"))
  writeLines("study_id: A", file.path(root, "study.yml"))
  at <- as.POSIXct("2026-12-30 03:16:29", tz = "UTC")
  local_mocked_bindings(Sys.time = function() at, .package = "base")
  one <- .back_up_spec(root)
  writeLines("study_id: B", file.path(root, "study.yml"))
  two <- .back_up_spec(root)
  expect_identical(two, paste0(one, "-2"))
  expect_identical(readLines(file.path(one, "study.yml")), "study_id: A")
  expect_identical(readLines(file.path(two, "study.yml")), "study_id: B")
})

test_that("a YAML file's comments, and what only looks like one", {
  expect_identical(.yaml_comments(c(
    "# one", "a: 1  # two", "b: \"x # no\"", "c: 'it''s # no'", "d: a#no", "code: |-", "  # R's own", "", "  x <- 1 # too",
    "  # three", "e: >", "    text # no", "list:", "  - !r |", "      # no", "  - 1 # four", "f: don't # five")),
    c("# one", "# two", "# four", "# five"))
})
