# Export the definition files, edit the copy, import it back (#274)

imp_study <- function(id = "IM-1") {
  p <- add_output(new_planner(), "T-1", type = "table", description = "one")
  p <- add_output(p, "T-2", type = "table", description = "two")
  p <- set_sheet_rows(p, "titles", "T-1", data.frame(line = "1", center = "Old title"))
  p <- set_sheet_rows(p, "titles", "T-2", data.frame(line = "1", center = "Other"))
  suppressMessages(new_study(id, planner = p))
}

# a report's file of the YAML spec, edited (fn: the tfl_output to the edited one)
edit_output <- function(f, fn) {
  tflspec::tfl_write_output(fn(tflspec::tfl_read_output(f)), f)
}
edit_book <- function(f, sheet, fn) {
  wb <- openxlsx::loadWorkbook(f)
  d <- openxlsx::read.xlsx(wb, sheet)
  d2 <- fn(d)
  openxlsx::deleteData(wb, sheet, cols = seq_len(ncol(d)), rows = seq_len(nrow(d) + 1L),
                       gridExpand = TRUE)
  openxlsx::writeData(wb, sheet, d2)
  openxlsx::saveWorkbook(wb, f, overwrite = TRUE)
}

test_that("the files go out as a folder or a zip: the YAML files and the series copy", {
  home <- local_home()
  s <- imp_study()
  out <- file.path(home, "copy")
  export_spec_files("IM-1", out)
  # (the study's copy of its series too: its look, tflspec#1078)
  want <- c(.spec_files_yaml(s$path), .series_copy_files(s$path), if (.xlsx_import) .flat_xlsx)
  expect_true(any(startsWith(want, "spec/series/")))
  expect_setequal(list.files(out, recursive = TRUE), want)
  z <- file.path(home, "copy.zip")
  export_spec_files("IM-1", z)
  expect_setequal(utils::unzip(z, list = TRUE)$Name, want)
})

test_that("an edited, renamed copy comes back part by part, the old files kept", {
  skip_on_cran()
  home <- local_home()
  s <- imp_study()
  out <- file.path(home, "copy")
  export_spec_files("IM-1", out)
  g <- file.path(home, "mine")
  dir.create(g)
  t1 <- file.path(g, "T-1 edited by me.yml")
  file.copy(file.path(out, "spec", "outputs", "T-1.yml"), t1)
  edit_output(t1, function(o) { o$page$titles[["1"]]$center <- "New title"; o })
  toc <- file.path(g, "my toc.yml")
  y <- yaml::read_yaml(file.path(out, "spec", "toc.yml"))
  y$outputs[[2L]]$label <- "renamed"
  writeLines(yaml::as.yaml(y), toc)
  pv <- preview_spec_import("IM-1", g)
  expect_true(pv$ok)
  expect_setequal(pv$parts, c("spec/toc.yml", "spec/outputs/T-1.yml"))
  # (each file with what changed in it, before and after)
  expect_match(pv$summary[pv$parts == "spec/outputs/T-1.yml"], "Old title \u2192 New title", fixed = TRUE)
  expect_match(pv$summary[pv$parts == "spec/toc.yml"], "outputs: T-2: label: two \u2192 renamed", fixed = TRUE)
  expect_true("T-1" %in% pv$outputs)
  # nothing changed by a preview
  expect_identical(sheet_rows(open_study("IM-1")$planner, "titles", "T-1")$center, "Old title")
  before <- unname(tools::md5sum(file.path(s$path, "spec", "outputs", "T-1.yml")))
  # only the report's file taken in
  r <- import_spec_files("IM-1", g, parts = "spec/outputs/T-1.yml")
  o <- open_study("IM-1")
  expect_identical(o$spec$status, "same")
  expect_identical(sheet_rows(o$planner, "titles", "T-1")$center, "New title")
  expect_identical(o$planner$outputs$description[2], "two")
  # the files as they were, kept before
  expect_true(dir.exists(r$backup))
  expect_identical(unname(tools::md5sum(file.path(r$backup, "spec", "outputs", "T-1.yml"))),
                   before)
  expect_match(r$backup, "spec/[.]backup/[0-9]{8}-[0-9]{6}$")
})

test_that("a copy that does not read changes nothing", {
  home <- local_home()
  s <- imp_study()
  g <- file.path(home, "T-1.yml")
  writeLines(c("id: [", "kind"), g)
  rec <- .read_state("IM-1")$files
  pv <- preview_spec_import("IM-1", g)
  expect_false(pv$ok)
  expect_true(any(grepl("T-1.yml", pv$problems$file, fixed = TRUE)))
  expect_error(import_spec_files("IM-1", g), class = "tflplanner_spec_invalid")
  expect_identical(.read_state("IM-1")$files, rec)
  expect_false(dir.exists(file.path(s$path, "spec", ".backup")))
})

test_that("a workbook, alone or in a zip or folder, stops an import with one sentence naming it", {
  skip_if(.xlsx_import, "the import from Excel is on")
  home <- local_home()
  s <- imp_study()
  out <- file.path(home, "copy")
  export_spec_files("IM-1", out)
  book <- file.path(home, "my rows.xlsx")
  writexl::write_xlsx(list(toc = data.frame(id = "T-1")), book)
  rec <- .read_state("IM-1")$files
  sentence <- "The import from Excel is not available: edit the YAML files or the app."
  # alone
  expect_error(preview_spec_import("IM-1", book), sentence, fixed = TRUE)
  expect_error(import_spec_files("IM-1", book), sentence, fixed = TRUE)
  # in an older zip, beside the YAML files: named, so that it can be taken out
  file.copy(book, out)
  z <- file.path(home, "older.zip")
  zip::zip(z, list.files(out, recursive = TRUE), root = out)
  expect_error(preview_spec_import("IM-1", z), "The workbook my rows.xlsx is in the copy", fixed = TRUE)
  expect_error(import_spec_files("IM-1", z), "or import the YAML files", fixed = TRUE)
  expect_error(import_spec_files("IM-1", out), sentence, fixed = TRUE)
  # taken out, the same copy imports
  unlink(file.path(out, basename(book)))
  expect_true(preview_spec_import("IM-1", out)$ok)
  expect_identical(.read_state("IM-1")$files, rec)
  expect_false(dir.exists(file.path(s$path, "spec", ".backup")))
})

test_that("the exported zip holds YAML only, comes back unchanged, and with an edited file", {
  skip_if(.xlsx_import, "the import from Excel is on")
  home <- local_home()
  s <- imp_study()
  z <- file.path(home, "copy.zip")
  export_spec_files("IM-1", z)
  expect_false(any(grepl("[.]xlsx$", utils::unzip(z, list = TRUE)$Name)))
  # unchanged: nothing differs
  pv <- preview_spec_import("IM-1", z)
  expect_true(pv$ok)
  expect_length(pv$parts, 0L)
  # edited
  out <- file.path(home, "copy")
  utils::unzip(z, exdir = out)
  edit_output(file.path(out, "spec", "outputs", "T-1.yml"),
              function(o) { o$page$titles[["1"]]$center <- "From the zip"; o })
  z2 <- file.path(home, "edited.zip")
  zip::zip(z2, list.files(out, recursive = TRUE), root = out)
  pv <- preview_spec_import("IM-1", z2)
  expect_identical(pv$parts, "spec/outputs/T-1.yml")
  import_spec_files("IM-1", z2)
  expect_identical(sheet_rows(open_study("IM-1")$planner, "titles", "T-1")$center, "From the zip")
  # a YAML file alone
  one <- file.path(home, "T-2 mine.yml")
  file.copy(file.path(out, "spec", "outputs", "T-2.yml"), one)
  edit_output(one, function(o) { o$page$titles[["1"]]$center <- "Alone"; o })
  import_spec_files("IM-1", one)
  expect_identical(sheet_rows(open_study("IM-1")$planner, "titles", "T-2")$center, "Alone")
})

test_that("a backup is restored as before: the import's own copy of the files, no workbook in it", {
  home <- local_home()
  s <- imp_study()
  g <- file.path(home, "T-1.yml")
  out <- file.path(home, "copy")
  export_spec_files("IM-1", out)
  file.copy(file.path(out, "spec", "outputs", "T-1.yml"), g)
  edit_output(g, function(o) { o$page$titles[["1"]]$center <- "Changed"; o })
  r <- import_spec_files("IM-1", g)
  expect_identical(sheet_rows(open_study("IM-1")$planner, "titles", "T-1")$center, "Changed")
  b <- list_spec_backups("IM-1")$name
  expect_length(b, 1L)
  pv <- preview_spec_backup("IM-1", b)
  expect_true(pv$ok)
  expect_identical(pv$parts, "spec/outputs/T-1.yml")
  restore_spec_backup("IM-1", b)
  expect_identical(sheet_rows(open_study("IM-1")$planner, "titles", "T-1")$center, "Old title")
})

test_that("the flat workbook comes back: its rows into the YAML files", {
  skip_if(!.xlsx_import, "the import from Excel is off (tflspec#1473; .xlsx_import)")
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  home <- local_home()
  s <- imp_study()
  out <- file.path(home, "copy")
  export_spec_files("IM-1", out)
  x <- file.path(out, .flat_xlsx)
  edit_book(x, "titles", function(d) { d$center[d$output_id %in% "T-2"] <- "From Excel"; d })
  pv <- preview_spec_import("IM-1", x)
  expect_true(pv$ok)
  expect_true("spec/outputs/T-1.yml" %in% pv$parts)
  import_spec_files("IM-1", x)
  expect_identical(sheet_rows(open_study("IM-1")$planner, "titles", "T-2")$center, "From Excel")
})

test_that("the workbooks of an earlier tflplanner are converted on import", {
  skip_if(!.xlsx_import, "the import from Excel is off (tflspec#1473; .xlsx_import)")
  skip_on_cran()
  skip_if_not_installed("openxlsx")
  home <- local_home()
  s <- imp_study()
  # the study's definition as the workbooks of before the YAML spec
  old <- file.path(home, "old")
  old_books_write(set_sheet_rows(s$planner, "titles", "T-1",
                                 data.frame(line = "1", center = "From the old workbook")),
                  old)
  pv <- preview_spec_import("IM-1", old)
  expect_true(pv$ok)
  expect_true("spec/outputs/T-1.yml" %in% pv$parts)
  import_spec_files("IM-1", old)
  o <- open_study("IM-1")
  expect_identical(sheet_rows(o$planner, "titles", "T-1")$center, "From the old workbook")
  # the study is still the YAML spec only
  expect_length(list.files(file.path(s$path, "spec"), "\\.(xlsx|json)$"), 0L)
})

test_that("a filter that is not R stops the import at its report", {
  skip_on_cran()
  home <- local_home()
  suppressMessages(sample_study_copy())
  out <- file.path(home, "copy")
  export_spec_files("SAMPLE-01", out)
  x <- file.path(out, "spec", "outputs", "T-14-1-1.yml")
  edit_output(x, function(o) { o$ard$analyses[[2L]]$where <- tflspec::tfl_r("AGE >"); o })
  pv <- preview_spec_import("SAMPLE-01", x)
  expect_false(pv$ok)
  p <- pv$problems[pv$problems$column %in% "where", ]
  expect_identical(p$file, "spec/outputs/T-14-1-1.yml")
  expect_identical(p$sheet, "analyses")
  expect_match(p$message, "R cannot read it")
  expect_error(import_spec_files("SAMPLE-01", x), class = "tflplanner_spec_invalid")
  # and the same put in spec/ directly: not taken in on open
  file.copy(x, file.path(studies_root(), "SAMPLE-01", "spec", "outputs", "T-14-1-1.yml"),
            overwrite = TRUE)
  o <- suppressMessages(open_study("SAMPLE-01"))
  expect_identical(o$spec$status, "invalid")
  expect_true("where" %in% o$spec$problems$column)
})

test_that("the sample study takes in a title edited in its exported zip, as the app imports it", {
  skip_on_cran()
  skip_if_quick()
  home <- local_home()
  s <- suppressMessages(sample_study_copy())
  # (the app sets no tflplanner.series: a study read from its state has
  # only its folder's copy of its series to say it -- the save of the
  # import stopped with "The planner's study has no series")
  withr::local_options(tflplanner.series = NULL)
  z <- file.path(home, "copy.zip")
  export_spec_files("SAMPLE-01", z)
  g <- file.path(home, "copy")
  utils::unzip(z, exdir = g)
  expect_true(file.exists(file.path(g, "spec", "series", "tflspec_v1", "series.yml")))
  edit_output(file.path(g, "spec", "outputs", "T-14-1-1.yml"), function(o) {
    o$page$titles[["1"]]$center <- "Edited title"
    o
  })
  # (the YAML files, not the flat workbook: it is taken only when edited after them)
  unlink(file.path(g, .flat_xlsx))
  z2 <- file.path(home, "edited.zip")
  zip::zip(normalizePath(z2, "/", mustWork = FALSE), list.files(g, recursive = TRUE), root = g)
  pv <- preview_spec_import("SAMPLE-01", z2)
  expect_true(pv$ok)
  expect_identical(pv$parts, "spec/outputs/T-14-1-1.yml")
  # (the same study's copy of its series: no part of its own)
  expect_false(.series_part %in% pv$parts)
  r <- import_spec_files("SAMPLE-01", z2)
  expect_true(dir.exists(r$backup))
  o <- suppressMessages(open_study("SAMPLE-01"))
  expect_identical(o$spec$status, "same")
  expect_true("Edited title" %in% sheet_rows(o$planner, "titles", "T-14-1-1")$center)
  saved <- tflspec::tfl_read_output(file.path(s$path, "spec", "outputs", "T-14-1-1.yml"))
  expect_true("Edited title" %in% unlist(lapply(saved$page$titles, `[[`, "center")))
})

test_that("a copy's series is a part of its own: taken whole, kept in the backup", {
  skip_on_cran()
  home <- local_home()
  s <- imp_study()
  out <- file.path(home, "copy")
  export_spec_files("IM-1", out)
  std <- file.path("spec", "series", "tflspec_v1", "series.yml")
  expect_true(file.exists(file.path(out, std)))
  was <- readLines(file.path(s$path, std))
  cat("# the copy's look\n", file = file.path(out, std), append = TRUE)
  unlink(file.path(out, .flat_xlsx))
  pv <- preview_spec_import("IM-1", out)
  expect_true(pv$ok)
  expect_identical(pv$parts, .series_part)
  expect_match(pv$summary, "tflspec_v1 \u2192 tflspec_v1 (1 file differs)", fixed = TRUE)
  # not checked: the study's copy stays
  import_spec_files("IM-1", out, parts = "spec/toc.yml")
  expect_identical(readLines(file.path(s$path, std)), was)
  # checked: the copy's, the study's kept in the backup
  r <- import_spec_files("IM-1", out)
  expect_identical(r$spec$parts, .series_part)
  expect_identical(utils::tail(readLines(file.path(s$path, std)), 1L), "# the copy's look")
  expect_identical(readLines(file.path(r$backup, std)), was)
  expect_identical(preview_spec_import("IM-1", out)$parts, character())
})

test_that("an import whose save stops leaves the study and no backup", {
  skip_on_cran()
  home <- local_home()
  s <- imp_study()
  out <- file.path(home, "copy")
  export_spec_files("IM-1", out)
  std <- file.path("spec", "series", "tflspec_v1", "series.yml")
  was <- readLines(file.path(s$path, std))
  cat("# the copy's look\n", file = file.path(out, std), append = TRUE)
  unlink(file.path(out, .flat_xlsx))
  edit_output(file.path(out, "spec", "outputs", "T-1.yml"), function(o) {
    o$page$titles[["1"]]$center <- "New title"
    o
  })
  # (stopped after the save wrote: the copy's series too are put back)
  taken <- NULL
  with_mocked_bindings(
    expect_error(import_spec_files("IM-1", out), "the save stopped"),
    .save_step = function(name) {
      if (name != "before commit") return()
      taken <<- readLines(file.path(s$path, std))
      stop("the save stopped")
    })
  expect_false(identical(taken, was))
  expect_false(dir.exists(file.path(s$path, "spec", ".backup")))
  expect_identical(readLines(file.path(s$path, std)), was)
  expect_identical(sheet_rows(open_study("IM-1")$planner, "titles", "T-1")$center, "Old title")
})

test_that("a backup that cannot be made whole stops the import before a file is written over", {
  home <- local_home()
  s <- imp_study()
  g <- file.path(home, "T-1.yml")
  out <- file.path(home, "copy")
  export_spec_files("IM-1", out)
  file.copy(file.path(out, "spec", "outputs", "T-1.yml"), g)
  edit_output(g, function(o) { o$page$titles[["1"]]$center <- "Changed"; o })
  f <- .spec_files(s$path)
  was <- tools::md5sum(file.path(s$path, f))
  # (a file where the backups' folder would be)
  writeLines("in the way", file.path(s$path, "spec", ".backup"))
  expect_error(suppressWarnings(import_spec_files("IM-1", g)), "Could not keep a copy of", fixed = TRUE)
  expect_identical(tools::md5sum(file.path(s$path, f)), was)
  expect_identical(sheet_rows(open_study("IM-1")$planner, "titles", "T-1")$center, "Old title")
})
