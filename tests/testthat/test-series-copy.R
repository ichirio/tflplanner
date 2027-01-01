# A study's own copy of the templates it uses (R/series_copy.R, moved from
# tflspec, canon 2026-12-01 Q7): tfl_copy_templates(), tfl_template_status(),
# tfl_template_diff(), tfl_recopy_templates(), tfl_series_values_set(), and
# tflspec reading the study's copy only.  Fictional names and data only.

# the package's tflspec_v1 R files, as a copy lists them after series.yml
# ("R/<file>.R"; none in a tflspec before tflspec#1102)
stc_v1_r <- function() {
  d <- system.file("series", "tflspec_v1", "R", package = "tflspec")
  if (!nzchar(d)) return(character())
  paste0("R/", sort(list.files(d, "[.][Rr]$")))
}

# the part files of the package's series, in the order a copy lists them
# (beside series.yml, canon 12-12)
stc_v1_parts <- function() {
  d <- system.file("series", "tflspec_v1", package = "tflspec")
  .copy_part_files[file.exists(file.path(d, .copy_part_files))]
}

stc_root <- function() {
  root <- tempfile("stc")
  dir.create(root)
  root
}

# a source series folder `<root>/src/acme_v1`: series.yml and small templates
stc_source <- function(root) {
  src <- file.path(root, "src")
  d <- file.path(src, "acme_v1", "templates")
  dir.create(d, recursive = TRUE)
  writeLines(c("# acme_v1: a fictional company series", "name: acme_v1", "label: Acme templates",
               "values:", "  # the page", "  max_rows: 30", "  total: false",
               "  total_label: Total", "descriptions:", "  max_rows: The most rows a page holds."),
             file.path(src, "acme_v1", "series.yml"))
  for (t in c("demog", "listing", "ae", "km")) {
    writeLines(c(paste0("template: ", t), paste0("label: Acme ", t), "params: {}"),
               file.path(d, paste0(t, ".yml")))
  }
  src
}

# a study folder with report SPECs naming acme_v1 templates
stc_study <- function(root) {
  st <- file.path(root, "STUDY-X")
  dir.create(file.path(st, "spec", "outputs", "sub"), recursive = TRUE)
  writeLines(c("spec_version: 3", "study_id: STUDY-X"), file.path(st, "study.yml"))
  writeLines(c("id: T-1", "kind: table", "template:", "  name: acme_v1/demog"),
             file.path(st, "spec", "outputs", "T-1.yml"))
  writeLines(c("outputs:", "  - id: L-1", "    kind: listing", "    template: {name: acme_v1/listing}",
               "  - id: F-1", "    kind: figure", "    template: {name: km}"),
             file.path(st, "spec", "outputs", "sub", "L-1.yml"))
  st
}

stc_copy <- function(st, ...) file.path(st, "spec", "series", "acme_v1", ...)

test_that("tfl_copy_templates() copies series.yml once and the templates the reports use", {
  root <- stc_root()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  src <- stc_source(root)
  st <- stc_study(root)
  r <- tfl_copy_templates(st, dir = src)
  expect_identical(names(r), c("series", "template", "file", "from", "md5", "status"))
  expect_identical(r$template, c(NA, "demog", "listing"))
  expect_identical(r$status, rep("copied", 3L))
  expect_identical(r$from[[2L]], file.path(normalizePath(file.path(src, "acme_v1"), winslash = "/"),
                                           "templates", "demog.yml"))
  expect_true(all(file.exists(r$file)))
  expect_identical(readLines(stc_copy(st, "templates", "demog.yml")),
                   readLines(file.path(src, "acme_v1", "templates", "demog.yml")))
  expect_false(file.exists(stc_copy(st, "templates", "ae.yml")))
  # copied.yml: written by tflspec, one entry a file
  cp <- yaml::read_yaml(stc_copy(st, "copied.yml"))
  expect_true(startsWith(readLines(stc_copy(st, "copied.yml"))[1L], "# copied.yml"))
  expect_identical(sort(names(cp)), c("series.yml", "templates/demog.yml", "templates/listing.yml"))
  e <- cp[["templates/demog.yml"]]
  expect_identical(e$from$source, "dir")
  expect_identical(e$from$folder, normalizePath(file.path(src, "acme_v1"), winslash = "/"))
  expect_identical(e$from$template, "demog")
  expect_null(e$from$version)
  expect_identical(e$md5, unname(as.character(tools::md5sum(stc_copy(st, "templates", "demog.yml")))))
  expect_true(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2} ", e$at))

  # never overwrites: a second call finds them present
  writeLines("label: the study's own", stc_copy(st, "templates", "demog.yml"))
  r2 <- tfl_copy_templates(st, dir = src)
  expect_identical(r2$status, rep("present", 3L))
  expect_identical(readLines(stc_copy(st, "templates", "demog.yml")), "label: the study's own")
  # one more, named (the source found again from the folder copied from)
  r3 <- tfl_copy_templates(st, "acme_v1/ae")
  expect_identical(r3$status, c("present", "copied"))
  expect_error(tfl_copy_templates(st, "acme_v1/nope"), "no template acme_v1/nope")
  expect_error(tfl_copy_templates(st, "other_v1/demog"), "no series \"other_v1\"")
  expect_error(tfl_copy_templates(st, "demog"), "write <series>/<name>")
  expect_error(tfl_copy_templates(file.path(root, "none")), "no study folder")
})

test_that("tfl_copy_templates() of the package's series records its version", {
  root <- stc_root()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  st <- file.path(root, "STUDY-P")
  dir.create(st)
  r <- tfl_copy_templates(st, "tflspec_v1/t_summary")
  # (series.yml, the template, and the styles its extends: names, its page
  # and its look: page_standard, style_table)
  # (and its R files, after series.yml)
  expect_identical(r$template, c(NA, stc_v1_r(), stc_v1_parts(), "t_summary", "page_standard", "style_table"))
  expect_true(all(r$status == "copied"))
  cp <- yaml::read_yaml(file.path(st, "spec", "series", "tflspec_v1", "copied.yml"))
  expect_identical(cp[["series.yml"]]$from$source, "package")
  expect_identical(cp[["series.yml"]]$from$version, as.character(utils::packageVersion("tflspec")))
  # no report names a template: nothing to copy
  expect_identical(nrow(tfl_copy_templates(st)), 0L)
})

test_that("a template with several parents (canon 12-07) is copied with all of them", {
  # (`extends: [a, b]`, a block list, one name, a comment, none)
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  ext <- function(lines) {
    writeLines(lines, f)
    .copy_extends_of(f)
  }
  expect_identical(ext(c("name: x", "extends: [page_standard, style_table]")),
                   c("page_standard", "style_table"))
  expect_identical(ext(c("name: x", "extends:", "  - page_standard  # the page",
                         "  - 'style_table'", "params:", "  - a: 1")),
                   c("page_standard", "style_table"))
  expect_identical(ext(c("name: x", "extends: standard_table  # its style")), "standard_table")
  expect_null(ext(c("name: x", "label: X")))
  root <- stc_root()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  st <- file.path(root, "STUDY-M")
  dir.create(st)
  r <- tfl_copy_templates(st, "tflspec_v1/t_summary")
  expect_identical(r$template, c(NA, stc_v1_r(), stc_v1_parts(), "t_summary", "page_standard",
                                 "style_table"))
  # (tflspec reads the copy's chain)
  d <- tflspec:::.tpl_def("tflspec_v1/t_summary", st)
  expect_identical(attr(d, "chain"), c("page_standard", "style_table", "t_summary"))
})

test_that("as: a copy under a new name, a template of the study only", {
  root <- stc_root()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  src <- stc_source(root)
  st <- stc_study(root)
  r <- tfl_copy_templates(st, "acme_v1/demog", as = "demog_wide", dir = src)
  expect_identical(r$template, c(NA, "demog_wide"))
  expect_identical(r$status, c("copied", "copied"))
  expect_true(file.exists(stc_copy(st, "templates", "demog_wide.yml")))
  expect_false(file.exists(stc_copy(st, "templates", "demog.yml")))
  cp <- yaml::read_yaml(stc_copy(st, "copied.yml"))
  expect_identical(cp[["templates/demog_wide.yml"]]$from$template, "demog")
  s <- tfl_template_status(st)
  expect_identical(s$status[s$template %in% "demog_wide"], "same")
  expect_identical(tfl_copy_templates(st, "acme_v1/demog", as = "demog_wide")$status,
                   c("present", "present"))
  expect_error(tfl_copy_templates(st, c("acme_v1/demog", "acme_v1/ae"), as = "x"), "one template")
  expect_error(tfl_copy_templates(st, "acme_v1/demog", as = "Bad-Name"), "`as` is a template's name")
})

test_that("tfl_template_status() gives each copied file's state, all five", {
  root <- stc_root()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  src <- stc_source(root)
  st <- stc_study(root)
  tfl_copy_templates(st, paste0("acme_v1/", c("demog", "listing", "ae", "km")), dir = src)
  s0 <- tfl_template_status(st)
  expect_identical(names(s0), c("series", "template", "file", "from", "copied_at", "status"))
  expect_identical(s0$template, c("series.yml", "ae", "demog", "km", "listing"))
  expect_true(all(s0$status == "same"))
  stmp <- file.path(src, "acme_v1", "templates")
  cat("# the study's note\n", file = stc_copy(st, "templates", "demog.yml"), append = TRUE)
  cat("# a source fix\n", file = file.path(stmp, "listing.yml"), append = TRUE)
  cat("# the study's note\n", file = stc_copy(st, "templates", "ae.yml"), append = TRUE)
  cat("# a source fix\n", file = file.path(stmp, "ae.yml"), append = TRUE)
  unlink(file.path(stmp, "km.yml"))
  s <- tfl_template_status(st)
  got <- stats::setNames(s$status, s$template)
  expect_identical(got, c(series.yml = "same", ae = "both_changed", demog = "study_changed",
                          km = "source_missing", listing = "source_changed"))
  # no copy at all
  empty <- file.path(root, "STUDY-E")
  dir.create(empty)
  expect_identical(nrow(tfl_template_status(empty)), 0L)
})

test_that("line ends alone are no change of a copied file, in the copy or in its source (8-4-4-3)", {
  root <- stc_root()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  src <- stc_source(root)
  ends <- function(f, eol) .write_lf(readLines(f, encoding = "UTF-8"), f, eol = eol)
  files <- function(d) list.files(d, "[.](yml|R)$", recursive = TRUE, full.names = TRUE)
  # recorded with one line end, both files then with the other, in turn
  for (eol in c("\n", "\r\n")) {
    other <- setdiff(c("\n", "\r\n"), eol)
    for (f in files(src)) ends(f, eol)
    st <- file.path(root, paste0("STUDY-", nchar(eol)))
    dir.create(st)
    tfl_copy_templates(st, "acme_v1/demog", dir = src)
    tfl_copy_templates(st, "acme_v1/demog", as = "demog_wide", dir = src)
    copies <- setdiff(files(file.path(st, "spec", "series")), file.path(st, "spec", "series", "acme_v1", "copied.yml"))
    # (the record is the md5 of the bytes copied, as earlier versions wrote it: CRLF's for a CRLF file)
    rec <- .copied_read(file.path(st, "spec", "series"), "acme_v1")
    demog <- grep("/demog[.]yml$", copies, value = TRUE)
    expect_identical(rec[["templates/demog.yml"]]$md5, unname(tools::md5sum(demog)), info = eol)
    expect_identical(any(readBin(demog, "raw", 1e4) == as.raw(13L)), eol == "\r\n")
    expect_identical(unique(tfl_template_status(st)$status), "same", info = eol)
    for (f in copies) ends(f, other)
    s <- tfl_template_status(st)
    expect_setequal(s$template, c("series.yml", "demog", "demog_wide"))
    expect_identical(unique(s$status), "same", info = eol)
    for (f in files(src)) ends(f, other)
    expect_identical(unique(tfl_template_status(st)$status), "same", info = eol)
    # a changed line is a change all the same
    wide <- grep("demog_wide", copies, value = TRUE, fixed = TRUE)
    .write_lf(c(readLines(wide, encoding = "UTF-8"), "# the study's note"), wide, eol = other)
    s <- tfl_template_status(st)
    expect_identical(s$status[s$template == "demog_wide"], "study_changed", info = eol)
    expect_identical(s$status[s$template == "demog"], "same", info = eol)
  }
})

test_that("tfl_template_diff() gives the copy's lines against the source", {
  root <- stc_root()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  src <- stc_source(root)
  st <- stc_study(root)
  tfl_copy_templates(st, "acme_v1/demog", dir = src)
  expect_identical(tfl_template_diff(st, "acme_v1/demog"),
                   c("--- copy", "+++ source", " template: demog", " label: Acme demog", " params: {}"))
  f <- stc_copy(st, "templates", "demog.yml")
  writeLines(c("template: demog", "label: Study demog", "params: {}", "# the study's note"), f)
  expect_identical(tfl_template_diff(st, "acme_v1/demog"),
                   c("--- copy", "+++ source", " template: demog", "-label: Study demog",
                     "+label: Acme demog", " params: {}", "-# the study's note"))
  expect_identical(.line_diff(character(), c("a", "b")), c("+a", "+b"))
  expect_identical(.line_diff(c("a", "b"), character()), c("-a", "-b"))
  expect_error(tfl_template_diff(st, "acme_v1/ae"),
               "tfl_copy_templates(\"", fixed = TRUE)
  unlink(file.path(src, "acme_v1", "templates", "demog.yml"))
  expect_error(tfl_template_diff(st, "acme_v1/demog"), "the source of template acme_v1/demog is missing")
})

test_that("tfl_recopy_templates() copies again, warning when the study's edits are lost", {
  root <- stc_root()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  src <- stc_source(root)
  st <- stc_study(root)
  tfl_copy_templates(st, paste0("acme_v1/", c("demog", "listing")), dir = src)
  cat("# the study's note\n", file = stc_copy(st, "templates", "demog.yml"), append = TRUE)
  cat("# a source fix\n", file = file.path(src, "acme_v1", "templates", "listing.yml"), append = TRUE)
  cat("# a source fix\n", file = file.path(src, "acme_v1", "templates", "demog.yml"), append = TRUE)
  expect_warning(r <- tfl_recopy_templates(st, "acme_v1/demog"), "the study's edits of .* are lost")
  expect_identical(names(r), c("series", "template", "file", "from", "md5", "status"))
  expect_identical(r$status, "recopied")
  expect_identical(readLines(stc_copy(st, "templates", "demog.yml"))[4L], "# a source fix")
  expect_warning(r2 <- tfl_recopy_templates(st, "acme_v1/listing"), NA)
  expect_identical(r2$md5, unname(as.character(tools::md5sum(stc_copy(st, "templates", "listing.yml")))))
  s <- tfl_template_status(st)
  expect_true(all(s$status == "same"))
  expect_error(tfl_recopy_templates(st, "acme_v1/ae"), "is not copied into the study")
})

test_that("tfl_recopy_templates() keeps the old copy in spec/.backup/ and the warning names it", {
  root <- stc_root()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  src <- stc_source(root)
  st <- stc_study(root)
  tfl_copy_templates(st, "acme_v1/demog", dir = src)
  f <- stc_copy(st, "templates", "demog.yml")
  cat("# the study's note\n", file = f, append = TRUE)
  old <- readLines(f)
  cat("# a source fix\n", file = file.path(src, "acme_v1", "templates", "demog.yml"), append = TRUE)
  w <- NULL
  withCallingHandlers(tfl_recopy_templates(st, "acme_v1/demog"),
                      warning = function(c) {
                        w <<- conditionMessage(c)
                        invokeRestart("muffleWarning")
                      })
  kept <- list.files(file.path(st, "spec", ".backup"), "demog[.]yml$", recursive = TRUE,
                     full.names = TRUE)
  expect_length(kept, 1L)
  expect_true(grepl("series/acme_v1/templates/demog.yml$", kept))
  expect_identical(readLines(kept), old)
  expect_true(grepl("kept in .*spec/[.]backup/.*series/acme_v1/templates/demog[.]yml[.]", w))
  # a second recopy in the same second does not replace the first backup
  cat("# a second note\n", file = f, append = TRUE)
  old2 <- readLines(f)
  suppressWarnings(tfl_recopy_templates(st, "acme_v1/demog"))
  kept2 <- list.files(file.path(st, "spec", ".backup"), "demog[.]yml$", recursive = TRUE,
                      full.names = TRUE)
  expect_length(kept2, 2L)
  expect_identical(readLines(kept), old)
  expect_true(any(vapply(kept2, function(k) identical(readLines(k), old2), NA)))
})

test_that("series.yml: a changed values: entry recopied by the id the status gives (#1134)", {
  root <- stc_root()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  src <- stc_source(root)
  st <- stc_study(root)
  tfl_copy_templates(st, "acme_v1/demog", dir = src)
  # the study's own value, then a changed value in the source
  tfl_series_values_set(st, "acme_v1", list(max_rows = 25L))
  f <- file.path(src, "acme_v1", "series.yml")
  writeLines(sub("total_label: Total", "total_label: All Patients", readLines(f), fixed = TRUE), f)
  s <- tfl_template_status(st)
  i <- which(s$template == "series.yml")
  expect_identical(s$status[i], "both_changed")
  id <- paste0(s$series[i], "/", s$template[i])
  expect_true(any(grepl("^[+]  total_label: All Patients$", tfl_template_diff(st, id))))
  expect_warning(r <- tfl_recopy_templates(st, id), "the study's edits of .* are lost")
  expect_identical(r$status, "recopied")
  expect_identical(yaml::read_yaml(stc_copy(st, "series.yml"))$values$total_label, "All Patients")
  expect_true(all(tfl_template_status(st)$status == "same"))
  kept <- list.files(file.path(st, "spec", ".backup"), "series[.]yml$", recursive = TRUE, full.names = TRUE)
  expect_length(kept, 1L)
  expect_identical(yaml::read_yaml(kept)$values$max_rows, 25L)
})

test_that("tfl_recopy_templates() of an identical copy makes no backup", {
  root <- stc_root()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  src <- stc_source(root)
  st <- stc_study(root)
  tfl_copy_templates(st, "acme_v1/demog", dir = src)
  expect_warning(tfl_recopy_templates(st, "acme_v1/demog"), NA)
  expect_false(dir.exists(file.path(st, "spec", ".backup")))
})

test_that("tfl_series_values_set() writes values: in the study's copy, keeping the rest", {
  root <- stc_root()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  src <- stc_source(root)
  st <- stc_study(root)
  expect_error(tfl_series_values_set(st, "acme_v1", list(max_rows = 25L)),
               "tfl_copy_templates(\"", fixed = TRUE)
  tfl_copy_templates(st, "acme_v1/demog", dir = src)
  f <- stc_copy(st, "series.yml")
  crlf <- any(readBin(f, "raw", file.size(f)) == as.raw(13L))
  out <- tfl_series_values_set(st, "acme_v1", list(max_rows = 25L, total_label = NULL,
                                                   any_row_label = "Subjects with at least one event",
                                                   formats = list(n = 0L, p = "xx.x%")))
  expect_identical(out, normalizePath(f, winslash = "/"))
  y <- yaml::read_yaml(f)
  expect_identical(y$values$max_rows, 25L)
  expect_null(y$values$total_label)
  expect_false(y$values$total)
  expect_identical(y$values$any_row_label, "Subjects with at least one event")
  expect_identical(y$values$formats, list(n = 0L, p = "xx.x%"))
  expect_identical(y$descriptions$max_rows, "The most rows a page holds.")
  x <- readLines(f)
  expect_identical(x[1L], "# acme_v1: a fictional company series")
  expect_true("  # the page" %in% x)
  expect_identical(any(readBin(f, "raw", file.size(f)) == as.raw(13L)), crlf)
  # the copy is what a template's !series reads
  expect_identical(tflspec::tfl_series_read("acme_v1", dir = dirname(dirname(f)))$values$max_rows, 25L)
  # values: in flow style is written again as a block
  writeLines(c("name: acme_v1", "values: {max_rows: 30, total: false}"), f)
  tfl_series_values_set(st, "acme_v1", list(total = TRUE))
  expect_identical(yaml::read_yaml(f)$values, list(max_rows = 30L, total = TRUE))
  # (a tag in a flow block stays the tag)
  writeLines(c("name: acme_v1", "values: {max_rows: 30, label: !fixed Total}"), f)
  tfl_series_values_set(st, "acme_v1", list(total = TRUE))
  expect_true(any(grepl("^  label: !fixed .?Total", readLines(f))))
  # no values: yet
  writeLines("name: acme_v1", f)
  tfl_series_values_set(st, "acme_v1", list(total = TRUE))
  expect_identical(yaml::read_yaml(f)$values, list(total = TRUE))
  expect_error(tfl_series_values_set(st, "acme_v1", list(1)), "named list")
})

test_that("a study reads its own copy only; a template not copied stops with the next step", {
  root <- stc_root()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  st <- file.path(root, "STUDY-R")
  dir.create(st)
  writeLines(c("spec_version: 3", "study_id: STUDY-R"), file.path(st, "study.yml"))
  rep <- yaml::yaml.load(paste(c(
    "id: T-1", "kind: table",
    "template:", "  name: tflspec_v1/t_summary", "  population: SAF", "  by: TRT01A",
    "  continuous: [AGE]", "  categorical: [SEX]"), collapse = "\n"))
  expect_error(tflspec::tfl_template_resolve(rep, study = st), "tflspec_v1/t_summary is not copied into the study")
  expect_error(tflspec::tfl_template_resolve(rep, study = st),
               paste0("tfl_copy_templates(\"", normalizePath(st, winslash = "/"), "\", \"tflspec_v1/t_summary\")"),
               fixed = TRUE)
  tfl_copy_templates(st, "tflspec_v1/t_summary")
  tfl_series_values_set(st, "tflspec_v1", list(max_rows_t_summary = 25L))
  f <- file.path(st, "spec", "series", "tflspec_v1", "templates", "t_summary.yml")
  x <- readLines(f)
  x[x == "label: Summary"] <- "label: Summary of STUDY-R"
  writeLines(x, f)
  for (s in list(st, file.path(st, "study.yml"))) {
    out <- tflspec::tfl_template_resolve(rep, study = s)
    expect_identical(attr(out, "args")$max_rows, 25L)
    expect_identical(attr(out, "origins")[["max_rows"]], "series")
    expect_true(is.na(out$label %||% NA))  # (never the template's label)
  }
  # a study given as a list, without its folder: the package's series
  expect_identical(attr(tflspec::tfl_template_resolve(rep, study = list()), "args")$max_rows, 26L)
  # a template of the study only (as)
  tfl_copy_templates(st, "tflspec_v1/t_summary", as = "summary_wide")
  rep$template$name <- "tflspec_v1/summary_wide"
  expect_identical(attr(tflspec::tfl_template_resolve(rep, study = st), "template"), "tflspec_v1/summary_wide")
  expect_true("by" %in% tflspec::tfl_arg_defs(template = "tflspec_v1/summary_wide", study_dir = st)$name)
  expect_error(tflspec::tfl_arg_defs(template = "tflspec_v1/summary_wide"), "no file")
  # (the copy says its own name, as tflspec reads a definition; it is the
  # source as such a copy holds it: the same, no diff)
  f <- file.path(st, "spec", "series", "tflspec_v1", "templates", "summary_wide.yml")
  expect_identical(grep("^name:", readLines(f), value = TRUE), "name: summary_wide")
  s <- tfl_template_status(st)
  expect_identical(s$status[s$template %in% "summary_wide"], "same")
  expect_false(any(grepl("^[-+]name:", tfl_template_diff(st, "tflspec_v1/summary_wide"))))
  # the series.yml copy gone: no fall-back to the source
  unlink(file.path(st, "spec", "series", "tflspec_v1", "series.yml"))
  expect_error(tflspec::tfl_template_resolve(rep, study = st), "series tflspec_v1 is not copied into the study")
})

# ---- a whole series copied into a study (tfl_copy_templates(series =), canon
# 2026-11-24).  Only tflspec_v1's basic templates are named; the series's
# full list is read from its folder, never counted here.

ssc_root <- function() {
  root <- tempfile("ssc")
  dir.create(root)
  root
}

ssc_study <- function(root, id = "STUDY-W") {
  st <- file.path(root, id)
  dir.create(file.path(st, "spec", "outputs"), recursive = TRUE)
  writeLines(c("spec_version: 3", paste0("study_id: ", id)), file.path(st, "study.yml"))
  # (the study's rounding is spec/defaults.yml `force:`, not study.yml `settings:`)
  writeLines(c("force:", "  content:", "    - plan_digits:", "        rounding: sas"),
             file.path(st, "spec", "defaults.yml"))
  st
}

ssc_copy <- function(st, ...) file.path(st, "spec", "series", "tflspec_v1", ...)

ssc_basic <- c("t_summary", "t_hierarchy", "t_shift", "l_records", "f_km")

# the package's tflspec_v1 templates, as its folder has them
ssc_source_templates <- function() {
  d <- system.file("series", "tflspec_v1", "templates", package = "tflspec")
  sort(sub("[.]yml$", "", list.files(d, "[.]yml$")))
}

test_that("series = copies series.yml and every template of the series; each resolves", {
  root <- ssc_root()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  st <- ssc_study(root)
  r <- tfl_copy_templates(st, series = "tflspec_v1")
  expect_identical(names(r), c("series", "template", "file", "from", "md5", "status"))
  expect_identical(r$series, rep("tflspec_v1", nrow(r)))
  expect_true(is.na(r$template[[1L]]))
  expect_identical(r$template[-1L], c(stc_v1_r(), stc_v1_parts(), ssc_source_templates()))
  expect_true(all(ssc_basic %in% r$template))
  expect_identical(unique(r$status), "copied")
  expect_true(all(file.exists(r$file)))
  expect_true(file.exists(ssc_copy(st, "series.yml")))
  src <- system.file("series", "tflspec_v1", package = "tflspec")
  for (t in ssc_basic) {
    expect_identical(readLines(ssc_copy(st, "templates", paste0(t, ".yml"))),
                     readLines(file.path(src, "templates", paste0(t, ".yml"))))
  }
  # copied.yml: the same record as one template's copy, one entry a file
  cp <- yaml::read_yaml(ssc_copy(st, "copied.yml"))
  expect_setequal(names(cp), c("series.yml", stc_v1_r(), stc_v1_parts(),
                               paste0("templates/", ssc_source_templates(), ".yml")))
  expect_identical(cp[["templates/f_km.yml"]]$from$source, "package")
  expect_identical(cp[["templates/f_km.yml"]]$from$template, "f_km")
  expect_identical(cp[["series.yml"]]$from$version, as.character(utils::packageVersion("tflspec")))
  expect_identical(unique(tfl_template_status(st)$status), "same")

  # each is read from the study's copy
  for (t in ssc_basic) {
    expect_true(nrow(tflspec::tfl_arg_defs(template = paste0("tflspec_v1/", t), study_dir = st)) > 0L)
  }
  rep <- yaml::yaml.load(paste(c(
    "id: T-1", "kind: table",
    "template:", "  name: tflspec_v1/t_summary", "  population: SAF", "  by: [TRT01A]",
    "  continuous: [AGE]", "  categorical: [SEX]"), collapse = "\n"))
  out <- tflspec::tfl_template_resolve(rep, study = st)
  expect_identical(attr(out, "template"), "tflspec_v1/t_summary")
})

test_that("series = again keeps every file the study has; nothing is overwritten", {
  root <- ssc_root()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  st <- ssc_study(root)
  first <- tfl_copy_templates(st, series = "tflspec_v1")
  f <- ssc_copy(st, "templates", "t_summary.yml")
  writeLines(c(readLines(f), "# the study's note"), f)
  tfl_series_values_set(st, "tflspec_v1", list(max_rows_t_summary = 25L))
  before <- yaml::read_yaml(ssc_copy(st, "copied.yml"))
  # a template the study removed is copied again; the rest are present
  unlink(ssc_copy(st, "templates", "f_km.yml"))
  again <- tfl_copy_templates(st, series = c("tflspec_v1", "tflspec_v1"))
  expect_identical(again$template, first$template)
  expect_identical(again$status[again$template %in% "f_km"], "copied")
  expect_identical(unique(again$status[!again$template %in% "f_km"]), "present")
  expect_identical(utils::tail(readLines(f), 1L), "# the study's note")
  expect_identical(yaml::read_yaml(ssc_copy(st, "series.yml"))$values$max_rows_t_summary, 25L)
  after <- yaml::read_yaml(ssc_copy(st, "copied.yml"))
  expect_identical(after[["templates/t_summary.yml"]], before[["templates/t_summary.yml"]])
  expect_identical(after[["series.yml"]], before[["series.yml"]])
  s <- tfl_template_status(st)
  expect_identical(s$status[s$template %in% "t_summary"], "study_changed")
})

test_that("series =: an unknown series, a bad name, `as` and a bad type stop clearly", {
  root <- ssc_root()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  st <- ssc_study(root)
  expect_error(tfl_copy_templates(st, series = "nope_v1"), "no series \"nope_v1\" in the series folders")
  expect_error(tfl_copy_templates(st, series = "Bad-Name"), "is not a series name")
  expect_error(tfl_copy_templates(st, series = NA_character_), "`series` is series names")
  expect_error(tfl_copy_templates(st, series = 1), "`series` is series names")
  expect_error(tfl_copy_templates(st, "tflspec_v1/t_summary", as = "summary_wide",
                                  series = "tflspec_v1"), "not with `series`")
  # nothing was copied by a call that stopped
  expect_false(dir.exists(file.path(st, "spec", "series", "nope_v1")))
  expect_false(file.exists(ssc_copy(st, "series.yml")))
  # a series with no templates
  src <- file.path(root, "src")
  dir.create(file.path(src, "empty_v1"), recursive = TRUE)
  writeLines(c("name: empty_v1", "label: Empty"), file.path(src, "empty_v1", "series.yml"))
  expect_error(tfl_copy_templates(st, series = "empty_v1", dir = src), "series empty_v1 has no templates")
})

test_that("a per-template copy and a series copy work together", {
  root <- ssc_root()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  src <- file.path(root, "src")
  dir.create(file.path(src, "acme_v1", "templates"), recursive = TRUE)
  writeLines(c("name: acme_v1", "label: Acme"), file.path(src, "acme_v1", "series.yml"))
  for (t in c("demog", "ae")) {
    writeLines(c(paste0("template: ", t), paste0("label: Acme ", t), "params: {}"),
               file.path(src, "acme_v1", "templates", paste0(t, ".yml")))
  }
  st <- ssc_study(root, "STUDY-B")
  # a report naming an acme_v1 template: with series = and no templates, it is not copied
  writeLines(c("id: T-1", "kind: table", "template:", "  name: acme_v1/demog"),
             file.path(st, "spec", "outputs", "T-1.yml"))
  one <- tfl_copy_templates(st, "tflspec_v1/t_summary")
  # (series.yml, its R files and part files, the template, the styles its chain names)
  expect_identical(one$status, rep("copied", 4L + length(stc_v1_r()) + length(stc_v1_parts())))
  wide <- tfl_copy_templates(st, "tflspec_v1/t_summary", as = "summary_wide")
  # (the chain's styles are there already)
  expect_identical(wide$template, c(NA, stc_v1_r(), stc_v1_parts(), "summary_wide", "page_standard", "style_table"))
  expect_identical(wide$status, c("present", rep("present", length(stc_v1_r()) + length(stc_v1_parts())),
                                  "copied", "present", "present"))
  whole <- tfl_copy_templates(st, series = "tflspec_v1", dir = src)
  expect_identical(whole$status[is.na(whole$template)], "present")
  expect_identical(whole$status[whole$template %in% "t_summary"], "present")
  expect_identical(whole$status[whole$template %in% "f_km"], "copied")
  expect_false("summary_wide" %in% whole$template)
  expect_false(dir.exists(file.path(st, "spec", "series", "acme_v1")))
  # the template given and a series in one call: both, each file once
  both <- tfl_copy_templates(st, c("acme_v1/demog", "tflspec_v1/f_km"), series = "tflspec_v1",
                             dir = src)
  expect_identical(sum(both$template %in% "f_km"), 1L)
  expect_identical(both$status[both$series == "acme_v1"], c("copied", "copied"))
  expect_identical(both$template[both$series == "acme_v1"], c(NA, "demog"))
  expect_false(file.exists(file.path(st, "spec", "series", "acme_v1", "templates", "ae.yml")))
  st_ <- tfl_template_status(st)
  expect_identical(sort(unique(st_$series)), c("acme_v1", "tflspec_v1"))
  expect_true(all(c(ssc_basic, "summary_wide") %in% st_$template[st_$series == "tflspec_v1"]))
  expect_identical(st_$template[st_$series == "acme_v1"], c("series.yml", "demog"))
})

# ---- a retired template's copy; the small helpers ----------------------------------

test_that("a copy of a retired template asked for: the stop names the template to use", {
  st <- withr::local_tempdir()
  expect_error(tfl_copy_templates(st, "tflspec_v1/lab_tox_shift"), "use tflspec_v1/t_shift instead",
               fixed = TRUE)
  expect_error(tfl_copy_templates(st, "tflspec_v1/orr_subgroup"),
               "no replacement yet; use tflspec_v1/t_summary", fixed = TRUE)
})

test_that("a copy of a retired template whose source is gone: the stop says it was retired", {
  root <- withr::local_tempdir()
  st <- file.path(root, "STUDY-R")
  dir.create(st)
  writeLines(c("spec_version: 3", "study_id: STUDY-R"), file.path(st, "study.yml"))
  suppressMessages(invisible(tfl_copy_templates(st, "tflspec_v1/t_summary")))
  sd <- file.path(st, "spec", "series", "tflspec_v1")
  # (the copy made, in an earlier tflspec, from tflspec_v1/demog)
  file.rename(file.path(sd, "templates", "t_summary.yml"), file.path(sd, "templates", "demog.yml"))
  cp <- readLines(file.path(sd, "copied.yml"))
  cp <- sub("^templates/t_summary.yml:", "templates/demog.yml:", cp)
  cp <- sub("template: t_summary$", "template: demog", cp)
  writeLines(cp, file.path(sd, "copied.yml"))
  err <- tryCatch(tfl_template_diff(st, "tflspec_v1/demog"), error = conditionMessage)
  expect_match(err, "the source of template tflspec_v1/demog is missing", fixed = TRUE)
  expect_match(err, "tflspec_v1/demog was retired from the series[^;]*; use tflspec_v1/t_summary instead[.]")
})

test_that(".copy_templates_used(): none is an empty frame; a pair is found once", {
  root <- withr::local_tempdir()
  f1 <- file.path(root, "a.yml")
  f2 <- file.path(root, "b.yml")
  writeLines(c("id: T-1", "kind: table", "content: []"), f1)
  expect_identical(.copy_templates_used(f1),
                   data.frame(series = character(), template = character()))
  writeLines(c("id: T-2", "kind: table", "template: {name: demo_v1/demog}",
               "page: {template: {name: plain}}", "other: {template: {name: [a, c/d]}}"), f2)
  u <- .copy_templates_used(c(f1, f2, f2))
  expect_identical(u, data.frame(series = "demo_v1", template = "demog"))
})

test_that(".copy_md5() is the file's md5, unnamed", {
  root <- withr::local_tempdir()
  f <- file.path(root, "x.txt")
  writeLines("abc", f)
  expect_identical(.copy_md5(f), unname(as.character(tools::md5sum(f))))
  expect_null(names(.copy_md5(f)))
})

test_that("a template's several extends come with it: a flow list or a line each (canon 12-07)", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("name: x", "extends: [page_standard, style_table]  # page, look", "page: {}"), f)
  expect_identical(.copy_extends_of(f), c("page_standard", "style_table"))
  writeLines(c("name: x", "extends:", "  - page_standard", "  # the look", "  - 'style_table'",
               "page: {}"), f)
  expect_identical(.copy_extends_of(f), c("page_standard", "style_table"))
  writeLines(c("name: x", "extends: page_small"), f)
  expect_identical(.copy_extends_of(f), "page_small")
  writeLines("name: x", f)
  expect_null(.copy_extends_of(f))
  # (a layout copied: both its parents, and a report's several names each one)
  d <- withr::local_tempdir()
  writeLines(c("spec_version: 3", "study_id: X-1"), file.path(d, "study.yml"))
  suppressMessages(tfl_copy_templates(d, "tflspec_v1/t_summary"))
  tpl <- file.path(d, "spec", "series", "tflspec_v1", "templates")
  expect_true(all(file.exists(file.path(tpl, c("t_summary.yml", "page_standard.yml",
                                               "style_table.yml")))))
  suppressMessages(tfl_copy_templates(d, "tflspec_v1/page_small+style_figure"))
  expect_true(all(file.exists(file.path(tpl, c("page_small.yml", "style_figure.yml")))))
})

test_that(".copy_templates_used(): a report's several templates are each one", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: T-1", "kind: table",
               "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}"), f)
  expect_identical(.copy_templates_used(f),
                   data.frame(series = "tflspec_v1", template = c("page_standard", "style_table")))
})
