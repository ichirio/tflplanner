# A study whose copy of its series is older than the packages: the refusal's
# files are renewed, what the study changed stays, the old files are kept.
# Made-up study (the package's sample); the "old copy" is made by changing
# files of its copy and the record (copied.yml) beside them.

tree_md5 <- function(d) {
  f <- list.files(d, recursive = TRUE, all.files = TRUE, full.names = TRUE)
  stats::setNames(unname(as.character(tools::md5sum(f))), substring(f, nchar(d) + 2L))
}

old_copy_study <- function(forest_changed = FALSE, registered = FALSE, env = parent.frame()) {
  home <- local_home(env)
  s <- suppressMessages(create_sample_study(run = FALSE, study_id = "OLD-001"))
  path <- s$path
  root <- file.path(path, "spec", "series")
  tpl <- file.path(root, "tflspec_v1", "templates")
  ent <- .copied_read(root, "tflspec_v1")
  append <- function(f, line) writeLines(c(readLines(f, warn = FALSE), line), f)
  record <- function(name) {
    k <- paste0("templates/", name, ".yml")
    ent[[k]]$md5 <<- .copy_md5(file.path(tpl, paste0(name, ".yml")))
  }
  # renewable and unreadable now: an old form of the file, the record says it is as copied
  # (the old form had `figure:` at the top of the template)
  ff <- file.path(tpl, "f_forest_hr.yml"); ln <- readLines(ff, warn = FALSE)
  writeLines(base::append(ln, "figure: forest_hr", after = 4L), ff)
  if (!forest_changed) record("f_forest_hr")   # (changed: the record keeps the old md5, the study "changed" it)
  # readable, the source moved on (the record says it is as copied): not needed, so left as it is
  append(file.path(tpl, "f_km.yml"), "# an older line")
  record("f_km")
  # the study's own edit (the source did not move)
  append(file.path(tpl, "t_summary.yml"), "# the study's own note")
  # the study's edit and a source that moved
  append(file.path(tpl, "t_event.yml"), "# the study's own note")
  ent[["templates/t_event.yml"]]$md5 <- "0"
  # a report written in the old way (its parameter was `ref:`): the renewal cannot change a report's own words
  rf <- file.path(path, "spec", "outputs", "F-14-2-4.yml")
  writeLines(sub("^  ref_group:", "  ref:", readLines(rf, warn = FALSE)), rf)
  # no longer shipped: stays
  file.copy(file.path(tpl, "t_shift.yml"), file.path(tpl, "compact.yml"))
  ent[["templates/compact.yml"]] <- ent[["templates/t_shift.yml"]]
  ent[["templates/compact.yml"]]$from$template <- "compact"
  # a file the old copy lacks
  unlink(file.path(tpl, "t_by_visit.yml"))
  ent[["templates/t_by_visit.yml"]] <- NULL
  .copied_write(root, "tflspec_v1", ent)
  if (registered) return(list(path = path, tpl = tpl))
  suppressMessages(unregister_study("OLD-001"))
  unlink(file.path(path, ".tflplanner"), recursive = TRUE)  # a copy made elsewhere: its files are read anew
  list(path = path, tpl = tpl)
}

test_that("the refusal names the file; the plan writes nothing", {
  x <- old_copy_study()
  e <- tryCatch(register_study(x$path), error = function(e) e)
  expect_s3_class(e, "tflplanner_spec_invalid")
  expect_true("spec/series/tflspec_v1/templates/f_forest_hr.yml" %in% e$problems$file)
  before <- tree_md5(x$path)
  pl <- .series_renew_plan(x$path, e$problems)
  expect_identical(tree_md5(x$path), before)
  act <- stats::setNames(pl$action, pl$id)
  expect_identical(act[["tflspec_v1/f_forest_hr"]], "renew")
  expect_identical(act[["tflspec_v1/t_summary"]], "keep")
  expect_identical(act[["tflspec_v1/t_event"]], "both")
  expect_identical(act[["tflspec_v1/compact"]], "gone")
  expect_true(pl$unreadable[pl$id == "tflspec_v1/f_forest_hr"])
})

test_that("renew: the files not changed by the study are renewed, the others stay byte for byte, the old ones are kept", {
  x <- old_copy_study()
  e <- tryCatch(register_study(x$path), error = function(e) e)
  keep <- c("t_summary", "t_event", "compact")
  kept_before <- tree_md5(x$tpl)[paste0(keep, ".yml")]
  f_km_before <- tree_md5(x$tpl)[["f_km.yml"]]
  old_forest <- readLines(file.path(x$tpl, "f_forest_hr.yml"))
  r <- .series_renew(x$path, problems = e$problems)
  expect_true("tflspec_v1/f_forest_hr" %in% r$done)
  expect_false(any(c("tflspec_v1/t_summary", "tflspec_v1/t_event", "tflspec_v1/compact") %in% r$done))
  expect_identical(tree_md5(x$tpl)[paste0(keep, ".yml")], kept_before)
  # only the file the refusal needs is renewed: a readable file of an older version stays (a report that
  # ran with it keeps running), and a file the old copy lacks is not brought along unless a renewed one names it
  expect_identical(r$done, "tflspec_v1/f_forest_hr")
  expect_identical(tree_md5(x$tpl)[["f_km.yml"]], f_km_before)
  expect_false(file.exists(file.path(x$tpl, "t_by_visit.yml")))
  # the report that still names `ref:` is said, by id, with the line now and the line tflspec says
  expect_identical(r$reports$id, "F-14-2-4")
  expect_identical(r$reports$new, sub("ref:", "ref_group:", r$reports$old, fixed = TRUE))
  expect_match(r$reports$old, "^  ref: ")
  # the old files: one folder with a date, under spec/.backup/, not a series
  expect_match(basename(r$backup), "^[0-9]{8}-[0-9]{6}$")
  expect_identical(dirname(r$backup), file.path(x$path, "spec", ".backup"))
  expect_identical(readLines(file.path(r$backup, "series", "tflspec_v1", "templates", "f_forest_hr.yml")), old_forest)
  expect_false(any(grepl("figure: km_curves", readLines(file.path(x$tpl, "f_forest_hr.yml")))))
  expect_false(".backup" %in% list.files(file.path(x$path, "spec", "series")))
  # the study opens, and a save leaves the backup alone
  s <- register_study(x$path)
  expect_s3_class(s, "rtfstudy")
  expect_true(dir.exists(r$backup))
})

# files the reading does not stop at, and the check refuses (what a copy of an earlier version has): the
# colours of the figures' style by their old name; `record`: the copy's record knows them as copied
late_refused <- function(x, record = TRUE) {
  f <- file.path(x$tpl, "style_figure.yml")
  ln <- readLines(f, warn = FALSE)
  stopifnot(any(grepl("^ +colours:", ln)))
  writeLines(sub("^( +)colours:", "\\1colors:", ln), f)
  if (!record) return(invisible())
  root <- dirname(dirname(x$tpl)); ent <- .copied_read(root, "tflspec_v1")
  ent[["templates/style_figure.yml"]]$md5 <- .copy_md5(f)
  .copied_write(root, "tflspec_v1", ent)
}

test_that("a copied file only the check refuses is renewed too, and every report is made; the others stay byte for byte", {
  skip_on_cran()
  x <- old_copy_study()
  late_refused(x)
  e <- tryCatch(register_study(x$path), error = function(e) e)
  # (the reading names the one it stops at)
  expect_false(any(grepl("style_figure", e$problems$file)))
  pl <- .series_renew_plan(x$path, e$problems)
  expect_setequal(pl$id[pl$unreadable], c("tflspec_v1/f_forest_hr", "tflspec_v1/style_figure"))
  before <- tree_md5(x$tpl)
  r <- .series_renew(x$path, problems = e$problems)
  expect_setequal(r$done, c("tflspec_v1/f_forest_hr", "tflspec_v1/style_figure"))
  after <- tree_md5(x$tpl)
  same <- setdiff(names(before), c("f_forest_hr.yml", "style_figure.yml"))
  expect_identical(after[same], before[same])
  expect_identical(nrow(tflspec::.check_copied_files(x$path)), 0L)
  # the lines it names, by hand, then the figures (all on that style) and a table are made
  for (i in seq_len(nrow(r$reports))) {
    f <- file.path(x$path, r$reports$file[i]); ln <- readLines(f, warn = FALSE)
    writeLines(replace(ln, match(r$reports$old[i], ln), r$reports$new[i]), f)
  }
  s <- suppressMessages(register_study(x$path))
  ids <- c("F-14-2-1", "F-14-2-2", "F-14-2-3", "F-14-2-4", "T-14-1-2")
  suppressMessages(run_study(s, ids, wait = TRUE))
  rtf <- list.files(file.path(x$path, "output"), "[.]rtf$", recursive = TRUE)
  for (id in ids) expect_true(any(startsWith(basename(rtf), id)), info = id)
})

test_that("a file only the check refuses that the study changed stays, and may be ticked", {
  x <- old_copy_study()
  late_refused(x, record = FALSE)
  e <- tryCatch(register_study(x$path), error = function(e) e)
  id <- "tflspec_v1/style_figure"
  pl <- .series_renew_plan(x$path, e$problems)
  expect_true(pl$unreadable[pl$id == id])
  expect_identical(pl$action[pl$id == id], "keep")
  expect_false(id %in% .series_renew(x$path, problems = e$problems)$done)
  expect_true(id %in% .series_renew(x$path, aside = id, problems = e$problems)$done)
})

test_that("an older form of the copied templates: the texts say to copy them again, not to change them by hand", {
  x <- old_copy_study()
  e <- tryCatch(register_study(x$path), error = function(e) e)
  expect_match(conditionMessage(e), "do not change them by hand, copy them again", fixed = TRUE)
  s <- list(path = x$path, spec = list(status = "invalid", old_form = TRUE, problems = e$problems))
  m <- tryCatch(.spec_note(s), message = conditionMessage)
  expect_match(m, "do not change them by hand, copy them again", fixed = TRUE)
  # (the R lines, as printed, copy them again)
  code <- parse(text = tail(strsplit(trimws(m), "\n", fixed = TRUE)[[1L]], 2L))
  env <- new.env(parent = asNamespace("tflplanner"))
  suppressWarnings(for (z in as.list(code)) eval(z, env))
  expect_identical(nrow(tflspec::.check_copied_files(x$path)), 0L)
  # a report's own line: nothing about the copy
  expect_null(.copy_again_text("spec/outputs/F-14-2-4.yml", x$path))
  # a template of the study's own, which this version does not ship: by hand
  expect_null(.copy_again_text("spec/series/tflspec_v1/templates/compact.yml", x$path))
})

test_that("a changed file that is itself unreadable is put aside only when named", {
  x <- old_copy_study(forest_changed = TRUE)
  e <- tryCatch(register_study(x$path), error = function(e) e)
  id <- "tflspec_v1/f_forest_hr"
  pl <- .series_renew_plan(x$path, e$problems)
  expect_identical(pl$action[pl$id == id], "keep")
  expect_true(pl$unreadable[pl$id == id])
  r1 <- .series_renew(x$path, problems = e$problems)
  expect_false(id %in% r1$done)
  e2 <- tryCatch(register_study(x$path), error = function(e) e)
  expect_s3_class(e2, "tflplanner_spec_invalid")
  expect_true("spec/series/tflspec_v1/templates/f_forest_hr.yml" %in% e2$problems$file)
  r2 <- .series_renew(x$path, aside = id, problems = e2$problems)
  expect_true(id %in% r2$done)
  expect_true(file.exists(file.path(r2$backup, "series", "tflspec_v1", "templates", "f_forest_hr.yml")))
  expect_s3_class(register_study(x$path), "rtfstudy")
})

test_that("a report on a template that is no longer shipped still previews beside the renewed files", {
  x <- old_copy_study()
  e <- tryCatch(register_study(x$path), error = function(e) e)
  invisible(.series_renew(x$path, problems = e$problems))
  s <- register_study(x$path)
  expect_true(file.exists(file.path(x$tpl, "compact.yml")))
  expect_identical(.series_renew_plan(x$path)$action[.series_renew_plan(x$path)$id == "tflspec_v1/compact"], "gone")
  expect_true(length(s$planner$outputs$output_id) > 0L)
})

test_that("the register dialog offers the renewal, writes nothing until the button, then opens the study", {
  x <- old_copy_study()
  suppressMessages(create_sample_study(run = FALSE, study_id = "OPEN-001"))
  shown <- NULL
  testthat::local_mocked_bindings(showModal = function(ui, session = NULL) shown <<- as.character(ui), .package = "shiny")
  before <- tree_md5(x$path)
  suppressWarnings(shiny::testServer(server_for("OPEN-001"), {
    session$setInputs(reg_path = x$path, reg_ok = 1L)
    expect_identical(session$userData$rv$study$meta$study_id, "OPEN-001")
    expect_match(shown, "f_forest_hr.yml", fixed = TRUE)
    expect_match(shown, "Files renewed", fixed = TRUE)
    expect_match(shown, "t_summary", fixed = TRUE)   # the study's own: stays, named
    expect_match(shown, "spec/.backup/", fixed = TRUE)
    # before the press: the reports that then need other names, with the line to write
    expect_match(shown, "F-14-2-4.yml", fixed = TRUE)
    expect_match(shown, "ref_group:", fixed = TRUE)
    expect_identical(tree_md5(x$path), before)       # nothing written yet
    session$setInputs(renew_ok = 1L)
    expect_identical(session$userData$rv$study$meta$study_id, "OLD-001")
  }))
  expect_true(dir.exists(file.path(x$path, "spec", ".backup")))
})

test_that("a study already registered whose copy does not read: the same offer in its dialog, then it reads again", {
  x <- old_copy_study(registered = TRUE)
  shown <- NULL
  testthat::local_mocked_bindings(showModal = function(ui, session = NULL) shown <<- as.character(ui), .package = "shiny")
  suppressWarnings(shiny::testServer(server_for("OLD-001"), {
    # (what the study's opening says when the packages are newer than its copy: the refusal's problems)
    pr <- data.frame(file = "spec/series/tflspec_v1/templates/f_forest_hr.yml", sheet = NA_character_,
                     severity = "error", message = "`figure`: no longer read", stringsAsFactors = FALSE)
    session$userData$rv$spec <- list(status = "invalid", problems = pr, files = NULL, old_form = TRUE)
    session$setInputs(spec_renew = 1L)
    expect_match(shown, "Files renewed: 1 (f_forest_hr)", fixed = TRUE)
    session$setInputs(renew_ok = 1L)
    expect_false(identical(session$userData$rv$spec$status, "invalid"))
  }))
  expect_true(dir.exists(file.path(x$path, "spec", ".backup")))
})

test_that("after the renewal the lines to change come first, then the dialog that the files do not read, without the overwrite", {
  x <- old_copy_study(registered = TRUE)
  shown <- list()
  testthat::local_mocked_bindings(showModal = function(ui, session = NULL) shown[[length(shown) + 1L]] <<- as.character(ui), .package = "shiny")
  pr <- data.frame(file = "spec/series/tflspec_v1/templates/f_forest_hr.yml", sheet = NA_character_,
                   severity = "error", message = "`figure`: no longer read", stringsAsFactors = FALSE)
  # (F-14-2-4 still writes `ref:`: read again, the files still do not read, of the old form too --
  # as the browser shows; here the reading is made to say it)
  testthat::local_mocked_bindings(
    reload_from_spec = function(...) stop(.spec_invalid_condition(pr, old_form = TRUE)), .package = "tflplanner")
  suppressWarnings(shiny::testServer(server_for("OLD-001"), {
    session$userData$rv$spec <- list(status = "invalid", problems = pr, files = NULL, old_form = TRUE)
    session$setInputs(spec_renew = 1L)
    shown <<- list()
    session$setInputs(renew_ok = 1L)
    expect_identical(session$userData$rv$spec$status, "invalid")
    expect_true(isTRUE(session$userData$rv$spec$old_form))
    # one dialog: the lines to change (the one that says the files do not read waits for its close)
    expect_length(shown, 1L)
    expect_match(shown[[1L]], "Reports that still write something this version no longer reads", fixed = TRUE)
    expect_match(shown[[1L]], "ref_group:", fixed = TRUE)
    expect_match(shown[[1L]], "renew_lines_closed", fixed = TRUE)
    session$setInputs(renew_lines_closed = 1L)
    expect_length(shown, 2L)
    expect_match(shown[[2L]], "The definition files do not read", fixed = TRUE)
    # (the last save is of the old form too: no overwrite with it is offered)
    expect_false(grepl("spec_writeback", shown[[2L]], fixed = TRUE))
    expect_match(shown[[2L]], "spec_reload_m", fixed = TRUE)
  }))
})

test_that("a renewed copy that a report as saved no longer reads with: the lines, then the dialog, its line changed: read", {
  x <- old_copy_study(registered = TRUE)
  # (saved by older packages, its files as recorded: only the renewal changes one)
  sf <- .state_file("OLD-001")
  st <- jsonlite::fromJSON(sf, simplifyVector = FALSE)
  st$files <- `attr<-`(.spec_fingerprints(x$path), "root", NULL)
  st$made_by$tflplanner <- "0.0.2.9100 R 4.6.1; ; 2026-11-01 10:00:00 UTC; unix"
  writeLines(jsonlite::toJSON(st, auto_unbox = TRUE, pretty = TRUE, null = "null"), sf)
  shown <- list()
  testthat::local_mocked_bindings(showModal = function(ui, session = NULL) shown[[length(shown) + 1L]] <<- as.character(ui), .package = "shiny")
  suppressWarnings(shiny::testServer(server_for("OLD-001"), {
    rv <- session$userData$rv
    expect_identical(rv$spec$status, "invalid")
    session$setInputs(spec_renew = 1L)
    shown <<- list()
    session$setInputs(renew_ok = 1L)
    expect_identical(rv$spec$status, "invalid")
    expect_identical(basename(rv$spec$problems$file), "F-14-2-4.yml")
    expect_length(shown, 1L)
    session$setInputs(renew_lines_closed = 1L)
    expect_length(shown, 2L)
    expect_match(shown[[2L]], "The definition files do not read", fixed = TRUE)
    expect_false(grepl("spec_writeback", shown[[2L]], fixed = TRUE))
    rf <- file.path(x$path, "spec", "outputs", "F-14-2-4.yml")
    writeLines(sub("^  ref:", "  ref_group:", readLines(rf, warn = FALSE)), rf)
    session$setInputs(spec_reload_m = 1L)
    expect_false(identical(rv$spec$status, "invalid"))
  }))
})

test_that("a refusal of the files carries whether they are of the old form, and a reading of them again keeps it", {
  x <- old_copy_study(registered = TRUE)
  e <- tryCatch(reload_from_spec("OLD-001"), error = function(e) e)
  expect_s3_class(e, "tflplanner_spec_invalid")
  expect_true(isTRUE(e$old_form))
  expect_false(isTRUE(.spec_invalid_condition(data.frame(file = "a", message = "b"))$old_form))
  # what the dialog is drawn from: the open's status a refusal says, with its reason kept
  pr <- data.frame(file = "a", sheet = NA_character_, severity = "error", message = "b", stringsAsFactors = FALSE)
  sp <- .spec_of_invalid(.spec_invalid_condition(pr, list(old_form = TRUE, not_changed = TRUE, other = 1)), files = NULL)
  expect_identical(sp$status, "invalid")
  expect_true(isTRUE(sp$old_form))
  expect_true(isTRUE(sp$not_changed))
  expect_null(sp$other)
  expect_false(isTRUE(.spec_of_invalid(.spec_invalid_condition(pr))$old_form))
})

# ------------------------------------------------ a report's own `figure:`

test_that("the lines for an old `figure:` block are made from its own text and read back to the same values", {
  old <- c("figure:", "  name: km_curves", "  args:", "    by: TRT01A", "    time: AVAL",
           "    legend: bottom   # kept as written", "    labels: {Drug X: \"薬 X\", Control: 'Ctrl: 1'}",
           "    where: !r PARAMCD == \"TTSKIN\" & SEX %in% c(\"F\", \"M\")",
           "    panels:", "      - {id: 1, text: \"it's, nested\"}")
  r <- .figure_new_lines(old)
  expect_true(r$ok)
  expect_identical(r$new[1:2], c("content:", "  - km_curves:"))
  # the arguments' own lines, moved in, comment and quotes as they were
  expect_true(any(grepl("legend: bottom   # kept as written", r$new, fixed = TRUE)))
  expect_true(any(grepl("labels: {Drug X: \"薬 X\", Control: 'Ctrl: 1'}", r$new, fixed = TRUE)))
  expect_true(any(grepl("!r PARAMCD", r$new, fixed = TRUE)))
  a <- .figure_yaml_read(old)$figure$args
  b <- .figure_yaml_read(r$new)$content[[1L]]$km_curves
  expect_equal(unclass(b$where), unclass(a$where))
  expect_equal(b$labels, a$labels)
  expect_equal(b$panels, a$panels)
  # flow forms
  f <- .figure_new_lines("figure: {name: km_curves, args: {by: TRT01A, time_unit: days}}")
  expect_true(f$ok)
  expect_equal(.figure_yaml_read(f$new)$content[[1L]]$km_curves, list(by = "TRT01A", time_unit = "days"))
  n <- .figure_new_lines("figure: km_curves")
  expect_true(n$ok)
  expect_identical(n$new, c("content:", "  - km_curves: {}"))
})

test_that("every report with an old `figure:` is listed, the content already there is told", {
  x <- old_copy_study()
  out <- file.path(x$path, "spec", "outputs")
  w <- function(id, extra) writeLines(c("spec_version: 3", paste0("id: ", id), "kind: figure",
                                        "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}",
                                        "figure:", "  name: km_curves", "  args:", "    by: TRT01A", extra),
                                      file.path(out, paste0(id, ".yml")))
  w("OLD-A", "tokens: {OUTPUT_TITLE: A}")
  w("OLD-B", c("content:", "  - other: {x: 1}"))
  r <- .figure_old_form(x$path)
  expect_identical(sort(r$id), c("OLD-A", "OLD-B"))
  expect_true(all(r$ok))
  expect_identical(r$has_content[r$id == "OLD-B"], TRUE)
  expect_identical(r$has_content[r$id == "OLD-A"], FALSE)
  # the block ends before the next key
  expect_identical(r$old[[which(r$id == "OLD-A")]], c("figure:", "  name: km_curves", "  args:", "    by: TRT01A"))
  # put the lines of one in its file: the study reads
  f <- file.path(out, "OLD-A.yml")
  l <- readLines(f)
  i <- grep("^figure:", l)
  writeLines(c(l[seq_len(i - 1L)], r$new[[which(r$id == "OLD-A")]], l[-seq_len(i + 3L)]), f)
  expect_false("OLD-A" %in% .figure_old_form(x$path)$id)
})

test_that("the register dialog shows the lines for an old `figure:` report, copyable, and changes nothing", {
  home <- local_home()
  s <- suppressMessages(create_sample_study(run = FALSE, study_id = "FIG-001"))
  suppressMessages(create_sample_study(run = FALSE, study_id = "OPEN-001"))
  writeLines(c("spec_version: 3", "id: OLD-A", "kind: figure",
               "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}",
               "figure:", "  name: km_curves", "  args:", "    by: TRT01A", "    legend: bottom",
               "tokens: {OUTPUT_TITLE: A}"), file.path(s$path, "spec", "outputs", "OLD-A.yml"))
  suppressMessages(unregister_study("FIG-001"))
  unlink(file.path(s$path, ".tflplanner"), recursive = TRUE)
  shown <- NULL
  testthat::local_mocked_bindings(showModal = function(ui, session = NULL) shown <<- as.character(ui), .package = "shiny")
  before <- tree_md5(s$path)
  suppressWarnings(shiny::testServer(server_for("OPEN-001"), {
    session$setInputs(reg_path = s$path, reg_ok = 1L)
    expect_match(shown, "OLD-A.yml", fixed = TRUE)
    expect_match(shown, "  - km_curves:", fixed = TRUE)
    expect_match(shown, "data-copy", fixed = TRUE)
    expect_identical(session$userData$rv$study$meta$study_id, "OPEN-001")
  }))
  expect_identical(tree_md5(s$path), before)
})

test_that("a template a renewed one extends that the old copy lacks is brought along, nothing else", {
  x <- old_copy_study()
  e <- tryCatch(register_study(x$path), error = function(e) e)
  expect_s3_class(e, "tflplanner_spec_invalid")
  root <- file.path(x$path, "spec", "series")
  ent <- .copied_read(root, "tflspec_v1")
  unlink(file.path(x$tpl, "style_figure.yml"))
  ent[["templates/style_figure.yml"]] <- NULL
  .copied_write(root, "tflspec_v1", ent)
  r <- .series_renew(x$path, problems = e$problems)
  expect_true("tflspec_v1/style_figure" %in% r$added)
  expect_true(file.exists(file.path(x$tpl, "style_figure.yml")))
  expect_false(file.exists(file.path(x$tpl, "t_by_visit.yml")))
})

# ------------------------------------------------ nothing changes before the person chooses (7-6-4-3)

test_that("opening an old copy and then cancelling changes nothing in the study folder, nor the registration", {
  x <- old_copy_study()
  suppressMessages(create_sample_study(run = FALSE, study_id = "OPEN-001"))
  before <- tree_md5(x$path)
  # the refusal itself (register from R): the folder as it was, the error names the files
  e <- tryCatch(register_study(x$path), error = function(e) e)
  expect_s3_class(e, "error")
  expect_identical(tree_md5(x$path), before)
  expect_false("OLD-001" %in% list_studies()$study_id)
  # the dialog: shown, then closed with its Cancel (a client-side close: no input reaches the server)
  shown <- NULL
  testthat::local_mocked_bindings(showModal = function(ui, session = NULL) shown <<- as.character(ui), .package = "shiny")
  suppressWarnings(shiny::testServer(server_for("OPEN-001"), {
    session$setInputs(reg_path = x$path, reg_ok = 1L)
    expect_match(shown, "data-bs-dismiss=\"modal\"", fixed = TRUE)
    expect_match(shown, "Cancel", fixed = TRUE)
    expect_identical(session$userData$rv$study$meta$study_id, "OPEN-001")
  }))
  expect_identical(tree_md5(x$path), before)
  expect_false(dir.exists(file.path(x$path, "spec", ".backup")))
  expect_false("OLD-001" %in% list_studies()$study_id)
})

test_that("a report that writes the old name `stats` is said with `rows` on the same line, a comment kept", {
  home <- local_home()
  s <- suppressMessages(create_sample_study(run = FALSE, study_id = "OLD-002"))
  out <- file.path(s$path, "spec", "outputs")
  # a bare rename (the list below the key stays), and a flow list with a comment
  rep <- function(id, rows) writeLines(c(paste0("id: ", id), "kind: table", paste0("label: ", id), "template:",
    "  name: tflspec_v1/t_survival", "  param: OS", "  by: TRT01P", "  population: FAS", rows),
    file.path(out, paste0(id, ".yml")))
  rep("S-1", c("  stats:", "    - events", "    - median"))
  rep("S-2", "  stats: [events, median, hr]   # the rows the DSMB reads")
  r <- .series_renew_reports(s$path)
  expect_identical(r$id, c("S-1", "S-2"))
  expect_identical(r$old, c("  stats:", "  stats: [events, median, hr]   # the rows the DSMB reads"))
  expect_identical(r$new, c("  rows:", "  rows: [events, median, hr]   # the rows the DSMB reads"))
  expect_match(r$message[1L], "`stats` is no longer read: write `rows`", fixed = TRUE)
})
