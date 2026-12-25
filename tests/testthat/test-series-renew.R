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
  old_forest <- readLines(file.path(x$tpl, "f_forest_hr.yml"))
  r <- .series_renew(x$path, problems = e$problems)
  expect_true("tflspec_v1/f_forest_hr" %in% r$done)
  expect_false(any(c("tflspec_v1/t_summary", "tflspec_v1/t_event", "tflspec_v1/compact") %in% r$done))
  expect_identical(tree_md5(x$tpl)[paste0(keep, ".yml")], kept_before)
  # the file the old copy lacked is brought along
  expect_true(file.exists(file.path(x$tpl, "t_by_visit.yml")))
  expect_true("tflspec_v1/t_by_visit" %in% r$added)
  # the report that still names `ref:` is said, by id
  expect_identical(r$reports$id, "F-14-2-4")
  expect_match(r$reports$message, "ref_group", fixed = TRUE)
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
    expect_match(shown, "Files renewed", fixed = TRUE)
    session$setInputs(renew_ok = 1L)
    expect_false(identical(session$userData$rv$spec$status, "invalid"))
  }))
  expect_true(dir.exists(file.path(x$path, "spec", ".backup")))
})
