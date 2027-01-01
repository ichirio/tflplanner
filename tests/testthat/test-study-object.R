# The study's own parts are objects (tflplanner#1513, step 4): a screen changes the
# study's object, a save writes the lines of what changed, nothing of the file's
# comments or other keys is lost, and the view's study facts are made from the
# object.  Each field: changed, emptied, saved, opened again.  Fictional data only.

skip_if_quick()

so_study <- function(env = parent.frame(), data = NULL) {
  local_home(env)
  s <- suppressMessages(sample_study_copy())
  # comments and a key of the person's own in study.yml and options.yml
  f <- file.path(s$path, "study.yml")
  x <- readLines(f, encoding = "UTF-8", warn = FALSE)
  writeLines(c("# the person's note on the study", x, "# a note at the end"), f, useBytes = TRUE)
  if (!is.null(data)) writeLines(data, file.path(s$path, "spec", "data.yml"), useBytes = TRUE)
  # (a file written by hand is taken in by reading the spec again)
  if (!is.null(data)) return(suppressMessages(reload_from_spec(s$meta$study_id)))
  suppressMessages(open_study(s$meta$study_id))
}

so_files <- function(s) {
  root <- s$path
  f <- c("study.yml", file.path("spec", c("data.yml", "options.yml", "defaults.yml", "toc.yml")))
  f <- f[file.exists(file.path(root, f))]
  stats::setNames(lapply(f, function(r) readLines(file.path(root, r), encoding = "UTF-8", warn = FALSE)), f)
}

# a view's rows with one more
so_add <- function(d, ...) {
  new <- d[NA_integer_, , drop = FALSE]
  v <- list(...)
  for (n in names(v)) new[[n]] <- v[[n]]
  rbind(d, new)
}

# the study's object in memory is what its files give when read
so_same <- function(s) expect_identical(s$planner$spec$study, .spec_load(s$path)$study)

# the study changed by `edit`, saved, and opened again: the files and the study
so_cycle <- function(s, edit) {
  before <- so_files(s)
  s$planner <- edit(s$planner)
  s <- suppressMessages(save_study(s))
  after <- so_files(s)
  again <- suppressMessages(open_study(s$meta$study_id))
  so_same(s)
  so_same(again)
  list(study = s, again = again, before = before, after = after,
       changed = names(after)[!vapply(names(after), function(n) identical(after[[n]], before[[n]]), NA)])
}

test_that("a study token: changed, emptied, saved, opened again; only study.yml's lines change, its comments stay", {
  s <- so_study()
  r <- so_cycle(s, function(p) set_study_token(p, "COMPANY", "Fictional Pharma"))
  expect_identical(r$changed, "study.yml")
  expect_identical(study_token(r$again$planner, "COMPANY"), "Fictional Pharma")
  expect_true("# the person's note on the study" %in% r$after[["study.yml"]])
  expect_true("# a note at the end" %in% r$after[["study.yml"]])
  r2 <- so_cycle(r$again, function(p) set_study_token(p, "COMPANY", NA))
  expect_true(is.na(study_token(r2$again$planner, "COMPANY")))
  expect_identical(r2$changed, "study.yml")
  expect_true("# a note at the end" %in% r2$after[["study.yml"]])
})

test_that("the treatment variable and the setup code: changed, emptied, saved, opened again", {
  s <- so_study()
  r <- so_cycle(s, function(p) set_study_settings(p, treatment = "TRT01P"))
  expect_identical(r$changed, "study.yml")
  expect_identical(.study_setting(r$again$planner, "treatment"), "TRT01P")
  r <- so_cycle(r$again, function(p) set_study_settings(p, treatment = ""))
  expect_true(is.na(.study_setting(r$again$planner, "treatment")))
  r <- so_cycle(r$again, function(p) set_study_setup_text(p, "library(dplyr)"))
  expect_identical(study_setup_text(r$again$planner), "library(dplyr)")
  expect_true("# a note at the end" %in% r$after[["study.yml"]])
  r <- so_cycle(r$again, function(p) set_study_setup_text(p, ""))
  expect_true(is.na(study_setup_text(r$again$planner)))
})

test_that("the rounding is options.yml's: its other lines stay", {
  s <- so_study()
  f <- file.path(s$path, "spec", "options.yml")
  writeLines(c("# the company's words", "spec_version: 3", "rounding: sas", "tokens:", "  COMPANY: Fictional Pharma"), f)
  s <- suppressMessages(open_study(s$meta$study_id))
  r <- so_cycle(s, function(p) set_study_settings(p, rounding = "r"))
  expect_identical(r$changed, "spec/options.yml")
  expect_true("# the company's words" %in% r$after[["spec/options.yml"]])
  expect_identical(.forced_rounding(r$again$planner), "r")
})

test_that("a dataset's path is the study's object: data.yml's own line changes", {
  s <- so_study()
  d <- ard_rows(s$planner, "datasets", "")
  d$path[d$dataset == "ADVS"] <- "data/adam/advs2.rds"
  r <- so_cycle(s, function(p) set_ard_rows(p, "datasets", "", d))
  expect_identical(r$changed, "spec/data.yml")
  expect_identical(ard_rows(r$again$planner, "datasets", "")$path[d$dataset == "ADVS"], "data/adam/advs2.rds")
  # (the other datasets' lines as they were)
  gone <- setdiff(r$before[["spec/data.yml"]], r$after[["spec/data.yml"]])
  expect_identical(gone, "    path: data/adam/advs.rds")
})

test_that("a population: its label changed, then a row emptied and one added; data.yml's own lines change, the screen shows what the file says", {
  s <- so_study()
  d <- ard_rows(s$planner, "populations", "")
  expect_gt(nrow(d), 1L)
  d$label[1L] <- "A changed label"
  r <- so_cycle(s, function(p) set_ard_rows(p, "populations", "", d))
  expect_identical(r$changed, "spec/data.yml")
  expect_identical(ard_rows(r$again$planner, "populations", "")$label[1L], "A changed label")
  expect_true(any(grepl("label: A changed label", r$after[["spec/data.yml"]], fixed = TRUE)))
  # (only the changed line is another: the rest of the file as it was)
  expect_length(setdiff(r$after[["spec/data.yml"]], r$before[["spec/data.yml"]]), 1L)
  # a row taken away
  d2 <- d[-nrow(d), , drop = FALSE]
  r <- so_cycle(r$again, function(p) set_ard_rows(p, "populations", "", d2))
  expect_identical(r$changed, "spec/data.yml")
  expect_identical(nrow(ard_rows(r$again$planner, "populations", "")), nrow(d2))
  expect_identical(ard_rows(r$again$planner, "populations", ""), ard_rows(r$study$planner, "populations", ""))
})

test_that("an entry nobody touched stays as it is: a population's where map, a comment; a renamed id and a new order keep their entry", {
  # (the sample's data.yml with one population's condition as a map, a comment above a dataset and at the end of a line)
  by_hand <- function(x) {
    x <- unlist(lapply(x, function(l) {
      if (identical(l, "    where: !r SAFFL == \"Y\"")) return(c("    where:", "      SAFFL: Y"))
      if (identical(l, "  - dataset: ADSL")) return(c("  # the subject-level data", l))
      if (identical(l, "    label: Safety Analysis Set")) return(paste0(l, "   # the SAP"))
      l
    }))
    x
  }
  f <- system.file("sample", "SAMPLE-01", "spec", "data.yml", package = "tflplanner", mustWork = TRUE)
  txt <- by_hand(readLines(f, encoding = "UTF-8", warn = FALSE))
  expect_true(all(c("      SAFFL: Y", "  # the subject-level data", "    label: Safety Analysis Set   # the SAP") %in% txt))
  s <- so_study(data = txt)
  d <- ard_rows(s$planner, "populations", "")
  expect_identical(d$population_id, c("SAF", "SCRF", "ENR"))
  d$label[d$population_id == "SCRF"] <- "Screen failures"
  r <- so_cycle(s, function(p) set_ard_rows(p, "populations", "", d))
  after <- r$after[["spec/data.yml"]]
  expect_identical(setdiff(after, txt), "    label: Screen failures")
  expect_identical(setdiff(txt, after), "    label: Screen Failures")
  # (the map where of the one nobody touched, comment and all)
  expect_true(all(c("    where:", "      SAFFL: Y", "    label: Safety Analysis Set   # the SAP", "  # the subject-level data") %in% after))
  # a renamed id: its entry, where map and all (not saved: a report still names the old id)
  p <- r$again$planner
  d <- ard_rows(p, "populations", "")
  d$population_id[d$population_id == "SAF"] <- "SAFX"
  q <- set_ard_rows(p, "populations", "", d)
  now <- q$spec$text[["spec/data.yml"]]
  expect_identical(setdiff(now, after), "  - id: SAFX")
  expect_true(all(c("    where:", "      SAFFL: Y", "    label: Safety Analysis Set   # the SAP") %in% now))
  # a new order: the same lines, the entries in the new order
  d <- ard_rows(p, "populations", "")
  q <- set_ard_rows(p, "populations", "", d[rev(seq_len(nrow(d))), , drop = FALSE])
  expect_setequal(q$spec$text[["spec/data.yml"]], after)
  expect_identical(ard_rows(q, "populations", "")$population_id, c("ENR", "SCRF", "SAF"))
  # a row taken away and one added
  q <- set_ard_rows(p, "populations", "", rbind(d[-2L, , drop = FALSE], transform(d[1L, , drop = FALSE], population_id = "NEWP", label = "A new set", where = NA)))
  now <- q$spec$text[["spec/data.yml"]]
  expect_false(any(grepl("Screen failures", now, fixed = TRUE)))
  expect_true(all(c("    where:", "      SAFFL: Y", "  - id: NEWP", "    label: A new set") %in% now))
})

test_that("the ADaM levels' setting is the study's object: set, emptied, saved, opened again", {
  s <- so_study()
  st <- ard_rows(s$planner, "study", "")
  st$value[st$key == "adam_levels"] <- NA
  r <- so_cycle(s, function(p) set_ard_rows(p, "study", "", st))
  expect_identical(ard_rows(r$again$planner, "study", ""), ard_rows(r$study$planner, "study", ""))
  expect_true("# a note at the end" %in% r$after[["study.yml"]])
})

test_that("the study's view facts are made from the object, and nobody in R/ assigns them", {
  assigns <- "(\\$ard\\$(datasets|populations)|\\$ard\\[\\[\"(datasets|populations)\"\\]\\]|\\$study\\[\\[\"(treatment|rounding|adam_levels)[a-z_]*\"\\]\\]|\\$setup) *<-"
  src <- list.files(testthat::test_path("..", "..", "R"), "[.]R$", full.names = TRUE)
  if (length(src)) {
    src <- src[!basename(src) %in% c("study_object.R")]
    code <- unlist(lapply(src, function(f) {
      x <- readLines(f, encoding = "UTF-8", warn = FALSE)
      paste0(basename(f), ":", seq_along(x), ": ", x)
    }))
    code <- code[!grepl("^[^:]*:[0-9]+: *#", code)]
    hit <- grepl(assigns, code)
    # (the view made from a state or a spec: read in, not a screen's write)
    allowed <- "^(home|planner|study_merge|sample)[.]R:"
    expect_identical(code[hit & !grepl(allowed, code)], character())
  } else {
    # (an installed package has no R/ sources: the same over the namespace's
    # functions, the allowed files' ones by name)
    ns <- asNamespace("tflplanner")
    fns <- Filter(function(n) is.function(get(n, ns)), ls(ns, all.names = TRUE))
    hit <- Filter(function(n) {
      any(grepl(assigns, deparse(get(n, ns), width.cutoff = 500L)))
    }, fns)
    allowed <- c(".planner_from_sheets", ".planner_from_state", ".renamed_outputs",
                 ".sample_place_results", ".spec_view_study")
    # (the search sees the view being made)
    expect_true(".spec_view_study" %in% hit)
    expect_identical(setdiff(hit, allowed), character())
  }
})

test_that("after each kind of study edit the object is the one the files give, on a new study and on the sample", {
  local_home()
  for (s in list(suppressMessages(create_study("XYZ-001", "tflspec_v1")), suppressMessages(sample_study_copy()))) {
    s <- suppressMessages(open_study(s$meta$study_id))
    so_same(s)
    edits <- list(
      token = function(p) set_study_token(p, "SPONSOR_NAME", "ACME"),
      setup = function(p) set_study_setup_text(p, "library(dplyr)"),
      datasets = function(p) {
        d <- ard_rows(p, "datasets", "")
        set_ard_rows(p, "datasets", "", so_add(d, dataset = "ADXX", path = "data/adam/adxx.rds"))
      },
      populations = function(p) {
        d <- ard_rows(p, "populations", "")
        set_ard_rows(p, "populations", "", so_add(d, population_id = "NEWP", label = "A new set", dataset = "ADSL"))
      },
      rounding = function(p) set_study_settings(p, rounding = if (identical(.forced_rounding(p), "r")) "sas" else "r"))
    for (e in names(edits)) {
      r <- so_cycle(s, edits[[e]])
      expect_gt(length(r$changed), 0L, label = paste(s$meta$study_id, e, "files changed"))
      s <- r$again
    }
  }
})

test_that("one title changed is the title's lines of the files that say it, and nothing else changes", {
  local_home()
  # (the second save is made on the next day: a program's date is no change of the title)
  day <- as.Date("2026-03-31")
  local_mocked_bindings(Sys.Date = function() day, .package = "base")
  s <- suppressMessages(sample_study_copy())
  s <- suppressMessages(save_study(suppressMessages(open_study(s$meta$study_id))))
  files <- function() {
    f <- c("study.yml", list.files(file.path(s$path, c("spec", "programs")), recursive = TRUE, full.names = TRUE))
    f[1L] <- file.path(s$path, f[1L])
    stats::setNames(lapply(f, function(x) {
      x <- grep("^updated:|^# +Checksum", readLines(x, encoding = "UTF-8", warn = FALSE), invert = TRUE, value = TRUE)
      sub("^(# +Generated .*, )[0-9-]{10}$", "\\1<day>", x)
    }), substring(f, nchar(s$path) + 2L))
  }
  before <- files()
  day <- day + 1
  s$meta$title <- "A title typed anew"
  s <- suppressMessages(save_study(s))
  after <- files()
  changed <- names(after)[!vapply(names(after), function(n) identical(after[[n]], before[[n]]), NA)]
  expect_true("study.yml" %in% changed)
  expect_true(all(changed %in% c("study.yml", "programs/study_setup.R")))
  for (n in changed) {
    expect_length(after[[n]], length(before[[n]]))
    # (the study's file says it once; the setup program says it where it sets it)
    if (n == "study.yml") expect_identical(sum(after[[n]] != before[[n]]), 1L)
    expect_match(after[[n]][after[[n]] != before[[n]]], "A title typed anew", fixed = TRUE)
  }
})

test_that("a new entry of a list goes before the blank lines at the list's end; the old lines stay", {
  x <- readLines(system.file("sample", "SAMPLE-01", "spec", "data.yml", package = "tflplanner", mustWork = TRUE),
                 encoding = "UTF-8", warn = FALSE)
  at <- grep("^[a-z_]+:", x)
  i <- which(at == grep("^populations:", x))
  end <- if (i < length(at)) at[i + 1L] - 1L else length(x)
  txt <- append(x, "", after = end)
  s <- so_study(data = txt)
  d <- ard_rows(s$planner, "populations", "")
  q <- set_ard_rows(s$planner, "populations", "", so_add(d, population_id = "NEWP", label = "A new set", dataset = "ADSL"))
  now <- q$spec$text[["spec/data.yml"]]
  new <- which(now == "  - id: NEWP")
  expect_length(new, 1L)
  expect_true(nzchar(trimws(now[new - 1L])))
  added <- length(now) - length(txt)
  expect_identical(now[-seq.int(new, length.out = added)], txt)
})

test_that("an edit of a page definition or a series value leaves the tables not ahead of the objects", {
  skip_on_cran()
  local_home()
  suppressMessages(.create_sample01(run = FALSE))
  p <- open_study("SAMPLE-01")$planner
  q <- .pgs_set_arg(p, "@tflspec_v1/page_small", "rtf_page", "margin_left_in", 0.6)
  expect_identical(names(q$style_edits), "tflspec_v1/page_small")
  expect_view_of_spec(q)
  q$series_edits <- list(tflspec_v1 = list(max_rows_t_summary = "12"))
  expect_view_of_spec(q)
  # ... and the study is unsaved all the same
  expect_true(.unsaved(list(planner = q, meta = list()), list(planner = p, meta = list())))
})

test_that("Save after a page edit of a definition: nothing said about others' changes, the study saved", {
  skip_on_cran()
  local_home()
  suppressMessages(.create_sample01(run = FALSE))
  said <- new.env()
  testthat::local_mocked_bindings(
    showNotification = function(ui, ...) {
      said$all <- c(said$all, paste(as.character(ui), collapse = ""))
      "id"
    }, .package = "shiny")
  shiny::testServer(server_for("SAMPLE-01"), {
    rv <- session$userData$rv
    session$flushReact()
    rv$p <- .pgs_set_arg(rv$p, "@tflspec_v1/page_small", "rtf_page", "margin_left_in", 0.6)
    session$setInputs(save = 1)
    expect_null(rv$p$style_edits)
    expect_false(session$userData$dirty())
    expect_false(any(grepl("Changes others saved", said$all, fixed = TRUE)))
  })
})
