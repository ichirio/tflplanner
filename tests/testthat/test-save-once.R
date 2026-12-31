# A save makes what it writes, once: the spec an edit leaves is the one its
# files read back as, so nothing is taken for changed by the save itself

# A study with every kind of report: the sample's (reports written as their own
# items, a listing, figures), and reports made from a template with no items of
# their own, with some, and one whose content is R of its own
once_study <- function(home) {
  s <- suppressMessages(sample_study_copy(home))
  add <- function(p, o, set = "SAF") .spec_add_output(p, tflspec::tfl_set_report_set(o, set), label = o$label, population = set)
  tpl <- function(id, kind = "table", name = "tflspec_v1/t_shift", args = list(population = "SAF", by = "TRT01A")) {
    tflspec::tfl_output(id, kind, label = id, template = list(name = name, args = args))
  }
  s$planner <- add(s$planner, tpl("T-ON-1"))
  own <- tpl("T-ON-2")
  own$content <- list(tflspec::tfl_item("plan_missing", list(text = "None")))
  s$planner <- add(s$planner, own)
  own_code <- list(name = c("tflspec_v1/page_standard", "tflspec_v1/style_table"))
  r <- tflspec::tfl_output("T-ON-3", "table", label = "T-ON-3", template = own_code)
  r$content <- tflspec::tfl_r("rtfreporter::rtf_table(data.frame(a = 1))")
  s$planner <- .spec_add_output(s$planner, r, label = "T-ON-3")
  s$planner <- .spec_add_output(s$planner, tflspec::tfl_output("T-ON-4", "table", label = "T-ON-4", template = own_code),
                                label = "T-ON-4")
  suppressWarnings(suppressMessages(save_study(s, home = home)))
}
# a report's file text, read
once_read <- function(lines) {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(lines, f, useBytes = TRUE)
  tflspec::tfl_read_output(f)
}

test_that("every kind of report edited in the view is, in the spec, what its file reads back as", {
  skip_on_cran()
  s <- once_study(local_home())
  p <- s$planner
  # (each on its own: a part of one is not another's)
  p$outputs$description <- paste(p$outputs$description, "edited")
  sp <- .spec_sync(p, s$meta)$spec
  ids <- names(sp$outputs)
  expect_true(all(c("T-ON-1", "T-ON-2", "T-ON-3", "T-ON-4") %in% ids))
  expect_setequal(vapply(sp$outputs, `[[`, "", "kind"), c("table", "listing", "figure"))
  for (id in ids) {
    expect_match(sp$outputs[[id]]$label, "edited", info = id)
    expect_identical(sp$outputs[[id]], once_read(sp$text[[sp$where[[id]]]]), info = id)
  }
})

test_that("a report whose items are all taken away is written so and read back so; one with none stays without", {
  skip_on_cran()
  s <- once_study(local_home())
  items <- function(id, p) length(p$spec$outputs[[id]]$content)
  file_of <- function(id) readLines(file.path(s$path, "spec", "outputs", paste0(id, ".yml")), encoding = "UTF-8")
  expect_identical(items("T-ON-2", s$planner), 1L)
  before <- file_of("T-ON-1")
  o <- s$planner$spec$outputs[["T-ON-2"]]
  o$content <- list()
  s$planner <- .spec_set_output(s$planner, "T-ON-2", o)
  s$planner <- .set_report_label(s$planner, "T-ON-1", "Another title")
  s <- suppressWarnings(suppressMessages(save_study(s)))
  expect_identical(items("T-ON-2", s$planner), 0L)
  expect_identical(once_read(file_of("T-ON-2"))$content, list())
  expect_false(any(grepl("plan_missing", file_of("T-ON-2"))))
  # (its title is all that is another in the file)
  after <- file_of("T-ON-1")
  expect_identical(after[!startsWith(after, "label:")], before[!startsWith(before, "label:")])
  again <- suppressMessages(open_study(s$meta$study_id))$planner$spec$outputs
  expect_identical(again[c("T-ON-1", "T-ON-2")], s$planner$spec$outputs[c("T-ON-1", "T-ON-2")])
})

test_that("a save of one report edited makes its program once, and does not build it again in the view", {
  skip_on_cran()
  home <- local_home()
  s <- once_study(home)
  titled <- function(s, id, title) {
    s$planner <- .set_report_label(s$planner, id, title)
    s
  }
  save <- function(s, mine) {
    suppressWarnings(suppressMessages(.save_study(mine, home, s, fill_widths = TRUE, stops = "ask", hold = TRUE)))
  }
  made <- set <- character()
  looked <- character()
  due <- .program_due
  prog <- program_code
  put <- .spec_set_output
  reader <- tflspec::tfl_read_output
  local_mocked_bindings(
    program_code = function(x, output_id, ...) {
      made <<- c(made, output_id)
      prog(x, output_id, ...)
    },
    .program_due = function(p, id, root) {
      looked <<- c(looked, id)
      due(p, id, root)
    },
    .spec_set_output = function(p, output_id, ...) {
      set <<- c(set, output_id)
      put(p, output_id, ...)
    })
  # (the first gives the report the widths it has not, where it needs some)
  s <- save(s, titled(s, "T-ON-1", "One"))
  read <- character()
  local_mocked_bindings(tfl_read_output = function(path, ...) {
    if (startsWith(path, s$path)) read <<- c(read, basename(path))
    reader(path, ...)
  }, .package = "tflspec")
  mine <- titled(s, "T-ON-1", "Two")
  made <- set <- looked <- character()
  s <- save(s, mine)
  # (each program looked at once, before anything is written)
  expect_identical(looked, output_ids(s$planner))
  # (no widths of its own to compare, none written: its file is read by nobody
  # here but the default widths, .read_outputs_some())
  expect_lte(length(read), 1L)
  expect_identical(made, "T-ON-1")
  expect_identical(set, character())
  written <- basename(s$files$file[s$files$status != "unchanged"])
  expect_setequal(written, c("T-ON-1.yml", "toc.yml", "T-ON-1.R"))
})

test_that("a report the save itself changes is looked at again: its program is the one of what is saved", {
  skip_on_cran()
  home <- local_home()
  s <- once_study(home)
  # (the widths step writes a title no edit had)
  local_mocked_bindings(tfl_fill_widths = function(study_dir, output_id = NULL, ...) {
    f <- file.path(study_dir, "spec", "outputs", paste0(output_id, ".yml"))
    o <- tflspec::tfl_read_output(f)
    o$content <- c(o$content, list(tflspec::tfl_item("plan_columns", list(widths = list(row_label = 3.21, .values = 1)))))
    tflspec::tfl_write_output(o, f)
    invisible(output_id)
  }, .package = "tflspec")
  mine <- s
  mine$planner <- .set_report_label(mine$planner, "T-ON-1", "One")
  s <- suppressWarnings(suppressMessages(.save_study(mine, home, s, fill_widths = TRUE, stops = "ask", hold = TRUE)))
  f <- file.path(s$path, "programs", "tfl", "T-ON-1.R")
  expect_match(paste(readLines(f), collapse = "\n"), "3.21", fixed = TRUE)
  expect_identical(.body_hash(readLines(f)), .body_hash(.with_study_code(program_code(s$planner, "T-ON-1"))))
})

test_that("two planners are the same for the programs but for the save's own records", {
  skip_on_cran()
  p <- once_study(local_home())$planner
  expect_false(.same_for_programs(NULL, p))
  q <- p
  q$spec$text <- q$spec$origin <- q$spec$copy <- NULL
  q$spec$study$study$updated <- "another"
  attr(q, "changed") <- "a file"
  expect_true(.same_for_programs(p, q))
  others <- list(
    function(q) { q$outputs$description[1L] <- "another"; q },
    function(q) { q$ard$analyses$label[1L] <- "another"; q },
    function(q) { q$setup <- "x <- 1"; q },
    function(q) { q$spec$outputs[[1L]]$label <- "another"; q },
    function(q) { q$spec$study$study$settings$note <- "another"; q },
    function(q) { q$spec["base"] <- list(NULL); q })
  for (f in others) expect_false(.same_for_programs(p, f(p)))
})

test_that("the datasets of the reports are worked out once a save, and again for another planner", {
  skip_on_cran()
  home <- local_home()
  s <- once_study(home)
  asked <- character()
  work <- .report_datasets_read
  local_mocked_bindings(.report_datasets_read = function(x, output_id, type) {
    asked <<- c(asked, paste(output_id, type))
    work(x, output_id, type)
  })
  mine <- s
  mine$planner <- .set_report_label(mine$planner, "T-ON-1", "One")
  s <- suppressWarnings(suppressMessages(.save_study(mine, home, s, fill_widths = TRUE, stops = "ask", hold = TRUE)))
  expect_true(all(output_ids(s$planner) %in% sub(" .*", "", asked)))
  expect_identical(anyDuplicated(asked), 0L)
  # (each part they are read from: the ARD's rows, the report's own registers)
  p <- s$planner
  k <- which(!is.na(p$ard$analyses$output_id) & is.na(p$ard$analyses$data))[1L]
  id <- p$ard$analyses$output_id[k]
  expect_false("ADOTHER" %in% .report_datasets(p, id))
  a <- ard_rows(p, "analyses", "")
  a$dataset[k] <- "ADOTHER"
  q <- set_ard_rows(p, "analyses", "", a)
  expect_true("ADOTHER" %in% .report_datasets(q, id))
  expect_false("ADOTHER" %in% .report_datasets(p, id))
})

test_that("fig_setup.R's text is made again only for another source of it", {
  skip_on_cran()
  local_home()
  n <- 0L
  make <- tflspec::tfl_setup_program
  std <- company_standards()
  local_mocked_bindings(tfl_setup_program = function(file, ...) {
    if (file == "fig_setup") n <<- n + 1L
    make(file, ...)
  }, .package = "tflspec")
  libs <- c("ggplot2", "patchwork", "dplyr")
  local_mocked_bindings(company_standards = function(...) std, .fig_setup_libs = function(p, ...) libs)
  .fig_setup_cache$key <- NULL
  code <- .fig_setup_code()
  expect_identical(.fig_setup_code(), code)
  expect_identical(n, 1L)
  # (each source, by itself)
  std$figure_settings$value[1L] <- "another"
  expect_false(identical(.fig_setup_code(), code))
  expect_identical(n, 2L)
  libs <- c(libs, "ggsurvfit")
  expect_true("library(ggsurvfit)" %in% .fig_setup_code())
  old <- options(tflspec.once_test = "x")
  on.exit(options(old), add = TRUE)
  .fig_setup_code()
  expect_identical(n, 4L)
  local_mocked_bindings(.setup_context_args = function() list(attached = "dplyr", study_code = TRUE))
  .fig_setup_code()
  expect_identical(n, 5L)
})

test_that("tflspec is asked once for the ARD sheets' columns", {
  n <- 0L
  tpl <- tflspec::tfl_ard_spec_template
  local_mocked_bindings(tfl_ard_spec_template = function(...) {
    n <<- n + 1L
    tpl(...)
  }, .package = "tflspec")
  .ard_sheets_made$cols <- NULL
  expect_identical(.ard_sheets(), lapply(tpl(), names))
  .normalize_ard_sheet(data.frame(), "analyses")
  expect_identical(n, 1L)
})

test_that("a study opened with nothing changed: its first save reads no file again, unless another saved since", {
  skip_on_cran()
  home <- local_home()
  s <- once_study(home)
  id <- s$meta$study_id
  fresh <- function() rm(list = ls(.state_seen, all.names = TRUE), envir = .state_seen)
  open <- function() suppressMessages(open_study(id, home = home))
  edit <- function(s, k, text) {
    s$planner <- .set_report_label(s$planner, k, text)
    s
  }
  title <- function(k) tflspec::tfl_read_output(file.path(open()$path, "spec", "outputs", paste0(k, ".yml")))$label
  loads <- 0L
  load <- .spec_load
  local_mocked_bindings(.spec_load = function(root, ...) {
    if (identical(normalizePath(root, "/"), normalizePath(s$path, "/"))) loads <<- loads + 1L
    load(root, ...)
  })
  fresh()
  base <- open()
  loads <- 0L
  suppressWarnings(suppressMessages(save_study(edit(base, "T-ON-1", "One"), home = home, base = base)))
  expect_identical(loads, 0L)
  expect_identical(title("T-ON-1"), "One")
  # another session's save after the opening: merged, as ever
  fresh()
  base <- open()
  seen <- mget(ls(.state_seen), envir = .state_seen)
  suppressWarnings(suppressMessages(save_study(edit(base, "T-ON-2", "Another's"), home = home, base = base)))
  list2env(seen, .state_seen)
  suppressWarnings(suppressMessages(save_study(edit(base, "T-ON-1", "Two"), home = home, base = base)))
  expect_identical(title("T-ON-2"), "Another's")
  expect_identical(title("T-ON-1"), "Two")
  # a save that stops as it writes the state is no last save: a file changed
  # after it opens with every other report as the files have it
  base <- open()
  write <- .write_lines_atomic
  stops <- TRUE
  local_mocked_bindings(.write_lines_atomic = function(x, f, ...) {
    if (stops && identical(basename(f), basename(.state_file(id, home)))) stop("the state is locked")
    write(x, f, ...)
  })
  expect_error(suppressWarnings(suppressMessages(
    save_study(edit(base, "T-ON-1", "Never saved"), home = home, base = base))), "the state is locked")
  stops <- FALSE
  other <- file.path(s$path, "spec", "outputs", "T-ON-2.yml")
  cat("# a note\n", file = other, append = TRUE)
  now <- open()
  expect_identical(.spec_now(now$planner)$outputs[["T-ON-1"]]$label, "Two")
  expect_identical(now$planner$outputs$description[now$planner$outputs$output_id == "T-ON-1"], "Two")
  # the state written while it was read: not the one remembered
  fresh()
  f <- .state_file(id, home)
  read <- .read_state
  local_mocked_bindings(.read_state = function(...) {
    x <- read(...)
    cat("\n", file = f, append = TRUE)
    x
  })
  base <- open()
  expect_false(identical(.state_seen[[f]]$md5, unname(tools::md5sum(f))))
})

test_that("a save reads no file of the series' copy for its record, unless one is another", {
  skip_on_cran()
  home <- local_home()
  s <- once_study(home)
  files <- file.path(s$path, .series_copy_files(s$path))
  expect_gt(length(files), 0L)
  read <- character()
  md5 <- .md5_text
  local_mocked_bindings(.md5_text = function(files, ...) {
    read <<- c(read, files)
    md5(files, ...)
  })
  .write_state(s, home)
  expect_identical(intersect(read, files), character())
  cat("\n# a note\n", file = files[1L], append = TRUE)
  .write_state(s, home)
  expect_identical(intersect(read, files), files[1L])
  rec <- .read_state(s$meta$study_id, home)$files
  expect_identical(rec[[.series_copy_files(s$path)[1L]]]$md5, unname(md5(files[1L])))
  expect_true(all(.spec_diff(rec, .spec_fingerprints(s$path))$status == "same"))
})

test_that("a report's file changed outside and taken in: its program is made for the check, and not again by the save", {
  skip_on_cran()
  home <- local_home()
  s <- once_study(home)
  f <- file.path(s$path, "spec", "outputs", "T-14-1-3.yml")
  writeLines(sub("^label: .*", "label: Changed outside", readLines(f, encoding = "UTF-8")), f, useBytes = TRUE)
  made <- character()
  prog <- program_code
  local_mocked_bindings(program_code = function(x, output_id, ...) {
    made <<- c(made, output_id)
    prog(x, output_id, ...)
  })
  now <- suppressMessages(reload_from_spec(s$meta$study_id, home = home))
  expect_identical(made, "T-14-1-3")
  now <- suppressWarnings(suppressMessages(.save_study(now, home, now, fill_widths = TRUE, stops = "ask", hold = TRUE)))
  expect_identical(made, "T-14-1-3")
  code <- readLines(file.path(s$path, "programs", "tfl", "T-14-1-3.R"))
  expect_identical(.body_hash(code), .body_hash(.with_study_code(prog(now$planner, "T-14-1-3"))))
})
