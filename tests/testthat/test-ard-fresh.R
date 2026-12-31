# An ARD made before is read again only while everything it is made from is
# what it was; what cannot be told counts as changed (R/ard_fresh.R)

# a study's folder with what an ARD is made from, and an official run of it
fresh_study <- function() {
  s <- suppressMessages(sample_study_copy())
  s$path <- normalizePath(s$path, "/")
  s
}
fresh_run <- function(s, id, versions = NULL, libs = .libPaths()) {
  root <- tempfile("run")
  dir.create(file.path(root, "output", "ard"), recursive = TRUE)
  ds <- unique(s$planner$ard$datasets$path)
  ds <- ds[!is.na(ds) & file.exists(.data_file(s$path, ds))]
  put <- function(x, f) utils::write.csv(x, file.path(root, f), row.names = FALSE)
  put(data.frame(program = paste0("programs/ard/", id, ".R"), file = ds, size = 1,
                 md5 = unname(tools::md5sum(.data_file(s$path, ds)))), "data_read.csv")
  st <- .study_setup_present(s$path)
  h <- function(k) if (k %in% names(st)) .setup_md5(st[[k]]) else ""
  put(data.frame(output_id = id, definition = "x", built = "", rows = 1, error = "",
                 company = h("company"), setup = h("setup"), user = h("user")), "output/ard/ard_status.csv")
  # (every file of programs/ and spec/, as the runner keeps it)
  r <- c(.setup_series_r_files(s$path), file.path(s$path, "programs", "study_helpers.R"))
  put(data.frame(path = sub(paste0(s$path, "/"), "", r, fixed = TRUE), size = rep(1, length(r)),
                 md5 = unname(tools::md5sum(r))), "snapshot.csv")
  v <- .installed_now(c("tflspec", "rtfreporter", "cards", "survival"))
  # (as the runner writes them: "3.8-12" is "3.8.12")
  v$version <- vapply(v$package, function(p) as.character(utils::packageVersion(p)), "")
  v$version[match(names(versions), v$package)] <- versions
  writeLines(c("The R and packages of the run", "", "package                  version",
               sprintf("%-24s %s", v$package, v$version), "",
               "The library paths the programs' R used:", paste0("  ", libs), ""),
             file.path(root, "session_info.txt"))
  saveRDS(1, .run_ard_file(root))
  root
}
a_table <- "T-14-1-2"

test_that("a file the study's own code sources counts, and one that cannot be told", {
  skip_on_cran()
  local_home()
  s <- fresh_study()
  dir.create(file.path(s$path, "programs", "own"), recursive = TRUE, showWarnings = FALSE)
  x <- file.path(s$path, "programs", "own", "x.R")
  y <- file.path(s$path, "programs", "own", "y.R")
  writeLines(c("# source(\"programs/own/not.R\")", "source('programs/own/y.R')"), x)
  writeLines("k <- 1", y)
  user <- file.path(s$path, .study_setup_files()[["user"]])
  writeLines("source(\"programs/own/x.R\", local = TRUE)", user)
  own <- unname(.study_setup_present(s$path))
  got <- .sourced_files(s$path, own)
  expect_true(all(c("programs/own/x.R", "programs/own/y.R") %in% got$files))
  expect_false("programs/own/not.R" %in% got$files)
  expect_true(got$all)
  # an official run: by its record of the files
  root <- fresh_run(s, a_table)
  expect_false(.run_ard_same(s, a_table, root))
  snap <- utils::read.csv(file.path(root, "snapshot.csv"), colClasses = "character")
  f <- got$files
  utils::write.csv(rbind(snap, data.frame(path = f, size = "1", md5 = .md5_kept(.data_file(s$path, f)))),
                   file.path(root, "snapshot.csv"), row.names = FALSE)
  expect_true(.run_ard_same(s, a_table, root))
  # the file sourced by a sourced one changed
  was <- .ard_print(s, a_table)
  writeLines("k <- 22", y)
  expect_false(identical(.ard_print(s, a_table), was))
  expect_false(.run_ard_same(s, a_table, root))
  # which file it is cannot be told: every program counts, a run's ARD is not read
  writeLines("source(file.path(\"programs\", \"own\", \"y.R\"))", user)
  expect_false(.sourced_files(s$path, own)$all)
  was <- .ard_print(s, a_table)
  writeLines("k <- 333", y)
  expect_false(identical(.ard_print(s, a_table), was))
  expect_identical(.ard_print(s, a_table), .ard_print(s, a_table))
})

test_that("an official run's ARD is read while its data, setup and packages are the same, by its record", {
  skip_on_cran()
  local_home()
  s <- fresh_study()
  root <- fresh_run(s, a_table)
  expect_true(.run_ard_same(s, a_table, root))
  # another report's record says nothing of this one
  expect_false(.run_ard_same(s, "T-14-1-1", root))
  # a file of the record missing: cannot be told
  for (f in c("data_read.csv", "session_info.txt", "output/ard/ard_status.csv")) {
    r2 <- fresh_run(s, a_table)
    unlink(file.path(r2, f))
    expect_false(.run_ard_same(s, a_table, r2), info = f)
  }
  # its ARD file gone: made again, no stop
  r2 <- fresh_run(s, a_table)
  unlink(.run_ard_file(r2))
  expect_false(.run_ard_same(s, a_table, r2))
  # the packages: another version; one under development from a library of another PC
  expect_false(.run_ard_same(s, a_table, fresh_run(s, a_table, versions = c(cards = "0.0.1"))))
  expect_false(.run_ard_same(s, a_table, fresh_run(s, a_table, libs = "/another/pc/lib")))
  # the setup
  f <- .study_setup_present(s$path)[[1L]]
  was <- readBin(f, "raw", file.size(f))
  cat("\n# changed\nx_changed <- 1\n", file = f, append = TRUE)
  if (!identical(.setup_md5(f), unname(tools::md5sum(f)))) {
    # (a change in the page section is not the ARD's: one in the ARD's)
    txt <- readLines(f)
    writeLines(append(txt, "x_changed <- 1", grep("^# ==== common:", txt)[1L]), f)
  }
  expect_false(.run_ard_same(s, a_table, root))
  writeBin(was, f)
  expect_true(.run_ard_same(s, a_table, root))
  # the data, with their old time kept
  ds <- .data_file(s$path, s$planner$ard$datasets$path)[1L]
  at <- file.mtime(ds)
  saveRDS(data.frame(x = 1), ds)
  Sys.setFileTime(ds, at)
  expect_false(.run_ard_same(s, a_table, root))
})

test_that("a preview's ARD, a table's and a figure's, is outdated after each thing it is made from changed once", {
  skip_on_cran()
  local_home()
  s <- fresh_study()
  # (a figure with an ARD of its own: the table's analyses)
  a_figure <- s$planner$outputs$output_id[vapply(s$planner$outputs$output_id, function(id)
    identical(report_info(s$planner, id)$type, "figure"), NA)][1L]
  expect_false(is.na(a_figure))
  a <- s$planner$ard$analyses
  a <- a[a$output_id %in% a_table, , drop = FALSE]
  a$output_id <- a_figure
  has <- ard_rows(s$planner, "analyses", a_figure)
  a <- rbind(has, a[!a$analysis_id %in% has$analysis_id, , drop = FALSE])
  # (with the data they read: a definition that is not valid has no fingerprint)
  ad <- s$planner$ard$analysis_data
  ad <- ad[ad$output_id %in% a_table, , drop = FALSE]
  ad$output_id <- a_figure
  # (a data the figure has already is its own: an id names one row)
  has <- s$planner$ard$analysis_data
  has <- has[has$output_id %in% a_figure, , drop = FALSE]
  s$planner <- set_ard_rows(s$planner, "analysis_data", a_figure,
                            rbind(has, ad[!ad$data_id %in% has$data_id, , drop = FALSE]))
  s$planner <- set_ard_rows(s$planner, "analyses", a_figure, a)
  made <- 0L
  local_mocked_bindings(.run_ard = function(...) {
    made <<- made + 1L
    list(ard = data.frame(stat = made), seconds = 1)
  }, .ard_rows_ready = function(...) FALSE)
  for (id in c(a_table, a_figure)) {
    print <- .ard_print(s, id)
    kept <- .preview_ard(s, id)
    # nothing changed: the same, in both rules
    expect_identical(ard_preview_state(s, id, meta = list(print = print)), "current", info = id)
    n <- made
    expect_identical(.preview_ard(s, id, kept), kept, info = id)
    expect_identical(made, n, info = id)
    # (... also by an app started again: it is kept in the home)
    expect_identical(.preview_ard(s, id)$ard, kept$ard, info = id)
    expect_identical(made, n, info = id)
    changed <- function(what, study = s) {
      expect_identical(ard_preview_state(study, id, meta = list(print = print)), "outdated",
                       info = paste(id, what))
      # (the kept file holds the last change's)
      unlink(sub("[.]rds$", "_fig.rds", .meta_file(s, id)))
      n <- made
      .preview_ard(study, id, kept)
      expect_identical(made, n + 1L, info = paste(id, what))
    }
    s2 <- s
    i <- which(s2$planner$ard$analyses$output_id %in% id)[1L]
    a <- ard_rows(s2$planner, "analyses", "")
    a$variables[i] <- "WEIGHTBL"
    s2$planner <- set_ard_rows(s2$planner, "analyses", "", a)
    changed("definition", s2)
    s2 <- s
    s2$planner <- set_ard_rows(s2$planner, "study", "",
                               rbind(s2$planner$ard$study, data.frame(key = "rounding", value = "r")))
    changed("study setting", s2)
    # (the study's rounding, as its settings hold it)
    if (!is.null(s$planner$spec$study)) {
      s2 <- s
      s2$planner$spec$study$options$rounding <- if (identical(s$planner$spec$study$options$rounding, "r")) "sas" else "r"
      changed("rounding", s2)
    }
    f <- .study_setup_present(s$path)[[1L]]
    was <- readBin(f, "raw", file.size(f))
    # (a comment alone is no change, test-ard-made-from.R)
    cat("\nacme_changed <- 1\n", file = f, append = TRUE)
    changed("setup")
    writeBin(was, f)
    now <- .installed_now
    with_mocked_bindings(changed("package"), .installed_now = function(pkgs) {
      d <- now(pkgs)
      d$version[d$package == "cardx"] <- "99.0.0"
      d
    })
    # a data file (last: its time cannot be put back)
    ds <- .data_file(s$path, s$planner$ard$datasets$path)[1L]
    d <- readRDS(ds)
    saveRDS(d[-1L, , drop = FALSE], ds)
    changed("data")
  }
})

test_that("the packages of an ARD: those its code and setup name, the core's, and what these use", {
  expect_identical(.code_packages(c("x <- survival::coxph(y)", "library(emmeans)", "requireNamespace(\"lme4\")", NA)),
                   c("emmeans", "lme4", "survival"))
  skip_on_cran()
  local_home()
  s <- fresh_study()
  d <- .ard_packages(s, "cardx::ard_regression(x)")
  expect_true(all(c("stats", "tflspec", "cards", "cardx", "broom.helpers") %in% d$package))
  uses <- strsplit(d$uses[d$package == "cardx"], " ", fixed = TRUE)[[1L]]
  here <- uses[vapply(uses, requireNamespace, NA, quietly = TRUE)]
  expect_identical(setdiff(here, d$package), character())
})

test_that("a function of the study's series changed: no ARD made with it before is read", {
  skip_on_cran()
  local_home()
  s <- fresh_study()
  f <- file.path(s$path, "spec", "series", "own_v1", "R", "own_stat.R")
  dir.create(dirname(f), recursive = TRUE)
  writeLines("own_stat <- function(x) mean(x)", f)
  local_mocked_bindings(.setup_series_r_files = function(root, ...) f)
  root <- fresh_run(s, a_table)
  print <- .ard_print(s, a_table)
  work <- file.path(s$path, .report_ard_rel(a_table))
  dir.create(dirname(work), recursive = TRUE, showWarnings = FALSE)
  saveRDS(1, work)
  .keep_work_ard(s, a_table, print)
  expect_true(.run_ard_same(s, a_table, root))
  expect_true(.work_ard_same(s, a_table))
  writeLines("own_stat <- function(x) median(x)", f)
  expect_false(.run_ard_same(s, a_table, root))
  expect_false(identical(.ard_print(s, a_table), print))
  expect_false(.work_ard_same(s, a_table))
})

test_that("a package installed while the app runs is seen at once", {
  lib <- tempfile("lib")
  dir.create(file.path(lib, "ownpkg"), recursive = TRUE)
  put <- function(v) writeLines(c("Package: ownpkg", paste("Version:", v), "Built: R 4.6.1; ; 2026-12-25; unix"),
                                file.path(lib, "ownpkg", "DESCRIPTION"))
  put("1.0")
  old <- .libPaths()
  on.exit(.libPaths(old), add = TRUE)
  .libPaths(c(lib, old))
  expect_identical(.installed_now("ownpkg")$version, "1.0")
  # (as R CMD INSTALL does: a new folder in the library)
  Sys.sleep(1.1)
  unlink(file.path(lib, "ownpkg"), recursive = TRUE)
  expect_true(is.na(.installed_now("ownpkg")$version))
  dir.create(file.path(lib, "ownpkg"))
  put("1.1")
  expect_identical(.installed_now("ownpkg")$version, "1.1")
})

# what .run_ard_same() compares, as text: said when it is not the same
run_ard_facts <- function(s, id, root) {
  d <- .read_run_csv(root, "data_read.csv", c("program", "file", "md5"))
  was <- .run_packages(root)
  now <- .installed_now(c(was$package, .ard_packages(s)$package))
  now$was <- was$version[match(now$package, was$package)]
  now$early <- as.numeric(file.info(.run_ard_file(root))$mtime) - now$at
  rs <- .read_ard_status(s, root = root)
  rec <- .ard_recorded_setup(rs[rs$output_id %in% id, , drop = FALSE][1L, ])
  paste(utils::capture.output({
    print(d)
    print(.md5_kept(.data_file(s$path, d$file)))
    print(c(rec = rec, changed = .setup_changed(rec, s$path)))
    print(attr(was, "libs"))
    print(now[c("package", "version", "was", "lib", "early")])
  }), collapse = "\n")
}

test_that("the ARDs of an official run just made are read, not made again", {
  skip_on_cran()
  local_home()
  s <- suppressMessages(save_study(fresh_study()))
  r <- suppressMessages(run_batch(s, only = a_table))
  expect_true(all(r$status %in% "OK"))
  s <- open_study(s$meta$study_id)
  st <- .ard_status(s, only = a_table)
  root <- .ard_run_current(s, a_table)
  expect_false(is.na(root))
  same <- .run_ard_same(s, a_table, root)
  expect_true(same, info = if (!same) run_ard_facts(s, a_table, root))
  expect_true(.ard_rows_ready(s, a_table, st))
  expect_identical(.ard_rows_where(s, a_table, st), root)
  # a working ARD no record tells of, of the same definition: the run's is
  # read, by the previews and by all who ask for the rows
  id <- a_table
  f <- file.path(s$path, .report_ard_rel(id))
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  rows <- study_ard_rows(s, id)
  old <- rows
  old$stat[] <- list(-1)
  saveRDS(old, f)
  rec <- .read_ard_status(s, root = root)
  .write_ard_record(s, rec[rec$output_id == id, , drop = FALSE])
  st <- .ard_status(s, only = id)
  expect_identical(st$state, "built")
  expect_identical(.ard_rows_where(s, id, st), root)
  expect_identical(study_ard_rows(s, id), rows)
  expect_identical(suppressMessages(fetch_ard(s, id))$made, "study")
  # with its record: the working one
  .keep_work_ard(s, id, .ard_print(s, id))
  expect_identical(.ard_rows_where(s, id, st), "work")
  expect_identical(study_ard_rows(s, id)$stat[[1L]], -1)
  # nothing tells of either: the working rows as they are, as before
  unlink(c(.work_ard_kept(s, id), file.path(root, "data_read.csv")))
  expect_true(is.na(.ard_rows_where(s, id, st)))
  expect_identical(study_ard_rows(s, id)$stat[[1L]], -1)
})
