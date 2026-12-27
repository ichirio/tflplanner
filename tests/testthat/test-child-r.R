# An R process started beside the session has the session's libraries, also
# where the site's profile sets its own (.child_r_env())
skip_on_cran()

child_says <- function(code, env) {
  r <- processx::run(file.path(R.home("bin"), "Rscript"),
                     c("--no-init-file", "--no-environ", "-e", code), env = env)
  strsplit(trimws(r$stdout), "\r?\n")[[1L]]
}
# a site profile that sets a library of its own, as a company's may
site_profile <- function(env = parent.frame()) {
  d <- withr_tempdir(env)
  dir.create(file.path(d, "sitelib"))
  f <- file.path(d, "Rprofile.site")
  writeLines(c("options(site.word = \"kept\", repos = c(CRAN = \"https://cran.example.com\"))",
               "Sys.setenv(SITE_VAR = \"kept too\")",
               # (what ?.libPaths has it set, and callr's profile does)
               ".Library.site <- character()", ".libPaths(.libPaths())",
               sprintf(".libPaths(\"%s\")", normalizePath(file.path(d, "sitelib"), "/"))), f)
  withr::local_envvar(R_PROFILE = f, .local_envir = env)
  f
}
libs_code <- "writeLines(normalizePath(.libPaths(), '/'))"

test_that("a site profile's own .libPaths() does not take the session's libraries away", {
  site_profile()
  here <- normalizePath(.libPaths(), "/")
  # (R_LIBS alone: the site's library in their place)
  alone <- child_says(libs_code, c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)))
  expect_false(identical(alone, here))
  expect_identical(child_says(libs_code, .child_r_env()), here)
  # what else the site's profile sets stays
  expect_identical(child_says("writeLines(c(getOption('site.word'), getOption('repos')[['CRAN']], Sys.getenv('SITE_VAR')))",
                              .child_r_env()), c("kept", "https://cran.example.com", "kept too"))
})

test_that("the site's own libraries stay after the session's where asked (an official run)", {
  f <- site_profile()
  got <- child_says(libs_code, .child_r_env(site_libs = TRUE))
  here <- normalizePath(.libPaths(), "/")
  own <- normalizePath(file.path(dirname(f), "sitelib"), "/")
  # (R's own library is the last of all)
  expect_identical(got[seq_len(length(here) - 1L)], here[-length(here)])
  expect_true(own %in% got)
  expect_true(all(here %in% got))
})

test_that("a site profile that is absent or prints is read as R reads it; an error in it is said, not the end", {
  f <- withr::local_tempfile(fileext = ".site")
  run <- function(env) {
    processx::run(file.path(R.home("bin"), "Rscript"),
                  c("--no-init-file", "--no-environ", "-e", "cat('started', getOption('a'), getOption('b'))"),
                  env = env, error_on_status = FALSE)
  }
  both <- function() {
    withr::local_envvar(R_PROFILE = f)
    list(r = run(c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))),
         ours = run(.child_r_env()))
  }
  # absent
  x <- both()
  expect_identical(x$ours[c("status", "stdout", "stderr")], x$r[c("status", "stdout", "stderr")])
  expect_match(x$ours$stdout, "started", fixed = TRUE)
  # a value printed
  writeLines(c("options(a = 1)", "5", "invisible(6)", "options(b = 2)"), f)
  x <- both()
  expect_identical(x$ours[c("status", "stdout")], x$r[c("status", "stdout")])
  expect_match(x$ours$stdout, "started 1 2", fixed = TRUE)
  # what ?.libPaths has a site's profile do, and an object of its own
  lib <- normalizePath(withr_tempdir(), "/")
  writeLines(c(sprintf(".Library.site <- '%s'", lib), sprintf(".libPaths(c('%s', .libPaths()))", lib),
               "options(a = class(environment()), b = environmentName(environment()))"), f)
  x <- both()
  expect_identical(x$ours[c("status", "stdout", "stderr")], x$r[c("status", "stdout", "stderr")])
  expect_match(x$ours$stdout, "started", fixed = TRUE)
  # an error: said, and the process goes on with the rest and the session's
  # libraries (R itself ends; a session started with it is there all the same)
  writeLines(c("options(a = 1)", "stop('my stop')", "options(b = 2)", ".libPaths(tempdir())"), f)
  x <- both()
  expect_false(x$r$status == 0L)
  expect_identical(x$ours$status, 0L)
  expect_match(x$ours$stdout, "started 1 2", fixed = TRUE)
  expect_match(x$ours$stderr, "my stop", fixed = TRUE)
  expect_match(x$ours$stderr, basename(f), fixed = TRUE)
  withr::with_envvar(c(R_PROFILE = f), expect_identical(child_says(libs_code, .child_r_env()), normalizePath(.libPaths(), "/")))
  # one of its syntax: what comes before it holds
  writeLines(c("options(a = 1)", "options(b = = 2)"), f)
  x <- both()
  expect_identical(x$ours$status, 0L)
  expect_match(x$ours$stdout, "started 1", fixed = TRUE)
  expect_true(nzchar(x$ours$stderr))
})

test_that("a process that one starts has them too, and one started as the session was", {
  f <- site_profile()
  here <- normalizePath(.libPaths(), "/")
  inner <- paste0("system2(file.path(R.home('bin'), 'Rscript'), c('--no-init-file', '--no-environ', '-e', ",
                  "shQuote(\"cat(normalizePath(.libPaths(), '/'), getOption('site.word'), sep = '\\n')\")))")
  expect_identical(child_says(inner, .child_r_env()), c(here, "kept"))
  # (the session itself started by the app: the site's own profile is kept)
  e <- .child_r_env()
  withr::local_envvar(as.list(e[-1L]))
  expect_identical(.child_r_env()[["TFLPLANNER_SITE_PROFILE"]], f)
  expect_identical(child_says("writeLines(getOption('site.word'))", .child_r_env()), "kept")
})

test_that("a preview's R has the session's libraries first too, started for it or ahead", {
  f <- site_profile()
  # (no user's profile: one that sets libraries, as callr's under R CMD check,
  # takes the site's own away, as in any R)
  withr::local_envvar(R_PROFILE_USER = "")
  own <- normalizePath(file.path(dirname(f), "sitelib"), "/")
  here <- normalizePath(.libPaths(), "/")
  wd <- withr_tempdir()
  code <- c(libs_code, "writeLines(getOption('site.word'))")
  ok <- function(out) {
    out <- strsplit(trimws(out), "\r?\n")[[1L]]
    expect_identical(out[seq_len(length(here) - 1L)], here[-length(here)])
    expect_true(all(c(own, here, "kept") %in% out))
  }
  withr::local_options(tflplanner.warm_r = FALSE)
  ok(.run_rscript(code, wd, 120)$stdout)
  w <- .rscript_start(code, wd, 120)
  w$p$wait(120000)
  ok(.rscript_end(w)$stdout)
  # the one started ahead
  withr::local_options(tflplanner.warm_r = TRUE)
  withr::defer(.pv_worker_stop())
  expect_false(is.null(.pv_worker_start(wd)))
  ok(.run_rscript(code, wd, 120)$stdout)
})

test_that("a personal .Rprofile is read by no preview, as by no official run (4-1)", {
  wd <- withr_tempdir()
  code <- "writeLines(c(format(length(getOption('my.word'))), format(1/3)))"
  mine <- file.path(wd, "mine.R")
  writeLines(c("options(my.word = 'mine', digits = 3, OutDec = ',')", "invisible(Sys.setlocale('LC_COLLATE', 'C'))"), mine)
  plain <- function(out) {
    out <- strsplit(trimws(out), "\r?\n")[[1L]]
    expect_identical(out[1:2], c("0", "0.3333333"))
  }
  withr::local_options(tflplanner.warm_r = FALSE)
  # named by R_PROFILE_USER; the folder's own
  withr::with_envvar(c(R_PROFILE_USER = mine), plain(.run_rscript(code, wd, 120)$stdout))
  file.copy(mine, file.path(wd, ".Rprofile"))
  withr::local_envvar(R_PROFILE_USER = NA)
  plain(.run_rscript(code, wd, 120)$stdout)
  w <- .rscript_start(code, wd, 120)
  w$p$wait(120000)
  plain(.rscript_end(w)$stdout)
  withr::local_options(tflplanner.warm_r = TRUE)
  withr::defer(.pv_worker_stop())
  expect_false(is.null(.pv_worker_start(wd)))
  plain(.run_rscript(code, wd, 120)$stdout)
  # the site's profile still is read
  site <- site_profile()
  withr::local_options(tflplanner.warm_r = FALSE)
  expect_identical(trimws(.run_rscript("writeLines(getOption('site.word'))", wd, 120)$stdout), "kept")
})

test_that("a preview's error says that a personal profile is not read, only where it can be the reason and one exists", {
  wd <- withr_tempdir()
  home <- withr_tempdir()
  withr::local_envvar(R_PROFILE_USER = NA)
  nf <- "could not find function \"my_fun\""
  expect_false(.personal_profile(wd, home))
  expect_identical(.with_profile_note(nf, wd, home), nf)
  writeLines("options(a = 1)", file.path(wd, ".Rprofile"))
  expect_true(.personal_profile(wd, home))
  got <- .with_profile_note(nf, wd, home)
  expect_match(got, "^could not find function .*\\.Rprofile")
  expect_match(.with_profile_note("object 'x' not found", wd, home), ".Rprofile", fixed = TRUE)
  # (R's Japanese messages too)
  expect_match(.with_profile_note("\u95a2\u6570 \"f\" \u3092\u898b\u3064\u3051\u308b\u3053\u3068\u304c\u3067\u304d\u307e\u305b\u3093\u3067\u3057\u305f", wd, home), ".Rprofile", fixed = TRUE)
  expect_match(.with_profile_note("\u30aa\u30d6\u30b8\u30a7\u30af\u30c8 'x' \u304c\u3042\u308a\u307e\u305b\u3093", wd, home), ".Rprofile", fixed = TRUE)
  # not after a column, a file or a package
  for (e in c("column 'AGE' not found", "cannot open file 'x.csv'", "there is no package called 'zz'")) {
    expect_identical(.with_profile_note(e, wd, home), e)
  }
  expect_identical(.problem_hint("column 'x' not found", wd = wd), "")
  expect_identical(.with_profile_note(NULL, wd, home), NULL)
  expect_identical(.with_profile_note(NA_character_, wd, home), NA_character_)
  # a profile named by R_PROFILE_USER counts when the file is there, else not
  withr::with_envvar(c(R_PROFILE_USER = file.path(wd, "none.R")), expect_false(.personal_profile(wd, home)))
  withr::with_envvar(c(R_PROFILE_USER = file.path(wd, ".Rprofile")), expect_true(.personal_profile(NULL, home)))
})

test_that("an environment file that names the profiles does not take the session's libraries from a preview", {
  here <- normalizePath(.libPaths(), "/")
  wd <- withr_tempdir()
  dir.create(file.path(wd, "mine"))
  mine <- normalizePath(file.path(wd, "mine"), "/")
  other <- file.path(wd, "other.R")
  writeLines(sprintf(".libPaths('%s')", mine), other)
  env <- file.path(wd, "Renviron")
  writeLines(sprintf(c("R_PROFILE=%s", "R_PROFILE_USER=%s"), normalizePath(other, "/")), env)
  withr::local_envvar(R_ENVIRON_USER = env)
  ok <- function(out) {
    out <- strsplit(trimws(out), "\r?\n")[[1L]]
    expect_identical(out[seq_len(length(here) - 1L)], here[-length(here)])
    expect_false(mine %in% out)
  }
  withr::local_options(tflplanner.warm_r = FALSE)
  ok(.run_rscript(libs_code, wd, 120)$stdout)
  w <- .rscript_start(libs_code, wd, 120)
  w$p$wait(120000)
  ok(.rscript_end(w)$stdout)
  withr::local_options(tflplanner.warm_r = TRUE)
  withr::defer(.pv_worker_stop())
  expect_false(is.null(.pv_worker_start(wd)))
  ok(.run_rscript(libs_code, wd, 120)$stdout)
})

test_that("a personal profile with digits, OutDec and a locale does not part a preview from the official run", {
  skip_if_not_installed("rtfreporter")
  local_home()
  s <- suppressMessages(create_sample_study(run = FALSE))
  id <- "T-14-1-2"
  prof <- withr::local_tempfile(fileext = ".R")
  writeLines(c("options(digits = 3, OutDec = ',', scipen = -3)", "invisible(Sys.setlocale('LC_COLLATE', 'C'))"), prof)
  withr::local_envvar(R_PROFILE_USER = prof)
  rtf <- function() list.files(s$path, paste0("^", id, "[.]rtf$"), recursive = TRUE, full.names = TRUE)[1L]
  same <- function(f) {
    x <- readLines(f, warn = FALSE, encoding = "UTF-8")
    # (the program's path in the footer: the study's, or the run folder's copy; written with \\ on Windows)
    x <- sub("^(.*[{]\\\\footer .*ri0 ).*(T-14-1-2[.]R)", "\\1<path>\\2", x)
    x <- gsub("[0-9]{4}-[0-9]{2}-[0-9]{2}|[0-9]{2}[A-Za-z]{3}[0-9]{4}|[0-9]{1,2}:[0-9]{2}(:[0-9]{2})?", "<time>", x)
    x
  }
  suppressMessages(run_study(s, id))
  expect_true(file.exists(rtf()))
  preview <- same(rtf())
  unlink(rtf())
  r <- suppressMessages(run_batch(s, c("ard", "tfl"), only = id))
  expect_true(r$ok, info = paste(r$output, collapse = "\n"))
  expect_true(file.exists(rtf()))
  expect_identical(preview, same(rtf()))
})

test_that("an official run where the site sets its own libraries: its ARDs are read, not made again", {
  local_home()
  site_profile()
  s <- suppressMessages(create_sample_study(run = FALSE))
  r <- suppressMessages(run_batch(s, "ard", only = "T-14-1-2"))
  expect_true(r$ok, info = paste(r$output, collapse = "\n"))
  s <- open_study(s$meta$study_id)
  root <- .ard_run_current(s, "T-14-1-2")
  here <- normalizePath(.libPaths(), "/")
  expect_true(all(here %in% attr(.run_packages(root), "libs")))
  expect_true(.run_ard_same(s, "T-14-1-2", root))
  # nothing of the app's own profile is in the study: a run by hand, or on
  # another PC, is as before
  fs <- list.files(s$path, "[.](R|csv|txt|log|yml|json)$", recursive = TRUE, full.names = TRUE)
  expect_true(any(startsWith(fs, root)))
  hit <- vapply(fs, function(x) any(grepl("child_r|TFLPLANNER_(LIBS|SITE|USER)", readLines(x, warn = FALSE), useBytes = TRUE)), NA)
  expect_identical(basename(fs[hit]), character())
})
