# A child R that has loaded other packages than the session says so (5-6-1-3,
# 5-6-1-4, 8-7-4-2): the check is base R in the child's profile, so an older
# tflplanner found first cannot hide it
skip_on_cran()

# a made-up package `name` of `version` (and a RemoteSha) in a new library
fake_pkg <- function(lib, name, version, sha = NA, env = parent.frame()) {
  d <- file.path(lib, name)
  dir.create(d, recursive = TRUE)
  writeLines(c(paste("Package:", name), paste("Version:", version), "Title: x", "Description: x.",
               if (!is.na(sha)) c("RemoteType: github", paste("RemoteSha:", sha))), file.path(d, "DESCRIPTION"))
  d
}
# the child: its output and status, started with the variables .child_r_env() sets, `pkgs` the session's
child <- function(lib, pkgs, guard = "say", file = tempfile(), lang = "en", code = "cat('RAN\n')") {
  env <- .child_r_env(site_libs = TRUE, guard = guard, guard_file = file)
  env[["R_LIBS"]] <- paste(c(lib, .libPaths()), collapse = .Platform$path.sep)
  env[["TFLPLANNER_LIBS"]] <- env[["R_LIBS"]]
  env[["TFLPLANNER_SESSION_PKGS"]] <- pkgs
  env[["TFLPLANNER_GUARD_LANG"]] <- lang
  r <- processx::run(file.path(R.home("bin"), "Rscript"), c("--no-init-file", "--no-environ", "-e", code),
                     env = env, error_on_status = FALSE)
  list(status = r$status, out = r$stdout, err = r$stderr, said = if (file.exists(file)) readLines(file, warn = FALSE))
}
row <- function(p, v, s = "", f = "", lib = "somewhere") paste(p, v, s, f, lib, sep = "|")

test_that("an older tflplanner found first: an official run ends before it does anything, others say it", {
  lib <- withr_tempdir()
  fake_pkg(lib, "tflplanner", "0.0.1", "aaaaaaaa11111111")
  s <- row("tflplanner", "0.0.2.9285", "3ab40192ffff")
  r <- child(lib, s, guard = "stop")
  expect_identical(r$status, 97L)
  expect_false(grepl("RAN", r$out))
  expect_match(r$err, "<<tflplanner-guard>> An R running in the background loads other packages than the app.", fixed = TRUE)
  expect_match(r$err, "tflplanner: app 0.0.2.9285 (3ab40192), background R 0.0.1 (aaaaaaaa).", fixed = TRUE)
  expect_match(r$err, "The run was stopped before it wrote anything.", fixed = TRUE)
  expect_true(any(grepl("background R 0.0.1", r$said, fixed = TRUE)))
  # a preview, a check, a send: the sentence, no stop, nothing about a run
  r <- child(lib, s, guard = "say")
  expect_identical(r$status, 0L)
  expect_true(grepl("RAN", r$out))
  expect_false(grepl("stopped before", r$err))
  expect_match(r$err, "Previews and check results may differ from what the app's own version makes.", fixed = TRUE)
  expect_true(any(grepl("Previews and check results may differ", r$said, fixed = TRUE)))
  # (an official run has the stop line instead)
  expect_false(grepl("Previews and check results", child(lib, s, guard = "stop")$err))
  expect_match(r$err, "background R 0.0.1", fixed = TRUE)
  # Japanese: the line of a child that does not stop
  r <- child(lib, s, guard = "say", lang = "ja")
  expect_match(r$err, "\u30d7\u30ec\u30d3\u30e5\u30fc\u3084\u691c\u67fb\u306e\u7d50\u679c\u304c\u3001\u30a2\u30d7\u30ea\u306e\u7248\u3067\u4f5c\u308b\u7269\u3068\u9055\u3046\u3053\u3068\u304c\u3042\u308a\u307e\u3059\u3002", fixed = TRUE)
  expect_false(grepl("\u5b9f\u884c\u306f\u3001", r$err))
  r <- child(lib, s, guard = "stop", lang = "ja")
  expect_match(r$err, "裏で動く R", fixed = TRUE)
  expect_match(r$err, "tflplanner：アプリ 0.0.2.9285（3ab40192）", fixed = TRUE)
  expect_match(r$err, "実行は、何も書き込む前に止めました。", fixed = TRUE)
  expect_true(length(r$said) >= 3L)
})

test_that("what is a difference, and what is only a line", {
  lib <- withr_tempdir()
  fake_pkg(lib, "tflplanner", "0.0.2.9285", "3ab40192ffffffff")
  stops <- function(s) child(lib, s, guard = "stop")$status == 97L
  # the same version and commit, in another place: a line, no stop
  r <- child(lib, row("tflplanner", "0.0.2.9285", "3ab40192", lib = "/elsewhere"), guard = "stop")
  expect_identical(r$status, 0L)
  expect_match(r$err, "same version and commit, in another library place", fixed = TRUE)
  expect_length(r$said, 0L)
  # the same commit, the library place written otherwise (case, slashes): nothing at all
  r <- child(lib, row("tflplanner", "0.0.2.9285", "3ab40192", lib = normalizePath(lib, "/")), guard = "stop")
  expect_identical(r$status, 0L)
  expect_false(grepl("guard", r$err))
  # same version, another commit: a difference
  expect_true(stops(row("tflplanner", "0.0.2.9285", "ffffffff")))
  # same version, the commit not known on one side: one line, no stop
  expect_false(stops(row("tflplanner", "0.0.2.9285", "")))
  expect_match(child(lib, row("tflplanner", "0.0.2.9285", ""), guard = "stop")$err, "known on one side only", fixed = TRUE)
  # another version: a difference, with or without commits
  expect_true(stops(row("tflplanner", "0.0.2.9300", "")))
  # a session package loaded from a folder: never a stop
  r <- child(lib, row("tflplanner", "0.0.2.9300", "", "F"), guard = "stop")
  expect_identical(r$status, 0L)
  expect_match(r$err, "loaded from a folder", fixed = TRUE)
  # a package the child does not find, or a row it cannot read: said, no stop
  r <- child(lib, paste(row("nopkgzz", "9.9.9", "abc"), "garbage", sep = ";"), guard = "stop")
  expect_identical(r$status, 0L)
  # no variable (a program run by hand): nothing
  env <- c("current", R_LIBS = lib)
  r <- processx::run(file.path(R.home("bin"), "Rscript"), c("--no-init-file", "--no-environ", "-e", "cat('RAN')"),
                     env = env, error_on_status = FALSE)
  expect_identical(r$stdout, "RAN")
  expect_identical(r$stderr, "")
})

test_that("a profile of its own that prints lines does not mix with the guard, and an error of the guard stops nothing", {
  lib <- withr_tempdir()
  fake_pkg(lib, "tflplanner", "0.0.1")
  fake_pkg(lib, "nopkgzz", "0.0.1")
  site <- file.path(lib, "Rprofile.site")
  writeLines("cat('line of the site\\t@@\\n')", site)
  withr::local_envvar(R_PROFILE = site)
  r <- child(lib, row("tflplanner", "0.0.2", ""), guard = "stop")
  expect_identical(r$status, 97L)
  expect_match(r$out, "line of the site", fixed = TRUE)
  expect_false(grepl("guard", r$out))
  # an unreadable DESCRIPTION: a note, the process goes on
  writeLines("\u0001\u0002", file.path(lib, "nopkgzz", "DESCRIPTION"))
  r <- child(lib, row("nopkgzz", "0.0.2", ""), guard = "stop")
  expect_identical(r$status, 0L)
  expect_true(grepl("RAN", r$out))
})

test_that("the session's own packages, as the children are told them", {
  s <- strsplit(strsplit(.session_pkgs(), ";", fixed = TRUE)[[1L]], "|", fixed = TRUE)
  expect_true("tflplanner" %in% vapply(s, `[`, "", 1L))
  e <- .child_r_env(guard = "stop", guard_file = "x.txt")
  expect_identical(unname(e[["TFLPLANNER_GUARD"]]), "stop")
  expect_false(any(grepl("(KEY|TOKEN|SECRET)", names(e))))
})

test_that("an official run whose child loads another version than the session stops before it writes anything", {
  skip_if_not_installed("rtfreporter")
  local_home()
  s <- suppressMessages(create_sample_study(run = FALSE))
  # (the session said to have another tflplanner than the one the child finds)
  testthat::local_mocked_bindings(.session_pkgs = function(...) "tflplanner|0.0.1|aaaaaaaa11111111||/somewhere")
  before <- list.files(s$path, recursive = TRUE, all.files = TRUE)
  .guard_poll()
  r <- suppressMessages(run_batch(s, "ard", only = "T-14-1-2"))
  expect_false(r$ok)
  expect_match(paste(r$output, collapse = "\n"), "The run was stopped before it wrote anything.", fixed = TRUE)
  expect_match(paste(r$output, collapse = "\n"), "tflplanner: app 0.0.1 (aaaaaaaa)", fixed = TRUE)
  expect_identical(list.files(s$path, recursive = TRUE, all.files = TRUE), before)
  # the app says it in the Runs page's box (what ended the run, 5-2-9), not as a second notice
  expect_length(.guard_poll(), 0L)
  why <- .run_ended_why(r$output)
  expect_identical(why$kind, "guard")
  expect_match(why$title, "An R running in the background loads other packages than the app.", fixed = TRUE)
})
