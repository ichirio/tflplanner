# A series in an installed package (tflspec#1311): a new study is made with it,
# its copy says where it is from, and the series card shows it.  Two invented
# packages with a series of one name, made in a library of the test.

# tflspec's own series under the name acme_v1 in the packages `pkgs`, each
# with its own value of population_safety
si_packages <- function(pkgs, env = parent.frame()) {
  lib <- withr_tempdir(env)
  for (p in names(pkgs)) {
    src <- file.path(withr_tempdir(env), p)
    dir.create(file.path(src, "inst", "series"), recursive = TRUE)
    writeLines(c(paste0("Package: ", p), "Version: 0.0.1", "Title: An Invented Series",
                 "Description: For a test.", "License: GPL-3"), file.path(src, "DESCRIPTION"))
    writeLines(character(), file.path(src, "NAMESPACE"))
    to <- file.path(src, "inst", "series")
    file.copy(tflspec::tfl_series_dir("tflspec_v1"), to, recursive = TRUE)
    file.rename(file.path(to, "tflspec_v1"), file.path(to, "acme_v1"))
    f <- file.path(to, "acme_v1", "series.yml")
    y <- sub("^name: tflspec_v1$", "name: acme_v1", readLines(f, encoding = "UTF-8"))
    y <- sub("^  population_safety: .*$", paste0("  population_safety: ", pkgs[[p]]), y)
    writeLines(y, f, useBytes = TRUE)
    utils::install.packages(src, lib = lib, repos = NULL, type = "source", quiet = TRUE)
  }
  withr::local_libpaths(lib, action = "prefix", .local_envir = env)
  lib
}

test_that("a new study is made with a series of an installed package, the one chosen of two", {
  skip_on_cran()
  home <- withr_tempdir()
  withr::local_options(tflplanner.home = home)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  si_packages(c(pkone = "ONE", pktwo = "TWO"))
  expect_true(all(c("tflspec_v1", "pkone::acme_v1", "pktwo::acme_v1") %in% .series_names()))
  expect_match(as.character(.series_select_input("ns_series")), "pktwo::acme_v1", fixed = TRUE)
  s <- suppressMessages(create_study("SI-001", series = "pktwo::acme_v1"))
  root <- file.path(s$path, "spec", "series")
  expect_identical(list.files(root), "acme_v1")
  expect_identical(tflspec::tfl_series_read("acme_v1", dir = root)$values$population_safety, "TWO")
  from <- yaml::read_yaml(file.path(root, "acme_v1", "copied.yml"))[["series.yml"]]$from
  expect_identical(from[c("source", "package", "version")],
                   list(source = "installed", package = "pktwo", version = "0.0.1"))
  expect_true(all(tfl_template_status(s$path)$status == "same"))
  # (a name alone is one of the series folders'; a package without it stops)
  expect_error(create_study("SI-002", series = "acme_v1"), "No template series acme_v1", fixed = TRUE)
  expect_error(.series_pick("pkthree::acme_v1"), "in an installed package pkthree", fixed = TRUE)
  # the card: the copy's own source is the row chosen, the other row is not the study's
  server <- function(input, output, session) {
    rv <- .series_server(input, output, session, study_dir = shiny::reactive(s$path))
  }
  shiny::testServer(server, {
    d <- tflspec::tfl_series_list()
    session$flushReact()
    expect_identical(rv$path, d$path[d$package %in% "pktwo"])
    expect_identical(rv$saved, list())
    session$setInputs(series_list_rows_selected = which(d$package %in% "pkone"))
    expect_match(output$series_values$html, "This study has no copy of this series", fixed = TRUE)
  })
  # a value changed on the card is saved against that package's values
  .series_save_edits(s$path, list(acme_v1 = list(population_safety = "SAF9")))
  expect_identical(tflspec::tfl_series_read("acme_v1", dir = root)$values$population_safety, "SAF9")
  .series_save_edits(s$path, list(acme_v1 = stats::setNames(list(), character())))
  expect_identical(tflspec::tfl_series_read("acme_v1", dir = root)$values$population_safety, "TWO")
})
