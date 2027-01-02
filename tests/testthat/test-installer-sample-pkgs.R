# The update script (inst/launcher/update.R) installs the three packages and
# what they need, then the app's packages and the sample study's.  A library
# made by it alone must make every report of the sample study: this test
# reads what the sample's programs call and fails when a package is neither
# in that library nor in the script's lists (#1480).

# The packages the script's `sample_pkgs` and `app_pkgs` name
.update_lists <- function() {
  up <- parse(system.file("launcher", "update.R", package = "tflplanner"), keep.source = FALSE)
  pick <- function(name) {
    for (e in up) {
      if (is.call(e) && identical(e[[1L]], as.name("<-")) && identical(e[[2L]], as.name(name))) {
        return(as.character(eval(e[[3L]])))
      }
    }
    stop("update.R has no `", name, "`")
  }
  c(pick("app_pkgs"), pick("sample_pkgs"))
}

# The packages a piece of R code names: `pkg::`, library()/requireNamespace()
.code_names_pkgs <- function(code) {
  code <- paste(code, collapse = "\n")
  ns <- regmatches(code, gregexpr("\\b[A-Za-z][A-Za-z0-9.]*(?=:::?[A-Za-z._])", code, perl = TRUE))[[1L]]
  lib <- regmatches(code, gregexpr("(?:library|require|requireNamespace|check_pkg_installed)\\(\\s*(?:pkg\\s*=\\s*)?[\"']?[A-Za-z][A-Za-z0-9.]*", code, perl = TRUE))[[1L]]
  c(ns, sub("^.*\\(\\s*(?:pkg\\s*=\\s*)?[\"']?", "", lib))
}

# What a cardx function checks for before it runs (broom.helpers for
# ard_regression(): the package the call itself does not name)
.cardx_fn_needs <- function(fn) {
  ns <- asNamespace("cardx")
  # (a generic checks nothing: its methods do)
  fns <- grep(paste0("^", gsub(".", "[.]", fn, fixed = TRUE), "([.]|$)"), ls(ns, all.names = TRUE), value = TRUE)
  b <- unlist(lapply(fns, function(f) {
    x <- get0(f, envir = ns, mode = "function")
    if (is.null(x)) character() else paste(deparse(x), collapse = " ")
  }))
  hit <- unlist(regmatches(b, gregexpr("check_pkg_installed\\(\\s*(?:pkg\\s*=\\s*)?(?:c\\()?[^)]*\\)", b, perl = TRUE)))
  unlist(lapply(hit, function(h) regmatches(h, gregexpr("(?<=\")[A-Za-z][A-Za-z0-9.]*(?=\")", h, perl = TRUE))[[1L]]))
}

test_that("the update script's lists hold what the sample study's programs need (#1480)", {
  skip_on_cran()
  skip_if_not_installed("cardx")
  local_home()
  # (the user's sample study, finished: the test helpers shadow
  # create_sample_study() with the fixture SAMPLE-01, so it is made as it does)
  h <- tflplanner_home()
  study <- suppressMessages(.sample_make(.sample_id, studies_root(h), FALSE, .sample_id,
                                         NULL, NULL, NULL, NULL, NULL, h))$path
  expect_identical(basename(study), "DMY-001-SAMPLE")
  progs <- list.files(file.path(study, "programs"), pattern = "[.][Rr]$", recursive = TRUE, full.names = TRUE)
  helper <- file.path(study, "programs", "study_helpers.R")
  expect_true(file.exists(helper))
  # (batch.R is the batch runner, whose optional logrx engine is a choice)
  report <- progs[!basename(progs) %in% c("study_helpers.R", "batch.R")]
  txt <- unlist(lapply(report, readLines, warn = FALSE))

  # the packages the programs name, and those cardx's functions they call check for
  needed <- .code_names_pkgs(txt)
  cardx_fns <- unique(sub("^cardx::", "", unlist(regmatches(txt, gregexpr("cardx::[A-Za-z0-9_.]+", txt)))))
  needed <- c(needed, unlist(lapply(cardx_fns, .cardx_fn_needs)))
  # the study helpers the programs call, and those they call in turn: what
  # each one's code names
  exprs <- parse(helper, keep.source = FALSE)
  fns <- Filter(function(e) is.call(e) && identical(e[[1L]], as.name("<-")) && is.name(e[[2L]]) &&
                  is.call(e[[3L]]) && identical(e[[3L]][[1L]], as.name("function")), exprs)
  code <- stats::setNames(lapply(fns, function(e) deparse(e[[3L]])), vapply(fns, function(e) as.character(e[[2L]]), ""))
  calls <- function(name, text) any(grepl(paste0("(?<![A-Za-z0-9._])", gsub(".", "[.]", name, fixed = TRUE), "\\("), text, perl = TRUE))
  used <- character()
  repeat {
    add <- setdiff(names(code)[vapply(names(code), function(n) calls(n, c(txt, unlist(code[used]))), NA)], used)
    if (!length(add)) break
    used <- c(used, add)
  }
  for (n in used) {
    needed <- c(needed, .code_names_pkgs(code[[n]]),
                unlist(lapply(unique(sub("^cardx::", "", unlist(regmatches(code[[n]], gregexpr("cardx::[A-Za-z0-9_.]+", code[[n]]))))), .cardx_fn_needs)))
  }
  # the bundled templates' own code
  tpl <- list.files(tflspec::tfl_series_dir("tflspec_v1"), pattern = "[.](yml|R)$",
                    recursive = TRUE, full.names = TRUE)
  tpl <- tpl[!grepl("ard_(methods|statistics)[.]yml$", tpl)]
  needed <- c(needed, .code_names_pkgs(unlist(lapply(tpl, readLines, warn = FALSE))))
  # its data are SAS transport files
  if (any(grepl("[.]xpt", readLines(file.path(study, "spec", "data.yml"), warn = FALSE)))) {
    needed <- c(needed, "haven")
  }
  needed <- setdiff(unique(needed), c("pkg", ""))

  # what the script's installs bring anyway: R's own, the three packages and
  # what they import, and the lists
  db <- utils::installed.packages()
  d <- read.dcf(system.file("DESCRIPTION", package = "tflplanner"), fields = c("Depends", "Imports"))
  seed <- trimws(sub("\\(.*$", "", unlist(strsplit(paste(stats::na.omit(as.vector(d)), collapse = ","), ","))))
  seed <- setdiff(seed[nzchar(seed)], "R")
  own <- c(rownames(db)[db[, "Priority"] %in% c("base", "recommended")], "tflplanner", seed,
           unlist(tools::package_dependencies(c(seed, "tflspec", "rtfreporter"), db = db,
                                              which = c("Depends", "Imports", "LinkingTo"),
                                              recursive = TRUE)))
  listed <- .update_lists()
  # (a listed package's own requirements come with it: patchwork with ggsurvfit)
  lacking <- setdiff(needed, c(own, listed, unlist(tools::package_dependencies(
    listed, db = db, which = c("Depends", "Imports", "LinkingTo"), recursive = TRUE))))
  expect_identical(sort(lacking), character(), info = paste(
    "the sample's programs need packages update.R does not install:", paste(sort(lacking), collapse = ", ")))
  # the four the first run of a clean library found missing
  expect_true(all(c("haven", "ggsurvfit", "broom.helpers", "ratesci") %in% listed))
})
