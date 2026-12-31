# May an ARD made before be read in place of making it again (a preview's,
# the builder's)?  Only when everything it is made from is what it was: the
# definition, the study's setup and its series' functions, the data files and
# the packages.  What cannot be told counts as changed: the ARD is made again,
# never an old number shown.
#
#   an official run's    by the run's own record: data_read.csv (each data
#                        file's md5), ard_status.csv (definition, setup),
#                        snapshot.csv (the series' R files),
#                        session_info.txt (the packages) -- a study copied to
#                        another PC keeps it
#   the working folder's by the app's record of what it was made from
#                        (.keep_work_ard()); without one, not read
#   a preview's          by its .ard_print()

# What an ARD is computed with besides the packages its code names: they are
# not in every record (cardx asks for them as it runs).  `stats`: R itself
.ard_core_packages <- c("stats", "tflspec", "rtfreporter", "cards", "cardx", "broom", "broom.helpers",
                        "dplyr", "survival")

# The later of the time a file was written and the time it came to its
# place: a copy may keep the time its original was written (a delivery made
# last week, copied in today)
.came_at <- function(x) {
  i <- file.info(x)
  pmax(as.numeric(i$mtime), as.numeric(i$ctime))
}

# Installed packages: `package`, `version`, `built`, `lib` (its library
# folder), `at` (when it came there) and `uses` (the packages it depends on,
# imports or suggests); NA for one that is not installed.  Its DESCRIPTION is
# read again only when another file is there
.installed_cache <- new.env(parent = emptyenv())
.installed_now <- function(pkgs) {
  pkgs <- unique(pkgs)
  libs <- .libPaths()
  # (a package installed or taken away changes its library's folder: with
  # the same folders, what was read a moment ago stands -- some hundred
  # files to ask for on Windows, at every report opened)
  key <- list(pkgs, libs, .came_at(libs))
  now <- as.numeric(Sys.time())
  for (x in .installed_cache$read) {
    if (now - x$time < 300 && identical(x$key, key)) return(x$value)
  }
  value <- .installed_read(pkgs, libs)
  .installed_cache$read <- utils::head(c(list(list(key = key, time = now, value = value)),
                                         .installed_cache$read), 12L)
  value
}
.installed_read <- function(pkgs, libs) {
  # (every place at once: a file's times asked for one at a time are slow on
  # Windows)
  f <- outer(libs, pkgs, function(l, p) file.path(l, p, "DESCRIPTION"))
  at <- matrix(.came_at(as.vector(f)), nrow = length(libs))
  do.call(rbind, lapply(seq_along(pkgs), function(k) {
    i <- which(!is.na(at[, k]))[1L]
    if (is.na(i)) {
      return(data.frame(package = pkgs[[k]], version = NA_character_, built = NA_character_,
                        lib = NA_character_, at = NA_real_, uses = "", stringsAsFactors = FALSE))
    }
    key <- paste(f[i, k], at[i, k])
    if (is.null(.installed_cache[[key]])) {
      d <- utils::packageDescription(pkgs[[k]], lib.loc = libs[[i]])
      u <- unlist(strsplit(paste(c(d$Depends, d$Imports, d$Suggests), collapse = ","), ",", fixed = TRUE))
      u <- setdiff(trimws(sub("[(].*", "", gsub("[[:space:]]+", " ", u))), c("R", ""))
      .installed_cache[[key]] <- data.frame(
        package = pkgs[[k]], version = as.character(d$Version), built = as.character(d$Built %||% NA),
        lib = normalizePath(libs[[i]], "/", FALSE), at = at[i, k], uses = paste(u, collapse = " "),
        stringsAsFactors = FALSE)
    }
    .installed_cache[[key]]
  }))
}

# The packages an R code names: pkg::fn, library(pkg), requireNamespace("pkg")
.code_packages <- function(code) {
  code <- as.character(code[!is.na(code)])
  a <- unlist(regmatches(code, gregexpr("[A-Za-z][A-Za-z0-9.]+(?=:::?[A-Za-z.`])", code, perl = TRUE)))
  re <- "(?:library|require|requireNamespace|loadNamespace)[(][[:space:]]*[\"']?([A-Za-z][A-Za-z0-9.]+)"
  b <- unlist(regmatches(code, gregexpr(re, code, perl = TRUE)))
  sort(unique(c(as.character(a), sub(re, "\\1", as.character(b), perl = TRUE))))
}

# The packages an ARD made by `code` in this study is computed with, as they
# are now: those the code, the study's setup and its series' functions name,
# and the core's; with what these use (cardx fits a model by the package it
# suggests for it).  Those installed.  `setup`: the code of study_setup.R as
# the report uses it (.ard_made_now()), in the place of the file's
.setup_packages_cache <- new.env(parent = emptyenv())
.ard_packages <- function(study, code = character(), setup = NULL) {
  f <- .study_setup_present(study$path)
  if (!is.null(setup)) f <- f[names(f) != "setup"]
  code <- c(code, setup)
  f <- c(unname(f), .setup_series_r_files(study$path))
  key <- paste(f, .md5_kept(f), collapse = "\r")
  if (!identical(.setup_packages_cache$key, key)) {
    .setup_packages_cache$named <- .code_packages(unlist(lapply(f, readLines, warn = FALSE, encoding = "UTF-8")))
    .setup_packages_cache$key <- key
  }
  d <- .installed_now(sort(unique(c(.code_packages(code), .setup_packages_cache$named, .ard_core_packages))))
  d <- .installed_now(sort(unique(c(d$package, unlist(strsplit(d$uses, " ", fixed = TRUE))))))
  d[!is.na(d$version), , drop = FALSE]
}

# ... as one text for .ard_print(), another when one is updated or installed again
.ard_packages_print <- function(study, code, setup = NULL) {
  d <- .ard_packages(study, code, setup)
  c(R.version.string, paste(d$package, d$version, d$built))
}

# A version under development (a fourth number): two builds may share it
.dev_version <- function(v) lengths(strsplit(as.character(v), "[.-]")) > 3L

# The packages an official run's session_info.txt says it used: `package`
# and `version`, with the library folders it used (attribute "libs").  NULL:
# no record
.run_packages <- function(root) {
  f <- file.path(root, "session_info.txt")
  if (!file.exists(f)) return(NULL)
  x <- readLines(f, warn = FALSE, encoding = "UTF-8")
  end <- which(!nzchar(x))
  part <- function(re) {
    i <- grep(re, x)[1L]
    if (is.na(i)) character() else x[seq(i + 1L, min(end[end > i], length(x) + 1L) - 1L)]
  }
  w <- strsplit(trimws(part("^package +version$")), " +")
  w <- w[lengths(w) >= 2L]
  # (study.yml's packages against those installed: package, study.yml's, installed, DIFFERS or
  # nothing -- the version the run had is the installed one, whatever study.yml says)
  w2 <- strsplit(trimws(part("^package +study[.]yml +installed$")), " +")
  w2 <- w2[lengths(w2) >= 3L & !vapply(w2, function(v) identical(v[[3L]], "(not"), NA)]
  d <- unique(data.frame(package = c(vapply(w, `[[`, "", 1L), vapply(w2, `[[`, "", 1L)),
                         version = c(vapply(w, function(v) v[[length(v)]], ""), vapply(w2, `[[`, "", 3L)),
                         stringsAsFactors = FALSE))
  if (!nrow(d)) return(NULL)
  libs <- part("^The library paths")
  structure(d, libs = normalizePath(trimws(libs[nzchar(trimws(libs))]), "/", FALSE))
}

# Every package of the run is the one installed now, and what these packages
# use.  A released version by
# its number; a version under development, or a package the record does not
# name, by its place and time: in a library the run used, there before the run
.run_packages_same <- function(study, root) {
  was <- .run_packages(root)
  if (is.null(was)) return(FALSE)
  now <- .installed_now(c(was$package, .ard_packages(study)$package))
  v <- was$version[match(now$package, was$package)]
  # (one no record names and that is not here: nothing used it)
  now <- now[!(is.na(v) & is.na(now$version)), , drop = FALSE]
  v <- was$version[match(now$package, was$package)]
  # ("3.8-12" is recorded as "3.8.12")
  dots <- function(x) gsub("-", ".", x, fixed = TRUE)
  if (anyNA(now$version) || any(!is.na(v) & dots(v) != dots(now$version))) return(FALSE)
  loose <- is.na(v) | .dev_version(now$version)
  made <- as.numeric(file.info(.run_ard_file(root))$mtime)
  if (is.na(made)) return(FALSE)
  isTRUE(all(!loose | (now$lib %in% attr(was, "libs") & now$at <= made)))
}

# The R files the study's own code sources (`files`: its setup files, `code`:
# a report's), and those they source: their paths, from the study's folder.
# `all`: FALSE when a source() names no file as text, so that which one it
# reads cannot be told (study_setup.R's own: the series' R files, counted
# beside this)
.sourced_files <- function(root, files, code = character()) {
  setup <- basename(files) == "study_setup.R"
  todo <- c(list(list(txt = code, own = TRUE)), Map(function(f, s) list(
    txt = readLines(f, warn = FALSE, encoding = "UTF-8"), own = !s), files, setup))
  out <- character()
  all <- TRUE
  lit <- "(?<![A-Za-z0-9_.])(?:sys[.])?source[(]\\s*(?:file\\s*=\\s*)?[\"']([^\"']+)[\"']"
  any <- "(?<![A-Za-z0-9_.])(?:sys[.])?source[(]"
  while (length(todo)) {
    txt <- unlist(strsplit(as.character(todo[[1L]]$txt), "\n", fixed = TRUE))
    own <- todo[[1L]]$own
    todo <- todo[-1L]
    txt <- paste(txt[!is.na(txt) & !grepl("^\\s*#", txt)], collapse = "\n")
    n <- function(re) lengths(regmatches(txt, gregexpr(re, txt, perl = TRUE)))
    if (own && n(any) > n(lit)) all <- FALSE
    f <- sub(lit, "\\1", regmatches(txt, gregexpr(lit, txt, perl = TRUE))[[1L]], perl = TRUE)
    f <- setdiff(f, c(out, substring(files, nchar(root) + 2L)))
    out <- c(out, f)
    full <- .data_file(root, f)
    todo <- c(todo, lapply(full[file.exists(full)], function(x) list(
      txt = readLines(x, warn = FALSE, encoding = "UTF-8"), own = TRUE)))
  }
  list(files = out, all = all)
}

# ... as one text for .ard_print().  Which file cannot be told: every R file
# of the study's programs folder counts
.sourced_print <- function(root, files, code = character()) {
  s <- .sourced_files(root, files, code)
  f <- .data_file(root, s$files)
  if (!s$all) f <- c(f, sort(list.files(file.path(root, "programs"), "[.][Rr]$", recursive = TRUE, full.names = TRUE)))
  if (length(f)) paste(f, .md5_kept(f), collapse = ";")
}

# md5 of files, kept while a file's size and times are the same
.md5_kept_cache <- new.env(parent = emptyenv())
.md5_kept <- function(files) {
  i <- file.info(files)
  vapply(seq_along(files), function(k) {
    if (is.na(i$size[k])) return(NA_character_)
    key <- paste(i$size[k], as.numeric(i$mtime[k]), as.numeric(i$ctime[k]))
    hit <- .md5_kept_cache[[files[[k]]]]
    if (!is.null(hit) && identical(hit$key, key)) return(hit$md5)
    md5 <- unname(tools::md5sum(files[[k]]))
    .md5_kept_cache[[files[[k]]]] <- list(key = key, md5 = md5)
    md5
  }, "")
}

# The study's own templates and its copies of series (spec/templates/,
# spec/series/: the templates, page standards, styles and R functions every
# report is made with), each file with its md5: what a preview and the AI's
# drafts' build are made from beside their own definitions
.study_series_md5 <- function(root) {
  dirs <- file.path(root, tflspec::tfl_study_layout()[["spec"]], c("templates", "series"))
  f <- unlist(lapply(dirs, function(d) {
    f <- sort(list.files(d, recursive = TRUE), method = "radix")
    if (length(f)) stats::setNames(file.path(d, f), file.path(basename(d), f))
  }))
  if (length(f)) paste(names(f), .md5_kept(f), collapse = ";") else ""
}

.read_run_csv <- function(root, name, need) {
  f <- file.path(root, name)
  d <- if (file.exists(f)) tryCatch(utils::read.csv(f, colClasses = "character"), error = function(e) NULL)
  if (is.data.frame(d) && all(need %in% names(d))) d
}

# The latest official run's ARD of a report (`root`: its folder) was made
# from what is there now (its definition: .ard_run_current())
.run_ard_same <- function(study, id, root) {
  # the data files its program read
  d <- .read_run_csv(root, "data_read.csv", c("program", "file", "md5"))
  if (is.null(d)) return(FALSE)
  d <- d[basename(d$program) == .ard_prog_name(id) & grepl("/ard/", d$program, fixed = TRUE), , drop = FALSE]
  if (!nrow(d) || anyNA(d$md5)) return(FALSE)
  if (!identical(.md5_kept(.data_file(study$path, d$file)), d$md5)) return(FALSE)
  # the setup, and the R files of the series it sources
  rs <- .read_ard_status(study, root = root)
  rec <- .ard_recorded_setup(rs[rs$output_id %in% id, , drop = FALSE][1L, ])
  if (!nzchar(rec) || .setup_changed(rec, study$path)) return(FALSE)
  r <- .setup_series_r_files(study$path)
  if (length(r)) {
    s <- .read_run_csv(root, "snapshot.csv", c("path", "md5"))
    # (<series>/R/<file>: the end of both paths)
    end3 <- function(p) sub("^.*/([^/]+/[^/]+/[^/]+)$", "\\1", gsub("\\", "/", p, fixed = TRUE))
    if (is.null(s) || !identical(s$md5[match(end3(r), end3(s$path))], .md5_kept(r))) return(FALSE)
  }
  # the other files its code sources
  own <- unname(.study_setup_present(study$path))
  code <- tryCatch(.ard_code_of(study$planner, id), error = function(e) NULL)
  o <- .sourced_files(study$path, own, code)
  if (!o$all) return(FALSE)
  if (length(o$files)) {
    s <- .read_run_csv(root, "snapshot.csv", c("path", "md5"))
    if (is.null(s) || !identical(s$md5[match(o$files, gsub("\\", "/", s$path, fixed = TRUE))],
                                 .md5_kept(.data_file(study$path, o$files)))) return(FALSE)
  }
  .run_packages_same(study, root)
}

# The working folder's ARD of a report, made by its program in the app
# (update_study_ard()): what it was made from (its .ard_print() before the
# program ran) and its file's md5, kept in tflplanner's home beside the
# preview's.  Made otherwise -- by the program run in the R console, on
# another PC -- it has none, and a preview makes its own
.work_ard_kept <- function(study, id) sub("[.]rds$", "_work.rds", .meta_file(study, id))
.keep_work_ard <- function(study, id, print) {
  f <- .work_ard_kept(study, id)
  ard <- file.path(study$path, .report_ard_rel(id))
  if (is.null(print) || !file.exists(ard)) return(invisible(unlink(f)))
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  saveRDS(list(print = print, md5 = .md5_kept(ard)), f)
}

# ... is that one still, and made from what is there now: anything different
# from its record, not only newer (a delivery may bring an older time)
.work_ard_same <- function(study, id) {
  f <- .work_ard_kept(study, id)
  was <- if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL)
  if (is.null(was$print) || is.null(was$md5)) return(FALSE)
  identical(was$md5, .md5_kept(file.path(study$path, .report_ard_rel(id)))) &&
    identical(was$print, .ard_print(study, id))
}
