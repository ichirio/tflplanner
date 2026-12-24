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
#   the working folder's by its record of the definition and the setup, and
#                        by time: none of the rest came after it was made
#   a preview's          by its .ard_print()

# What an ARD is computed with besides the packages its program names: they
# are not in every record (cardx asks for them as it runs)
.ard_core_packages <- c("tflspec", "rtfreporter", "cards", "cardx", "broom", "broom.helpers", "dplyr", "survival")

# The later of the time a file was written and the time it came to its
# place: a copy may keep the time its original was written (a delivery made
# last week, copied in today)
.came_at <- function(x) {
  i <- file.info(x)
  pmax(as.numeric(i$mtime), as.numeric(i$ctime))
}

# Installed packages: `package`, `version`, `built`, `lib` (its library
# folder) and `at` (when it came there); NA for one that is not installed.
# Its DESCRIPTION is read again only when another file is there
.installed_cache <- new.env(parent = emptyenv())
.installed_now <- function(pkgs) {
  do.call(rbind, lapply(unique(pkgs), function(p) {
    dir <- find.package(p, lib.loc = .libPaths(), quiet = TRUE)
    if (!length(dir)) {
      return(data.frame(package = p, version = NA_character_, built = NA_character_,
                        lib = NA_character_, at = NA_real_, stringsAsFactors = FALSE))
    }
    at <- .came_at(file.path(dir[[1L]], "DESCRIPTION"))
    key <- paste(dir[[1L]], at)
    if (is.null(.installed_cache[[key]])) {
      d <- utils::packageDescription(p, lib.loc = dirname(dir[[1L]]))
      .installed_cache[[key]] <- data.frame(
        package = p, version = as.character(d$Version), built = as.character(d$Built %||% NA),
        lib = normalizePath(dirname(dir[[1L]]), "/", FALSE), at = at, stringsAsFactors = FALSE)
    }
    .installed_cache[[key]]
  }))
}

# The packages an R code names (pkg::fn)
.code_packages <- function(code) {
  x <- unlist(regmatches(code, gregexpr("[A-Za-z][A-Za-z0-9.]+(?=:::?[A-Za-z.`])", code, perl = TRUE)))
  sort(unique(as.character(x)))
}

# The packages an ARD made by `code` is computed with, as they are now: one
# text for .ard_print(), another when one is updated or installed again
.ard_packages_print <- function(code) {
  d <- .installed_now(sort(unique(c(.code_packages(code), .ard_core_packages))))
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
  w <- strsplit(trimws(c(part("^package +version$"), part("^package +study[.]yml +installed$"))), " +")
  w <- w[lengths(w) >= 2L]
  if (!length(w)) return(NULL)
  d <- unique(data.frame(package = vapply(w, `[[`, "", 1L),
                         version = vapply(w, function(v) v[[length(v)]], ""), stringsAsFactors = FALSE))
  libs <- part("^The library paths")
  structure(d, libs = normalizePath(trimws(libs[nzchar(trimws(libs))]), "/", FALSE))
}

# Every package of the run is the one installed now.  A released version by
# its number; a version under development, or a package the record does not
# name, by its place and time: in a library the run used, there before the run
.run_packages_same <- function(root) {
  was <- .run_packages(root)
  if (is.null(was)) return(FALSE)
  now <- .installed_now(c(was$package, .ard_core_packages))
  v <- was$version[match(now$package, was$package)]
  # (one no record names and that is not here: nothing used it)
  now <- now[!(is.na(v) & is.na(now$version)), , drop = FALSE]
  v <- was$version[match(now$package, was$package)]
  if (anyNA(now$version) || any(!is.na(v) & v != now$version)) return(FALSE)
  loose <- is.na(v) | .dev_version(now$version)
  made <- as.numeric(file.info(.run_ard_file(root))$mtime)
  all(!loose | (now$lib %in% attr(was, "libs") & now$at <= made))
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
  d <- d[basename(d$program) == paste0(id, ".R") & grepl("/ard/", d$program, fixed = TRUE), , drop = FALSE]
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
  .run_packages_same(root)
}

# The working folder's ARD file `f` was made after everything it reads came:
# the data files, the series' R files and the packages
.work_ard_same <- function(study, f) {
  made <- as.numeric(file.info(f)$mtime)
  if (is.na(made) || .data_newer(study, f)) return(FALSE)
  r <- .setup_series_r_files(study$path)
  at <- c(if (length(r)) .came_at(r), .installed_now(.ard_core_packages)$at)
  !any(at > made, na.rm = TRUE)
}

# A data file of the study came after the file `f` was written
.data_newer <- function(study, f) {
  ds <- study$planner$ard$datasets$path
  ds <- ds[!is.na(ds) & nzchar(ds)]
  if (!length(ds)) return(FALSE)
  any(.came_at(.data_file(study$path, ds)) > as.numeric(file.info(f)$mtime), na.rm = TRUE)
}
