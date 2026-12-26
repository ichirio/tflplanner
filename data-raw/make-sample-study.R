# The results of the finished sample study (inst/sample/DMY-001-SAMPLE/results.zip):
# one command rebuilds them from the study's SPEC, so that a change of a
# template (or of the SPEC) is one run of this script.
#
#   Rscript data-raw/make-sample-study.R      (from the repository's root)
#
# What it does:
#   1. makes the study the way a user gets it, in a temporary folder: the SPEC
#      of inst/sample/DMY-001-SAMPLE, the data from the AI sample's generator,
#      the series copied from the installed tflspec (create_sample_study(run = FALSE));
#   2. runs every report of the study's SPEC as an official run (run_batch()) with
#      the clock of the page footers fixed, so that a rebuild with nothing changed
#      writes the same files;
#   3. writes the reports' ARDs and RTFs into one zip, inst/sample/DMY-001-SAMPLE/results.zip
#      (fixed file times and order: the same results give the same file).  The
#      pages' footers name the program by its full path: a mark is written in its
#      place ("@RUN@/programs/tfl/<program>"), which create_sample_study() replaces
#      by the path of the run's folder it makes.  It stops when a file still carries a
#      path of this PC.
# The time in the footers is fixed on purpose (24Dec2026 09:00): so that a rebuild
# without a change gives the same files.  The Runs tab shows the time the study was made.
# The reports are the ones the SPEC's outputs folder has: no list of ids is kept.
# Needs the installed tflspec, rtfreporter, cards, cardx and haven; run it with
# tflplanner installed from this checkout (or pkgload).

repo <- normalizePath(".", "/")
stopifnot("run it from the repository's root" = file.exists(file.path(repo, "DESCRIPTION")),
          "run it from tflplanner's repository" = grepl("^Package: tflplanner", readLines(file.path(repo, "DESCRIPTION"), 1L)))
if (requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(repo, quiet = TRUE, helpers = FALSE)  # (the tests' helpers mask create_sample_study())
} else {
  library(tflplanner)
}
ship <- file.path(repo, "inst", "sample", "DMY-001-SAMPLE")
stamp <- as.POSIXct("2026-12-24 09:00:00", tz = "UTC")  # the clock of the footers and records
work <- tempfile("sample-build")
dir.create(work)
home <- file.path(work, "home")
setup_tflplanner(home = home)
s <- suppressMessages(create_sample_study(root = file.path(work, "studies"), run = FALSE, home = home))
s <- suppressMessages(save_study(s, home = home))
# the clock of the footers, in the study's own R file the programs read
user <- file.path(s$path, "programs", "study_user.R")
cat(sprintf("\noptions(rtfreporter.render_time = as.POSIXct('%s', tz = 'UTC'))\n",
            format(stamp, "%Y-%m-%d %H:%M:%S")), file = user, append = TRUE)
b <- run_batch(s, c("ard", "tfl"))
if (!isTRUE(b$ok)) {
  print(b$result[b$result$status != "OK", c("part", "output_id", "status", "note")])
  stop("the official run had errors: see ", b$batch, call. = FALSE)
}

# the results, from the run's folder (run_batch() gives its path, or its name)
bdir <- if (dir.exists(b$batch)) b$batch else file.path(s$path, "runs", basename(b$batch))
stopifnot(dir.exists(bdir))
res <- file.path(tempfile("results"))  # packed into one zip below
dir.create(res)
ard_to <- file.path(res, "ard", "report")
tfl_to <- file.path(res, "tfl")
for (d in c(ard_to, tfl_to)) dir.create(d, recursive = TRUE)
ids <- s$planner$outputs$output_id
# (the page footer names the program by its full path on this PC: a mark in its
# place, which create_sample_study() replaces by the path of the run's folder it makes)
path_swap <- utils::getFromNamespace(".sample_path_swap", "tflplanner")
lay <- study_layout()
for (id in ids) {
  info <- report_info(s$planner, id)
  rtf <- info$file  # relative to the run's folder (output/tfl/<id>.rtf)
  stopifnot(file.copy(file.path(bdir, rtf), file.path(tfl_to, basename(rtf))))
  n <- path_swap(file.path(tfl_to, basename(rtf)), bdir, file.path(lay[["programs_tfl"]], info$program), "mark")
  if (!n) {
    page <- readLines(file.path(tfl_to, basename(rtf)), warn = FALSE)
    stop("the page of ", id, " does not name its program by the path expected (",
         utils::getFromNamespace(".sample_path_rtf", "tflplanner")(bdir, file.path(lay[["programs_tfl"]], info$program)),
         "): ", paste(unique(regmatches(page, regexpr("[^ {}]*Generated on", page))), collapse = " | "),
         " | ", paste(unique(unlist(regmatches(page, gregexpr("[^ {}]*programs[^ {}]*", page)))), collapse = " | "), call. = FALSE)
  }
}
for (f in list.files(file.path(bdir, "output", "ard", "report"), full.names = TRUE)) {
  stopifnot(file.copy(f, ard_to))
}
# the records: the times of the build are the fixed ones; the fingerprints are
# written again when a study is made (they are that study's)
fixed <- format(stamp, "%Y-%m-%d %H:%M:%S")
for (f in list.files(ard_to, "[.]csv$", full.names = TRUE)) {
  r <- utils::read.csv(f, colClasses = "character")
  r$built <- fixed
  utils::write.csv(r, f, row.names = FALSE)
}
st <- utils::read.csv(file.path(bdir, "output", "tfl", "report_status.csv"), colClasses = "character")
st$built <- fixed
utils::write.csv(st[st$output_id %in% ids, ], file.path(tfl_to, "report_status.csv"), row.names = FALSE)

# no path of this PC, no temporary folder, in any shipped result
bad <- character()
for (f in list.files(res, recursive = TRUE, full.names = TRUE)) {
  x <- readBin(f, "raw", file.size(f))
  for (pat in c(normalizePath(work, "/"), work, Sys.getenv("HOME"), "/home/", "/tmp/", "C:/Users")) {
    if (nzchar(pat) && length(grepRaw(pat, x, fixed = TRUE))) bad <- c(bad, paste(basename(f), pat))
  }
}
if (length(bad)) stop("a shipped result holds a path of this PC:\n  ", paste(bad, collapse = "\n  "), call. = FALSE)
# one zip: the same bytes for the same results (fixed file times and order, no
# directory entries, no extra fields), so that a rebuild without a change gives
# the same file; create_sample_study() unpacks it with utils::unzip()
fs <- sort(list.files(res, recursive = TRUE))
Sys.setFileTime(file.path(res, fs), as.POSIXct("2026-12-24 09:00:00", tz = "UTC"))
zipfile <- file.path(ship, "results.zip")
unlink(zipfile)
unpacked <- sum(file.size(file.path(res, fs)))
unlink(file.path(ship, "results"), recursive = TRUE)  # (an older build's folder)
old <- setwd(res)
Sys.setenv(TZ = "UTC")
utils::zip(zipfile, fs, flags = "-X -D -9 -q")
setwd(old)
unlink(res, recursive = TRUE)
sz <- file.size(zipfile)
cat(sprintf("results: %d reports, %d files, %.2f MB unpacked, %.2f MB in the zip (the package gets the zip)\n",
            length(ids), length(fs), unpacked / 1e6, sz / 1e6))
if (!nzchar(Sys.getenv("SAMPLE_KEEP"))) unlink(work, recursive = TRUE) else cat("kept:", work, "\n")
