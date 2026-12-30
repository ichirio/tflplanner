# What a SPEC says of its reports for the combine (spec 5-7): each report's
# number, printed title, section and RTF name, in the combine's order.
# tflspec works every report out for it (10 s and more for 37), so it is kept
# -- by the content it was made from (.spec_titles_file()), so that it cannot
# be old: another content is another file.  A run's folder has its own copy of
# the SPEC, the same files as the study's when the run started: what was made
# from the study then is found for the run.  What is kept is a cache: losing
# it costs time only.

# Kept files at most, the oldest go
.spec_titles_max <- 50L

# The SPEC's own files in the folder `dir` (a study, or a run's copy): the md5
# of their names and contents; NULL: no SPEC there
.spec_titles_md5 <- function(dir) {
  own <- c(.study_file(), study_layout()[["spec"]])
  if (!all(file.exists(file.path(dir, own)))) return(NULL)
  f <- c(own[1L], file.path(own[2L], list.files(file.path(dir, own[2L]), recursive = TRUE, all.files = TRUE)))
  f <- sort(f, method = "radix")
  .code_hash_md5(list(f, unname(tools::md5sum(file.path(dir, f)))))
}

# Where the titles of a SPEC of the md5 `md5` are kept: named by it and by what
# else they are made with (.maker_env()).  A package loaded from its source
# (no build time) changes without a sign: kept for this R only
.spec_titles_file <- function(md5) {
  env <- .maker_env()
  root <- if (all(nzchar(env$builds))) file.path(tflplanner_home(), "cache") else tempdir()
  file.path(root, "titles", paste0(.code_hash_md5(list(md5, env)), ".rds"))
}

# The titles of the SPEC in `dir` as kept: list(rows, problem, file) -- `rows`
# NULL with a `problem` when tflspec does not read the SPEC, both NULL when
# nothing is kept (or the kept file does not read: made anew) -- and `md5`
.spec_titles_kept <- function(dir) {
  md5 <- .spec_titles_md5(dir)
  if (is.null(md5)) return(list(problem = paste("There is no SPEC in", dir)))
  f <- .spec_titles_file(md5)
  # safe: a kept file that does not read is made anew
  x <- if (file.exists(f)) tryCatch(suppressWarnings(readRDS(f)), error = function(e) NULL)
  c(if (is.list(x)) x, list(file = f, md5 = md5))
}

# Kept, or none: is there anything to work out?
.spec_titles_known <- function(x) !is.null(x$rows) || !is.null(x$problem)

# The titles of the SPEC in `dir`, worked out when none are kept
.spec_titles <- function(dir) {
  x <- .spec_titles_kept(dir)
  if (.spec_titles_known(x)) x else .spec_titles_make(dir, x$file, x$md5)
}

# The titles worked out and kept in `file`, unless the SPEC is no longer the
# one of `md5`, the content the file is named by
.spec_titles_make <- function(dir, file, md5) {
  x <- .spec_titles_read(dir)
  if (!identical(.spec_titles_md5(dir), md5)) {
    stop("The SPEC in ", dir, " changed while it was read: try again.", call. = FALSE)
  }
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile("titles-", tmpdir = dirname(file))
  .write_whole(saveRDS(x, tmp))
  .rename_retry(tmp, file)
  all <- list.files(dirname(file), "[.]rds$", full.names = TRUE)
  unlink(all[order(file.mtime(all), decreasing = TRUE)][-seq_len(.spec_titles_max)])
  c(x, list(file = file, md5 = md5))
}

# tflspec's reading: list(rows) or, for a SPEC it does not read, list(problem)
.spec_titles_read <- function(dir) {
  not_read <- function(e) list(problem = conditionMessage(e))
  # safe: what tflspec warns of a SPEC the Check tab says; the combine wants its titles
  st <- tryCatch(suppressWarnings(suppressMessages(tflspec::tfl_read_study_spec(dir))), error = not_read)
  if (!is.null(st$problem)) return(st)
  # (a form this tflspec refuses may show only when the reports are read)
  tryCatch({
    # (no RTF is asked of it: it wants a file all the same)
    # safe: as above
    r <- suppressMessages(tflspec::tfl_combine_rtf(st, file.path(dir, .study_file()), output_file = NULL))$rows
    outs <- tflspec::tfl_read_outputs(dir)
    list(rows = data.frame(
      output_id = r$output_id, number = r$number, title = r$title,
      section = .toc_sections(st$toc$outputs, r$output_id),
      file = vapply(outs[r$output_id], function(o) basename(tflspec::tfl_report_path(o, study = st)), ""),
      stringsAsFactors = FALSE, row.names = NULL))
  }, tflspec_spec_form = not_read)
}

# The reports' sections by a TOC's entries (NA: none)
.toc_sections <- function(entries, ids) {
  vapply(entries[match(ids, .toc_ids(entries))], function(e) as.character(e$section %||% NA)[1L], "",
         USE.NAMES = FALSE)
}

# The titles worked out behind, in an R process of its own (.combine_job()),
# for the next one who asks: when an official run starts, and by the combine
# dialog.  The job's key; NULL: they are kept already.  One job for one
# content, whoever asks and from whichever folder
.spec_titles_ahead <- function(dir) {
  x <- .spec_titles_kept(dir)
  if (.spec_titles_known(x)) return(invisible(NULL))
  key <- paste("titles", x$file)
  if (!.combine_bg_busy(key)) {
    .combine_job(key, ".spec_titles_make", list(dir = dir, file = x$file, md5 = x$md5), wd = dir)
  }
  invisible(key)
}
