# "Download the study (zip)" (the Study tab): the study folder as a ZIP file.
# Without the data, no copy of a dataset goes, wherever it is in the folder:
# told by what the files are, not by one folder's name.

# The formats that hold a dataset and nothing else (R's workspaces too), and
# those a dataset may be in: these go when they are named as a dataset is
.zip_data_only <- "sas7bdat|sas7bcat|sas7bvew|xpt|v8xpt|v9xpt|xport|cport|cpt|stc|parquet|feather|arrow|sav|zsav|dta|rda|rdata"
.zip_data_maybe <- "rds|qs|qs2|csv|tsv|txt|tab|dat|json|ndjson|xlsx|xls|xlsm|xml"
.zip_archives <- "zip|7z|rar|tar|tgz|gz|bz2|xz"

# The datasets the study's data.yml files name (the study's, and those in
# the runs' and the backups' copies of the spec): their names and paths.
# Read line by line, so that a file that is no valid YAML still says them.
.zip_data_named <- function(root, files) {
  ln <- unlist(lapply(files[grepl("^data.*[.]yml$", basename(files), ignore.case = TRUE)], function(f) {
    readLines(file.path(root, f), warn = FALSE, encoding = "UTF-8")
  }), use.names = FALSE)
  get <- function(key) {
    m <- regmatches(ln, regexpr(sprintf("\\b%s:[ ]*(\"[^\"]*\"|'[^']*'|[^,}#]+)", key), ln, perl = TRUE))
    v <- gsub("^[\"']|[\"']$", "", trimws(sub("^[a-z]+:[ ]*", "", m)))
    unique(v[nzchar(v)])
  }
  path <- gsub("\\", "/", get("path"), fixed = TRUE)
  top <- paste0(tolower(sub("/+$", "", normalizePath(root, "/", mustWork = FALSE))), "/")
  inside <- startsWith(tolower(path), top)
  path[inside] <- substring(path[inside], nchar(top) + 1L)
  path <- sub("/+$", "", sub("^([.]/)+", "", path))
  list(path = tolower(path[nzchar(path)]),
       name = tolower(unique(c(get("dataset"), sub("[.][^.]*$", "", basename(path))))))
}

# Whether each of `files` (paths in the study folder `root`) is a copy of the
# data, or an archive that holds one (or that cannot be looked into)
.zip_is_data <- function(files, root) {
  if (!length(files)) return(logical())
  named <- .zip_data_named(root, files)
  f <- tolower(files)
  ends <- function(x, ext) grepl(sprintf("[.](%s)$", ext), x)
  told <- function(x) {
    # (adsl.rds, adsl_20260101.csv, adsl (2).csv; adsl.csv.gz)
    b <- basename(x)
    stem <- sub("[.].*$", "", b)
    first <- sub("[^a-z0-9].*$", "", stem)
    # the data folders: the study's, a run's
    grepl("^(runs/[^/]+/)?data/", x) |
      ends(sub("[.](gz|bz2|xz)$", "", x), .zip_data_only) |
      (stem %in% named$name | first %in% named$name) &
        ends(sub("[.](gz|bz2|xz)$", "", x), .zip_data_maybe)
  }
  out <- told(f)
  # the places data.yml names, in the study and in a run's copy of it (a
  # path may be a folder)
  for (p in named$path) {
    out <- out | f == p | endsWith(f, paste0("/", p)) | startsWith(f, paste0(p, "/")) |
      (startsWith(f, "runs/") & grepl(paste0("/", p, "/"), f, fixed = TRUE))
  }
  # a dataset's file copied under another name
  full <- file.path(root, files)
  size <- file.size(full)
  same <- which(!out & size > 0 & size %in% size[out])
  if (length(same)) {
    md5 <- tools::md5sum(full[out & size %in% size[same]])
    out[same] <- tools::md5sum(full[same]) %in% md5
  }
  for (i in which(!out & ends(f, .zip_archives))) {
    inner <- if (ends(f[i], "zip")) {
      tryCatch(tolower(zip::zip_list(full[i])$filename), error = function(e) NULL)
    }
    # (a study's or a run's own folder is the archive's first level)
    out[i] <- is.null(inner) ||
      any(told(inner) | told(sub("^[^/]+/", "", inner)) | grepl("(^|/)data/.", inner) | ends(inner, .zip_archives))
  }
  out
}

# The study folder `path` as the ZIP `file`; `data`: with its data
.study_zip <- function(path, file, data = FALSE) {
  # (trial/ -- the trial runs' working files -- is no part of the study)
  top <- list.files(path, all.files = FALSE)
  top <- top[tolower(top) != "trial"]
  if (!isTRUE(data)) {
    dirs <- top[dir.exists(file.path(path, top)) & tolower(top) != "data"]
    files <- c(top[!dir.exists(file.path(path, top))],
               unlist(lapply(dirs, function(d) {
                 file.path(d, list.files(file.path(path, d), recursive = TRUE, all.files = TRUE))
               }), use.names = FALSE))
    files <- files[file.exists(file.path(path, files)) & !dir.exists(file.path(path, files))]
    files <- files[!.zip_is_data(files, path)]
    # (an empty folder too: the study opens as it was)
    sub <- unlist(lapply(dirs, function(d) {
      c(d, file.path(d, list.dirs(file.path(path, d), full.names = FALSE)[-1L]))
    }), use.names = FALSE)
    sub <- sub[!grepl("^runs/[^/]+/data(/|$)", sub, ignore.case = TRUE)]
    # (a write of ai/decisions.md going on at this moment: its lock folder
    # and the file beside it are not the study's -- .ai_decisions_lock())
    files <- files[!grepl("^ai/[.]decisions", files)]
    sub <- sub[!grepl("^ai/[.]decisions", sub)]
    empty <- vapply(file.path(path, sub), function(d) {
      !length(list.files(d, all.files = TRUE, no.. = TRUE))
    }, NA)
    top <- c(sub[empty], files)
  }
  # (with the data the folders go in whole: ai/ then by what it holds, when
  # a write of ai/decisions.md is going on -- the same rule in both ZIPs)
  if (isTRUE(data) && "ai" %in% top) {
    kids <- list.files(file.path(path, "ai"), all.files = TRUE, no.. = TRUE)
    mid <- grepl("^[.]decisions", kids)
    if (any(mid)) top <- c(setdiff(top, "ai"), file.path("ai", kids[!mid]))
  }
  zip::zip(file, file.path(basename(path), top), root = dirname(path))
}

#' Download a study, or a run, as a ZIP
#'
#' The same as the Study tab's "Download the study (zip)" and the Run tab's
#' ZIP of a run.  `export_study_zip()` writes the study's folder as a ZIP
#' (the files that unpack as the study; its data only with `data = TRUE`, as
#' the tab's "with data" box).  `zip_batch()` writes one run's folder
#' ([list_batches()]) as a ZIP: `what = "output"` its output, logs and
#' run.csv; `"all"` the whole folder (not over the size limit of
#' config.yml's `zip_download_limit_mb`, 500 MB).
#'
#' @param study A study ([open_study()], [create_study()]).
#' @param file The ZIP file to write.
#' @param data Include the study's data folders (`FALSE`, as the tab does).
#' @param batch The run: its folder's name, as [list_batches()] shows it.
#' @param what `"output"` or `"all"`.
#' @return `file`, invisibly.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' s <- create_sample_study(run = FALSE)
#' z <- export_study_zip(s, tempfile(fileext = ".zip"))
#' head(utils::unzip(z, list = TRUE)$Name)
#' }
#' options(old)
#' @export
export_study_zip <- function(study, file, data = FALSE) {
  if (!inherits(study, "rtfstudy")) stop("`study` is a study (open_study()).", call. = FALSE)
  .study_zip(study$path, file, data = isTRUE(data))
  invisible(file)
}

#' @rdname export_study_zip
#' @export
zip_batch <- function(study, batch, file, what = c("output", "all")) {
  what <- match.arg(what)
  if (!inherits(study, "rtfstudy")) stop("`study` is a study (open_study()).", call. = FALSE)
  d <- list_batches(study)
  i <- match(batch, d$batch)
  if (is.na(i)) stop("The study has no run `", batch, "` (list_batches() lists them).", call. = FALSE)
  if (identical(d$state[i], "running")) {
    stop(batch, " is still running: download its ZIP when it has ended.", call. = FALSE)
  }
  if (identical(what, "all") && .dir_size_mb(d$path[i]) > .zip_limit_mb()) {
    stop("Over the ZIP download limit (", .zip_limit_mb(), " MB): use what = \"output\".", call. = FALSE)
  }
  .batch_zip(file, d$path[i], what)
}
