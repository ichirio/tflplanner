# A study whose copy of its series is older than the packages (7-6-4-3,
# 7-6-4-4): the copy's files that no longer read are renewed from the
# series the packages ship, with what tfl_template_status() knows of each
# file.  Internal; from R, tfl_recopy_templates() stays the way.
#
#   source_changed  renewed          (the study did not change it)
#   study_changed   stays            (the study changed it)
#   both_changed    stays, listed    (the study changed it, the source moved)
#   source_missing  stays            (no longer shipped: reports may still name it)
#   same            nothing
# A kept file that is itself unreadable is put aside only when it is named in
# `aside` (the dialog: one tick each).  Nothing is ever deleted: a file that
# is replaced goes to <spec>/.backup/<yyyymmdd-HHMMSS>/ (not under spec/series/,
# so no reader takes it for a series).

# The files of the study's series copy and what to do with each:
# series, template, id (what tfl_recopy_templates() takes), rel (path under
# the study folder), status, action ("renew", "keep", "both", "gone", "same")
# and `unreadable` (the file is named by `problems$file`).
.series_renew_plan <- function(study_dir, problems = NULL) {
  study_dir <- normalizePath(study_dir, "/", mustWork = TRUE)
  st <- tfl_template_status(study_dir)
  if (!nrow(st)) {
    return(cbind(st[, c("series", "template")], id = character(), rel = character(),
                 status = character(), action = character(), unreadable = logical(),
                 stringsAsFactors = FALSE))
  }
  rel <- substring(normalizePath(st$file, "/", mustWork = FALSE), nchar(study_dir) + 2L)
  action <- c(source_changed = "renew", study_changed = "keep", both_changed = "both",
              source_missing = "gone", same = "same")[st$status]
  data.frame(series = st$series, template = st$template,
             id = paste0(st$series, "/", st$template), rel = rel, status = st$status,
             action = unname(action), unreadable = rel %in% (problems$file %||% character()),
             stringsAsFactors = FALSE)
}

# Renews the study's copy: every "renew" file, and the files of `aside` (ids
# of the plan; a kept file the study changed, put aside and replaced).  Then
# the files the old copy lacks are brought along (tfl_copy_templates(series =)
# copies what is not there and leaves what is).  Gives the plan's rows with
# `done` (what was replaced), `added` (the ids brought along) and `backup`
# (the folder the old files are in, NULL when none was replaced).
.series_renew <- function(study_dir, aside = character(), problems = NULL) {
  study_dir <- normalizePath(study_dir, "/", mustWork = TRUE)
  plan <- .series_renew_plan(study_dir, problems)
  stamp <- format(Sys.time(), "%Y%m%d-%H%M%S")
  old <- options(tflplanner.backup_stamp = stamp)
  on.exit(options(old), add = TRUE)
  todo <- plan$id[plan$action == "renew" | (plan$id %in% aside & plan$action %in% c("keep", "both"))]
  for (id in todo) suppressWarnings(tfl_recopy_templates(study_dir, id))
  before <- paste0(plan$series, "/", plan$template)
  added <- character()
  for (s in unique(plan$series)) {
    r <- tryCatch(suppressMessages(tfl_copy_templates(study_dir, series = s)), error = function(e) NULL)
    if (!is.null(r)) added <- c(added, paste0(r$series, "/", ifelse(is.na(r$template), "series.yml", r$template))[r$status == "copied"])
  }
  bdir <- file.path(study_dir, study_layout()[["spec"]], ".backup")
  list(plan = plan, done = todo, added = setdiff(added, before), reports = .series_renew_reports(study_dir),
       backup = if (length(todo) && dir.exists(file.path(bdir, stamp))) file.path(bdir, stamp))
}

# The reports that still name something the renewed series no longer reads
# (a template's parameter written as it was, `ref:` for `ref_group:`): their
# ids and what tflspec says, a data frame.  The renewal cannot change a
# report's own words; the study opens, and these reports say so when run.
.series_renew_reports <- function(study_dir) {
  out <- list()
  dir <- file.path(study_dir, study_layout()[["spec"]], "outputs")
  for (f in list.files(dir, "[.]ya?ml$", full.names = TRUE)) {
    y <- tryCatch(yaml::read_yaml(f), error = function(e) NULL)
    if (is.null(y$template)) next
    m <- tryCatch({
      tflspec::tfl_template_resolve(y, study = study_dir)
      NA_character_
    }, error = function(e) conditionMessage(e))
    if (!is.na(m) && grepl("no longer read", m, fixed = TRUE)) {
      out[[length(out) + 1L]] <- data.frame(id = as.character(y$id %||% sub("[.]ya?ml$", "", basename(f))),
                                            message = sub("^tfl_template_resolve\\(\\): ", "", m), stringsAsFactors = FALSE)
    }
  }
  if (length(out)) do.call(rbind, out) else data.frame(id = character(), message = character())
}
