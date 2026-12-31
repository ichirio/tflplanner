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
# and `unreadable` (this version refuses the file: named by `problems$file`, the
# reading's, or an error of tflspec's check on it, .check_copied_files() -- a
# reading stops at some files only, the others stop the check or the run).
.series_renew_plan <- function(study_dir, problems = NULL) {
  study_dir <- normalizePath(study_dir, "/", mustWork = TRUE)
  st <- tfl_template_status(study_dir)
  if (!nrow(st)) {
    return(cbind(st[, c("series", "template")], id = character(), rel = character(),
                 status = character(), action = character(), unreadable = logical(),
                 stringsAsFactors = FALSE))
  }
  rel <- substring(normalizePath(st$file, "/", mustWork = FALSE), nchar(study_dir) + 2L)
  refused <- c(problems$file, file.path(study_layout()[["spec"]], tflspec::.check_copied_files(study_dir)$file))
  action <- c(source_changed = "renew", study_changed = "keep", both_changed = "both",
              source_missing = "gone", same = "same")[st$status]
  data.frame(series = st$series, template = st$template,
             id = paste0(st$series, "/", st$template), rel = rel, status = st$status,
             action = unname(action), unreadable = rel %in% refused,
             stringsAsFactors = FALSE)
}

# The rows of a plan the renewal can put right: refused by this version, and shipped by it
.series_renewable <- function(plan) plan$unreadable & plan$action %in% c("renew", "keep", "both")

# What to do about a refused file of the study's copy of a series, for the texts that say
# "change the files as each line says": not that, the copy is made again.  `path`, the study
# folder; NULL: not known here.  `files`, the refused files; NULL when none is a copied one.
.copy_again_text <- function(files, path = NULL) {
  hit <- files[grepl("^spec/series/", files)]
  if (length(hit) && !is.null(path)) {
    # safe: a copy whose plan cannot be made keeps every file it was asked about
    pl <- tryCatch(.series_renew_plan(path), error = function(e) NULL)
    if (!is.null(pl)) hit <- intersect(hit, pl$rel[pl$action %in% c("renew", "keep", "both")])
  }
  if (!length(hit)) return(NULL)
  q <- encodeString(if (is.null(path)) "<study folder>" else normalizePath(path, "/", FALSE), quote = "\"")
  paste0("The files under spec/series/ are the study's copy of the templates: do not change them by hand, ",
         "copy them again. In the app: \"Renew the copy of the series\". In R:\n",
         "  st <- tfl_template_status(", q, ")\n",
         "  tfl_recopy_templates(", q, ", paste0(st$series, \"/\", st$template)[st$status == \"source_changed\"])")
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
  # only the files refused: a renewed template takes its own parameter names, so a file that
  # reads is left as it is (a report that runs with it keeps running); `aside`: ticked, changed by the study
  todo <- plan$id[(plan$action == "renew" & plan$unreadable) | (plan$id %in% aside & plan$action %in% c("keep", "both"))]
  for (id in todo) suppressWarnings(tfl_recopy_templates(study_dir, id))
  # a template the renewed ones name in `extends:` that the old copy lacks is brought along; nothing else
  added <- character()
  repeat {
    miss <- character()
    for (id in unique(c(todo, added))) {
      sr <- sub("/.*$", "", id); nm <- sub("^[^/]+/", "", id)
      f <- file.path(study_dir, study_layout()[["spec"]], "series", sr, "templates", paste0(nm, ".yml"))
      ex <- tryCatch(yaml::read_yaml(f)$extends, error = function(e) NULL)
      for (e in as.character(unlist(ex))) {
        e <- sub("^[^/]+/", "", e)
        have <- file.exists(file.path(study_dir, study_layout()[["spec"]], "series", sr, "templates", paste0(e, ".yml")))
        if (!have) miss <- c(miss, paste0(sr, "/", e))
      }
    }
    miss <- setdiff(unique(miss), added)
    if (!length(miss)) break
    for (m in miss) tryCatch(suppressMessages(tfl_copy_templates(study_dir, m)), error = function(e) NULL)
    added <- c(added, miss)
  }
  bdir <- file.path(study_dir, study_layout()[["spec"]], ".backup")
  list(plan = plan, done = todo, added = added, reports = .series_renew_reports(study_dir),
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
    if (is.na(m) || !grepl("no longer read", m, fixed = TRUE)) next
    m <- sub("^tfl_template_resolve\\(\\): ", "", m)
    # tflspec's own words: "`ref` is no longer read: write `ref_group: Control`" -- the line in the file
    # with that key, and the line tflspec says to write there; no guess beyond that
    kv <- regmatches(m, regexec("`([^`]+)` is no longer read: write `([^`]+)`", m))[[1L]]
    old <- new <- NA_character_
    if (length(kv) == 3L) {
      lines <- readLines(f, warn = FALSE, encoding = "UTF-8")
      i <- grep(paste0("^\\s+", gsub("([.])", "\\\\\\1", kv[2L]), ":( |$)"), lines)
      if (length(i)) {
        old <- lines[i[1L]]
        # (tflspec names a bare key, a rename: the line keeps its value; a `key: value` is the line itself)
        new <- if (grepl(":", kv[3L], fixed = TRUE)) paste0(sub("^(\\s+).*$", "\\1", old), kv[3L]) else
          sub(paste0("^(\\s+)", gsub("([.])", "\\\\\\1", kv[2L]), ":"), paste0("\\1", kv[3L], ":"), old)
      }
    }
    out[[length(out) + 1L]] <- data.frame(id = as.character(y$id %||% sub("[.]ya?ml$", "", basename(f))),
                                          file = file.path("spec", "outputs", basename(f)), message = m,
                                          old = old, new = new, stringsAsFactors = FALSE)
  }
  if (length(out)) do.call(rbind, out) else
    data.frame(id = character(), file = character(), message = character(), old = character(), new = character())
}

# ---------------------------------------------------- a report's own `figure:`
# An older report file names its figure function at the top of the file,
# `figure: {name: km_curves, args: {...}}` (or `figure: km_curves`); this
# version reads the function as the one card of `content:`.  The lines to put
# in are made from the report's own text (the arguments' lines are kept as
# they are, only moved in), and checked by reading both back and comparing
# the values.  Nothing is written: the study's files are the study's.

.figure_yaml_read <- function(lines) {
  keep <- function(x) x
  yaml::yaml.load(paste(lines, collapse = "\n"),
                  handlers = list(r = function(x) structure(x, class = "tfl_r_value"), expr = keep))
}

# The report files of a study with a top-level `figure:` key, and what to put
# instead, all of them (no stop at the first).  A data frame, one row a report:
# file (under the study), id, old (the lines), new (the lines), `has_content`
# (the report has a `content:` of its own already), ok (the new lines read back
# to the same function and arguments) and note.
.figure_old_form <- function(study_dir) {
  dir <- file.path(study_dir, study_layout()[["spec"]], "outputs")
  rows <- list()
  for (f in sort(list.files(dir, "[.]ya?ml$", full.names = TRUE))) {
    lines <- readLines(f, warn = FALSE, encoding = "UTF-8")
    i <- grep("^figure:", lines)
    if (!length(i)) next
    i <- i[[1L]]
    # the block: the key's line and the lines after it that are indented or empty or comments
    j <- i
    while (j < length(lines) && grepl("^(\\s|#|$)", lines[j + 1L])) j <- j + 1L
    while (j > i && grepl("^\\s*(#.*)?$", lines[j])) j <- j - 1L
    old <- lines[i:j]
    fix <- .figure_new_lines(old)
    # what this version says to the report with those lines in it (an argument the
    # function calls otherwise now, say): told, never changed for the study
    check <- if (isTRUE(fix$ok)) .figure_check(study_dir, c(lines[seq_len(i - 1L)], fix$new, lines[-seq_len(j)])) else ""
    rows[[length(rows) + 1L]] <- data.frame(
      file = substring(normalizePath(f, "/"), nchar(normalizePath(study_dir, "/")) + 2L),
      id = sub("[.]ya?ml$", "", basename(f)), stringsAsFactors = FALSE,
      old = I(list(old)), new = I(list(fix$new)), has_content = any(grepl("^content:", lines)),
      ok = fix$ok, note = fix$note, check = check)
  }
  if (length(rows)) do.call(rbind, rows) else
    data.frame(file = character(), id = character(), old = I(list()), new = I(list()),
               has_content = logical(), ok = logical(), note = character(), check = character(), stringsAsFactors = FALSE)
}

# The `content:` lines for the old `figure:` block `old` (its lines).
.figure_new_lines <- function(old) {
  v <- tryCatch(.figure_yaml_read(old)$figure, error = function(e) NULL)
  if (is.null(v)) return(list(new = character(), ok = FALSE, note = "the block does not read as YAML"))
  name <- if (is.character(v) && length(v) == 1L) v else v$name
  args <- if (is.list(v)) v$args else NULL
  if (!is.character(name) || length(name) != 1L || !nzchar(name)) {
    return(list(new = character(), ok = FALSE, note = "no function name in it"))
  }
  # block form: the `args:` lines kept as written, moved in by two spaces
  a <- grep("^\\s+args:\\s*$", old)
  new <- if (length(a) == 1L && a < length(old)) {
    body <- old[(a + 1L):length(old)]
    c("content:", paste0("  - ", name, ":"), ifelse(nzchar(body), paste0("  ", body), body))
  } else if (is.null(args) || !length(args)) {
    c("content:", paste0("  - ", name, ": {}"))
  } else {
    # (flow form: written from the values)
    y <- yaml::as.yaml(args, indent.mapping.sequence = TRUE)
    c("content:", paste0("  - ", name, ":"), paste0("      ", strsplit(sub("\n$", "", y), "\n", fixed = TRUE)[[1L]]))
  }
  back <- tryCatch(.figure_yaml_read(new)$content, error = function(e) NULL)
  same <- !is.null(back) && length(back) == 1L && identical(names(back[[1L]]), name) &&
    isTRUE(all.equal(back[[1L]][[name]] %||% list(), args %||% list(), check.attributes = FALSE))
  list(new = new, ok = same,
       note = if (same) "" else "the new lines do not read back to the same values: write them by hand")
}

# What tflspec says to a report file made of `lines` ("" when it is content it
# can work out): its function's arguments are checked as a run checks them.
.figure_check <- function(study_dir, lines) {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  writeLines(lines, f, useBytes = TRUE)
  tryCatch({
    tflspec::tfl_content_code(tflspec::tfl_template_resolve(f, study = study_dir), study = study_dir)
    ""
  }, error = function(e) sub("^[^:]*: ", "", conditionMessage(e)))
}

# What the renewal would make of the reports, before it is pressed: the study's spec/ and study.yml
# copied to a temporary folder, renewed there, the reports looked at as .series_renew() does.  Nothing
# of the study is written.  `aside`: the ticked ids.  What .series_renew() gives (`done`, `added`,
# `reports`); NULL when it cannot be worked out.
.series_renew_preview <- function(study_dir, problems = NULL, aside = character()) {
  study_dir <- normalizePath(study_dir, "/", mustWork = TRUE)
  tmp <- tempfile("renew-preview")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  spec <- study_layout()[["spec"]]
  ok <- file.copy(file.path(study_dir, c("study.yml", spec)), tmp, recursive = TRUE)
  if (!all(ok)) return(NULL)
  tryCatch(.series_renew(tmp, aside = aside, problems = problems), error = function(e) NULL)
}
