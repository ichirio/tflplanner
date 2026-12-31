# The study definition as tflspec's YAML spec (2026-10-15): study.yml and
# spec/ (data.yml, defaults.yml, toc.yml,
# outputs/<id>.yml), one file a report.  The planner holds the spec itself
# and the sheets the screens read are a view of it (spec_model.R, #407).  A study whose
# spec/ still holds the workbooks of an earlier tflplanner is not read: it
# says the old files are no longer read, and how to convert them.

# Whether a study folder has a YAML spec: spec/outputs/, or spec/toc.yml
# (a study saved with no report yet has no outputs folder)
.has_yaml_spec <- function(root) {
  sp <- file.path(root, study_layout()[["spec"]])
  dir.exists(file.path(sp, tflspec::.study_file("outputs"))) || file.exists(file.path(sp, tflspec::.study_file("toc")))
}

# The format of a study folder's definition: "yaml" (.has_yaml_spec()),
# "sheets" (the old files of an earlier tflplanner -- the workbooks, the
# ARD's JSON -- no longer read: only said) or "none" (nothing yet)
.study_format <- function(root) {
  sp <- file.path(root, study_layout()[["spec"]])
  if (.has_yaml_spec(root)) return("yaml")
  old <- c(.table_file, .report_file, .ard_json, .ard_file, .lf_file)
  if (any(file.exists(file.path(sp, old)))) "sheets" else "none"
}

# The YAML spec's files, relative to the study folder (the converter's list
# of what it could not convert and the backups are not the study's)
.spec_files_yaml <- function(root) {
  sp <- study_layout()[["spec"]]
  f <- tflspec::.study_path(c("study", "data", "defaults", "options", "toc"))
  dd <- tflspec::.study_path("outputs", root)
  if (dir.exists(dd)) {
    f <- c(f, file.path(sp, "outputs", sort(list.files(dd, "\\.ya?ml$", recursive = TRUE))))
  }
  f[file.exists(file.path(root, f))]
}

# The planner read from a study folder: its spec (.spec_of_folder()) and the
# view made from it.  What the YAML holds that the sheets cannot is the
# attribute `not_converted`.
.planner_from_yaml <- function(root) {
  sp <- .spec_of_folder(root)
  # (a study.yml alone, with no copy of a series yet: no page to make rows of)
  p <- if (.has_yaml_spec(root) || length(.study_series_in(root))) .planner_from_spec(sp$study, sp$outputs) else .empty_view()
  p$spec <- sp
  p
}

# The study's own code lists of tflspec's study$codelists: its defaults.yml's,
# without the names only its series copies have (attribute "from": "study"
# or "series <name>", tflspec R/series_codelists.R).  The sheets and the
# defaults.yml a save writes hold the study's own; a series' list stays in
# the series.  Lists with no "from" are all the study's.
.own_codelists <- function(cl) .tflspec_fn(".study_own_codelists")(cl)

# The keys study.yml takes, by the map they are keys of ("study", its top
# level; "settings", "ai", "keys"): tflspec's one list (its R/spec_keys.R,
# spec-keys-v2), which every reader and writer follows
.study_yml_keys <- function(part = "study") .tflspec_fn(".spec_keys_of")(part)

# study.yml's top-level keys the save writes: the study's fields, when it
# was created and updated and by which tflplanner (.spec_put_study()), and
# tflspec's own (spec_version, packages, settings, keys, setup, tokens) --
# of the keys
# study.yml takes (.study_yml_keys()).  Always written from the planner,
# never kept from the file before: a key the writer leaves out (it is
# empty) is gone.
.study_yml_writer_keys <- function() {
  intersect(c(.study_fields(), "created", "updated", "tflplanner", "spec_version",
              "packages", "settings", "keys", "setup", "tokens"), .study_yml_keys())
}

# The keys of study.yml's `settings:` the save writes: the study sheets'
# (.study_keys; the study's rounding is options.yml's `rounding:`, not a
# setting), the report sheet's study row (file, program) and the app's own
# (.study_own_settings) -- of the keys `settings:` takes
# (.study_yml_keys("settings")).  The same: never kept from the file
# before.
.study_yml_writer_settings <- function() {
  intersect(c(unlist(.study_keys, use.names = FALSE), "file", "program",
              .study_own_settings), .study_yml_keys("settings"))
}

# A YAML text's keys at `indent` spaces, each with its lines, by key: from
# the comment lines just above the key to the line before the next key
# (the comment lines just above the next key belong to that one).
.yaml_key_chunks <- function(lines, indent = 0L) {
  lines <- as.character(lines)
  body <- substring(lines, indent + 1L)
  at <- which(startsWith(lines, strrep(" ", indent)) & grepl("^[^[:space:]#-][^:]*:", body))
  if (!length(at)) return(list())
  keys <- gsub("^[\"']|[\"']$", "", sub(":.*$", "", body[at]))
  is_comment <- grepl("^[[:space:]]*#", lines)
  out <- lapply(seq_along(at), function(n) {
    i <- at[n]
    j <- if (n < length(at)) at[n + 1L] - 1L else length(lines)
    while (j > i && is_comment[j]) j <- j - 1L
    from <- i
    while (from > 1L && is_comment[from - 1L]) from <- from - 1L
    lines[from:j]
  })
  stats::setNames(out, keys)
}

# A `settings:` key's lines (.yaml_key_chunks()) as the keys of its map, by
# key, each at 2 spaces as the writer has them.  A flow map
# (`settings: {a: 1}`): its keys as the YAML package writes them.
.study_yml_settings_chunks <- function(chunk) {
  if (is.null(chunk)) return(list())
  k <- grep("^settings:", chunk)[1L]
  if (is.na(k)) return(list())
  rest <- chunk[-seq_len(k)]
  if (!grepl("^settings:[[:space:]]*(#.*)?$", chunk[k])) {
    v <- tryCatch(yaml::yaml.load(paste(chunk[k:length(chunk)], collapse = "\n"))$settings,
                  error = function(e) NULL)
    if (!is.list(v) || is.null(names(v))) return(list())
    return(stats::setNames(lapply(names(v), function(n) {
      paste0("  ", strsplit(sub("\n$", "", yaml::as.yaml(v[n])), "\n", fixed = TRUE)[[1L]])
    }), names(v)))
  }
  vals <- rest[nzchar(trimws(rest)) & !grepl("^[[:space:]]*#", rest)]
  if (!length(vals)) return(list())
  ind <- nchar(sub("^( *).*$", "\\1", vals[1L]))
  out <- .yaml_key_chunks(rest, ind)
  if (ind != 2L) {
    pad <- strrep(" ", ind)
    out <- lapply(out, function(x) ifelse(startsWith(x, pad), paste0("  ", substring(x, ind + 1L)), x))
  }
  out
}

# study.yml's text as the save writes it (`lines`), with what of `old` (the
# file's text before) the writer does not write kept as it was:
# - every top-level key that is not the writer's (.study_yml_writer_keys())
#   and not in `lines` -- the AI screens' `ai:`, a key tflspec or the AI kit
#   writes, a block written by hand -- its lines and the comment lines just
#   above it, in their old order, at the end;
# - every key of the old `settings:` that is not the writer's
#   (.study_yml_writer_settings()) and not in the new `settings:` -- a key
#   no sheet holds -- at the end of the new `settings:` (a `settings:` of
#   its own when `lines` has none).
# A key the writer writes is the writer's line, never the old one.  A key
# study.yml does not take (.study_yml_keys()) is kept too, as it was: it is
# said when the study opens (.study_spec_read()), and the file's own to
# change, never dropped by a save.
.keep_study_yml_keys <- function(lines, old) {
  lines <- as.character(lines)
  new_top <- .yaml_key_chunks(lines)
  old_top <- .yaml_key_chunks(old)
  top <- as.character(setdiff(names(old_top), c(names(new_top), .study_yml_writer_keys())))
  old_set <- .study_yml_settings_chunks(old_top[["settings"]])
  new_set <- .study_yml_settings_chunks(new_top[["settings"]])
  set <- as.character(setdiff(names(old_set), c(names(new_set), .study_yml_writer_settings())))
  if (length(set)) {
    # (a `settings:` the writer wrote as a flow map: as it is)
    add <- unlist(old_set[set], use.names = FALSE)
    at <- grep("^settings:[[:space:]]*(#.*)?$", lines)[1L]
    if (!is.na(at)) {
      end <- at
      while (end < length(lines) && grepl("^[ ]", lines[end + 1L])) end <- end + 1L
      lines <- append(lines, add, after = end)
    } else if (is.null(new_top[["settings"]])) {
      lines <- c(lines, "settings:", add)
    }
  }
  c(lines, unlist(old_top[top], use.names = FALSE))
}

# The study's definition written into its folder: the spec's text of each file,
# only when it differs from the file's (a save that changes one report writes its
# file), a report's file gone from the definition removed when it is the one the
# last save wrote (`own(rel)`).  The files, as save_study() lists them: file,
# status; the planner saved is the attribute `planner`.  `before_write`: called
# with the planner just before the files are written (what they were is read then).
.save_yaml_spec <- function(p, meta, root, own = function(rel) FALSE,
                            before_write = NULL) {
  p$spec$study$dir <- normalizePath(root, "/", mustWork = FALSE)
  if (is.function(before_write)) before_write(p)
  files <- .spec_write(p, root, own)
  # (the study's copy of its series is its files from now on: a text kept
  # here would write an older state over a later change of the file -- a
  # copy again from the source, a Page dialog edit -- at the next save;
  # review 2026-12-06, finding 3)
  p <- .spec_drop_series_text(p)
  # the series card's unsaved values, into the study's copies of the
  # series (#753); the planner saved has none left
  if (length(p$series_edits)) {
    files <- rbind(files, .series_save_edits(root, p$series_edits))
    p$series_edits <- NULL
  }
  # the Page tab's unsaved study-wide page edits, into the `page:` block of
  # the study's copied style definitions (R/style_page.R); none left either
  if (length(p$style_edits)) {
    files <- rbind(files, .style_save_edits(root, p$style_edits))
    p$style_edits <- NULL
  }
  # (the programs written next are of the copy as it is written now)
  p <- .view_of_copy(p, meta, root)
  # (what is saved is what the next renames are renamed from)
  p$spec$origin <- .saved_origin(p$spec$outputs)
  attr(files, "planner") <- p
  files
}

# Is a file (its path in the study) one of the study's copy of its series?
.is_series_file <- function(f) startsWith(as.character(f), paste0(study_layout()[["spec"]], "/series/"))

# The planner whose view is read with the study's copy of its series as it is
# now: one read with another (a value of the copy saved now, another session's
# save, the last save written back) is read again from its spec, its analyses
# and values being the copy's
.view_of_copy <- function(p, meta, root) {
  now <- .study_series_md5(root)
  if (!is.null(p$spec$copy) && !identical(p$spec$copy, now)) {
    p <- .put_other_edits(.planner_of_spec(p$spec, meta), .other_edits(p))
  }
  p$spec$copy <- now
  p
}

# The planner without the spec texts of the study's copy of its series
# (spec/series/...): all of them, or the files `rels` (paths in the study).
# The copy's files are what tflspec and the screens read once they are
# written or copied again.
.spec_drop_series_text <- function(p, rels = NULL) {
  tx <- p$spec$text
  if (is.null(tx)) return(p)
  drop <- .is_series_file(names(tx))
  if (!is.null(rels)) drop <- drop & names(tx) %in% rels
  if (any(drop)) p$spec$text <- tx[!drop]
  p
}
