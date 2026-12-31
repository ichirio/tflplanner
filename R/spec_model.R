# The study's model is its YAML spec (#407, step B1 of the "YAML native"
# plan, _archive/tflplanner-yaml-native-plan-2026-10-17.md).  A planner of
# a study carries, in `p$spec`:
#
#   study    the study's spec, tflspec::tfl_read_study_spec() (study.yml,
#            data, defaults, toc)
#   outputs  the reports as their files say them (not resolved), a named
#            list of tfl_output, by id
#   text     every file's text (its lines), by its path relative to the
#            study folder: what was read, or what a save writes
#   where    the file each report is in, by id
#   base     the sheets' view (the planner without `spec`) the spec was
#            last in step with
#   meta     the study's fields then
#
# The sheets every screen reads (p$sheets, p$outputs, p$ard, p$lf,
# p$fig_designs, p$study, p$setup) are a view of the spec, made by
# tflspec::tfl_sheets_from_spec() (.planner_from_spec()).  A screen that
# still edits the sheets edits the view only; .spec_sync() takes the edits
# back into the spec through the bridge (tflspec::tfl_yaml_from_sheets(),
# what .planner_sheets() gives it) -- but only the files the edits change:
# the bridge is run on the view as it was (`base`) and as it is, and a file
# whose bridged text is the same both times keeps the spec's own text (and
# whatever of it the sheets cannot hold).  A report's file the edits do
# change takes from the bridge only the parts (and content items, and
# their arguments) the edits change; the rest stays the spec's
# (.spec_output_parts(), #415).  A save writes the files whose
# text differs from the disk's.  A part written straight into the spec
# (.spec_set_output(), the screens to come) has its view made again, for
# that report only.  A planner with no `spec` (a new study, the company
# standards, workbooks) is written whole from the bridge, as before.

# ------------------------------------------------------------- reading

# The spec of a study folder as the model holds it (NULL when the folder
# has no YAML spec; a spec with no report yet -- no outputs folder -- is
# one, its study a tfl_study_spec)
.spec_load <- function(root) {
  if (is.null(root) || !.has_yaml_spec(root)) {
    return(NULL)
  }
  rels <- sort(.spec_files_yaml(root), method = "radix")
  text <- stats::setNames(lapply(rels, function(r)
    readLines(file.path(root, r), encoding = "UTF-8", warn = FALSE)), rels)
  # the reports, in tfl_read_outputs()'s order (its files' list)
  out_dir <- file.path(root, study_layout()[["spec"]], "outputs")
  files <- list.files(out_dir, "\\.ya?ml$", recursive = TRUE)
  outputs <- list()
  where <- character()
  # (one pass of tflspec's reads: what every report asks for -- the series'
  # ARD methods catalog for each analysis -- found once, not once a report)
  if (tflspec::.call_once_open()) on.exit(tflspec::.call_once_close(), add = TRUE)
  for (f in files) {
    r <- tflspec::tfl_read_output(file.path(out_dir, f))
    if (inherits(r, "tfl_output")) r <- list(r)
    rel <- file.path(study_layout()[["spec"]], "outputs", f)
    for (o in r) {
      if (o$id %in% names(outputs)) {
        stop("The report ", o$id, " is in two files: ", where[[o$id]], " and ", rel, ".",
             call. = FALSE)
      }
      outputs[[o$id]] <- o
      where[[o$id]] <- rel
    }
  }
  # (a key study.yml does not take: the study without it, the key's
  # problem in `key_problems`, said when the study opens: .adopt_spec())
  study <- .study_spec_read(root)
  kp <- attr(study, "key_problems")
  attr(study, "key_problems") <- NULL
  list(study = study, outputs = outputs, text = text,
       where = where, base = NULL, meta = NULL, key_problems = kp, origin = .saved_origin(outputs))
}

# tflspec::tfl_sheets_from_spec() with the template reports expanded first
# (tflspec::tfl_template_to_spec()): the sheets then hold each one's items
# -- its ARD, preview and program -- whichever tflspec is installed (one
# that writes a template report to its own `templates` sheet, by name and
# args, leaves the expanding to the caller).  One that cannot be expanded
# (a KM type with no `data:` steps) is passed as it is, for tflspec to say.
.sheets_from_spec <- function(study, outputs) {
  .sheets_bridge(study, .sheets_expand(study, outputs))
}

# The reports as the sheets are made from them: a template report's items
.sheets_expand <- function(study, outputs) {
  lapply(outputs, function(o) {
    # (a code report, which names its kind's style, is its items already:
    # as tflspec's own expanding leaves it, PR-3b)
    if (!.names_template(o, study$dir)) return(o)
    full <- tryCatch(tflspec::tfl_template_to_spec(o, study), error = identity)
    if (inherits(full, "error")) return(o)
    .keep_header_cols(study$dir, o, full)
    full
  })
}

.sheets_bridge <- function(study, outputs) {
  # (what the sheets cannot hold is the view's loss only: a save keeps the
  # spec's own text for whatever the edits do not change (.spec_sync()),
  # and the view records it in `not_converted`.  tflspec's warnings of it
  # -- "... is not kept" -- are not shown: they never meant a loss in the
  # study's files, #1203 G7)
  withCallingHandlers(
    tflspec::tfl_sheets_from_spec(study, outputs),
    warning = function(w) {
      if (grepl("not kept", conditionMessage(w), fixed = TRUE)) invokeRestart("muffleWarning")
    })
}

# The planner (the sheets' view) made from a spec in memory: the sheets,
# the report list and setup, the ARD definition, the listing and figure
# sheets and the figure designs.  What the spec holds that the sheets cannot is the
# attribute `not_converted`.
.planner_from_spec <- function(study, outputs) {
  back <- .sheets_from_spec(study, outputs)
  p <- .planner_from_sheets(back$table, back$planner)
  # study.yml's settings no sheet holds (the treatment variable, the missing SD)
  st <- study$study$settings %||% list()
  for (k in .study_own_settings) {
    v <- st[[k]]
    if (length(v) == 1L && !is.na(v) &&
        (k %in% .study_settings_blank_ok || nzchar(as.character(v)))) {
      p$study[[k]] <- as.character(v)
    }
  }
  p$ard <- stats::setNames(lapply(names(.ard_sheets()), function(s)
    .normalize_ard_sheet(back$ard[[s]] %||% data.frame(), s)), names(.ard_sheets()))
  p$lf <- .empty_lf()
  for (sh in intersect(.lf_sheet_names, names(back$listing))) {
    p$lf[[sh]] <- .normalize_lf_sheet(back$listing[[sh]], sh)
  }
  for (id in names(back$figures)) {
    # (a figure with nothing in its list -- no template, no content, no
    # data -- has none)
    d <- .fig_norm(back$figures[[id]])
    if (length(Filter(length, d))) p <- .set_fig_list(p, id, d)
  }
  p <- .renamed_outputs(p)
  attr(p, "not_converted") <- back$not_converted
  p
}

# The planner without its spec: the view the screens edit (what is compared
# to tell an edit; what the state keeps)
.planner_body <- function(p) {
  if (is.null(p)) return(NULL)
  p$spec <- NULL
  # (what waits beside the spec for the save -- the Page tab's and the series
  # card's edits of the study's copy of its series -- is no part of the view:
  # unsaved by .other_edits())
  p$style_edits <- p$series_edits <- NULL
  attr(p, "not_converted") <- NULL
  # (what a writer tells the screen: the datasets made, the records left -- no part of the view)
  attr(p, "made") <- attr(p, "left") <- attr(p, "left_of") <- NULL
  p
}

# Two planners the same, whatever spec they carry
.same_planner <- function(a, b) identical(.planner_body(a), .planner_body(b))

# A view without what reaches study.yml alone (#738): the study's own
# settings (.study_own_settings: the planner writes them into study.yml's
# `settings:` itself, .study_yml_own_settings(); .planner_sheets() gives the
# bridge none of them) and the ARD study sheet's `adam_levels` row
# (tfl_yaml_from_sheets() reads it into study.yml's settings only).  Two
# views the same by it bridge to the same files but study.yml, so a change
# of these is bridged as a change of the study's fields is: study.yml alone
# (.spec_bridge_study()).  So are the study's tokens (the tokens sheet's rows
# of no report: COMPANY ..., study.yml `tokens:`), which no report's file
# says (#749).  test-study-token-speed.R compares the files with those of
# the whole bridge.
.planner_core <- function(body) {
  if (is.null(body)) return(NULL)
  body$sheets$tokens <- .own_token_rows(body$sheets$tokens)
  if (length(body$study)) body$study <- body$study[setdiff(names(body$study), .study_own_settings)]
  st <- body$ard$study
  if (is.data.frame(st) && "key" %in% names(st) && any(st$key %in% "adam_levels")) {
    st <- st[!st$key %in% "adam_levels", , drop = FALSE]
    rownames(st) <- NULL
    body$ard$study <- st
  }
  body
}

# The tokens sheet's rows of reports (and patterns): without the study's
.own_token_rows <- function(d) {
  if (!is.data.frame(d) || !"output_id" %in% names(d)) return(d)
  d <- d[!is.na(d$output_id) & nzchar(d$output_id), , drop = FALSE]
  rownames(d) <- NULL
  d
}

.spec_meta <- function(meta) {
  m <- lapply(stats::setNames(.study_fields(), .study_fields()), function(k) {
    v <- meta[[k]]
    if (is.null(v) || !length(v)) NA_character_ else as.character(v[1L])
  })
  m
}

# The spec and the view in step: the view as it is now is the one the spec
# was made from (open, register, reload, save)
.spec_rebase <- function(p, meta) {
  if (is.null(p$spec)) return(p)
  p$spec$base <- .planner_body(p)
  p$spec$meta <- .spec_meta(meta)
  p
}

# The study folder's spec put into a study's planner, in step with its
# view (NULL spec when the folder has none or it does not read: the
# planner is then written whole on save).  An old form of the SPEC
# (tflspec's `tflspec_old_form`: a study.yml with no spec_version, a
# pattern file ...) is not a spec that does not read: it stops, and says
# what to write instead (.adopt_spec() shows it as a read error).
.spec_attach <- function(s) {
  sp <- tryCatch(.spec_load(s$path), error = .old_form_reraise)
  s$planner$spec <- sp
  if (!is.null(sp)) s$planner$spec$copy <- .study_series_md5(s$path)
  # (a report's list that is one of the study's: its rows as the study's
  # lists are now -- spec/defaults.yml read again, R/codelist_refs.R)
  s$planner <- .spec_codelist_refs(s$planner)
  s$planner <- .spec_rebase(s$planner, s$meta)
  s
}

# ------------------------------------------------------------- the bridge

# The files the bridge writes from a view: their text by path (study.yml
# as tflspec writes it, without the study's own lines), and the folder
# they are in (the caller removes it).  `codelists`: the study's lists
# (the spec's study$codelists), which a report's `list` cell names: the
# bridge reads its rows from them (defaults.yml's `codelists:` text itself
# is the spec's, .spec_sync_run()).  `company`: the study's company tokens
# (spec/options.yml `tokens:`, .planner_sheets())
.spec_bridge <- function(body, meta, style = NULL, codelists = NULL, company = NULL, seed = NULL,
                         only = NULL) {
  .spec_bridge_run(body, meta, style, codelists, company, seed, only)
}
.spec_bridge_run <- function(body, meta, style, codelists, company, seed, only) {
  tmp <- tempfile("tflplanner-yaml")
  s <- .bridge_seed(body, tmp, seed)
  sh <- .planner_sheets(body, meta, style, codelists, company)
  if (!is.null(only)) sh <- .sheets_only(sh, only)
  tflspec::tfl_yaml_from_sheets(sh, tmp, overwrite = TRUE, series = s$series)
  .study_yml_own_settings(file.path(tmp, .study_file()), body$study)
  rel <- list.files(tmp, recursive = TRUE)
  rel <- setdiff(rel, file.path(study_layout()[["spec"]], "_not_converted.yml"))
  # (the copy of the series the bridge started from is no file it writes: the
  # sheets hold reports only, so the converter writes nothing into a copy,
  # tflspec#1078; the study's look is edited in its copy itself)
  rel <- rel[!startsWith(rel, paste0(file.path(study_layout()[["spec"]], "series"), "/"))]
  list(dir = tmp, text = stats::setNames(lapply(rel, function(r)
    readLines(file.path(tmp, r), encoding = "UTF-8", warn = FALSE)), rel))
}

# The series a planner's study holds its copy of: the one its folder has
# copied (spec/series/<series>/), else the one it was made for (`series`,
# a planner of a study not yet written: create_study()), else the option
# tflplanner.series (a planner of no study, e.g. a test's).  The bridge
# names it (tflspec's tfl_yaml_from_sheets(series = ): the style a report
# with a blank template names; nothing is written into the copy,
# tflspec#1078; canon: every study has its copy).  `dir`: the study folder
# a planner with no spec yet is saved into (one read from its state:
# import_spec_files(), write_spec(), .save_yaml_spec()) -- its copy, the
# planner knowing no folder of its own
# the folder of the series' copies a trial run reads in place of the study's
# (NULL: the study's own)
.series_override <- new.env()

.planner_series <- function(planner, dir = NULL) {
  have <- .study_series_copy_of(planner)
  if (!length(have$series) && is.null(planner$spec) && !is.null(dir)) {
    have <- .study_series_copy_of(list(spec = list(study = list(dir = dir))))
  }
  if (length(have$series)) {
    .check_one_series(have$dir)
    # (a trial run's programs are made from the series card's unsaved values:
    # its copy of the series, R/trial_run.R)
    root <- .series_override$root %||% .series_copy_root(have$dir)
    return(list(series = have$series, from = file.path(root, have$series), own = TRUE))
  }
  s <- planner$series %||% getOption("tflplanner.series")
  if (!is.character(s) || length(s) != 1L || is.na(s) || !nzchar(s)) {
    d <- planner$spec$study$dir %||% dir
    stop("The planner's study has no series: ",
         if (is.null(d) || .spec_is_view_dir(d)) {
           "make it with new_planner(series = ), or the study with create_study(series = )."
         }
         else sprintf("copy one into it with tfl_copy_templates(\"%s\", series = ).", d),
         call. = FALSE)
  }
  list(series = s, from = .series_seed(s), own = FALSE)
}

# One copy of a series, made once an R session (tfl_copy_templates() into a
# folder of its own): what a planner with no study folder bridges with
.series_seeds <- new.env(parent = emptyenv())
.series_seed <- function(series) {
  d <- .series_seeds[[series]]
  if (!is.null(d) && file.exists(tflspec::.series_spec_file(d))) return(d)
  root <- tempfile("tflplanner-seed")
  dir.create(root, recursive = TRUE)
  invisible(tfl_copy_templates(root, series = series))
  d <- file.path(.series_copy_root(root), series)
  assign(series, d, envir = .series_seeds)
  d
}

# The study folder of the spec of a planner with no study folder: a copy of
# the bridge's folder (`from`), kept for the R session.  tflspec reads a
# report's template there (the copy of its series the bridge started
# from), after the bridge's own
# folder is gone (removed after the sync, or by the base cache).  Such a
# folder is no study's: its copy of a series is not the planner's own
# (.study_series_copy_of()), so the next bridge starts from the session's
# copy again (.series_seed()).
.spec_view_dirs <- new.env(parent = emptyenv())
.spec_view_dir <- function(from) {
  to <- tempfile("tflplanner-view")
  dir.create(to)
  top <- list.files(from, all.files = TRUE, no.. = TRUE, full.names = TRUE)
  if (!isTRUE(all(file.copy(top, to, recursive = TRUE)))) {
    unlink(to, recursive = TRUE)
    stop("Could not copy the bridge's folder ", from, ".", call. = FALSE)
  }
  to <- normalizePath(to, "/")
  .spec_view_dirs$dirs <- c(.spec_view_dirs$dirs, to)
  to
}
.spec_is_view_dir <- function(dir) {
  is.character(dir) && length(dir) == 1L && !is.na(dir) &&
    normalizePath(dir, "/", mustWork = FALSE) %in% .spec_view_dirs$dirs
}

# The bridge's folder `to` given the planner's copy of its series
# (spec/series/<series>/, a plain file copy): list(series, the name for
# tfl_yaml_from_sheets(series = ); own, TRUE when the copy is the study's).
# `s`: .planner_series() of the planner with its spec -- the bridge is given
# the body (.planner_body(), no spec), which knows no study folder
.bridge_seed <- function(planner, to, s = NULL) {
  if (is.null(s)) s <- .planner_series(planner)
  root <- .series_copy_root(to)
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  if (!isTRUE(all(file.copy(s$from, root, recursive = TRUE)))) {
    stop("Could not copy the series ", s$series, " for the bridge (", s$from, ").", call. = FALSE)
  }
  s[c("series", "own")]
}

# The sheets with the study's rows and the rows of reports `only` (NULL:
# the study's rows alone), the other reports' rows and figures left out
.sheets_only <- function(sh, only = NULL) {
  own <- function(d) {
    if (!is.data.frame(d) || !"output_id" %in% names(d)) return(d)
    o <- d$output_id
    d[is.na(o) | !nzchar(o) | startsWith(o, "@") | o %in% only, , drop = FALSE]
  }
  sh$planner <- own(sh$planner)
  for (k in c("table", "ard", "listing")) {
    if (is.list(sh[[k]])) for (s in names(sh[[k]])) sh[[k]][[s]] <- own(sh[[k]][[s]])
  }
  sh$figures <- if (length(only)) sh$figures[intersect(names(sh$figures), only)] else list()
  sh
}

# The bridge of a view whose reports did not change: study.yml alone (its
# text the only one returned).  The study's fields (`meta`) reach study.yml
# only -- tfl_yaml_from_sheets() writes them nowhere else -- so a change to
# them is bridged without the reports' rows (#749: a title edit bridged all
# the reports twice).  The folder holds the rest the bridge wrote of the
# study (data, defaults, toc), for .spec_load().
.spec_bridge_study <- function(body, meta, style = NULL, codelists = NULL, company = NULL,
                               seed = NULL) {
  sh <- .sheets_only(.planner_sheets(body, meta, style, codelists, company))
  tmp <- tempfile("tflplanner-yaml")
  s <- .bridge_seed(body, tmp, seed)
  tflspec::tfl_yaml_from_sheets(sh, tmp, overwrite = TRUE, series = s$series)
  .study_yml_own_settings(file.path(tmp, .study_file()), body$study)
  list(dir = tmp, text = stats::setNames(list(
    readLines(file.path(tmp, .study_file()), encoding = "UTF-8", warn = FALSE)), .study_file()))
}

# The study's own settings (.study_own_settings: the treatment variable and
# the missing-SD text)
# put into study.yml's `settings:` as tflspec wrote it: each one set, a
# line at the block's end (a block of its own when tflspec wrote none); none
# set: the file as it is
.study_yml_own_settings <- function(f, study) {
  v <- vapply(.study_own_settings, function(k) {
    x <- if (k %in% names(study)) study[[k]] else NA_character_
    if (length(x) != 1L || is.na(x)) return(NA_character_)
    if (k %in% .study_settings_blank_ok) return(as.character(x))
    if (nzchar(trimws(x))) trimws(x) else NA_character_
  }, "")
  v <- v[!is.na(v)]
  if (!length(v) || !file.exists(f)) return(invisible(f))
  lines <- readLines(f, encoding = "UTF-8", warn = FALSE)
  add <- strsplit(sub("\n$", "", yaml::as.yaml(as.list(v))), "\n", fixed = TRUE)[[1L]]
  at <- which(lines == "settings:")
  if (length(at)) {
    # (a key tflspec wrote too -- adam_levels, from the ARD's study sheet --
    # once: the planner's line)
    end <- at[1L]
    while (end < length(lines) && grepl("^[ ]", lines[end + 1L])) end <- end + 1L
    i <- seq_len(end - at[1L]) + at[1L]
    # (the key's line, quoted or not, and the lines indented under it)
    key <- gsub("^[\"']|[\"']$", "", sub("^  ([^ ][^:]*):.*$", "\\1", lines[i]))
    dup <- i[grepl("^  [^ #]", lines[i]) & key %in% names(v)]
    for (d in dup) {
      k <- d
      while (k < end && grepl("^   ", lines[k + 1L])) k <- k + 1L
      if (k > d) dup <- c(dup, (d + 1L):k)
    }
    dup <- unique(dup)
    if (length(dup)) {
      lines <- lines[-dup]
      end <- end - length(dup)
    }
    lines <- append(lines, paste0("  ", add), after = end)
  } else {
    lines <- c(lines, "settings:", paste0("  ", add))
  }
  .write_lf(lines, f)
  invisible(f)
}

# A YAML file's top-level blocks, by key: each key's line to the next
# top-level key's, as written (its tags, comments and quoting kept)
.yaml_top_blocks <- function(lines) {
  lines <- as.character(lines)
  top <- grep("^[^[:space:]#-][^:]*:", lines)
  if (!length(top)) return(list())
  ends <- c(top[-1L] - 1L, length(lines))
  keys <- gsub("^[\"']|[\"']$", "", sub(":.*$", "", lines[top]))
  stats::setNames(lapply(seq_along(top), function(i) lines[top[i]:ends[i]]), keys)
}

# Which part of the spec a file is: study, data, defaults, toc, output or
# series (a file of the study's copy of its series, spec/series/)
.spec_part <- function(rel) {
  sp <- study_layout()[["spec"]]
  if (identical(rel, .study_file())) return(list(kind = "study"))
  if (startsWith(rel, paste0(sp, "/outputs/"))) return(list(kind = "output"))
  if (startsWith(rel, paste0(sp, "/series/"))) return(list(kind = "series"))
  list(kind = tools::file_path_sans_ext(basename(rel)))
}

# An error caught where a read may fail quietly (NULL): one of tflspec's
# old forms (`tflspec_old_form`) is raised again, for the user to see what
# to write instead; any other gives NULL
.old_form_reraise <- function(e) {
  if (inherits(e, "tflspec_spec_form")) stop(e)
  NULL
}

# A study folder's study as tflspec reads it (tflspec::tfl_read_study_spec()),
# every read of the app's: a key its files do not take (tflspec's
# `tflspec_spec_keys`, of the family `tflspec_spec_form`) does not keep the
# study from opening.  The study read without those keys (the condition's
# `spec`), the keys' problems as the attribute `key_problems`
# (.spec_key_problems(), warnings); a stop with no study beside it is
# raised again.
.study_spec_read <- function(root) {
  tryCatch(tflspec::tfl_read_study_spec(root), tflspec_spec_keys = function(e) {
    if (is.null(e$spec)) stop(e)
    s <- e$spec
    attr(s, "key_problems") <- .spec_key_problems(e, root, "warning")
    s
  })
}

# The problems of tflspec's stop of a file's keys (`e`, `tflspec_spec_keys`)
# found in the study folder `root` as the app's problems (.spec_problems()):
# a row a key, its file (relative to the study folder), the key's path and
# line, and the YAML to write under it
.spec_key_problems <- function(e, root, severity = "error") {
  rel <- function(f) {
    f <- as.character(f)
    ab <- grepl("^([A-Za-z]:)?/", chartr("\\", "/", f)) & file.exists(f)
    f[ab] <- normalizePath(f[ab], "/")
    r <- paste0(normalizePath(root, "/", mustWork = FALSE), "/")
    ifelse(startsWith(f, r), substring(f, nchar(r) + 1L), f)
  }
  p <- e$problems
  if (!NROW(p)) return(.spec_problems(rel(as.character(e$file %||% .study_file())[1L]), conditionMessage(e), severity))
  more <- if ("more" %in% names(p)) ifelse(is.na(p$more) | !nzchar(p$more), "", paste0("\n", p$more)) else ""
  .spec_problems(rel(p$file), paste0("`", p$key, "`: ", p$text, more), severity)
}

# The edits of the view taken into the spec.  `meta`: the study's fields
# (and `created`).  Each file whose bridged text the edits change takes
# the bridge's text and what it reads as; the others keep the spec's.  The
# result is in step (its base the view now).  The files changed are the
# attribute `changed`.
#
# (kept for the last planner and fields asked for: the study tab's
# plan_cells() card asks for the spec at each edit, twice, and a bridge
# writes the whole study -- a select took a minute, #738)
.spec_sync_cache <- new.env(parent = emptyenv())
.spec_sync <- function(p, meta, codelists = NULL, dir = NULL, only = NULL) {
  k <- .spec_sync_cache
  # (`only` in the key: a cut sync is not a whole one, #1203 G1)
  if (!is.null(k$out) && identical(k$meta, meta) && identical(k$p, p) &&
      identical(k$codelists, codelists) && identical(k$dir, dir) &&
      identical(k$only, only)) return(k$out)
  out <- .spec_sync_run(p, meta, codelists, dir, only)
  k$out <- NULL
  k$p <- p
  k$meta <- meta
  k$codelists <- codelists
  k$dir <- dir
  k$only <- only
  k$out <- out
  out
}

# The base's bridge, kept while the base is the same (it is until the next
# save or open: each edit bridged it again), its folder kept with it.  Two
# are kept, the last used first: the base of the view, and the bridge of the
# view last synced -- the base a save makes (#749: a save made the next
# edit bridge the base again).
.spec_base_cache <- new.env(parent = emptyenv())
.spec_base_keep <- 2L
.spec_base_put <- function(key, was) {
  k <- .spec_base_cache
  ents <- Filter(function(e) !identical(e$key, key), k$entries %||% list())
  ents <- c(list(list(key = key, was = was)), ents)
  for (e in ents[-seq_len(min(length(ents), .spec_base_keep))]) unlink(e$was$dir, recursive = TRUE)
  k$entries <- ents[seq_len(min(length(ents), .spec_base_keep))]
  invisible(was)
}
.spec_bridge_base <- function(base, meta, style, codelists = NULL, company = NULL, seed = NULL) {
  k <- .spec_base_cache
  key <- list(base, .spec_meta(meta), style, codelists, company, seed)
  for (i in seq_along(k$entries)) {
    e <- k$entries[[i]]
    if (identical(e$key, key) && dir.exists(e$was$dir)) {
      k$entries <- c(k$entries[i], k$entries[-i])
      return(e$was)
    }
  }
  near <- .spec_bridge_base_near(key)
  if (!is.null(near)) return(.spec_base_put(key, near))
  .spec_base_put(key, .spec_bridge(base, meta, style, codelists, company, seed))
}

# The base's bridge for reports `only`, kept as the whole one is: the edits
# of one report each bridged the same base for it again.  The last one alone;
# the study's copy of its series, which the bridge starts from, is compared
# by its files.
.spec_cut_cache <- new.env(parent = emptyenv())
.spec_bridge_cut_base <- function(base, meta, style, codelists, company, seed, only) {
  k <- .spec_cut_cache
  f <- list.files(seed$from, recursive = TRUE, full.names = TRUE)
  fi <- file.info(f, extra_cols = FALSE)
  key <- list(base, .spec_meta(meta), style, codelists, company, seed, sort(only),
              f, fi$size, as.numeric(fi$mtime))
  if (!is.null(k$was) && identical(k$key, key) && dir.exists(k$was$dir)) return(k$was)
  was <- .spec_bridge(base, meta, style, codelists, company, seed, only = only)
  if (!is.null(k$was)) unlink(k$was$dir, recursive = TRUE)
  k$key <- key
  k$was <- was
  was
}

# The bridge of a base from a kept one that differs from it only in what
# reaches study.yml alone (the study's fields, .planner_core()): its files
# copied, study.yml bridged anew (#738: a save of a title, or of a study
# setting, is bridged study.yml alone and keeps no bridge of its base, so
# the next edit of a report bridged the whole study again).  Taken only when
# the kept bridge's study.yml is what .spec_bridge_study() writes for it
# (the two writers agree for that base); else NULL, and the base is bridged
# whole.  Cache key: the kept entry's key list(base, fields, style, lists,
# company tokens), the same style, study lists, tokens and core required.
.spec_bridge_base_near <- function(key) {
  core <- .planner_core(key[[1L]])
  for (e in .spec_base_cache$entries) {
    if (!identical(e$key[[3L]], key[[3L]]) || !identical(e$key[4L], key[4L]) ||
        !identical(e$key[5L], key[5L]) || !identical(e$key[6L], key[6L]) || !dir.exists(e$was$dir) ||
        !identical(.planner_core(e$key[[1L]]), core)) next
    old <- tryCatch(.spec_bridge_study(e$key[[1L]], e$key[[2L]], key[[3L]], key[4L][[1L]], key[5L][[1L]],
                                       key[6L][[1L]]),
                    error = function(err) NULL)
    if (is.null(old)) return(NULL)
    unlink(old$dir, recursive = TRUE)
    if (!identical(old$text[[.study_file()]], e$was$text[[.study_file()]])) return(NULL)
    now <- tryCatch(.spec_bridge_study(key[[1L]], key[[2L]], key[[3L]], key[4L][[1L]], key[5L][[1L]],
                                       key[6L][[1L]]),
                    error = function(err) NULL)
    if (is.null(now)) return(NULL)
    on.exit(unlink(now$dir, recursive = TRUE), add = TRUE)
    tmp <- tempfile("tflplanner-yaml")
    dir.create(tmp)
    top <- list.files(e$was$dir, all.files = TRUE, no.. = TRUE)
    if (!all(file.copy(file.path(e$was$dir, top), tmp, recursive = TRUE))) {
      unlink(tmp, recursive = TRUE)
      return(NULL)
    }
    out <- e$was
    out$dir <- tmp
    out$text[[.study_file()]] <- now$text[[.study_file()]]
    .write_lf(now$text[[.study_file()]], file.path(tmp, .study_file()))
    return(out)
  }
  NULL
}

# (`codelists`: the study's code lists for a planner with no spec -- the
# study folder's, .save_yaml_spec(); a spec's are its own).  `dir`: the
# study folder a planner with no spec is saved into (its copy of its
# series, .planner_series())
.spec_sync_run <- function(p, meta, codelists = NULL, dir = NULL, only = NULL) {
  sp <- p$spec
  body <- .planner_body(p)
  m <- .spec_meta(meta)
  if (!is.null(sp) && !is.null(sp$base) && identical(body, sp$base) && identical(m, sp$meta)) {
    attr(p, "changed") <- character()
    return(p)
  }
  # MEASURE (this branch alone): who still has rows turned into the object
  local({
    fn <- vapply(sys.calls(), function(cl) {
      h <- cl[[1L]]
      if (is.name(h)) as.character(h) else ""
    }, "")
    ns <- fn[nzchar(fn) & vapply(fn, function(f) nzchar(f) && exists(f, envir = topenv(), inherits = FALSE), NA)]
    ns <- setdiff(ns, c("guarded", "builder_guard", "tr", "t"))
    tst <- unlist(lapply(sys.calls(), function(cl) if (identical(cl[[1L]], as.name("test_that"))) as.character(cl[[2L]])[1L]))
    base <- if (is.null(sp)) NULL else sp$base
    what <- if (is.null(sp)) "NOSPEC" else if (is.null(base)) "NOBASE" else if (identical(body, base)) "FIELDS" else {
      d <- unlist(lapply(union(names(body), names(base)), function(n) {
        if (identical(body[[n]], base[[n]])) return(NULL)
        if (n %in% c("sheets", "ard", "lf")) {
          k <- union(names(body[[n]]), names(base[[n]]))
          paste0(n, "$", k[!vapply(k, function(i) identical(body[[n]][[i]], base[[n]][[i]]), NA)])
        } else n
      }))
      paste0("ROWS ", paste(d, collapse = ","))
    }
    cat(sprintf("\n@SYNC@ %s | %s | %s\n", what, paste(utils::tail(ns, 7L), collapse = ">"), tst[1L] %||% "-"), file = stderr())
  })
  # (the study's default page configuration travels with the sheets)
  style <- sp$study$study$settings$style
  # (and the study's code lists: a report's `list` cell names one)
  # (its own: a list only its series have stays in the series)
  scl <- if (!is.null(sp)) .own_codelists(sp$study$codelists %||% list()) else codelists
  # (and the study's company tokens: the sheets' rows that say them are not
  # the study's own)
  sco <- sp$study$options$tokens
  # (the view the same, the study's fields not: study.yml alone can change;
  # a study the cut bridge cannot write is bridged whole, as before)
  # (the same but for the study's own settings -- the ADaM levels, the
  # treatment variable: study.yml alone too, .planner_core(), #738)
  study_only <- !is.null(sp) && !is.null(sp$base) &&
    (identical(body, sp$base) || identical(.planner_core(body), .planner_core(sp$base)))
  # (the study's copy of its series, which the bridge starts from: the
  # planner's, with its spec -- the body has none)
  seed <- .planner_series(p, dir)
  now <- if (study_only) tryCatch(.spec_bridge_study(body, meta, style, scl, sco, seed), error = function(e) NULL)
  was <- if (!is.null(now)) tryCatch(.spec_bridge_study(sp$base, sp$meta, style, scl, sco, seed),
                                     error = function(e) NULL)
  # (the edits the caller says are reports `only`'s own: those reports
  # bridged alone, the base's and the view's, their files the only ones
  # taken -- the study's files and the TOC are the caller's to write, as
  # .write_report_population() does.  Else, or when a file of theirs holds
  # another report too, or the study's rows differ: bridged whole)
  cut_toc <- NULL
  cut <- !study_only && length(only) && !is.null(sp) && !is.null(sp$base) &&
    all(only %in% names(sp$where)) &&
    all(names(sp$where)[sp$where %in% sp$where[only]] %in% only)
  if (cut) {
    now <- tryCatch(.spec_bridge(body, meta, style, scl, sco, seed, only = only), error = function(e) NULL)
    was <- if (!is.null(now)) tryCatch(.spec_bridge_cut_base(sp$base, sp$meta, style, scl, sco, seed, only),
                                       error = function(e) NULL)
    own <- function(b) b$text[!vapply(names(b$text), function(r)
      .spec_part(r)$kind %in% c("output", "toc"), NA)]
    if (is.null(now) || is.null(was) || !identical(own(now), own(was))) {
      unlink(now$dir, recursive = TRUE)
      now <- was <- NULL
      cut <- FALSE
    } else {
      # (the base's folder is kept for the next edit, .spec_bridge_cut_base())
      on.exit(unlink(now$dir, recursive = TRUE), add = TRUE)
      # (the reports' TOC entries as the cut bridge writes them: taken into
      # the spec's TOC below, its file left to the caller -- a report's
      # description, file or program read from the TOC, #1203 G1 review)
      # (what differs from the base's alone, .keys_changed())
      toc_of <- function(b) {
        rel <- names(b$text)[vapply(names(b$text), function(r) identical(.spec_part(r)$kind, "toc"), NA)]
        e <- if (length(rel)) tryCatch(
          yaml::yaml.load(paste(b$text[[rel[1L]]], collapse = "\n"))$outputs, error = function(e) NULL)
        stats::setNames(e, .toc_ids(e))
      }
      cut_toc <- toc_of(now)
      cut_was <- toc_of(was)
      for (b in c("now", "was")) {
        x <- get(b)
        x$text <- x$text[vapply(names(x$text), function(r) identical(.spec_part(r)$kind, "output"), NA)]
        assign(b, x)
      }
    }
  }
  if (!cut && (is.null(now) || is.null(was))) {
    for (d in c(now$dir, was$dir)) unlink(d, recursive = TRUE)
    study_only <- FALSE
    now <- .spec_bridge(body, meta, style, scl, sco, seed)
  }
  # (the view's bridge, as the bridge wrote it: the base's once in step)
  keep_now <- if (!study_only && !cut) now
  kept_now <- FALSE
  on.exit(if (!kept_now) unlink(now$dir, recursive = TRUE), add = TRUE)
  if (!study_only && !cut) was <- NULL
  if (is.null(sp) || is.null(sp$base)) {
    changed <- union(names(sp$text), names(now$text))
    # (a file of the study's copy of its series is no file of the bridge's:
    # the spec's own edit of it, .spec_set_study_cells(), stays)
    changed <- changed[!vapply(changed, function(r) identical(.spec_part(r)$kind, "series"), NA)]
  } else {
    if (study_only) {
      on.exit(unlink(was$dir, recursive = TRUE), add = TRUE)
    } else if (!cut) {
      was <- .spec_bridge_base(sp$base, sp$meta, style, scl, sco, seed)
    }
    rels <- union(names(was$text), names(now$text))
    changed <- rels[!vapply(rels, function(r) identical(was$text[[r]], now$text[[r]]), NA)]
  }
  if (length(changed)) {
    # study.yml with the study's own lines: when it was created, when
    # updated, by which tflplanner
    sy <- file.path(now$dir, .study_file())
    if (.study_file() %in% changed && file.exists(sy)) {
      more <- list(created = meta$created %||% sp$study$study$created %||% format(Sys.Date()),
                   updated = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                   tflplanner = as.character(utils::packageVersion("tflplanner")))
      lines <- now$text[[.study_file()]]
      # (no blank line between tflspec's part and the study's)
      while (length(lines) && !nzchar(trimws(lines[length(lines)]))) lines <- lines[-length(lines)]
      .write_lf(c(lines, sub("\n$", "", yaml::as.yaml(more))), sy)
      now$text[[.study_file()]] <- readLines(sy, encoding = "UTF-8", warn = FALSE)
    }
    new <- .spec_load(now$dir)
    # (the study as the bridge wrote it before the edits: read when a layer needs it)
    was_study <- local({
      st <- NULL
      function() {
        if (is.null(st) && !is.null(was)) {
          st <<- tryCatch(.study_spec_read(was$dir), error = .old_form_reraise)
        }
        st
      }
    })
    dir <- sp$study$dir
    if (is.null(sp)) sp <- list(study = NULL, outputs = list(), text = list(), where = character())
    if (is.null(sp$study)) sp$study <- new$study
    for (r in changed) {
      # (a file the bridge no longer writes: gone from the spec)
      old_text <- sp$text[[r]]
      sp$text[[r]] <- now$text[[r]]
      part <- .spec_part(r)
      switch(part$kind,
        output = {
          gone <- names(sp$where)[sp$where == r]
          kept <- .spec_output_parts(sp$outputs[gone], was, r, new$outputs[names(new$where)[new$where == r]],
                                     study = sp$study)
          sp$outputs[gone] <- NULL
          sp$where <- sp$where[!names(sp$where) %in% gone]
          for (id in names(kept$outputs)) {
            sp$outputs[[id]] <- kept$outputs[[id]]
            sp$where[[id]] <- r
          }
          if (!is.null(kept$text)) sp$text[[r]] <- kept$text
        },
        study = {
          # study.yml as the writer writes it, with every key of the spec's
          # text before that the writer does not write kept as it was (ai:,
          # a block by hand, a settings: key no sheet holds ...):
          # .keep_study_yml_keys()
          mine <- new$study$study
          was_st <- if (length(old_text) && !is.null(sp$study$study)) was_study()$study
          if (!is.null(was_st)) {
            # (the object is the file's: what the writer changed between the base's study.yml and
            # the view's is put onto it, key by key, and the file's lines of the rest stay -- a
            # key the view leaves out, as the retired `program:` default, is the object's still)
            sp$study["study"] <- list(.list_apply_diff(sp$study$study, was_st, mine))
            x <- .yaml_lines_changed(.keep_study_yml_keys(.study_object_lines(sp$study, "study"), old_text)$lines,
                                     old_text)
            attr(x, "unmerged") <- NULL
            sp$text[[r]] <- x
          } else {
            if (length(old_text)) {
              k <- .keep_study_yml_keys(sp$text[[r]], old_text)
              sp$text[[r]] <- k$lines
              mine <- .keep_study_yml_values(mine, sp$study$study, k$kept)
            }
            sp$study["study"] <- list(mine)
          }
        },
        # (a file of the study's copy of its series: never the bridge's, which
        # writes nothing into the copy, tflspec#1078 -- the spec's own edit of
        # it, which a save writes)
        series = NULL,
        {
          mine <- new$study[[part$kind]]
          styles_kept <- FALSE
          if (identical(part$kind, "toc")) {
            # (spec/toc.yml: what the list changed; a planned report, a key
            # or a comment only the file has stays)
            sp$text[[r]] <- old_text
            sp <- .spec_put_toc(sp, .toc_take(sp$study$toc, was_study()$toc, mine))
            next
          }
          if (identical(part$kind, "options")) {
            # (spec/options.yml: the rounding is the bridge's, the study
            # sheet's key `rounding`; the company tokens are the spec's --
            # the sheets do not hold them)
            mine <- .options_kept(mine, sp$study$options)
          }
          if (identical(part$kind, "defaults")) {
            mine <- .keep_layer_keys(sp$study$defaults, was_study()$defaults, mine)
            # (the page configurations: the sheets' blank rows are the
            # study's default one, the bridge's `standard`; the others and the
            # content halves are the spec's)
            sty <- .keep_style_sets(sp$study$styles, was_study()$styles, new$study$styles)
            styles_kept <- !identical(sty, new$study$styles)
            sp$study$styles <- sty
          }
          # (data.yml's conditions: the rows the sheets give as R text are written by the rule of one
          # condition against the form the study's row had, R/where_map.R)
          if (identical(part$kind, "data")) mine <- .where_part_rule(mine, sp$study$data)
          sp$study[part$kind] <- list(mine)
          # (defaults.yml has nothing a builder writes -- tflspec's
          # tfl_write_study_part("defaults") stops, PR-3b: its blocks are the
          # bridge's and the spec's own, below; the study's page and content
          # defaults are its copy of the series, edited there, tflspec#1078)
          if (!identical(part$kind, "defaults") &&
              (!identical(mine, new$study[[part$kind]]) || styles_kept)) {
            sp$text[[r]] <- .study_part_lines(sp$study, part$kind, old = old_text)
          }
          # (the bridge's file has no `adam_meta:`, and its `codelists:` is
          # the study's lists as the writer writes them: the spec's text of
          # both stays, its comments and form)
          if (identical(part$kind, "defaults") && length(old_text)) {
            sp$text[[r]] <- .keep_study_blocks(sp$text[[r]], old_text, keep = .defaults_stopped(sp$study))
          }
        })
    }
    sp$study$dir <- dir %||% sp$study$dir
    # (a planner with no study folder: its spec reads its copy of the series
    # in a folder of its own that outlives the bridge's, .spec_view_dir())
    if (!isTRUE(seed$own) && (is.null(dir) || .spec_is_view_dir(dir))) {
      sp$study$dir <- .spec_view_dir(now$dir)
    }
    # the files and the reports in the files' order (as read from a folder)
    sp$text <- sp$text[sort(names(sp$text), method = "radix")]
    sp$where <- sp$where[order(sp$where, seq_along(sp$where), method = "radix")]
    sp$outputs <- sp$outputs[names(sp$where)]
  }
  if (cut && length(cut_toc) && !is.null(sp$study$toc)) {
    ids <- vapply(sp$study$toc$outputs %||% list(), function(e) e$id %||% NA_character_, "")
    toc_was <- sp$study$toc
    for (e in cut_toc) {
      if (!isTRUE(e$id %in% only)) next
      i <- match(e$id, ids)
      if (!is.na(i)) sp$study$toc$outputs[[i]] <- .keys_changed(sp$study$toc$outputs[[i]], cut_was[[e$id]], e)
    }
    # (its file written from it, as .spec_set_toc_population() does: the
    # spec's TOC and its text the same)
    if (!identical(toc_was, sp$study$toc)) {
      sp <- .spec_put_toc(sp, sp$study$toc)
      changed <- union(changed, tflspec::.study_path("toc"))
    }
  }
  p$spec <- sp
  p <- .spec_rebase(p, meta)
  # the view's bridge kept as the bridge of the base it now is (as
  # .spec_bridge_base() would make it: its study.yml without the stamps, the
  # same configuration and fields)
  if (!is.null(keep_now) && identical(style, p$spec$study$study$settings$style) &&
      identical(.bridge_fields(meta), .bridge_fields(p$spec$meta))) {
    if (!is.null(keep_now$text[[.study_file()]])) {
      .write_lf(keep_now$text[[.study_file()]], file.path(now$dir, .study_file()))
    }
    .spec_base_put(list(p$spec$base, p$spec$meta, style, scl, sco, seed), keep_now)
    kept_now <- TRUE
  }
  attr(p, "changed") <- changed
  p
}

# The study's fields as .planner_sheets() gives them to the bridge
.bridge_fields <- function(meta) {
  st <- meta[intersect(.study_fields(), names(meta))]
  st[!vapply(st, function(v) is.null(v) || !length(v) || is.na(v[1L]), NA)]
}

# The page configuration of the spec that `name` is: itself, or (a name new
# here) the one gone with the same page, when there is exactly one (a rename on
# the sheets changes the name).  NULL: none.
.renamed_from <- function(spec, was, now, name) {
  if (!is.null(spec[[name]])) return(name)
  gone <- setdiff(names(spec), names(now))
  gone <- gone[vapply(gone, function(g) identical(was[[g]]$page, now[[name]]$page), NA)]
  if (length(gone) == 1L && !is.null(now[[name]])) gone else NULL
}

# A layer (the defaults) as the sheets give it (`now`) with what
# the edits did not touch kept as the spec (`spec`) has it: the bridge gives
# the page and little else (code lists, data ... empty; content as rows, and
# an item the rows cannot say is lost), so a key whose bridge value is the
# same before the edits (`was`) is the spec's.  Without `was` (no base): a
# key the bridge gives empty.  A layer new or gone is the bridge's.  (The
# study's page, `page`, spec/defaults.yml `page: defaults:`, has no place
# in the sheets: the bridge gives none, so the spec's is kept.)
.keep_layer_keys <- function(spec, was, now) {
  if (is.null(spec) || is.null(now)) return(now)
  for (k in names(spec)) {
    same <- if (is.null(was)) !length(now[[k]]) else identical(was[[k]], now[[k]])
    if (same) now[k] <- list(spec[[k]])
  }
  now
}

# The page configurations (defaults.yml styles:) after the sheets' edits: the
# bridge gives the configurations the sheets' rows name (the blank rows' is
# `standard`, a pattern's its own name), their page only.  `spec`: the spec's,
# `was` the bridge's before the edits, `now` as it is.  A configuration the
# bridge gives takes its page from it when the edits changed it, and keeps the
# spec's content half; one it gave and no longer gives (its rows all taken
# away) has an empty page; the others stay as the spec has them.  A page the
# edits did not change is the spec's: the sheets hold a set with the study's
# page over it (spec/defaults.yml `page: defaults:`), and a set of no page
# set (`<name>: {}`, a name of the data or content step only) as none.  A
# page the bridge gives as none stays none (a copied series' set of that
# name is the page then).
.keep_style_sets <- function(spec, was, now) {
  out <- spec %||% list()
  # (a configuration renamed in the view is new here and the old one gone:
  # its set, content half and all, goes to the new name)
  for (nm in setdiff(names(now), names(was))) {
    from <- .renamed_from(out, was, now, nm)
    if (is.null(from) || identical(from, nm)) next
    out[[nm]] <- out[[from]]
    out[[from]] <- NULL
    was[[nm]] <- was[[from]]
    was[[from]] <- NULL
  }
  for (nm in union(names(was), names(now))) {
    cur <- out[[nm]] %||% list()
    if (is.null(out[[nm]]) && !nm %in% names(now)) next
    same <- !is.null(out[[nm]]) && !is.null(was) && nm %in% names(was) && nm %in% names(now) &&
      identical(was[[nm]]$page, now[[nm]]$page)
    if (!same) {
      page <- if (nm %in% names(now)) now[[nm]]$page else list()
      if (is.null(page)) cur$page <- NULL else cur["page"] <- list(page)
    }
    if (is.null(cur$content)) cur$content <- now[[nm]]$content %||% list()
    out[[nm]] <- cur
  }
  out
}

# A report file the edits change, part by part (#415): the bridge's value
# of a part (label, population, ard, data, codelists, content, page, ...)
# is taken only where the bridge's text of the view as it was (`was`) and
# as it is (`now`) differ; the rest stays as the spec has it, with what the
# sheets cannot hold.  `spec`: the spec's reports of the file `rel`; `now`:
# the bridge's.  The reports to put, and the file's text when it is not
# the bridge's.  (A file of several reports, or a report new or gone, is
# the bridge's.)
.spec_output_parts <- function(spec, was, rel, now, study = NULL) {
  whole <- list(outputs = now, text = NULL)
  if (is.null(was) || !rel %in% names(was$text) || length(spec) != 1L || length(now) != 1L) {
    return(whole)
  }
  w <- tryCatch(tflspec::tfl_read_output(file.path(was$dir, rel)), error = function(e) NULL)
  if (inherits(w, "tfl_output")) w <- list(w)
  if (length(w) != 1L || !identical(w[[1L]]$id, now[[1L]]$id) ||
      !identical(spec[[1L]]$id, now[[1L]]$id)) {
    return(whole)
  }
  w1 <- w[[1L]]
  n1 <- now[[1L]]
  # a template report: the sheets have its template's items expanded, its
  # file the template and its own items -- only the items the edits
  # change are written, each as the report's own after the template, with
  # the arguments the edit changed (not the template's items all over again)
  tc <- .spec_tpl_items(spec[[1L]], w1, n1, study)
  if (!is.null(tc)) {
    # (none of its own: an empty list, as its file reads back)
    n1["content"] <- list(tc)
    w1["content"] <- list(spec[[1L]]$content)
  }
  m <- .merge3(spec[[1L]], w1, n1)
  # (the listing's grid gives its condition back as typed R: a changed one by the rule of one condition)
  if (is.list(m$ard$analysis_data) && is.null(names(m$ard$analysis_data)) && length(m$ard$analysis_data)) {
    old <- spec[[1L]]$ard$analysis_data
    ids <- vapply(old %||% list(), .item_id, "")
    m$ard$analysis_data <- lapply(m$ard$analysis_data, function(r) {
      k <- match(.item_id(r), ids)
      if (is.na(k)) return(r)
      .where_item_rule(r, old[[k]], data_row = TRUE)
    })
  }
  if (identical(m, now[[1L]])) return(whole)
  f <- tempfile("tflplanner-output", fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  tflspec::tfl_write_output(m, f)
  list(outputs = stats::setNames(list(m), m$id),
       text = readLines(f, encoding = "UTF-8", warn = FALSE))
}

# A template report's own items after an edit of its sheets: `was` and
# `now` the bridge's report before and after (the template's items
# expanded, in the same verbs), `spec` the file's.  Each item the edit
# changed is put as the report's own (tflspec::tfl_item_own(): the
# arguments it changes over what is below it -- the template's, the
# study's), the rest of the file's own items as they are.  NULL: not a
# template report, or an edit that adds or takes away a verb (the general
# merge then).
.spec_tpl_items <- function(spec, was, now, study = NULL) {
  if (is.null(spec) || !is.list(spec$template) || is.null(spec$template$name)) return(NULL)
  items <- function(x) is.null(x) || (is.list(x) && is.null(names(x)) &&
                                         all(vapply(x, inherits, NA, "tfl_item")))
  fns <- function(x) vapply(x, function(i) as.character(i$fn %||% ""), "")
  wc <- was$content
  nc <- now$content
  if (inherits(spec$content, "tfl_r") || !items(wc) || !items(nc) ||
      !identical(fns(wc), fns(nc))) {
    return(NULL)
  }
  r <- tryCatch(tflspec::tfl_resolve_output(spec, study, provenance = TRUE),
                error = function(e) NULL)
  if (is.null(r) || inherits(r$content, "tfl_r")) return(NULL)
  rf <- fns(r$content)
  content <- spec$content %||% list()
  seen <- list()
  for (i in seq_along(nc)) {
    fn <- fns(nc)[[i]]
    k <- (seen[[fn]] %||% 0L) + 1L
    seen[[fn]] <- k
    if (identical(wc[[i]], nc[[i]])) next
    at <- which(rf == fn)
    if (length(at) < k) next
    below <- r$content[[at[k]]]$below
    # the item as it is in effect (the template's, with the report's own),
    # with only the arguments the edit changed (the sheets' view of an item
    # may not hold every argument: one it lacks is not taken away)
    args <- r$content[[at[k]]]$args %||% list()
    wa <- wc[[i]]$args %||% list()
    na <- nc[[i]]$args %||% list()
    for (a in union(names(wa), names(na))) {
      if (!identical(wa[[a]], na[[a]])) args[a] <- list(na[[a]])
    }
    args <- Filter(Negate(is.null), args)
    content <- .content_put(content, fn, k, tflspec::tfl_item_own(tflspec::tfl_item(fn, args), below))
  }
  content
}

# A three-way merge of a value of the spec: `was` and `now` are the
# bridge's before and after the edits.  Unchanged by the edits: the spec's.
# Maps (a report, an item, named arguments) key by key: the keys only the
# spec has are kept; a key the edits add, change or remove follows `now`,
# in now's order.  A report's content item by item (.merge3_items()).
# Anything else changed: now's.
.merge3 <- function(spec, was, now) {
  if (identical(was, now)) return(spec)
  if (identical(spec, was)) return(now)
  if (.is_map(spec) && .is_map(was) && .is_map(now)) {
    out <- list()
    for (k in names(now)) {
      if (!k %in% names(was)) {
        out[k] <- list(now[[k]])
      } else if (k %in% names(spec)) {
        out[k] <- list(.merge3(spec[[k]], was[[k]], now[[k]]))
      } else if (!identical(was[[k]], now[[k]])) {
        out[k] <- list(now[[k]])
      }
    }
    for (k in setdiff(names(spec), union(names(was), names(now)))) out[k] <- list(spec[[k]])
    attributes(out) <- c(list(names = names(out)), attributes(now)[setdiff(names(attributes(now)), "names")])
    return(out)
  }
  items <- function(x) is.list(x) && is.null(names(x)) && all(vapply(x, inherits, NA, "tfl_item"))
  if (items(spec) && items(was) && items(now)) return(.merge3_items(spec, was, now))
  now
}

# ... a report's content: its items keyed by verb and its count of that
# verb (the 2nd plan_append), as a map.  An item the three have: merged;
# one the edits add or change: now's; one they take away, or the spec took
# away and the edits left as it was: gone; one only the spec has (a card
# the sheets cannot say, `plan_filter()` of no argument, #827): kept, after
# the spec's item before it (an edit of the sheets never drops it).  In
# now's order.
.merge3_items <- function(spec, was, now) {
  key <- function(x) {
    f <- vapply(x, function(i) as.character(i$fn %||% ""), "")
    paste0(f, "#", stats::ave(seq_along(f), f, FUN = seq_along))
  }
  ks <- key(spec)
  kw <- key(was)
  kn <- key(now)
  out <- list()
  ko <- character()
  for (i in seq_along(now)) {
    k <- kn[[i]]
    if (k %in% kw && k %in% ks) {
      it <- .merge3(spec[[match(k, ks)]], was[[match(k, kw)]], now[[i]])
    } else if (k %in% kw && identical(was[[match(k, kw)]], now[[i]])) {
      next
    } else {
      it <- now[[i]]
    }
    out <- c(out, list(it))
    ko <- c(ko, k)
  }
  for (j in which(!ks %in% c(kw, kn))) {
    before <- intersect(rev(ks[seq_len(j - 1L)]), ko)
    at <- if (length(before)) match(before[[1L]], ko) else 0L
    out <- append(out, spec[j], after = at)
    ko <- append(ko, ks[[j]], after = at)
  }
  out
}

.is_map <- function(x) {
  is.list(x) && length(x) && !is.null(names(x)) && all(nzchar(names(x))) &&
    !anyDuplicated(names(x)) &&
    (is.null(oldClass(x)) || inherits(x, c("tfl_output", "tfl_item")))
}

# ------------------------------------------------------------- writing

# The spec's files written into the study folder: each whose text differs
# from the file's (study.yml: but for the time it was updated); a file of
# the folder's spec the spec no longer has removed when it is the one the
# last save wrote (`own(rel)`).  The files, as save_study() lists them:
# file, status.
.spec_write <- function(p, root, own = function(rel) FALSE) {
  text <- p$spec$text
  .keep_commented(root, text, own)
  files <- data.frame(file = character(), status = character(), stringsAsFactors = FALSE)
  for (r in names(text)) {
    to <- file.path(root, r)
    same <- .spec_file_same(root, r, text[[r]])
    if (!same) {
      dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
      eol <- .spec_line_end(to, r)
      .save_write(to, .write_lf(text[[r]], to, eol = eol))
      .save_step("spec file")
    }
    files[nrow(files) + 1L, ] <- list(to, if (same) "unchanged" else "written")
  }
  # a report's file no longer in the definition
  for (r in .save_unused(root, .spec_files_yaml(root), c(names(text), .study_file()))) {
    if (isTRUE(own(r))) {
      unlink(file.path(root, r))
      files[nrow(files) + 1L, ] <- list(file.path(root, r), "removed")
    }
  }
  files
}

# A file is written whole from the definition, which has no comments: one on
# disk with comments the new text does not have is copied first, to
# spec/.backup/comments-<time>/, and the app says so after the save.  Not a
# file the app made itself (the define.xml's levels: "# md5: " first), nor a
# comment the save puts into another file (its block moved there, its report
# renamed).  A file the save removes (`own(rel)`) is one without comments
.keep_commented <- function(root, text, own = function(rel) FALSE) {
  on_disk <- function(r) {
    f <- file.path(root, r)
    if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE)
  }
  made <- function(x) startsWith(c(x, "")[1L], "# md5: ")
  gone <- setdiff(.spec_files_yaml(root), c(names(text), .study_file()))
  moved <- NULL
  for (r in c(names(text), gone[vapply(gone, function(r) isTRUE(own(r)), NA)])) {
    f <- file.path(root, r)
    if (!file.exists(f) || (r %in% names(text) && .spec_file_same(root, r, text[[r]]))) next
    was <- on_disk(r)
    if (made(was)) next
    lost <- setdiff(.yaml_comments(was), .yaml_comments(text[[r]]))
    if (length(lost) && is.null(moved)) {
      # (the comments each file gets that it does not have yet)
      moved <- unlist(lapply(names(text), function(k) {
        setdiff(.yaml_comments(text[[k]]), if (!made(text[[k]])) .yaml_comments(on_disk(k)))
      }), use.names = FALSE)
    }
    if (!length(setdiff(lost, moved))) next
    .keep_commented_file(root, r)
  }
}
# (the copy of the file `r` of the study, and the word about it)
.keep_commented_file <- function(root, r) {
  spec <- study_layout()[["spec"]]
  to <- file.path(spec, ".backup", format(Sys.time(), "comments-%Y%m%d-%H%M%S"),
                  if (startsWith(r, paste0(spec, "/"))) substring(r, nchar(spec) + 2L) else r)
  dir.create(dirname(file.path(root, to)), recursive = TRUE, showWarnings = FALSE)
  .keep_copy(file.path(root, r), file.path(root, to), copy.date = TRUE)
  .note_put(root, list(key = .commented_msg, args = list(r, to)))
}
.commented_msg <- "The comments (# ...) in %s are not kept by a save from the app. The file with them is kept as %s."

# The comments of a YAML file's lines (without the spaces before them).
# Those of a text block (`|`, `>`: R code) are the text's, and a # in quotes
# is a character
.yaml_comments <- function(x) {
  out <- character()
  block <- NA_integer_
  for (l in x) {
    at <- nchar(sub("^( *).*$", "\\1", l))
    if (!is.na(block)) {
      if (!nzchar(trimws(l)) || at > block) next
      block <- NA_integer_
    }
    bare <- gsub("\"([^\"\\\\]|\\\\.)*\"|(?<![A-Za-z0-9])'([^']|'')*'", "x", l, perl = TRUE)
    if (grepl("(^|\\s)#", bare, perl = TRUE)) out <- c(out, trimws(sub("^(.*?)(^|\\s)#", "#", bare, perl = TRUE)))
    if (grepl("(^|[:-]\\s+)(!\\S+\\s+)?[|>][-+0-9]*\\s*(\\s#.*)?$", bare, perl = TRUE)) block <- at
  }
  out
}

# The line end a spec file is written with: the one the folder's file has
# (CRLF where it has any CR; a new file LF)
.spec_line_end <- function(to, rel) {
  if (!file.exists(to)) return("\n")
  if (any(readBin(to, "raw", file.size(to)) == as.raw(13L))) "\r\n" else "\n"
}

# A spec file's text the same as the study folder's file (study.yml: but
# for the time it was updated)
.spec_file_same <- function(root, rel, text) {
  to <- file.path(root, rel)
  drop <- if (identical(rel, .study_file())) function(x) x[!startsWith(x, "updated:")] else identity
  file.exists(to) && identical(drop(readLines(to, encoding = "UTF-8", warn = FALSE)), drop(text))
}

# The spec's files .spec_write() will write (their text not the folder's)
.spec_to_write <- function(p, root) {
  text <- p$spec$text
  names(text)[!vapply(names(text), function(r) .spec_file_same(root, r, text[[r]]), NA)]
}

# ------------------------------------------------------------- accessors
# (for the screens that will read and write the spec's items themselves)

# The spec with the view's edits in it (NULL: the planner has none)
#
.spec_now <- function(p, meta = p$spec$meta) {
  if (is.null(p$spec)) return(NULL)
  .spec_sync_ahead(p, meta)$spec
}

# .spec_sync() with only what is ahead bridged: a view ahead of its spec by some
# reports' own rows alone has those reports bridged alone (the whole study took
# 3.5 s at each edit or save of one report, #1203); .spec_sync() bridges whole
# itself when the cut cannot hold.  (`...`: its other arguments)
.spec_sync_ahead <- function(p, meta, ...) {
  only <- .spec_ahead_reports(p)
  # (the study's fields changed too: after the reports, each its own short way)
  if (length(only) && !identical(.spec_meta(meta), p$spec$meta)) {
    # safe: the same one sync, its two parts one after the other
    p <- .spec_sync(p, p$spec$meta, ..., only = only)
    # (it is no part of the view: with it the view is not the base's)
    attr(p, "changed") <- NULL
    only <- NULL
  }
  .spec_sync(p, meta, ..., only = only)
}

# The reports a planner's view is ahead of its spec by, when it is by their
# own rows alone (.body_changed_reports()); NULL when by anything else, by
# nothing, or when there is no base to say
.spec_ahead_reports <- function(p) {
  if (is.null(p$spec$base)) return(NULL)
  tryCatch(.body_changed_reports(.planner_body(p), p$spec$base), error = function(e) NULL)
}

# The study's spec, and a report as its file says it
.spec_study <- function(p) .spec_now(p)$study
.spec_output <- function(p, output_id) .spec_now(p)$outputs[[output_id]]

# A report's content items as the program has them: its file's over the
# layers it extends (tflspec::tfl_resolve_output(provenance = TRUE)), each
# item with `arg_from` (where each argument comes from: "own", "defaults",
# "style:<name>" ...) and `below` (the same verb's item without the
# report's own: what a revert goes back to); `own` the report's own items.
# NULL: the planner has no spec or edits of its sheets not yet in it (the
# program is then written from the sheets: .code_spec()), the spec has no
# such report, or its content is R of its own.
.spec_items <- function(p, output_id) {
  if (!is.null(.part_of(output_id))) return(.spec_part_items(p, output_id))
  sp <- .code_spec(p)
  o <- sp$outputs[[output_id]]
  if (is.null(o) || inherits(o$content, "tfl_r")) return(NULL)
  # (resolved once while the report, the study and the study's copy of its
  # series are the same: a report opened again, or its form drawn again,
  # resolved it each time -- a second and more of a report's opening, #1204)
  key <- list(o, sp$study, .series_copy_state(sp$study$dir))
  hit <- .spec_items_cache[[output_id]]
  if (!is.null(hit) && identical(hit$key, key)) return(hit$value)
  r <- tryCatch(tflspec::tfl_resolve_output(o, sp$study, provenance = TRUE),
                error = function(e) NULL)
  value <- if (!is.null(r) && !inherits(r$content, "tfl_r")) {
    list(items = r$content %||% list(), own = o$content %||% list())
  }
  assign(output_id, list(key = key, value = value), envir = .spec_items_cache)
  value
}

.spec_items_cache <- new.env(parent = emptyenv())

# The study's copy of its series as files, sizes and times (NULL: no
# folder): what a resolved report also depends on, cheaply
.series_copy_state <- function(dir) {
  if (!is.character(dir) || length(dir) != 1L || is.na(dir) || !nzchar(dir)) return(NULL)
  d <- .series_copy_root(dir)
  if (!dir.exists(d)) return(NULL)
  .files_state(sort(list.files(d, recursive = TRUE, full.names = TRUE)))
}
# (files as they are now, by name, size and time)
.files_state <- function(f) {
  fi <- file.info(f, extra_cols = FALSE)
  paste(f, fi$size, as.numeric(fi$mtime))
}

# A report resolved, kept for the next reader of the same one: the page
# step's sample asked for it three times at each edit (its table, its
# tokens, its orientation; #1203).  Key as .spec_items()'s.  One keep for
# every reader -- the preview, the template's cards, the scope of the cards,
# the data card (it asks for the report without its own rows) --, of the last
# few reports: another report opened and this one again is not worked out again.
.resolved_cache <- new.env(parent = emptyenv())
.resolved_last <- function(output, study) {
  copy <- .series_copy_state(study$dir)
  # (no copy of the series: read from elsewhere, whose files no key follows)
  if (is.null(copy)) return(tflspec::tfl_resolve_output(output, study))
  .resolved_kept(output, study, copy, again = TRUE)
}
# (`again`: one that stopped is tried again -- what stopped it may be
# mended outside the key; the cards' many readers take the kept stop)
.resolved_kept <- function(output, study, copy, again = FALSE) {
  key <- list(output, study, copy)
  k <- .resolved_cache$kept
  hit <- NULL
  for (x in k) if (identical(x$key, key)) hit <- x
  if (is.null(hit) || (again && inherits(hit$value, "error"))) {
    # safe: a kept answer says a warning to its first reader only, whoever that is; the run says them
    hit <- list(key = key, value = suppressWarnings(suppressMessages(
      tryCatch(tflspec::tfl_resolve_output(output, study), error = identity))))
  }
  .resolved_cache$kept <- utils::head(c(list(hit), Filter(function(x) !identical(x$key, key), k)), 12L)
  if (inherits(hit$value, "error")) stop(hit$value)
  hit$value
}

# A planner with a spec in step with its view: one with none (a study not
# saved as YAML yet) is given the one a save would write (the bridge's);
# one never in step (no base) is taken as the view's
.spec_ensure <- function(p, meta = p$spec$meta) {
  if (is.null(p$spec)) {
    p <- .spec_sync(p, meta)
    attr(p, "changed") <- NULL
    return(p)
  }
  if (is.null(p$spec$base)) p <- .spec_rebase(p, meta)
  p
}

.content_fns <- function(content) vapply(content, function(it) as.character(it$fn), "")

# A content (a report's own items) with the `k`-th item of `fn` replaced by
# `item` (NULL: taken away); an item it has not put in by the schema's rank
# (after the items of its rank or before).  A card's `when:` (a template
# report's card placed only when a param says so, plan 18) is not one of
# its arguments: an item that replaces it keeps the old one's unless it
# says its own -- every writer of a card goes through here.
.content_put <- function(content, fn, k, item) {
  content <- content %||% list()
  at <- which(.content_fns(content) == fn)
  if (length(at) >= k) {
    if (is.null(item)) {
      content[at[k]] <- NULL
    } else {
      old <- content[[at[k]]]
      if (is.list(item) && is.null(item[["when"]]) && is.list(old) && !is.null(old[["when"]])) {
        item[["when"]] <- old[["when"]]
      }
      content[[at[k]]] <- item
    }
    return(content)
  }
  if (is.null(item)) return(content)
  rank <- function(f) as.numeric(.schema_of(f)$rank %||% 500)
  r <- rank(fn)
  before <- which(vapply(.content_fns(content), rank, 0) <= r)
  where <- if (length(at)) max(at) else if (length(before)) max(before) else 0L
  append(content, list(item), after = where)
}

# The `k`-th item of `fn` of a report set to `args` -- its whole arguments,
# as the program is to have them: the report's own layer holds what differs
# from the layers below (tflspec::tfl_item_own(): a verb of named `...` key
# by key; any other the item whole, so a card of the study's defaults
# changed is the report's own from then on, the defaults' later changes
# no longer reaching it -- #417 Q1), or nothing when it is the same.
# `below_args`: arguments that stay the layers' (the study's rounding).
.spec_set_item <- function(p, output_id, fn, args, k = 1L, below_args = character(),
                           changes_only = FALSE) {
  .spec_set_items(p, output_id, list(list(fn = fn, args = args %||% list(), k = k,
                                          below_args = below_args)), changes_only = changes_only)
}

# ... several items of a report at once (one write of its file): `items` a
# list of list(fn, args, k = 1, below_args = character(), drop_empty =
# FALSE).  `drop_empty`: an item left with no argument and nothing below it
# is taken away (a verb of named `...` emptied: plan_levels() of no
# variable is no call).
.spec_set_items <- function(p, output_id, items, changes_only = FALSE) {
  if (!is.null(.part_of(output_id))) return(.spec_set_part_items(p, output_id, items))
  p <- .spec_ensure(p)
  p <- .spec_sync(p, p$spec$meta)
  attr(p, "changed") <- NULL
  o <- p$spec$outputs[[output_id]]
  if (is.null(o)) stop("The spec has no report ", output_id, ".", call. = FALSE)
  if (inherits(o$content, "tfl_r")) {
    stop("The report ", output_id, "'s content is R of its own.", call. = FALSE)
  }
  r <- tflspec::tfl_resolve_output(o, p$spec$study, provenance = TRUE)
  fns <- .content_fns(r$content)
  for (w in items) {
    fn <- w$fn
    k <- w$k %||% 1L
    at <- which(fns == fn)
    below <- if (length(at) >= k) r$content[[at[k]]]$below
    args <- w$args %||% list()
    for (a in w$below_args %||% character()) args[a] <- list(below$args[[a]])
    # (a condition the card gave as typed R: the form by the rule of one condition, R/where_map.R)
    args <- .where_args_written(args, if (length(at) >= k) r$content[[at[k]]]$args)
    args <- Filter(Negate(is.null), args)
    own <- if (isTRUE(w$drop_empty) && !length(args) && is.null(below)) NULL else
      tflspec::tfl_item_own(tflspec::tfl_item(fn, args), below)
    o$content <- .content_put(o$content, fn, k, own)
  }
  .spec_set_output(p, output_id, o, content_only = TRUE, changes_only = changes_only)
}

# The study's rounding, forced on every report (canon 1.33): spec/options.yml
# `rounding:` (canon 12-01), as tflspec reads it (tflspec::tfl_study_rounding()),
# "sas" or "r"; a study that says none has tflspec's default
# (tflspec::.rounding_default(): what its programs use), shown but never
# written into the file by looking at it.
# A planner with no spec yet: the view's study key (the study sheet's
# `rounding`, which the bridge writes to options.yml).
.forced_rounding <- function(p) {
  r <- if (!is.null(p$spec$study)) {
    if (inherits(p$spec$study, "tfl_study_spec")) tflspec::tfl_study_rounding(p$spec$study)
  } else unname(p$study[["rounding"]] %||% NA_character_)
  if (length(r) == 1L && !is.na(r) && nzchar(r)) as.character(r) else tflspec::.rounding_default()
}

# ... and the report's own `k`-th item of `fn` taken away: the layers' again
# (none: the verb is gone from the report's plan)
.spec_revert_item <- function(p, output_id, fn, k = 1L, changes_only = FALSE) {
  if (!is.null(.part_of(output_id))) return(.spec_revert_part_item(p, output_id, fn, k))
  p <- .spec_ensure(p)
  o <- .spec_output(p, output_id)
  if (is.null(o) || inherits(o$content, "tfl_r")) return(p)
  if (sum(.content_fns(o$content) == fn) < k) return(p)
  o$content <- .content_put(o$content, fn, k, NULL)
  .spec_set_output(p, output_id, o, content_only = TRUE, changes_only = changes_only)
}

# A report written straight into the spec (a tfl_output; NULL removes
# it): the view's edits taken in first, the report's text made by
# tflspec::tfl_write_output(), and its rows of the view made again from it
# -- in the view and in the base, so the bridge does not take it back
.spec_set_output <- function(p, output_id, output, content_only = FALSE, page_only = FALSE,
                             changes_only = FALSE) {
  if (is.null(p$spec)) stop("The planner has no YAML spec.", call. = FALSE)
  p <- .spec_sync(p, p$spec$meta)
  attr(p, "changed") <- NULL
  sp <- p$spec
  was <- if (changes_only) sp
  rel <- (if (output_id %in% names(sp$where)) sp$where[[output_id]]) %||%
    file.path(study_layout()[["spec"]], "outputs", paste0(output_id, ".yml"))
  if (sum(sp$where == rel) > 1L) {
    .stop_said("The report %s shares its file %s with others. Give each report a file of its own to change it here.", output_id, rel)
  }
  if (is.null(output)) {
    sp$outputs[[output_id]] <- NULL
    sp$where <- sp$where[names(sp$where) != output_id]
    sp$origin <- sp$origin[names(sp$origin) != output_id]
    sp$text[[rel]] <- NULL
  } else {
    if (!inherits(output, "tfl_output") || !identical(output$id, output_id)) {
      stop("A report is a tfl_output of the id ", output_id, ".", call. = FALSE)
    }
    f <- tempfile("tflplanner-output", fileext = ".yml")
    on.exit(unlink(f), add = TRUE)
    tflspec::tfl_write_output(output, f)
    # (as its file gives it: the object in the study and the one of the study
    # opened again are the same, and what is made from it -- a program's
    # record -- too)
    sp$outputs[[output_id]] <- tflspec::tfl_read_output(f)
    sp$where[[output_id]] <- rel
    sp$text[[rel]] <- readLines(f, encoding = "UTF-8", warn = FALSE)
  }
  p$spec <- sp
  .spec_view_output(p, output_id, content_only = content_only && !is.null(output),
                    page_only = page_only && !is.null(output), was = was)
}

# A write that changes a report's code lists and nothing else its sheets are
# made from changes the codelists sheet alone, and those rows need no items:
# saying the items on the sheets is most of a bridge's time, and the view
# before and after the write would take two.  A template's items can be made
# from a list, so the items are compared too.  NULL for any other write.
.spec_view_lists <- function(p, id, was) {
  without <- function(x) { x$codelists <- NULL; x }
  o0 <- was$outputs[[id]]
  o1 <- p$spec$outputs[[id]]
  if (is.null(o0) || is.null(o1) || !identical(without(o0), without(o1))) return(NULL)
  made_of <- function(spec, o) {
    study <- .spec_study_lean(spec$study, list(o))
    list(study = study, o = .sheets_expand(study, list(o))[[1L]])
  }
  a <- made_of(was, o0)
  b <- made_of(p$spec, o1)
  if (!identical(a$study, b$study) || !identical(without(a$o), without(b$o))) return(NULL)
  rows <- function(x) {
    x$o[c("content", "template", "ard", "data", "page")] <- list(NULL)
    d <- .sheets_bridge(x$study, stats::setNames(list(x$o), id))$table$codelists
    d <- .normalize_sheet(d, "codelists")
    d <- d[!is.na(d$output_id) & d$output_id == id, names(d) != "output_id", drop = FALSE]
    rownames(d) <- NULL
    d
  }
  new <- rows(b)
  old <- sheet_rows(p, "codelists", id)
  old$output_id <- NULL
  rownames(old) <- NULL
  if (!identical(rows(a), new) && !identical(old, new)) p <- set_sheet_rows(p, "codelists", id, new)
  if (!is.null(p$spec$base)) p$spec$base <- .planner_body(p)
  p
}

# One report's rows of the view made again from the spec, and the base
# with them.  Only that report is bridged (the study's defaults, which
# give no row of the report's, left out: .spec_study_lean()),
# only its sheets whose rows changed are set, and the base -- the view as
# the spec was last in step with it, as it is before an edit here -- is the
# view again (#417: a card's save in well under a second).
.spec_view_output <- function(p, output_id, content_only = FALSE, page_only = FALSE,
                              was = NULL) {
  sp <- p$spec
  no_id <- function(d) { d$output_id <- NULL; rownames(d) <- NULL; d }
  if (!is.null(was)) {
    lists <- .spec_view_lists(p, output_id, was)
    if (!is.null(lists)) return(lists)
  }
  # (only the report's page or extends changed -- step 3's form: its report
  # sheets alone, bridged without its content's items and its ARD; #438)
  if (page_only && !is.null(sp$outputs[[output_id]])) {
    o <- sp$outputs[[output_id]]
    o["ard"] <- list(NULL)
    if (!inherits(o$content, "tfl_r")) o["content"] <- list(NULL)
    v <- .planner_from_spec(.spec_study_lean(sp$study, list(o)), stats::setNames(list(o), output_id))
    for (s in intersect(report_sheets(), names(p$sheets))) {
      new <- no_id(sheet_rows(v, s, output_id))
      if (!identical(no_id(sheet_rows(p, s, output_id)), new)) p <- set_sheet_rows(p, s, output_id, new)
    }
    if (!is.null(p$spec$base)) p$spec$base <- .planner_body(p)
    return(p)
  }
  # (only the report's content changed -- a card's edit: its table sheets
  # alone, bridged from its content and code lists)
  if (content_only && !is.null(sp$outputs[[output_id]])) {
    rows_of <- function(spec) {
      o <- spec$outputs[[output_id]]
      o[c("ard", "data", "page")] <- list(NULL)
      back <- .sheets_from_spec(.spec_study_lean(spec$study, list(o)), stats::setNames(list(o), output_id))
      lapply(stats::setNames(nm = intersect(table_sheets(), names(p$sheets))), function(s) {
        d <- .normalize_sheet(back$table[[s]], s)
        no_id(d[!is.na(d$output_id) & d$output_id == output_id, , drop = FALSE])
      })
    }
    new <- rows_of(sp)
    old <- if (!is.null(was)) rows_of(was)
    for (s in names(new)) {
      # (after a write that changes only some parts: the others keep what
      # was typed and the object cannot hold, see below)
      if (!is.null(old) && identical(old[[s]], new[[s]])) next
      if (!identical(no_id(sheet_rows(p, s, output_id)), new[[s]])) p <- set_sheet_rows(p, s, output_id, new[[s]])
    }
    if (!is.null(p$spec$base)) p$spec$base <- .planner_body(p)
    return(p)
  }
  view <- function(spec) {
    outs <- spec$outputs[intersect(output_id, names(spec$outputs))]
    .planner_from_spec(.spec_study_lean(spec$study, outs), outs)
  }
  v <- view(sp)
  v0 <- if (!is.null(was)) view(was)
  nc <- attr(p, "not_converted")
  # a part of the report's view is set where the planner's differs from the
  # object's; after a write that changes some parts (`was`: the spec before
  # it), only where that write changed the object's -- the others keep what
  # was typed and the object cannot hold
  set_part <- function(p, part, put) {
    new <- part(v)
    if (!is.null(v0) && identical(part(v0), new)) return(p)
    if (identical(part(p), new)) p else put(p, new)
  }
  for (s in names(p$sheets)) {
    p <- set_part(p, function(x) no_id(sheet_rows(x, s, output_id)),
                  function(p, new) set_sheet_rows(p, s, output_id, new))
  }
  # (a template item's condition rows and calls too -- conditions and ards,
  # tflspec#827 -- a tflspec without them none)
  for (s in c("analysis_data", .ard_report_sheets)) {
    if (!"output_id" %in% names(v$ard[[s]])) next
    p <- set_part(p, function(x) {
      d <- x$ard[[s]]
      if (!is.null(d)) no_id(d[!is.na(d$output_id) & d$output_id == output_id, , drop = FALSE])
    }, function(p, new) .put_ard_rows(p, s, output_id, new))
  }
  for (s in names(p$lf %||% .empty_lf())) {
    p <- set_part(p, function(x) no_id(.view_lf_rows(x, s, output_id)),
                  function(p, new) .put_lf_rows(p, s, output_id, new))
  }
  p <- set_part(p, function(x) .fig_list(x, output_id),
                function(p, new) .set_fig_list(p, output_id, new))
  p <- set_part(p, function(x) {
    d <- x$outputs[x$outputs$output_id == output_id, names(p$outputs), drop = FALSE]
    rownames(d) <- NULL
    d
  }, function(p, new) {
    i <- match(output_id, p$outputs$output_id)
    if (!nrow(new)) p$outputs <- p$outputs[-i, , drop = FALSE]
    else if (is.na(i)) p$outputs <- rbind(p$outputs, new)
    else p$outputs[i, ] <- new
    rownames(p$outputs) <- NULL
    p
  })
  attr(p, "not_converted") <- nc
  if (!is.null(p$spec$base)) p$spec$base <- .planner_body(p)
  p
}

# The study's spec with no rows of its own for the bridge to make: its
# defaults' content and page (a report's rows are its own).
# A template report among `outputs` keeps the defaults: its template
# extends them (tflspec#779), so they give rows of the report's own -- left
# out, its rows would differ from the ones the files give.
.spec_study_lean <- function(study, outputs = list()) {
  if (is.null(study)) return(study)
  tpl <- any(vapply(outputs, function(o) !is.null(o$template), logical(1L)))
  if (!tpl && !is.null(study$defaults)) study$defaults[c("content", "page")] <- list(NULL)
  study
}

# A part's items (`part_id`: .part_id()): the plan_append() item's own
# content, in the report's own content -- a part is nothing but the
# report's own item (the layers' parts, if any, are the defaults'; not
# for the cards), and its content is its own, with no layers.  Read from
# the spec as it is: the sheets hold none of a part's, so an edit of them
# not yet in the spec leaves it as it is.  NULL: no spec, no such part,
# or the report's content is R of its own.
.spec_part_items <- function(p, part_id) {
  pt <- .part_of(part_id)
  o <- p$spec$outputs[[pt$id]]
  if (is.null(o) || inherits(o$content, "tfl_r")) return(NULL)
  at <- .part_at(o$content, pt$name)
  if (is.na(at)) return(NULL)
  content <- o$content[[at]]$args$content %||% list()
  list(items = lapply(content, function(it) c(it, list(from = "own"))), own = content)
}

# ... written: the items set in the part's content (as .spec_set_items()
# does a report's, each whole), the part item put back in the report's own
# content.  An error when the part is not the report's own.
.spec_set_part_items <- function(p, part_id, items) {
  pt <- .part_of(part_id)
  p <- .spec_ensure(p)
  p <- .spec_sync(p, p$spec$meta)
  attr(p, "changed") <- NULL
  o <- p$spec$outputs[[pt$id]]
  if (is.null(o)) stop("The spec has no report ", pt$id, ".", call. = FALSE)
  if (inherits(o$content, "tfl_r")) {
    stop("The report ", pt$id, "'s content is R of its own.", call. = FALSE)
  }
  at <- .part_at(o$content, pt$name)
  if (is.na(at)) {
    stop("The report ", pt$id, " has no part of its own called ", pt$name, ".", call. = FALSE)
  }
  part <- o$content[[at]]
  content <- part$args$content %||% list()
  for (w in items) {
    args <- Filter(Negate(is.null), w$args %||% list())
    it <- if (isTRUE(w$drop_empty) && !length(args)) NULL else tflspec::tfl_item(w$fn, args)
    content <- .content_put(content, w$fn, w$k %||% 1L, it)
  }
  part$args$content <- content
  o$content[[at]] <- part
  .spec_set_output(p, pt$id, o, content_only = TRUE)
}

# ... and a part's `k`-th item of `fn` taken away
.spec_revert_part_item <- function(p, part_id, fn, k = 1L) {
  .spec_set_part_items(p, part_id, list(list(fn = fn, args = list(), k = k, drop_empty = TRUE)))
}

# The reports two views differ by, when they differ by reports' own rows
# alone (a row of a sheet with an output_id, a report's figure design):
# their ids; NULL when anything else differs too (the study's rows, a
# sheet's columns, the list of reports or its order) or nothing does.  A
# sheet the same in both is not looked into.  `own`: the reports' ids whatever
# else differs (a view edited keeps the study's rows no report uses any more,
# which reading it again leaves out)
.body_changed_reports <- function(a, b, own = FALSE) {
  if (is.null(a) || is.null(b)) return(NULL)
  own_id <- function(o) {
    o <- as.character(o)
    !is.na(o) & nzchar(o) & !startsWith(o, "@")
  }
  ids <- character()
  one <- function(da, db) {
    if (identical(da, db)) return(TRUE)
    if (!is.data.frame(da) || !is.data.frame(db) || !identical(names(da), names(db)) ||
        !"output_id" %in% names(da)) return(FALSE)
    for (i in unique(c(da$output_id, db$output_id))) {
      if (!own_id(i)) next
      ra <- da[da$output_id %in% i, , drop = FALSE]
      rb <- db[db$output_id %in% i, , drop = FALSE]
      rownames(ra) <- NULL
      rownames(rb) <- NULL
      if (!identical(ra, rb)) ids <<- c(ids, i)
    }
    rest <- function(d) {
      d <- d[!own_id(d$output_id), , drop = FALSE]
      rownames(d) <- NULL
      d
    }
    identical(rest(da), rest(db))
  }
  if (!own && !identical(names(a), names(b))) return(NULL)
  # (a report added or gone, or the reports in another order: the study's
  # list of reports, spec/toc.yml, differs -- no report's own rows)
  if (!own && !identical(a$outputs$output_id, b$outputs$output_id)) return(NULL)
  for (g in names(a)) {
    if (identical(a[[g]], b[[g]])) next
    if (identical(g, "fig_designs")) {
      ka <- a[[g]] %||% list()
      kb <- b[[g]] %||% list()
      for (i in union(names(ka), names(kb))) if (!identical(ka[[i]], kb[[i]])) ids <- c(ids, i)
      next
    }
    if (is.data.frame(a[[g]])) {
      if (!one(a[[g]], b[[g]]) && !own) return(NULL)
      next
    }
    if (!is.list(a[[g]]) || !is.list(b[[g]]) || !identical(names(a[[g]]), names(b[[g]]))) {
      if (own) next
      return(NULL)
    }
    for (s in names(a[[g]])) {
      # (a column that one report's rows need is no difference of the others')
      d <- .sheet_optional_even(list(a[[g]][[s]], b[[g]][[s]]), s)
      if (!one(d[[1L]], d[[2L]]) && !own) return(NULL)
    }
  }
  if (length(ids)) unique(ids)
}
