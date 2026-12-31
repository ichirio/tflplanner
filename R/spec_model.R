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
#   meta     the study's fields its study.yml says
#   origin   which report of the study as saved each one is (.renames())
#   copy     the study's copy of its series the view was made with
#
# Every planner has one: a study with no report yet the empty one
# (.empty_spec()).  Every edit writes it, and the file's text with it, for one
# kind of thing by one function: a report .spec_set_output(), the study's parts
# .spec_study_edit(), the list .spec_set_toc().  A save writes the files whose
# text differs from the disk's.
#
# The sheets the screens read (p$sheets, p$outputs, p$ard, p$lf,
# p$fig_designs, p$study, p$setup) are a view of the spec, made by
# tflspec::tfl_sheets_from_spec() (.planner_from_spec()) and made again after
# each edit for what it changed (.spec_view_output(), .spec_view_study()).
# They are never read back: rows changed by hand reach no file, and
# save_study() says so (.rows_by_hand()).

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
       where = where, meta = NULL, key_problems = kp, origin = .saved_origin(outputs))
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
  # (what the sheets cannot hold is the view's loss only: a save writes the
  # spec's own text, and the view records it in `not_converted`.  tflspec's warnings of it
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

# The planner without its spec: the view the screens read (what the state keeps)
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

.spec_meta <- function(meta) {
  m <- lapply(stats::setNames(.study_fields(), .study_fields()), function(k) {
    v <- meta[[k]]
    if (is.null(v) || !length(v)) NA_character_ else as.character(v[1L])
  })
  m
}

# The planner whose spec's files say the study's fields `meta` (open, register,
# reload): .spec_put_study() writes those another `meta` changes
.spec_of_fields <- function(p, meta) {
  p$spec$meta <- .spec_meta(meta)
  p
}

# The study folder's spec put into a study's planner.  An old form of the SPEC
# (tflspec's `tflspec_old_form`: a study.yml with no spec_version, a
# pattern file ...) stops, and says what to write instead (.adopt_spec() shows
# it as a read error).
.spec_attach <- function(s) {
  s$planner$spec <- .spec_of_folder(s$path)
  # (a report's list that is one of the study's: its rows as the study's
  # lists are now -- spec/defaults.yml read again, R/codelist_refs.R)
  s$planner <- .spec_of_fields(.spec_codelist_refs(s$planner), s$meta)
  s
}

# The spec of a study folder; of one that has only its study.yml yet, that
# file's study with no report: the other files a save then writes
.spec_of_folder <- function(root) {
  sp <- .spec_load(root)
  if (is.null(sp)) {
    text <- .empty_spec()$text
    f <- .study_file()
    text[[f]] <- .study_yml_lines(file.path(root, f))
    if (is.na(.study_yml_head(root)$spec_version)) {
      text[[f]] <- .yml_set_key(text[[f]], "spec_version", tflspec::.spec_version)
    }
    sp <- .study_places(.spec_from_text(text, root))
  }
  sp$copy <- .study_series_md5(root)
  sp
}

# The series a planner's study holds its copy of: the one its folder has
# copied (spec/series/<series>/), else the one it was made for (`series`,
# a planner of a study not yet written: create_study()), else the option
# tflplanner.series (a planner of no study, e.g. a test's): list(series, its
# name; from, the copy's folder)
.planner_series <- function(planner) {
  have <- .study_series_copy_of(planner)
  if (length(have$series)) {
    .check_one_series(have$dir)
    # (a trial run's programs are made from the series card's unsaved values:
    # its copy of the series, R/trial_run.R)
    root <- .series_override$root %||% .series_copy_root(have$dir)
    return(list(series = have$series, from = file.path(root, have$series)))
  }
  s <- planner$series %||% getOption("tflplanner.series")
  if (!is.character(s) || length(s) != 1L || is.na(s) || !nzchar(s)) {
    d <- planner$spec$study$dir
    stop("The planner's study has no series: ",
         if (is.null(d) || .spec_is_view_dir(d)) {
           "make it with new_planner(series = ), or the study with create_study(series = )."
         }
         else sprintf("copy one into it with tfl_copy_templates(\"%s\", series = ).", d),
         call. = FALSE)
  }
  list(series = s, from = .series_seed(s))
}
# (a trial run's folder of the series' copies, read in place of the study's, and
# its spec: R/trial_run.R; empty: none)
.series_override <- new.env()

# One copy of a series, made once an R session (tfl_copy_templates() into a
# folder of its own): the copy of a planner with no study folder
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
# `from`, kept for the R session; tflspec reads the reports' templates there.
# Such a folder is no study's: its copy of a series is not the planner's own
# (.study_series_copy_of()).
.spec_view_dirs <- new.env(parent = emptyenv())
.spec_view_dir <- function(from) {
  to <- tempfile("tflplanner-view")
  dir.create(to)
  top <- list.files(from, all.files = TRUE, no.. = TRUE, full.names = TRUE)
  if (!isTRUE(all(file.copy(top, to, recursive = TRUE)))) {
    unlink(to, recursive = TRUE)
    stop("Could not copy the folder ", from, ".", call. = FALSE)
  }
  to <- normalizePath(to, "/")
  .spec_view_dirs$dirs <- c(.spec_view_dirs$dirs, to)
  to
}
.spec_is_view_dir <- function(dir) {
  is.character(dir) && length(dir) == 1L && !is.na(dir) &&
    normalizePath(dir, "/", mustWork = FALSE) %in% .spec_view_dirs$dirs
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

# A three-way merge of a value of the spec: `was` and `now` are it
# before and after the edits.  Unchanged by the edits: the spec's.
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
# A report's content items as the program has them: its file's over the
# layers it extends (tflspec::tfl_resolve_output(provenance = TRUE)), each
# item with `arg_from` (where each argument comes from: "own", "defaults",
# "style:<name>" ...) and `below` (the same verb's item without the
# report's own: what a revert goes back to); `own` the report's own items.
# NULL: the spec has no such report, or its content is R of its own.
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
.forced_rounding <- function(p) {
  r <- if (inherits(p$spec$study, "tfl_study_spec")) tflspec::tfl_study_rounding(p$spec$study)
  if (length(r) == 1L && !is.na(r) && nzchar(r)) as.character(r) else tflspec::.rounding_default()
}

# ... and the report's own `k`-th item of `fn` taken away: the layers' again
# (none: the verb is gone from the report's plan)
.spec_revert_item <- function(p, output_id, fn, k = 1L, changes_only = FALSE) {
  if (!is.null(.part_of(output_id))) return(.spec_revert_part_item(p, output_id, fn, k))
  o <- p$spec$outputs[[output_id]]
  if (is.null(o) || inherits(o$content, "tfl_r")) return(p)
  if (sum(.content_fns(o$content) == fn) < k) return(p)
  o$content <- .content_put(o$content, fn, k, NULL)
  .spec_set_output(p, output_id, o, content_only = TRUE, changes_only = changes_only)
}

# A report written into the spec (a tfl_output; NULL removes it): the
# report's text made by tflspec::tfl_write_output(), and its rows of the view
# made again from it
.spec_set_output <- function(p, output_id, output, content_only = FALSE, page_only = FALSE,
                             changes_only = FALSE) {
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
# saying the items on the sheets is most of the time a view takes, and the view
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
  p
}

# One report's rows of the view made again from the spec: that report's alone
# (the study's defaults, which give no row of the report's, left out:
# .spec_study_lean()), and only its sheets whose rows changed are set (#417: a
# card's save in well under a second).
.spec_view_output <- function(p, output_id, content_only = FALSE, page_only = FALSE,
                              was = NULL) {
  sp <- p$spec
  no_id <- function(d) { d$output_id <- NULL; rownames(d) <- NULL; d }
  if (!is.null(was)) {
    lists <- .spec_view_lists(p, output_id, was)
    if (!is.null(lists)) return(lists)
  }
  # (only the report's page or extends changed -- step 3's form: its report
  # sheets alone, made without its content's items and its ARD; #438)
  if (page_only && !is.null(sp$outputs[[output_id]])) {
    o <- sp$outputs[[output_id]]
    o["ard"] <- list(NULL)
    if (!inherits(o$content, "tfl_r")) o["content"] <- list(NULL)
    v <- .planner_from_spec(.spec_study_lean(sp$study, list(o)), stats::setNames(list(o), output_id))
    for (s in intersect(report_sheets(), names(p$sheets))) {
      new <- no_id(sheet_rows(v, s, output_id))
      if (!identical(no_id(sheet_rows(p, s, output_id)), new)) p <- set_sheet_rows(p, s, output_id, new)
    }
    return(p)
  }
  # (only the report's content changed -- a card's edit: its table sheets
  # alone, made from its content and code lists)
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
  p
}

# The study's spec with no rows of its own for the view: its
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
# for the cards), and its content is its own, with no layers.  NULL: no such
# part, or the report's content is R of its own.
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
