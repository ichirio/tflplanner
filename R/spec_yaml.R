# The study definition as tflspec's YAML spec (2026-10-15): study.yml and
# spec/ (data.yml, defaults.yml, toc.yml,
# outputs/<id>.yml), one file a report.  The planner holds the spec itself
# and the sheets every screen edits are a view of it (spec_model.R, #407);
# the view's edits go back through tflspec's tfl_yaml_from_sheets().  A study whose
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

# The planner read from a study folder's YAML spec: its view of the spec
# (.planner_from_spec()), the spec in `$spec` (.spec_load(); in step with
# the view once .spec_rebase() is given the study's fields).  What the YAML
# holds that the sheets cannot is the attribute `not_converted`.
.planner_from_yaml <- function(root) {
  sp <- .spec_load(root)
  if (is.null(sp)) {
    # (a spec with no reports' folder: what tflspec reads of it)
    return(.planner_from_spec(.study_spec_read(root), tflspec::tfl_read_outputs(root)))
  }
  p <- .planner_from_spec(sp$study, sp$outputs)
  p$spec <- sp
  p$spec$copy <- .study_series_md5(root)
  # (the view made from the object, in step with it: the program of a report is the object's
  # -- a `program:` its file says is used -- whichever way the planner was made)
  .spec_ensure(p)
}

# What tflspec's tfl_yaml_from_sheets() writes the YAML spec from: the
# planner's sheets as one definition (with the study keys), the report list
# and setup (the _tflplanner sheet's rows), the ARD definition, the listing
# and figure sheets, the figure designs, the study's fields, and the study's
# code lists (`codelists`, study$codelists: the study_codelists sheet, which
# a report's `list` cell names; NULL -- a planner with no spec -- none given,
# and tflspec reads the defaults.yml it writes over), and the study's company
# tokens (`company`, spec/options.yml `tokens:`: the sheets' study rows that
# say the same are not the study's own, so not written to study.yml --
# tflspec's `study_options`, canon 12-01)
.planner_sheets <- function(p, meta, style = NULL,
                            codelists = if (!is.null(p$spec)) .own_codelists(p$spec$study$codelists %||% list()),
                            company = p$spec$study$options$tokens) {
  o <- p$outputs[names(.empty_outputs())]
  o$setup_code <- rep(NA_character_, nrow(o))
  planner <- rbind(
    data.frame(output_id = NA_character_, description = "(every report)",
               setup_code = p$setup, process_code = NA_character_,
               section = NA_character_, population = NA_character_,
               datasets = NA_character_, batches = NA_character_,
               stringsAsFactors = FALSE),
    o)
  study <- .bridge_fields(meta)
  # (`style`: not used.  A study has no default page configuration of its own
  # since PR-3b -- study.yml has no settings: style; its look is its copy of
  # the series' page_standard and style_table, no rows: the sheets hold
  # reports only, tflspec#1078)
  out <- list(table = unclass(.spec_object(p, c(table_sheets(), report_sheets()),
                                           unique(unlist(.study_keys)))),
              planner = planner, ard = p$ard, listing = p$lf,
              figures = p$fig_designs %||% list(), study = study)
  if (!is.null(codelists)) out$study_codelists <- .study_codelists_sheet(codelists)
  if (length(company)) out$study_options <- list(tokens = company)
  out
}

# The study's own code lists of tflspec's study$codelists: its defaults.yml's,
# without the names only its series copies have (attribute "from": "study"
# or "series <name>", tflspec R/series_codelists.R).  The sheets and the
# defaults.yml a save writes hold the study's own; a series' list stays in
# the series.  Lists with no "from" are all the study's.
.own_codelists <- function(cl) {
  from <- attr(cl, "from")
  if (is.null(from) || !length(cl)) return(cl)
  cl[names(cl)[from[names(cl)] %in% "study"]]
}

# The study's code lists (study$codelists: by name, each its codes, named by
# them when it has labels) as tflspec's study_codelists sheet: a code a row
# -- the list's name, the code, its label (blank: the list has none), its
# place -- as tfl_sheets_from_spec() writes it
.study_codelists_sheet <- function(cl) {
  rows <- lapply(names(cl), function(nm) {
    x <- cl[[nm]]
    codes <- as.character(names(x) %||% unname(x))
    lab <- if (is.null(names(x))) rep(NA_character_, length(x)) else as.character(unname(x))
    data.frame(name = rep(nm, length(codes)), value = codes, label = lab,
               order = as.character(seq_along(codes)), stringsAsFactors = FALSE)
  })
  do.call(rbind, c(list(data.frame(name = character(), value = character(), label = character(),
                                   order = character(), stringsAsFactors = FALSE)), rows))
}

# The keys study.yml takes, by the map they are keys of ("study", its top
# level; "settings", "ai", "keys"): tflspec's one list (its R/spec_keys.R,
# spec-keys-v2), which every reader and writer follows
.study_yml_keys <- function(part = "study") .tflspec_fn(".spec_keys_of")(part)

# study.yml's top-level keys the save writes: the study's fields, when it
# was created and updated and by which tflplanner (.spec_sync_run()), and
# what tflspec's tfl_yaml_from_sheets() writes from the sheets
# (spec_version, packages, settings, keys, setup, tokens) -- of the keys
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
# list(lines, kept = list(top, settings)): the text and the keys kept.
.keep_study_yml_keys <- function(lines, old) {
  lines <- as.character(lines)
  new_top <- .yaml_key_chunks(lines)
  old_top <- .yaml_key_chunks(old)
  top <- as.character(setdiff(names(old_top), c(names(new_top), .study_yml_writer_keys())))
  old_set <- .study_yml_settings_chunks(old_top[["settings"]])
  new_set <- .study_yml_settings_chunks(new_top[["settings"]])
  set <- as.character(setdiff(names(old_set), c(names(new_set), .study_yml_writer_settings())))
  if (length(set)) {
    add <- unlist(old_set[set], use.names = FALSE)
    at <- grep("^settings:[[:space:]]*(#.*)?$", lines)[1L]
    if (!is.na(at)) {
      end <- at
      while (end < length(lines) && grepl("^[ ]", lines[end + 1L])) end <- end + 1L
      lines <- append(lines, add, after = end)
    } else if (is.null(new_top[["settings"]])) {
      lines <- c(lines, "settings:", add)
    } else {
      # (a flow map the writer wrote: as it is)
      set <- character()
    }
  }
  if (length(top)) lines <- c(lines, unlist(old_top[top], use.names = FALSE))
  list(lines = lines, kept = list(top = top, settings = set))
}

# A study's study.yml as read (`mine`, as the writer wrote it) with the
# keys .keep_study_yml_keys() kept (`kept`) as `old` (the one before) has
# them
.keep_study_yml_values <- function(mine, old, kept) {
  if (!is.list(old)) return(mine)
  for (k in intersect(kept$top, names(old))) mine[k] <- list(old[[k]])
  ks <- intersect(kept$settings, names(old$settings))
  if (length(ks)) {
    st <- if (is.list(mine$settings)) mine$settings else list()
    for (k in ks) st[k] <- list(old$settings[[k]])
    mine$settings <- st
  }
  mine
}

# Do two study.yml texts say the same?  What a person or the writer says apart from
# the stamps (packages, created, updated, tflplanner), the retired `program:` default
# and blank fields; the order of the keys and the spelling of a setup code (`!r` or
# not) do not count
.study_yml_same <- function(new, old) {
  norm <- function(l) {
    # safe: a file's own lines, joined to be read; a text that does not read is not "the same"
    y <- tryCatch(yaml::yaml.load(paste(l, collapse = "\n"), handlers = list(r = function(x) as.character(x))),
                  error = function(e) NULL)
    if (!is.list(y)) return(NULL)
    y <- y[setdiff(names(y), c("packages", "created", "updated", "tflplanner"))]
    y$settings$program <- NULL
    y <- y[!vapply(y, function(v) is.null(v) || (length(v) == 1L && is.na(v)) || identical(v, "") || (is.list(v) && !length(v)), NA)]
    sorted <- function(v) if (is.list(v) && !is.null(names(v))) lapply(v[order(names(v), method = "radix")], sorted) else v
    sorted(y)
  }
  a <- norm(new)
  !is.null(a) && identical(a, norm(old))
}

# A planner's spec with what of the study folder's study.yml the writer
# does not write (.keep_study_yml_keys()) kept as the file has it
.spec_keep_file_blocks <- function(p, root) {
  f <- file.path(root, .study_file())
  txt <- p$spec$text[[.study_file()]]
  if (is.null(txt) || !file.exists(f)) return(p)
  was <- readLines(f, encoding = "UTF-8", warn = FALSE)
  # (a planner with no spec -- one read from its state, write_spec() -- is written whole: a
  # study.yml that says what the writer would say is the file's, as it is: its stamps, its
  # spelling of the setup code, its `program:`; the object is the file's)
  if (.study_yml_same(txt, was)) {
    p$spec$text[[.study_file()]] <- was
    if (!is.null(p$spec$study$study)) {
      p$spec$study$study <- tryCatch(.study_spec_read(root)$study, error = .old_form_reraise)
    }
    return(p)
  }
  k <- .keep_study_yml_keys(txt, was)
  if (!length(k$kept$top) && !length(k$kept$settings)) return(p)
  p$spec$text[[.study_file()]] <- k$lines
  if (!is.null(p$spec$study$study)) {
    y <- tryCatch(.study_spec_read(root)$study, error = .old_form_reraise)
    p$spec$study$study <- .keep_study_yml_values(p$spec$study$study, y, k$kept)
  }
  p
}

# ... and with the folder's other study files as they are written there, but
# for what the sheets change: data.yml and toc.yml when they say the same
# (their comments, their form), options.yml's company words and options
# (`tokens:`, `options:`), defaults.yml's blocks (`codelists:`, `adam_meta:`,
# `figure_style:` ...) -- what no sheet holds, for the programs too
.spec_keep_study_files <- function(p, root) {
  y <- .study_spec_read(root)
  now <- function(part) {
    f <- tflspec::.study_path(part, root)
    if (file.exists(f)) readLines(f, encoding = "UTF-8", warn = FALSE)
  }
  put <- function(p, part, lines) {
    if (!is.null(lines)) p$spec$text[[tflspec::.study_path(part)]] <- lines
    p
  }
  # (the file's own `spec_version:` is the file's, not a sheet's: the object
  # as read keeps it, absent as absent, so an object nobody changed is the
  # same object and its file is not touched, SR0011)
  for (part in c("data", "toc", "defaults", "options")) {
    if (is.list(p$spec$study[[part]])) {
      p$spec$study[[part]]["spec_version"] <- list(y[[part]][["spec_version"]])
      if (is.null(y[[part]][["spec_version"]])) p$spec$study[[part]][["spec_version"]] <- NULL
    }
  }
  for (part in c("data", "toc")) {
    if (identical(p$spec$study[[part]], y[[part]])) p <- put(p, part, now(part))
  }
  op <- .options_kept(p$spec$study$options, y$options)
  p$spec$study["options"] <- list(op)
  was <- .options_kept(y$options, y$options)
  if (identical(op[order(names(op))], was[order(names(was))])) {
    p <- put(p, "options", now("options"))
  } else if (length(op)) {
    p <- put(p, "options", .study_part_lines(p$spec$study, "options"))
  }
  old <- now("defaults")
  if (!is.null(old)) {
    text <- .keep_study_blocks(p$spec$text[[tflspec::.study_path("defaults")]], old)
    # (no other block: the file as it is, its own comments too)
    p <- put(p, "defaults", if (identical(p$spec$study$defaults, y$defaults)) old else text)
    for (k in c("adam_meta", "figure_style")) p$spec$study[k] <- list(y[[k]])
  }
  p$spec$text <- p$spec$text[sort(names(p$spec$text), method = "radix")]
  p
}

# The study's definition written as the YAML spec into its folder: the
# view's edits taken into the spec (.spec_sync(): only the files they
# change come from the bridge, the others keep the spec's text), study.yml
# with the study's fields, when it was created and by which tflplanner; each
# file written only when its text changed (a save that changes one report
# writes its file), a report's file gone from the definition removed when
# it is the one the last save wrote (`own(rel)`).  The files, as
# save_study() lists them: file, status; the planner, in step with the
# spec now, is the attribute `planner`.  `before_write`: called with the
# planner in step just before the files are written (what they were is
# read then).
.save_yaml_spec <- function(p, meta, root, own = function(rel) FALSE,
                            before_write = NULL) {
  whole <- is.null(p$spec)
  # (written whole: the study's code lists, which a report's `list` cell
  # names, are the folder's defaults.yml's -- the bridge writes them back)
  scl <- if (whole && .has_yaml_spec(root)) {
    tryCatch(.own_codelists(.study_spec_read(root)$codelists %||% list()), error = .old_form_reraise)
  }
  # (and its copy of its series, the folder's: a planner read from its
  # state -- an import, write_spec() -- has no spec to say it)
  p <- .spec_sync_ahead(p, meta, codelists = scl, dir = if (whole) root)
  attr(p, "changed") <- NULL
  # (a planner with no spec is written whole: what of study.yml the writer
  # does not write -- the AI screens' ai:, a block by hand, a settings:
  # key no sheet holds -- kept from the file as it is; spec/'s study files too)
  if (whole) {
    p <- .spec_keep_file_blocks(p, root)
    if (.has_yaml_spec(root)) p <- .spec_keep_study_files(p, root)
  }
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
  if (is.null(p$spec)) return(p)
  now <- .study_series_md5(root)
  if (!is.null(p$spec$copy) && !identical(p$spec$copy, now)) {
    p <- .put_other_edits(.planner_of_spec(.spec_in_step(p, meta)$spec, meta), .other_edits(p))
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
