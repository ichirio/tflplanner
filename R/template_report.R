# Template reports (#440, _archive/template-spec-input-design-2026-10-20.md):
# a report whose YAML file says `template: {name, args}` -- one of the
# study's series templates ("<series>/<template>") and the values of its
# arguments (tflspec::tfl_arg_defs()).  The view (the sheets) has the
# template's items, as tflspec::tfl_sheets_from_spec() expands them, so the
# ARD, the preview and the program are made as for any report; the
# report's file keeps the template and its arguments only.  There are no
# templates outside the series (tflspec#1340): a report naming another is
# read by tflspec, which says what to write instead.

# The templates of a kind of report: name and kind.  `dir`: the study's
# folder -- its series' templates are its own copies only (a study is made
# with its copy of a series, canon 11-24; nothing is copied on first use)
.tpl_list <- function(kind, dir = NULL) {
  # (the series' templates only, "<series>/<template>": there are no others,
  # tflspec#1340)
  s <- if (is.null(dir)) .tpl_series_templates() else .tpl_series_templates(.tpl_copied_lister(dir), dir)
  x <- s[s$kind %in% kind, c("name", "kind"), drop = FALSE]
  # (the series' samples -- a function's or a part's example, "sample_*" --
  # after the templates a report is made from, still offered; first, the
  # kind's usual template, .tpl_list_first: the list's first is the
  # dialog's choice when it opens, tflplanner#1203 G8)
  short <- sub("^.*/", "", x$name)
  x <- x[order(grepl("^sample_", short), !short %in% .tpl_list_first), , drop = FALSE]
  rownames(x) <- NULL
  x
}

# The template a kind's list starts with (its name in the series): a table's
# summary, a figure's Kaplan-Meier curves, a listing's records
.tpl_list_first <- c(table = "t_summary", figure = "f_km", listing = "l_records")

# The templates of tflspec's series (tflspec#819/#824: tfl_series_list(), each
# series' templates/<t>.yml): name "<series>/<t>", kind and label as
# .tpl_series_head() reads them.  A style definition (page_standard,
# style_table ...: the page or look a template extends) is no
# template and is left out, as tflspec's own list leaves it out.  None for a tflspec
# with no series.  `dir`: the study whose copies are listed, each read as
# the study's (its own kind and label; one only in the copy read at all).
# `only`: these names alone, no other file read.
.tpl_series_templates <- function(lister = .tpl_series_lister(), dir = NULL, only = NULL) {
  none <- data.frame(name = character(), kind = character(), label = character())
  s <- if (is.function(lister)) tryCatch(lister(), error = function(e) NULL)
  if (!is.data.frame(s) || !nrow(s)) return(none)
  # (a series found in two folders: the first, as tflspec reads it)
  s <- s[!duplicated(s$name), , drop = FALSE]
  out <- lapply(seq_len(nrow(s)), function(i) {
    files <- sort(list.files(tflspec::.series_templates_dir(s$path[[i]]), "\\.yml$", full.names = TRUE))
    nms <- paste0(s$name[[i]], "/", sub("\\.yml$", "", basename(files)), recycle0 = TRUE)
    wanted <- which(is.null(only) | nms %in% only)
    if (!length(wanted)) return(NULL)
    files_key <- .tpl_files_key(dirname(files[[1L]]))
    rows <- lapply(wanted, function(k) {
      nm <- nms[[k]]
      fl <- files[[k]]
      h <- .tpl_series_head(nm, fl, dir, files_key)
      if (isTRUE(h$style)) return(NULL)
      data.frame(name = nm, kind = h$kind, label = h$label)
    })
    do.call(rbind, rows)
  })
  out <- do.call(rbind, out)
  if (is.null(out)) none else out
}

# A series template's kind, label and whether it is a style definition, as
# tflspec reads its definition (`name` "<series>/<t>", `file` its file):
# its `extends:` chain folded, its kind the one kind its blocks and cards
# take (tflspec's kinds table, else a table), a style when the definition
# holds a style's keys only.  Kept by .tpl_files_key(): the lists ask often.
# A tflspec without the chain reader, or a file it cannot read: the file's
# own lines (a content card `- km_curves:` or `- forest_hr:` a figure, else a
# table), no style.  `dir`: the
# study folder whose copy `file` is (tflspec reads the definition there;
# review 2026-12-06, finding 5), NULL for the installed series.
# `files_key`: the folder's, from a caller that asks for each of its templates.
.tpl_series_head <- function(name, file, dir = NULL, files_key = .tpl_files_key(dirname(file))) {
  key <- paste(name, file, files_key, dir %||% "")
  hit <- .tpl_head_cache[[key]]
  if (!is.null(hit)) return(hit)
  ns <- asNamespace("tflspec")
  rd <- get0(".tpl_def", envir = ns, mode = "function")
  kd <- get0(".tpl_kind_of", envir = ns, mode = "function")
  y <- if (is.function(rd) && is.function(kd)) tryCatch(rd(name, dir), error = function(e) NULL)
  if (is.list(y)) {
    lab <- y[["label"]]
    h <- list(kind = kd(y), style = identical(attr(y, "style"), sub("^.*/", "", name)),
              label = if (is.character(lab) && length(lab) == 1L && !is.na(lab)) trimws(lab) else "")
  } else {
    top <- readLines(file, n = 80L, warn = FALSE, encoding = "UTF-8")
    lab <- sub("^label:\\s*", "", grep("^label:", top, value = TRUE)[1L])
    h <- list(kind = if (any(grepl("^\\s*-\\s+(km_curves|forest_hr):", top))) "figure" else "table", style = FALSE,
              label = if (is.na(lab)) "" else trimws(lab))
  }
  assign(key, h, envir = .tpl_head_cache)
  h
}
.tpl_head_cache <- new.env(parent = emptyenv())
# What a kept reading of a template is good for: every definition file of its
# folder (`templates`: a template extends others of it, and is read with
# them) and the series' own file beside it, by size and time
.tpl_files_key <- function(templates) {
  .code_hash_md5(.files_state(c(sort(list.files(templates, "[.]yml$", full.names = TRUE)),
                                file.path(dirname(templates), "series.yml"))))
}

# a name as a part of an input's id (letters, digits and _)
.tpl_id_part <- function(x) gsub("[^A-Za-z0-9_]", "_", x)

# tflspec's tfl_series_list(), NULL for a tflspec that has none
.tpl_series_lister <- function() {
  if (requireNamespace("tflspec", quietly = TRUE)) {
    .series_dir_option()
    get0("tfl_series_list", envir = asNamespace("tflspec"), inherits = FALSE)
  }
}

# A template's one line for the list: its label (the series template's);
# "" for none.  By itself it reads that template alone, not all of them
.tpl_desc_of <- function(name, series = .tpl_series_templates(only = name)) {
  lab <- series$label[match(name, series$name)]
  if (length(lab) && !is.na(lab)) lab else ""
}

# A template's parameters, named, in its order (none: a template unknown).
# A series template ("<series>/<template>") whose file tfl_arg_defs() reads:
# its params from those defs (.tpl_params_from_defs()); any other name has
# none (no templates outside the series, tflspec#1340).  A series template's are kept with the defs they
# came from (the dialog asks a template's several times, #1086): made again
# only when .arg_defs() gives other defs (its file changed, or a reset).
.tpl_params <- function(name) {
  defs <- .tpl_defs(name)
  if (!is.null(defs)) {
    key <- paste0("params:", name, "@", .tpl_study_dir() %||% "")
    hit <- get0(key, envir = .arg_defs_cache, inherits = FALSE)
    if (!is.null(hit) && identical(hit$defs, defs)) return(hit$params)
    p <- .tpl_params_from_defs(defs)
    # (a header no automatic one stands behind: written in the plain table)
    for (a in names(p)[vapply(p, .tpl_is_header, NA)]) {
      p[[a]]$no_auto <- !.tpl_gives_header(name, .tpl_study_dir())
    }
    assign(key, list(defs = defs, params = p), envir = .arg_defs_cache)
    return(p)
  }
  list()
}

# A series template's argument definitions ("<series>/<template>": a
# name with a series), NULL for a template of no series or no file yet.
# Read from the open study's copy when it has one (a study reads only its
# copies, canon 2026-11-19; a template copied under a name of its own has
# no other), else from the series folders (a template not added yet).
.tpl_defs <- function(name) {
  if (!is.character(name) || length(name) != 1L || !grepl("^[^/]+/[^/]+$", name)) return(NULL)
  dir <- .tpl_study_dir()
  d <- if (!is.null(dir) && file.exists(.tpl_copy_file(dir, name))) {
    .arg_defs(template = name, study_dir = dir)
  } else {
    .arg_defs(template = name)
  }
  if (is.data.frame(d) && nrow(d)) d
}

# The study's copied templates read ahead (#1086): each one's head
# (.tpl_series_head(): its `extends:` chain folded) and its argument
# definitions (.arg_defs()), into their caches, so that the add-report
# dialog's first opening reads no template file.  `dir`: the study folder
# (as .tpl_study_dir() is told it).  The names read, invisibly; none when
# the folder is not there or a template cannot be read.
.tpl_warm <- function(dir) {
  nm <- if (!is.null(dir)) .tpl_warm_names(dir)
  for (n in nm) .tpl_warm_one(dir, n)
  invisible(nm)
}
# (the app reads them one a tick, so that a click is answered between:
# all of them in one go held the page about 1.5 s, #1203; their names are the
# files', no definition read for them.  `dir` NULL: the installed series')
.tpl_warm_files <- function(dir) {
  if (!is.null(dir) && !dir.exists(dir)) return(character())
  s <- (if (is.null(dir)) .tpl_series_lister() else .tpl_copied_lister(dir))()
  s <- s[!duplicated(s$name), , drop = FALSE]
  f <- lapply(s$path, function(p) sort(list.files(tflspec::.series_templates_dir(p), "\\.yml$", full.names = TRUE)))
  stats::setNames(unlist(f), paste0(rep(s$name, lengths(f)), "/", sub("\\.yml$", "", basename(as.character(unlist(f))))))
}
.tpl_warm_names <- function(dir) names(.tpl_warm_files(dir))
.tpl_warm_one <- function(dir, name, file = .tpl_copy_file(dir, name)) {
  tryCatch(.tpl_series_head(name, file, dir), error = function(e) NULL)
  tryCatch(.arg_defs(template = name, study_dir = dir), error = function(e) NULL)
  # (its data rows too: the dialog and the data step read them)
  tryCatch(.tpl_data_def_rows(name, dir), error = function(e) NULL)
  invisible(name)
}

# The open study's folder, which the template cards read the study's
# copies from: set by the app (`dir`), NULL when none is open
.tpl_ctx <- new.env(parent = emptyenv())
.tpl_study_dir <- function(dir) {
  if (missing(dir)) return(.tpl_ctx$dir)
  .tpl_ctx$dir <- if (length(dir) && !is.na(dir[1L]) && dir.exists(dir[1L])) dir[1L]
  invisible(.tpl_ctx$dir)
}

# A study's copy of a template "<series>/<name>"
# (<study>/spec/series/<series>/templates/<name>.yml)
.tpl_copy_file <- function(dir, name) {
  tflspec::.series_template_file(file.path(.series_copy_root(dir), sub("/.*$", "", name)), sub("^[^/]*/", "", name))
}

# The study's copied series as tfl_series_list() gives series (name,
# path): a lister for .tpl_series_templates(), its copies only
.tpl_copied_lister <- function(dir) {
  function() {
    root <- .series_copy_root(dir)
    s <- if (dir.exists(root)) basename(list.dirs(root, recursive = FALSE)) else character()
    s <- s[file.exists(tflspec::.series_spec_file(file.path(root, s)))]
    data.frame(name = s, path = file.path(root, s), stringsAsFactors = FALSE)
  }
}

# Whether the study holds its own copy of a series template "<series>/<name>"
# (a name of no series: TRUE, it is no copy)
.tpl_is_copied <- function(dir, name) {
  if (!is.character(name) || !grepl("^[^/]+/[^/]+$", name)) return(TRUE)
  !is.null(dir) && file.exists(.tpl_copy_file(dir, name))
}

# A parameter marked "key" (tflspec's tier: a default that stays on top of
# the card); a tflspec with no such tier, or a parameter with no tier: no
.tpl_is_key <- function(x) identical(x$tier, "key")

# A required parameter (tier "required" or required = TRUE) that has no default
.tpl_required_empty <- function(x) {
  (isTRUE(x$required) || identical(x$tier, "required")) && is.null(x$default)
}

# The card's arguments of a section in two groups: `up`, kept on top -- the
# required, the report's own (`changed`: what it writes but for the defaults
# written out) and the key ones, whatever their value -- and `low`, the others,
# folded away (their order kept).  `prm`: the section's parameters, named.
.tpl_card_groups <- function(prm, args, changed = names(args)) {
  nm <- names(prm)
  on_top <- vapply(nm, function(a) isTRUE(prm[[a]]$required) || a %in% changed ||
                     .tpl_is_key(prm[[a]]), NA)
  list(up = nm[on_top], low = nm[!on_top])
}

# A report's template, as its file says it (NULL: none; a figure
# designer's `template: km_simple`, a name, is no template SPEC)
.tpl_of <- function(p, output_id) {
  o <- p$spec$outputs[[output_id]]
  if (is.null(o) || !is.list(o$template) || is.null(o$template$name)) return(NULL)
  nm <- as.character(o$template$name)
  # (a report that names its kind's styles -- [tflspec_v1/page_standard,
  # tflspec_v1/style_table] -- is its own cards over those styles,
  # not a template report: PR-3b, as tfl_template_to_spec() writes a
  # converted one)
  if (.tpl_names_style(nm, p$spec$study$dir)) return(NULL)
  list(name = nm, args = .tpl_args_of(o$template))
}

# Whether a series template name is a style definition of the study's copy
# of its series (tflspec's .tpl_is_style_name()); FALSE for a tflspec
# without it
.tpl_names_style <- function(name, study_dir) {
  f <- get0(".tpl_is_style_name", envir = asNamespace("tflspec"), mode = "function")
  is.function(f) && isTRUE(tryCatch(f(name, study_dir), error = function(e) FALSE))
}

# Whether a report (`o`, as its file says it) is a template report: it names
# a template that is not a style of its series.  Every report names one
# (PR-3b): a report written as its own code names its kind's styles
# ([tflspec_v1/page_standard, tflspec_v1/style_table]), as a
# converted one does, and is no template report.
.names_template <- function(o, study_dir) {
  t <- o$template
  if (is.null(t)) return(FALSE)
  if (!is.list(t) || is.null(t$name)) return(TRUE)
  !.tpl_names_style(as.character(unlist(t$name)), study_dir)
}

# The places a report may write its template's arguments, as tflspec reads
# them (#751 item 1).  A series template (`<series>/<name>`, tflspec's
# tfl_template_resolve() -> .tr_given()): the flat `args:`, the step
# sections `data:`, `analysis:`, `content:`, `page:` (a map, not one of the
# template's own parameters), and any other key directly under `template:`
# -- all read as one map in the file's order, a later one winning.  The
# direct form is the canon's (plan 23, P2) and the one tflplanner writes
# (.tpl_write_args()); `args:` and the step sections are the old forms,
# read while files still have them (until tflspec's PR-3b).  A built-in
# template (tflspec's .tpl_spec_args()): `args:` and the two parts
# `analysis:` and `content:` (a name in two places stops there; here the first
# is kept).
.tpl_arg_steps <- c("data", "analysis", "content", "page")
.tpl_builtin_parts <- c("analysis", "content")
.tpl_is_series <- function(name) grepl("/", as.character(name)[1L], fixed = TRUE)
.tpl_secs_for <- function(name) if (.tpl_is_series(name)) .tpl_arg_steps else .tpl_builtin_parts
.tpl_is_map <- function(v) is.list(v) && !is.null(names(v))

# The names of a template's own parameters (none for one not found)
.tpl_own_names <- function(name) tryCatch(names(.tpl_params(name)), error = function(e) character())

# A report's template arguments as one map (`t`: its `template:`)
.tpl_args_of <- function(t) {
  name <- as.character(t$name)[1L]
  if (!.tpl_is_series(name)) {
    args <- as.list(t$args %||% list())
    for (k in .tpl_builtin_parts) {
      v <- t[[k]]
      if (!.tpl_is_map(v)) next
      for (a in setdiff(names(v), names(args))) args[a] <- list(v[[a]])
    }
    return(args)
  }
  out <- list()
  for (k in setdiff(names(t), "name")) {
    v <- t[[k]]
    # (no parameter can be named `args`; for a step's name the template's
    # definitions say, read only when a map stands under it)
    if (.tpl_is_map(v) && (k == "args" || (k %in% .tpl_arg_steps && !k %in% .tpl_own_names(name)))) {
      for (a in names(v)) out[a] <- list(v[[a]])
    } else {
      out[k] <- list(v)
    }
  }
  out
}

# The step sections a report's `template:` has (maps, not one of the
# template's own parameters), in the file's order: a series template's old
# form, a built-in template's parts
.tpl_step_secs <- function(t) {
  name <- as.character(t$name)[1L]
  ks <- intersect(names(t), .tpl_secs_for(name))
  ks <- ks[vapply(ks, function(k) .tpl_is_map(t[[k]]), NA)]
  if (length(ks)) setdiff(ks, .tpl_own_names(name)) else ks
}

# A report's `template:` with its arguments written.  A series template
# (`<series>/<name>`): every value directly under `template:`, after
# `name` -- the canon's form (plan 23, P2) -- in the order the values had
# in the file (.tpl_args_of(), whichever form it read), a new one after
# them; the old `args:` and step sections go (their values moved up).  A
# key named like a section that is one of the template's own parameters
# is a value, written as one.  A built-in template: its arguments as
# tflspec's tfl_output holds them, one list `args` (.tpl_spec_in()), which
# tfl_write_output() writes directly under `template:`, beside `name:`;
# an old part (`analysis:` / `content:`) is read into it and goes --
# tflspec#1083 reads no part, nor `args:`, in a file.
.tpl_write_args <- function(t, args) {
  # (the file's order kept, a new value after it)
  keep_order <- function(x, was) x[c(intersect(was, names(x)), setdiff(names(x), was))]
  if (.tpl_is_series(t$name)) {
    return(c(list(name = t$name), keep_order(as.list(args), names(.tpl_args_of(t)))))
  }
  for (k in .tpl_step_secs(t)) t[[k]] <- NULL
  t$args <- if (length(args) || !is.null(t$args)) args
  t
}

# The study's datasets, by dataset (upper case), read once a study folder:
# through spec/data.yml's paths and readers (`planner`'s datasets, as the
# programs read them -- an .xpt too, #518), else the .rds files under data/.
# Read again when data.yml's rows or the files change (a path pointed at the
# .xpt given, a file replaced); none read is not kept.
.tpl_cols_cache <- new.env()
.tpl_data_cols <- function(root, planner = NULL) {
  if (is.null(root)) return(list())
  dt <- if (!is.null(planner)) planner$ard$datasets
  ds <- if (!is.null(dt)) toupper(stats::na.omit(dt$dataset))
  files <- if (length(ds)) {
    p <- as.character(dt$path %||% rep(NA_character_, nrow(dt)))
    ifelse(grepl("^(/|~|[A-Za-z]:)", p), p, file.path(root, p))
  } else {
    list.files(file.path(root, "data"), "\\.(rds|RDS)$", recursive = TRUE, full.names = TRUE)
  }
  rows <- if (length(ds)) do.call(paste, c(lapply(dt, as.character), sep = ","))
  key <- paste(c(normalizePath(root, "/", mustWork = FALSE), sort(rows), files,
                 format(as.numeric(file.mtime(files)), digits = 15)), collapse = "|")
  if (!is.null(.tpl_cols_cache[[key]])) return(.tpl_cols_cache[[key]])
  out <- if (length(ds)) {
    .study_data(list(planner = planner, path = root), ds)
  } else {
    o <- list()
    for (f in files) {
      d <- tryCatch(readRDS(f), error = function(e) NULL)
      if (is.data.frame(d)) o[[toupper(sub("\\.[^.]*$", "", basename(f)))]] <- d
    }
    o
  }
  if (length(out)) .tpl_cols_cache[[key]] <- out
  out
}

# The columns a parameter chooses from: the dataset's `dataset`, else
# every dataset's
.tpl_columns <- function(data, dataset = NULL) {
  .tpl_dataset_columns(data, dataset) %||% unique(unlist(lapply(data, names)))
}

# A dataset's columns, by its name or a template's data id (adsl_sub: its
# dataset, ADSL -- as a table's vars(<id>) reads it); NULL when the study
# has no such dataset
.tpl_dataset_columns <- function(data, dataset) {
  d <- .tpl_dataset_named(data, dataset)
  if (!is.null(d)) names(data[[d]])
}

# ... the study's dataset it is, by name; NULL for none
.tpl_dataset_named <- function(data, dataset) {
  ds <- toupper(as.character(dataset %||% "")[1L])
  if (is.na(ds) || !nzchar(ds)) return(NULL)
  for (d in unique(c(ds, sub("_.*$", "", ds)))) {
    if (!is.null(data[[d]])) return(d)
  }
  NULL
}

.tpl_is_varlike <- function(x) {
  is.character(x) && length(x) > 0L && is.null(names(x)) &&
    all(grepl("^[A-Z][A-Z0-9_]*$", x))
}

# The input a parameter gets: var (one column), vars
# (columns, in order), levels (a variable's values), flag, number, text,
# chips (several texts), choice (one of the parameter's choices), choices
# (several of them), pick / picks (from a def's source words), list (a small table of lines, "a | b"), columns (a
# listing's: R/tpl_columns_ui.R).  By the type
# its definition declares; guessed from the default and the
# doc only when it declares none.
.tpl_type <- function(prm, columns = character()) {
  several <- isTRUE(prm$multiple)
  ty <- prm$type
  if (identical(ty, "table") && !is.null(.tpl_table_spec(prm))) return("table")
  if (.tpl_is_columns(prm)) return("columns")
  if (length(ty) == 1L && nzchar(ty)) {
    return(switch(ty,
      vars = if (several) "vars" else "var",
      levels = "levels",
      flag = "flag",
      number = "number",
      r = "r",
      text = if (several) "chips" else "text",
      choice = if (several) "choices" else "choice",
      pick = if (several) "picks" else "pick",
      list = "list",
      lines = "lines",
      "text"))
  }
  d <- prm$default
  doc <- prm$doc %||% ""
  if (is.logical(d) && length(d) == 1L) return("flag")
  if (is.numeric(d) && length(d) == 1L && is.null(names(d))) return("number")
  if (.tpl_is_varlike(d) && (!length(columns) || all(d %in% columns))) {
    return(if (length(d) > 1L || several) "vars" else "var")
  }
  if (is.null(d)) {
    if (grepl("variable|flag", doc, ignore.case = TRUE)) return("var")
    return("text")
  }
  if (is.character(d) && is.null(names(d))) {
    return(if (length(d) == 1L) "text" else "chips")
  }
  "list"
}

# An R parameter's value as the text its field shows (a tfl_r's text, a
# string as it is, a logical or number as R writes it); "" for none
.tpl_r_text <- function(x) {
  if (is.null(x) || !length(x)) return("")
  if (inherits(x, "tfl_r") || is.character(x)) return(paste(as.character(unclass(x)), collapse = "\n"))
  if (.is_where_map(x) || (is.list(x) && is.null(names(x)) && any(vapply(x, .is_where_map, NA)))) return(.where_value_r(x))
  paste(deparse(x, width.cutoff = 500L), collapse = " ")
}

# The R field of a template card (the one the builder's R conditions use:
# monospace, the dataset's columns offered as it is typed); `id` its input id
.tpl_r_field <- function(id, label, value, cols = character(), placeholder = NULL) {
  dl <- paste0(id, "__dl")
  w <- shiny::textInput(id, label, value = .tpl_r_text(value), width = "100%", updateOn = "blur",
                        placeholder = placeholder)
  w <- htmltools::tagQuery(w)$find("input")$addClass("rp-mono rp-condition")$
    addAttrs(spellcheck = "false", list = if (length(cols)) dl)$allTags()
  shiny::tagList(w, if (length(cols)) shiny::tags$datalist(
    id = dl, lapply(unique(as.character(cols)), function(x) shiny::tags$option(value = x))))
}

# The variable whose values a levels parameter chooses from: its `of` -- a
# parameter's name (that parameter's value, or its default), else a
# variable's name itself
.tpl_levels_of <- function(prm, params, args) {
  of <- as.character(prm$of %||% "")[1L]
  if (is.na(of) || !nzchar(of)) return(NA_character_)
  if (of %in% names(params)) {
    v <- args[[of]] %||% params[[of]]$default
    v <- as.character(v %||% character())
    return(if (length(v)) v[1L] else NA_character_)
  }
  of
}

# The values of a variable in the study's data: the dataset's the report
# reads first, else the first dataset that has it
.tpl_levels <- function(data, variable, dataset = NULL) {
  if (is.na(variable) || !nzchar(variable)) return(character())
  ds <- toupper(as.character(dataset %||% "")[1L])
  sets <- c(if (!is.na(ds) && nzchar(ds)) ds, names(data))
  for (s in unique(sets)) {
    d <- data[[s]]
    if (is.data.frame(d) && variable %in% names(d)) {
      x <- d[[variable]]
      lv <- if (is.factor(x)) levels(x) else sort(unique(as.character(x[!is.na(x)])))
      return(lv[nzchar(lv)])
    }
  }
  character()
}

# A list parameter as lines of a small table, "a | b" a line: a named
# vector or list of one value each (fields name, text -- "AGE | Age
# (years)"), or records (a parameter of several records, its fields) a line
# each, a field's several values comma separated.  NULL: a value the lines
# cannot hold (edited in R).
.tpl_list_fields <- function(prm) {
  f <- as.character(prm$fields %||% character())
  if (length(f)) f else c("name", "text")
}
.tpl_list_records <- function(prm) isTRUE(prm$multiple) && length(prm$fields) > 0L

.tpl_list_text <- function(x, prm) {
  if (is.null(x) || !length(x) || .is_unset(x)) return("")
  cell <- function(v) {
    if (is.null(v)) return("")
    if (!is.atomic(v) || !is.null(names(v))) return(NULL)
    v <- as.character(v)
    if (any(grepl("[|\n]", v))) return(NULL)
    paste(v, collapse = ", ")
  }
  if (.tpl_list_records(prm)) {
    if (!is.list(x)) return(NULL)
    f <- .tpl_list_fields(prm)
    lines <- character()
    for (r in x) {
      if (!is.list(r) || !all(names(r) %in% f)) return(NULL)
      cs <- lapply(f, function(k) cell(r[[k]]))
      if (any(vapply(cs, is.null, NA))) return(NULL)
      lines <- c(lines, sub("( \\| )+$", "", paste(unlist(cs), collapse = " | ")))
    }
    return(paste(lines, collapse = "\n"))
  }
  if (is.null(names(x)) || any(!nzchar(names(x)))) return(NULL)
  vs <- lapply(x, cell)
  if (any(vapply(vs, is.null, NA)) || any(grepl("[|\n]", names(x)))) return(NULL)
  paste(paste(names(x), unlist(vs), sep = " | "), collapse = "\n")
}

# ... and the lines read back (NULL: none).  A cell of a number reads as a
# number, TRUE / FALSE as a flag; a records' field of several values
# (comma separated) as a vector.
.tpl_list_parse <- function(text, prm) {
  lines <- strsplit(paste(as.character(text %||% ""), collapse = "\n"), "\r?\n")[[1L]]
  lines <- trimws(lines)
  lines <- lines[nzchar(lines)]
  if (!length(lines)) return(NULL)
  cells <- lapply(lines, function(l) trimws(strsplit(l, "|", fixed = TRUE)[[1L]]))
  val <- function(v, several = FALSE) {
    if (!nzchar(v)) return(NULL)
    if (v %in% c("TRUE", "FALSE")) return(v == "TRUE")
    # (a whole number as one: a column's width 15, not 15.0)
    if (grepl("^-?[0-9]+$", v)) return(as.integer(v))
    if (grepl("^-?[0-9]+(\\.[0-9]+)?$", v)) return(as.numeric(v))
    if (several && grepl(",", v, fixed = TRUE)) return(trimws(strsplit(v, ",", fixed = TRUE)[[1L]]))
    v
  }
  if (.tpl_list_records(prm)) {
    f <- .tpl_list_fields(prm)
    recs <- lapply(cells, function(cs) {
      r <- list()
      for (i in seq_along(f)) {
        if (i > length(cs)) break
        v <- val(cs[[i]], several = TRUE)
        if (!is.null(v)) r[[f[[i]]]] <- v
      }
      r
    })
    # (a line of empty cells is no record)
    recs <- recs[lengths(recs) > 0L]
    return(if (length(recs)) recs)
  }
  keys <- vapply(cells, function(cs) cs[[1L]], "")
  vals <- vapply(cells, function(cs) if (length(cs) > 1L) paste(cs[-1L], collapse = " | ") else "", "")
  # (a name with no value is not an entry: an empty cell is "not given",
  # never "" -- the rule of an empty field)
  keep <- nzchar(keys) & nzchar(vals)
  if (!any(keep)) return(NULL)
  # (a map whose value is several, fields `values`: a line's comma-separated
  # values as a vector -- RACE | ASIAN, WHITE)
  if (identical(.tpl_list_fields(prm)[2L], "values")) {
    return(stats::setNames(lapply(vals[keep], function(v) trimws(strsplit(v, ",", fixed = TRUE)[[1L]])), keys[keep]))
  }
  # (a rule a side, fields `edge`, `line`: TRUE / FALSE as a flag, a width as a number)
  if (identical(.tpl_list_fields(prm)[2L], "line")) {
    return(stats::setNames(lapply(vals[keep], val), keys[keep]))
  }
  stats::setNames(vals[keep], keys[keep])
}

# A sequence of plain values (a "lines" field, .tpl_param_type(): list<string>,
# list<number>, list<integer>) as the text of its box, a value a line; "" for
# none.  Only the values are shown: a map written where a sequence belongs
# (a map of "" the add-report dialog once wrote) shows its non-empty values,
# so its echo reads back as the sequence they make (none: not given).  An
# entry of several lines is shown as its lines (a field of this kind holds
# none: a heading's lines are its entries).
.tpl_lines_text <- function(x) {
  if (is.null(x) || !length(x) || .is_unset(x)) return("")
  v <- as.character(unlist(x, use.names = FALSE))
  paste(v[!is.na(v) & nzchar(trimws(v))], collapse = "\n")
}

# ... and the box read back: a value a line (blank lines dropped; NULL for
# none).  Lines that all start "- " are YAML (.tpl_yaml_read()).  A number
# type's lines are numbers when every one is (.tpl_whole()), else they stay
# as typed; a string's keep their leading spaces (an indented heading line).
.tpl_lines_parse <- function(text, prm = NULL) {
  txt <- paste(as.character(text %||% ""), collapse = "\n")
  lines <- sub("[ \t\r]+$", "", strsplit(txt, "\n", fixed = TRUE)[[1L]])
  lines <- lines[nzchar(trimws(lines))]
  if (!length(lines)) return(NULL)
  if (all(grepl("^\\s*- ", lines))) {
    v <- .tpl_yaml_read(paste(lines, collapse = "\n"))
    if (is.list(v) && is.null(names(v)) &&
          all(vapply(v, function(e) is.atomic(e) && length(e) == 1L, NA))) v <- unlist(v)
    return(v)
  }
  ty <- as.character(prm$def$type %||% "")[1L]
  if (grepl("^list<(number|integer)>$", ty)) {
    n <- suppressWarnings(as.numeric(trimws(lines)))
    if (!anyNA(n)) return(.tpl_whole(n, prm))
  }
  lines
}

# A value as one line to read (a default; a list's value): a plain string as
# itself, anything else in YAML flow form (`[a, b]`, `{k: v}`, `!r code` for
# raw R) -- what .tpl_text_parse() reads back
.tpl_show <- function(x) {
  if (is.null(x)) return("NULL")
  if (.is_unset(x)) return(.none_word)
  if (is.character(x) && length(x) == 1L && is.null(names(x)) && !inherits(x, "tfl_r")) return(x)
  .tpl_yaml_flow(x)
}

# The YAML handlers the card reads text with (`!r` is raw R: a tfl_r)
# (a sequence holding an `!r` or a map stays a list, as in tflspec's reader, so a
# guard's R keeps its class; one of plain scalars of one kind is a vector)
.tpl_yaml_handlers <- function() {
  seq <- function(x) {
    if (!length(x)) return(list())
    if (any(vapply(x, function(e) inherits(e, "tfl_r") || is.list(e), NA))) return(x)
    if (all(vapply(x, function(e) is.atomic(e) && length(e) == 1L, NA)) &&
          length(unique(vapply(x, function(e) class(e)[1L], ""))) == 1L) return(unlist(x))
    x
  }
  list(r = function(x) tflspec::tfl_r(as.character(x)), seq = seq)
}

# A value in YAML flow form (one line).  A string is quoted only when its
# plain form would not read back as itself.
.tpl_yaml_flow <- function(x) {
  back <- function(txt) tryCatch(yaml::yaml.load(paste0("[", txt, "]"), handlers = .tpl_yaml_handlers())[[1L]],
                                 error = function(e) structure(list(), failed = TRUE))
  quote_it <- function(s) {
    s <- gsub("\\", "\\\\", s, fixed = TRUE)
    s <- gsub("\"", "\\\"", s, fixed = TRUE)
    s <- gsub("\n", "\n", s, fixed = TRUE)
    s <- gsub("\t", "\t", s, fixed = TRUE)
    paste0("\"", s, "\"")
  }
  str <- function(s) {
    if (is.na(s)) return("null")
    if (!nzchar(s)) return("\"\"")
    if (identical(back(s), s)) s else quote_it(s)
  }
  scalar <- function(v) {
    if (inherits(v, "tfl_r")) {
      s <- as.character(unclass(v))[1L]
      plain <- paste0("!r ", s)
      if (identical(back(plain), v)) plain else paste0("!r ", quote_it(s))
    } else if (is.null(v)) "null"
    else if (is.logical(v)) if (is.na(v)) "null" else if (v) "true" else "false"
    else if (is.numeric(v)) {
      if (is.na(v)) ".nan" else if (is.infinite(v)) (if (v > 0) ".inf" else "-.inf") else
        format(v, scientific = FALSE, drop0trailing = TRUE, trim = TRUE, digits = 15)
    } else str(as.character(v))
  }
  key <- function(k) if (nzchar(k)) str(k) else "\"\""
  go <- function(v) {
    if (inherits(v, "tfl_r") || is.null(v)) return(scalar(v))
    if (is.list(v)) {
      nm <- names(v)
      items <- vapply(v, go, "")
      if (!is.null(nm) && all(nzchar(nm))) {
        return(paste0("{", paste(paste0(vapply(nm, key, ""), ": ", items), collapse = ", "), "}"))
      }
      return(paste0("[", paste(items, collapse = ", "), "]"))
    }
    if (length(v) == 1L && is.null(names(v))) return(scalar(v))
    nm <- names(v)
    items <- vapply(seq_along(v), function(i) scalar(v[[i]]), "")
    if (!is.null(nm) && all(nzchar(nm))) {
      return(paste0("{", paste(paste0(vapply(nm, key, ""), ": ", items), collapse = ", "), "}"))
    }
    paste0("[", paste(items, collapse = ", "), "]")
  }
  go(x)
}

# A list value in YAML block form (several lines), for a list the rows box
# cannot show: a map's key on a line, its value after it, or indented below;
# a sequence's entry a `- ` line.  A leaf is written as .tpl_yaml_flow() does
# (`!r code` for raw R; numbers as typed digits), so .tpl_yaml_read() reads it back.
.tpl_yaml_block <- function(x) {
  leaf <- function(v) inherits(v, "tfl_r") || is.null(v) || (!is.list(v) && length(v) <= 1L) ||
    (is.list(v) && !length(v))
  # (raw R plain, as a person writes it in a block, when that reads back as itself)
  one <- function(e) {
    if (inherits(e, "tfl_r")) {
      s <- as.character(unclass(e))[1L]
      plain <- paste0("!r ", s)
      ok <- !grepl("[\r\n]", s) && identical(tryCatch(yaml::yaml.load(paste0("- ", plain), handlers = .tpl_yaml_handlers())[[1L]],
                                                       error = function(err) NULL), e)
      if (ok) return(plain)
    }
    .tpl_yaml_flow(e)
  }
  go <- function(v, pad) {
    if (is.list(v) || (is.atomic(v) && length(v) > 1L && is.null(names(v)))) {
      items <- as.list(v)
      nm <- names(items)
      if (!is.null(nm) && all(nzchar(nm))) {
        return(unlist(lapply(seq_along(items), function(i) {
          k <- .tpl_yaml_flow(nm[[i]])
          if (leaf(items[[i]]) || !is.null(names(items[[i]])) && is.atomic(items[[i]])) {
            paste0(pad, k, ": ", one(items[[i]]))
          } else c(paste0(pad, k, ":"), go(items[[i]], paste0(pad, "  ")))
        }), use.names = FALSE))
      }
      return(unlist(lapply(items, function(e) paste0(pad, "- ", one(e))), use.names = FALSE))
    }
    paste0(pad, one(v))
  }
  if (is.null(x) || (is.list(x) && !length(x))) return("")
  paste(go(x, ""), collapse = "\n")
}

# ... and the YAML text of a list read back (NULL: empty).  An error (not YAML,
# or not a map / sequence) is raised for the caller to say.
.tpl_yaml_read <- function(text) {
  text <- paste(as.character(text %||% ""), collapse = "\n")
  if (!nzchar(trimws(text))) return(NULL)
  r <- yaml::yaml.load(text, handlers = .tpl_yaml_handlers())
  if (is.null(r) || (is.list(r) && !length(r))) return(NULL)
  # a sequence of one entry (`- label`, `[label]`) is read as one value by
  # yaml: it is a list as typed, not a scalar
  lines <- trimws(strsplit(text, "\n", fixed = TRUE)[[1L]])
  first <- lines[nzchar(lines) & !startsWith(lines, "#")][1L]
  if (grepl("^(-( |$)|[[])", first)) return(r)
  if (!is.list(r) && is.null(names(r)) && length(r) == 1L) {
    stop("a map (`name: value` lines) or a list (`- value` lines) is expected", call. = FALSE)
  }
  r
}

# Text in the card's box read as a value.  One starting with `[` or `!r ` is
# YAML (`!r` raw R, as .tpl_show() writes it): an error (not YAML) is raised
# for the caller to say.  One starting with `{` is a map only when it parses
# to a named list with no empty value; otherwise (`{n} ({p:.1f%})`, `{n}`: a
# format) it is the string as typed, with no error.  Any other text is a string.
.tpl_text_parse <- function(v) {
  if (!is.character(v) || length(v) != 1L) return(v)
  if (grepl("^([[]|!r )", v)) return(yaml::yaml.load(v, handlers = .tpl_yaml_handlers()))
  if (!startsWith(v, "{")) return(v)
  r <- tryCatch(yaml::yaml.load(v, handlers = .tpl_yaml_handlers()), error = function(e) NULL)
  if (is.list(r) && length(r) && !is.null(names(r)) && all(nzchar(names(r))) &&
        !any(vapply(r, is.null, NA))) r else v
}

# A number as typed: a whole one an integer where the argument is a count
# -- its default an integer, or its name says so (max_rows, n_*, *_digits)
# -- so the SPEC YAML says 25, not 25.0
.tpl_whole <- function(v, prm) {
  count <- is.integer(prm$default) || grepl("(^n_|_n$|rows$|lines$|digits$)", prm$name %||% "")
  if (count && all(is.finite(v)) && all(v == round(v)) && all(abs(v) < .Machine$integer.max)) as.integer(v) else v
}

# An edit of a list shown as YAML text: `same` (the text it was drawn with, no
# edit), `bad` (not YAML, or not a map / list: the value stays; `msg` says why)
# or `edit` (`value`, the list read back).  `shown`: the value drawn.
.tpl_yaml_edit <- function(text, shown) {
  if (identical(trimws(paste(as.character(text), collapse = "\n")), trimws(.tpl_yaml_block(shown)))) {
    return(list(kind = "same"))
  }
  r <- tryCatch(list(value = .tpl_yaml_read(text)), error = function(e) conditionMessage(e))
  if (is.character(r)) return(list(kind = "bad", msg = r))
  list(kind = "edit", value = r$value)
}

# What an input gives, as the argument's value (NULL: none -- the default)
.tpl_value <- function(v, type, prm = NULL, keep_blanks = FALSE) {
  if (is.null(v)) return(NULL)
  # ("(none)" on an argument that may be left out, .tpl_none_ok(): `!unset`; among other
  # items of a many-valued field it is just not one of them)
  # (in any language: "(none)", "\uff08\u306a\u3057\uff09")
  nn <- is.character(v) && .tpl_none_ok(prm) && any(trimws(v) %in% .none_texts())
  if (nn) {
    if (length(v) == 1L) return(tflspec::tfl_unset())
    v <- v[!trimws(v) %in% .none_texts()]
  }
  switch(type,
    flag = isTRUE(v),
    number = {
      v <- suppressWarnings(as.numeric(v))
      if (!length(v) || is.na(v)) NULL else .tpl_whole(v, prm)
    },
    vars = , chips = , choices = , picks = , levels = {
      v <- as.character(v)
      v <- v[nzchar(trimws(v))]
      if (!length(v)) NULL else if (identical(type, "levels") && !isTRUE(prm$multiple)) v[1L] else v
    },
    list = , columns = .tpl_list_parse(v, prm),
    lines = .tpl_lines_parse(v, prm),
    table = if (.tbl_is_state(v)) .tbl_read(v),
    # (R as typed, never YAML: TRUE stays the text TRUE, `x: y` stays that text)
    r = {
      v <- trimws(paste(as.character(v), collapse = "\n"))
      if (nzchar(v)) tflspec::tfl_r(v)
    },
    {
      raw <- paste(as.character(v), collapse = "\n")
      v <- trimws(raw)
      # (YAML flow or `!r`: what .tpl_show() writes; a text that does not parse is kept as typed --
      # the card checks it first with .tpl_text_parse())
      if (!nzchar(v)) return(NULL)
      out <- tryCatch(.tpl_text_parse(v), error = function(e) v)
      # (a text whose blank at an edge matters -- the argument's default has one:
      # cont_label " (Cont.)" -- comes back as typed, a plain text only)
      if (keep_blanks && identical(out, v)) raw else out
    })
}

# A text with a blank at an edge (a default such as " (Cont.)", whose blank is
# what sets the text off the heading it follows): such a text is kept as typed
.tpl_edge_blank <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && is.null(names(x)) &&
    !inherits(x, "tfl_r") && nzchar(trimws(x)) && !identical(x, trimws(x))
}

# What a field drawn with `shown` (tpl_widget()) sends before anyone touches
# it, read back as .tpl_value() reads it: the value an untouched field
# gives -- not always `shown` itself (a FALSE text says "false", a list's
# vectors come back as its lines say them, NULL a flag is FALSE)
.tpl_untouched <- function(shown, type, prm = NULL) {
  raw <- tryCatch(switch(type,
    flag = isTRUE(shown),
    number = .num_or_null(shown),
    text = if (is.null(shown)) "" else .tpl_show(shown),
    r = .tpl_r_text(shown),
    # (a list the rows cannot show is drawn as its YAML box)
    list = .tpl_list_text(shown, prm) %||% .tpl_yaml_block(shown),
    columns = .tpl_list_text(shown, prm),
    lines = .tpl_lines_text(shown),
    table = .tpl_table_state(shown, prm),
    vars = , chips = , choices = , picks = as.character(shown %||% character()),
    levels = if (isTRUE(prm$multiple)) as.character(shown %||% character()) else
      as.character(shown %||% "")[1L],
    as.character(shown %||% "")[1L]), error = function(e) NULL)
  if (is.null(raw)) return(NULL)
  tryCatch(.tpl_field_arg(raw, type, prm, shown, echo = FALSE), error = function(e) NULL)
}

# A template argument's field read back the way tpl_widget() drew it -- the
# add-report dialog and the card both read through here: a list the
# "name | text" rows cannot show is its YAML box (.tpl_yaml_read()), any other
# field its own reader (.tpl_value()).  The rule of an empty field:
#   NULL          "not given" (the argument left out, the template's
#                 default): an empty or blank field, a list whose entries
#                 are all empty, and (`echo`) a field that says what it sent
#                 untouched when drawn with `shown` (.tpl_untouched());
#   tfl_unset()   "(none)";
#   the value     else, a list's empty entries ("", NA, none) dropped.
# `shown`: the value the field was drawn with.  An error: a YAML box that
# does not read (the caller says so).  No Shiny.
.tpl_field_arg <- function(raw, type, prm = NULL, shown = NULL, echo = TRUE) {
  if (is.null(raw)) return(NULL)
  if (identical(type, "list") && is.null(.tpl_list_text(shown, prm))) {
    txt <- paste(as.character(raw), collapse = "\n")
    if (.tpl_none_ok(prm) && trimws(txt) %in% .none_texts()) return(tflspec::tfl_unset())
    v <- .tpl_yaml_read(txt)
  } else {
    v <- .tpl_value(raw, type, prm, keep_blanks = identical(type, "text") &&
                      (.tpl_edge_blank(prm$default) || .tpl_edge_blank(shown)))
  }
  if (.is_unset(v)) return(v)
  if (identical(type, "table")) v <- .tbl_keep_entries(v, shown)
  if (type %in% c("list", "lines", "columns")) v <- .tpl_drop_empty(v)
  if (is.null(v)) return(NULL)
  # (a condition keeps the form it was written in: a map stays a map while the
  # R fits one, R/where_map.R)
  if (identical(type, "r") && identical(prm$def$input, "condition")) v <- .where_keep_form(v, shown)
  if (echo && !is.null(shown) && identical(v, .tpl_untouched(shown, type, prm))) return(NULL)
  v
}

# A list value's empty entries dropped (none, NA, "" or a blank text, an
# empty vector or list); NULL when none is left.  R code and other tagged
# values are kept as they are.
.tpl_drop_empty <- function(v) {
  if (is.null(v) || is.object(v) || !(is.list(v) || is.atomic(v))) return(v)
  empty <- vapply(as.list(v), function(e) {
    is.null(e) || (!is.object(e) && (is.atomic(e) || is.list(e)) &&
                     (!length(e) || (is.atomic(e) && length(e) == 1L &&
                                       (is.na(e) || !nzchar(trimws(as.character(e)))))))
  }, NA)
  v <- v[!empty]
  if (length(v)) v
}

# The value the dialog's field of an argument starts with: the study's, else
# the template's default (a `!series` one from `series`, the series' values;
# a table shows those itself, light), else (`sample`: reports are written in
# full) its sample value, which the user edits or takes away
.tpl_dialog_start <- function(x, study = NULL, sample = FALSE, series = NULL) {
  .tpl_study_value(study, x) %||% x$default %||%
    (if (!identical(.tpl_type(x), "table")) .tpl_series_value(study, NULL, x, series)) %||%
    if (isTRUE(sample) && length(x$sample)) x$sample
}

# The arguments the add-report dialog writes for template `prm_all`
# (.tpl_params()), from what its fields send: `raws` by argument name (a
# pick's "Add all suggested" already expanded; the argument of role
# population is one of them, a field as any other, its value the report's
# set too -- the one setter, .write_report_population()), `nones` by name a
# switch's <id>__none input, `study` the study SPEC (its values prefill the
# fields).  An optional argument is written only when its field says other
# than what it sent untouched (.tpl_field_arg()); a required one empty
# gives no args and attribute "missing" (its name).  No Shiny.
# `series`: the series' values, which a `!series` default's field starts with.
# (`sample`: the fields of arguments with no value started with the template's
# sample values, .tpl_dialog_start(): an argument so started is written as its
# field says, unchanged too)
.tpl_dialog_args <- function(prm_all, raws, study = NULL, nones = list(), sample = FALSE,
                             series = NULL) {
  args <- list()
  for (x in .tpl_shown(prm_all)) {
    raw <- raws[[x$name]]
    type <- .tpl_type(x)
    start <- .tpl_dialog_start(x, study, series = series)
    smp <- if (is.null(start)) .tpl_dialog_start(x, study, sample)
    if (!is.null(smp)) {
      v <- tryCatch(.tpl_field_arg(raw, type, x, smp, echo = FALSE), error = function(e) NULL)
      if (is.null(v) && isTRUE(x$required)) return(structure(list(), missing = x$name))
      if (!is.null(v)) args[[x$name]] <- v
      next
    }
    if (!isTRUE(x$required)) {
      # (an optional one: written only when changed from what its field
      # sent untouched -- not compared with the start value itself: a
      # FALSE shown as "false", a list's vectors as its lines, are no edit)
      if (is.null(raw)) next
      # (a switch the "(none)" button turned off: its own input, <id>__none)
      none_in <- nones[[x$name]]
      if (identical(type, "flag") && isTRUE(none_in)) raw <- .none_word
      # (a YAML box that does not read: not written)
      v <- tryCatch(.tpl_field_arg(raw, type, x, start), error = function(e) NULL)
      if (.tpl_flag_off_drawn(type, v, start, none_in)) next
      # (an unset only equals an unset; other values: as the field sent them untouched)
      same <- .same_unset(v, start)
      if (is.null(v) || isTRUE(same)) next
      if (is.na(same) && (identical(v, .tpl_untouched(start, type, x)) ||
                            .tpl_same_value(v, start, type, x))) next
      args[[x$name]] <- v
      next
    }
    v <- tryCatch(.tpl_field_arg(raw, type, x, start, echo = FALSE), error = function(e) NULL)
    if (is.null(v)) return(structure(list(), missing = x$name))
    # (the study's own value, as prefilled: left to the study)
    sv <- .tpl_study_value(study, x)
    if (!is.null(sv) && .tpl_same_value(v, sv, type, x)) next
    args[[x$name]] <- v
  }
  args
}

# A table parameter (a def's input "table": a map<K,V> or a rows<...>,
# R/arg_defs_table.R): its table's columns (NULL: its type is no table, or
# it has no columns to show); `ctx` what the card knows (.tpl_table_ctx())
.tpl_table_spec <- function(prm, ctx = NULL, value = NULL, lang = "en") {
  d <- prm$def
  if (!is.list(d) || is.null(d$type)) return(NULL)
  .tbl_spec(d$type, def = d, ctx = ctx, value = value, lang = lang)
}

# The state an untouched table field holds (NULL: no table)
.tpl_table_state <- function(shown, prm) {
  spec <- .tpl_table_spec(prm, value = shown)
  if (!is.null(spec)) .tbl_state(spec, shown)
}

# A table's value as one text to compare (a data frame and its records, read
# back from the field, say the same): each row its non-blank cells by name,
# the rows in order
.tpl_table_key <- function(x, prm) {
  spec <- .tpl_table_spec(prm, value = x)
  if (is.null(spec)) return("")
  rows <- lapply(.tbl_rows(spec, x), function(r) {
    names(r) <- spec$cols
    r <- r[nzchar(r)]
    if (identical(spec$shape, "rows")) r[order(names(r))] else r
  })
  rows <- Filter(length, rows)
  as.character(jsonlite::toJSON(lapply(rows, as.list), auto_unbox = TRUE))
}

# What a template card knows for a table's choices (the ctx of
# .choice_values()): the columns of a data row (vars(<id>): the dataset its
# `from` reads, .tpl_data_rows(); else a dataset of that name, else the one
# its id begins with -- adsl_sub: ADSL; else the report's dataset), a
# variable's values, the card's arguments and the template's params.
# `rows`: the template's data rows and the report's own (.tpl_data_rows());
# their names are the report's data (objects(data)), a renamed one still found
# by the id its template gives it; NULL: the report's dataset
.tpl_table_ctx <- function(data, dataset = NULL, args = list(), params = list(),
                           populations = NULL, rows = NULL) {
  ds <- function(x) {
    x <- toupper(as.character(unlist(x)))
    unique(x[!is.na(x) & nzchar(x)])
  }
  has_rows <- is.data.frame(rows) && nrow(rows) > 0L
  row_of <- function(w) {
    if (!has_rows || is.na(w)) return(NA_integer_)
    match(w, rows$name %||% rows$id, nomatch = match(w, rows$id))
  }
  list(
    # (the source words of a pick: the study's data, the report's objects --
    # its data: the ids of its data rows (tflspec's arg defs: a data row's
    # id), else the report's dataset -- and the study's analysis sets)
    study_data = ds(names(data)),
    objects = list(data = if (has_rows) unique(rows$name %||% rows$id) else ds(dataset)),
    populations = populations,
    # (vars(adsl_sub): the data row's dataset's columns -- not every
    # dataset's: its `from`, else the dataset its id names or begins with,
    # else the report's dataset)
    vars = function(what = NULL) {
      w <- as.character(what %||% "")[1L]
      k <- row_of(w)
      from <- if (!is.na(k)) rows$from[[k]]
      .tpl_dataset_columns(data, from) %||% .tpl_dataset_columns(data, w) %||%
        .tpl_columns(data, dataset)
    },
    # (levels(PARAMCD, <data>): of the data row's or the dataset named, and
    # of no other; with none named, of the report's dataset -- the
    # template's dataset pick -- first)
    levels = function(what = NULL, of = NULL) {
      what <- as.character(what %||% NA_character_)[1L]
      w <- as.character(of %||% "")[1L]
      k <- row_of(w)
      s <- .tpl_dataset_named(data, if (!is.na(k)) rows$from[[k]]) %||% .tpl_dataset_named(data, w)
      if (!is.null(s)) return(.tpl_levels(data[s], what, s))
      .tpl_levels(data, what, dataset %||% .tpl_source_dataset(args, params))
    },
    args = args,
    defaults = lapply(params, function(p) if (is.list(p)) p$default),
    params = names(params))
}

# A series template's file (<series>/templates/<template>.yml), NULL for
# none (a name of no series, a series not found)
.tpl_series_file <- function(name, lister = .tpl_series_lister()) {
  if (!is.character(name) || length(name) != 1L || !grepl("^[^/]+/[^/]+$", name)) return(NULL)
  s <- if (is.function(lister)) tryCatch(lister(), error = function(e) NULL)
  if (!is.data.frame(s) || !nrow(s)) return(NULL)
  parts <- strsplit(name, "/", fixed = TRUE)[[1L]]
  path <- s$path[match(parts[[1L]], s$name)]
  if (!length(path) || is.na(path)) return(NULL)
  f <- tflspec::.series_template_file(path, parts[[2L]])
  if (file.exists(f)) f
}

# A series template's own `data:` rows as its file writes them, a list of
# maps (a "{param}" kept as written, an `!r` its text); NULL when it has
# none (no file, or its data are its steps)
.tpl_data_raw <- function(file) {
  if (is.null(file)) return(NULL)
  keep <- function(x) x
  y <- tryCatch(yaml::read_yaml(file, handlers = list(r = keep, series = keep, study = keep,
                                                      fixed = keep, unset = function(x) NULL)),
                error = function(e) NULL)
  if (is.list(y$data) && is.null(names(y$data))) y$data
}

# A series template's `data:` rows as its definition writes them, its
# `extends:` chain folded (tflspec's tfl_template_data_fields(): each
# field's text, a "{param}" as written); a list of maps, NULL for none.
# Read from the study's copy when it has one (`dir`, as .tpl_defs()), kept
# as the definitions are (read ahead by .tpl_warm()).  A tflspec without
# it: the template's own file (.tpl_data_raw()).
.tpl_data_def_rows <- function(name, dir = .tpl_study_dir()) {
  f <- if (requireNamespace("tflspec", quietly = TRUE)) {
    get0("tfl_template_data_fields", envir = asNamespace("tflspec"), inherits = FALSE)
  }
  if (!is.function(f)) return(.tpl_data_raw(.tpl_series_file(name)))
  if (!is.character(name) || length(name) != 1L || !grepl("^[^/]+/[^/]+$", name)) return(NULL)
  cf <- if (!is.null(dir)) .tpl_copy_file(dir, name)
  copy <- !is.null(cf) && file.exists(cf)
  key <- paste0("datarows:", name, if (copy) paste0("@", dir, "@", .tpl_files_key(dirname(cf))))
  hit <- get0(key, envir = .arg_defs_cache, inherits = FALSE)
  if (!is.null(hit)) return(hit$rows)
  .series_dir_option()
  m <- tryCatch(if (copy) f(name, series_dir = dirname(dirname(cf))) else f(name),
                error = function(e) NULL)
  rows <- if (is.data.frame(m) && nrow(m)) {
    lapply(unique(m$row_id), function(id) {
      k <- which(m$row_id == id)
      f <- unique(m$field[k])
      # (a `where` of several conditions is a map row each: one text here)
      r <- lapply(stats::setNames(nm = f), function(x) paste(m$text[k[m$field[k] == x]], collapse = " & "))
      # (each field's params, and the row's kind: R/data_card.R places the
      # params' fields by them)
      structure(r, params = lapply(stats::setNames(nm = f), function(x) {
        unique(as.character(unlist(m$params[k[m$field[k] == x]])))
      }), kind = m$kind[k[1L]])
    })
  }
  assign(key, list(rows = rows), envir = .arg_defs_cache)
  rows
}

# A data row's value that names one thing (its `from`), filled: a
# "{param}" is the report's argument or the param's default; NA when
# neither says, or the value is not one text
.tpl_fill_one <- function(x, args = list(), params = list()) {
  x <- as.character(unlist(x))
  if (length(x) != 1L || is.na(x)) return(NA_character_)
  m <- regmatches(x, regexec("^[{]([A-Za-z][A-Za-z0-9_.]*)[}]$", x))[[1L]]
  if (length(m) == 2L) {
    v <- as.character(unlist(args[[m[[2L]]]] %||% params[[m[[2L]]]]$default))
    return(if (length(v) && !is.na(v[[1L]]) && nzchar(v[[1L]])) v[[1L]] else NA_character_)
  }
  x
}

# A template report's data rows: the template's `data:` rows and the
# report's own (its `data:` rows, a list of maps with an id), each its id and
# the dataset it reads (`from`; a "{param}" is the report's argument or the
# param's default, NA when neither says) and its name in the report (`name`:
# its id, or the one the report gives it, `new_id`).  A data frame (id, from,
# name), no rows for a template with none.
.tpl_data_rows <- function(name, args = list(), params = list(), own = NULL) {
  tpl <- .tpl_data_def_rows(name)
  mine <- if (is.list(own) && length(own) && is.null(names(own))) own
  rows <- Filter(function(r) is.list(r) && length(r$id) == 1L && !is.na(r$id), c(tpl, mine))
  fill <- function(x) .tpl_fill_one(x, args, params)
  out <- data.frame(id = vapply(rows, function(r) as.character(r$id), ""),
                    from = vapply(rows, function(r) fill(r$from), ""),
                    stringsAsFactors = FALSE)
  out$name <- out$id
  for (r in Filter(.dcard_is_row, mine)) {
    n <- .dcard_name(list(id = .dcard_id(r), tpl = TRUE, over = r))
    out$name[out$id %in% .dcard_id(r) & out$id %in% out$id[seq_along(tpl)]] <- n
  }
  out[!duplicated(out$id), , drop = FALSE]
}

# The value a `!series K` default takes (canon 2026-11-19: the series'
# values.K in the study's copy of the series, else in its source) -- NULL
# for a param whose default is no series value, a template of no series,
# or a tflspec that cannot say.  `study`: the study spec (rv$p$spec$study,
# its folder in $dir)
.tpl_series_value <- function(study, name, prm, values = .tpl_series_values(study, name)) {
  key <- as.character(prm$series %||% "")[1L]
  if (!is.na(key) && nzchar(key) && is.list(values)) values[[key]]
}

# A parameter whose default is a `!series` value, with that value as its
# default: a field shows what applies (canon 11-19), and a value sent back as
# shown is no edit.  A table's stays its own: it shows the series' rows light
.tpl_series_default <- function(prm, study, name, values = .tpl_series_values(study, name)) {
  if (is.null(prm$default) && length(prm$series) && !identical(.tpl_type(prm), "table")) {
    prm$default <- .tpl_series_value(study, name, prm, values)
  }
  prm
}

# ... all the values of the template's series (NULL: of no series)
.tpl_series_values <- function(study, name) {
  if (!is.character(name) || !grepl("/", name, fixed = TRUE)) return(NULL)
  s <- sub("/.*$", "", name)
  dir <- if (is.list(study) && is.character(study$dir)) study$dir
  tryCatch({
    x <- if (.series_copied(dir, s)) {
      tflspec::tfl_series_read(s, dir = .series_copy_root(dir))
    } else {
      .series_dir_option()
      tflspec::tfl_series_read(s)
    }
    x$values
  }, error = function(e) NULL)
}

# Whether a field says the same as another value of its argument: a table by
# its rows (a map's names too), the others by their texts
.tpl_same_value <- function(a, b, type, prm) {
  if (identical(type, "table")) return(identical(.tpl_table_key(a, prm), .tpl_table_key(b, prm)))
  identical(as.character(unlist(a)), as.character(unlist(b)))
}

# The args with one argument set (NULL, or the default itself: taken away)
.tpl_set_arg <- function(args, prm, value) {
  args <- args %||% list()
  if (is.null(value) || (!isTRUE(prm$required) && identical(value, prm$default)) ||
      (!isTRUE(prm$required) && !is.null(prm$default) && !.is_unset(value) && !.is_unset(prm$default) &&
       # (a map's names are what it says too: a statistic renamed is an edit)
       identical(names(value), names(prm$default)) &&
       identical(unname(as.vector(value)), unname(as.vector(prm$default))))) {
    args[[prm$name]] <- NULL
  } else {
    args[[prm$name]] <- value
  }
  # (in the template's order)
  args
}

# The required arguments still empty: those the card shows (a hidden one is
# not the report's argument)
.tpl_missing <- function(name, args, study = NULL) {
  prm <- .tpl_shown(.tpl_params(name))
  req <- names(prm)[vapply(prm, function(x) isTRUE(x$required), NA)]
  # (a required argument the study gives -- not `by`, whose treatment is a
  # grey suggestion only -- is not empty: tflspec fills it)
  given <- function(a) {
    v <- args[[a]] %||% if (!is.null(study)) .tpl_study_value(study, prm[[a]])
    length(v) > 0L && any(nzchar(as.character(v)))
  }
  req[!vapply(req, given, NA)]
}

# A template report's required values still empty, as its card says them:
# .tpl_missing()'s (character(): none, or not a template report).  With
# none of those, the required arguments
# tflspec finds empty (.tpl_rule_missing(): demog's `continuous` or
# `categorical`), with that error as the attribute `rule`.
.tpl_missing_report <- function(p, output_id) {
  tp <- .tpl_of(p, output_id)
  if (is.null(tp)) return(character())
  miss <- .tpl_missing(tp$name, tp$args, p$spec$study)
  if (!length(miss)) {
    rule <- .tpl_rule_missing(p, output_id)
    if (!is.null(rule) && is.null(rule$text)) miss <- structure(rule$args, rule = rule)
  }
  miss
}

# The required arguments tflspec finds empty when it resolves a template
# report: a rule the card's own marks do not hold (demog: `continuous` or
# `categorical`).  Read from tflspec's condition
# (tflspec_template_args_missing: its template, arguments and whether one
# of them is enough), never from its message.  NULL: none, or another
# error (said where the report is run).
.tpl_rule_missing <- function(p, output_id) {
  o <- p$spec$outputs[[output_id]]
  if (is.null(o)) return(NULL)
  # (only its error is read)
  tryCatch({
    .resolved_kept(o, p$spec$study, .series_copy_state(p$spec$study$dir))
    NULL
  }, tflspec_template_args_missing = .tpl_args_missing_of,
  tflspec_template_refused = .tpl_refused_of, error = function(e) NULL)
}

# tflspec's required-argument error as data
.tpl_args_missing_of <- function(e) {
  list(template = as.character(e$template)[1L], args = as.character(e$args),
       any = isTRUE(e$any))
}

# ... and its error of a template's own rule that refuses what the arguments
# say (tflspec_template_refused): the arguments the rule names, and its words
.tpl_refused_of <- function(e) {
  list(template = as.character(e$template)[1L], args = as.character(e$args), text = as.character(e$text)[1L])
}

# What a save would refuse a template report for (a rule of its template, not
# an empty argument): .tpl_refused_of()'s, NULL for none
.tpl_refused <- function(p, output_id) {
  tp <- .tpl_of(p, output_id)
  if (is.null(tp) || length(.tpl_missing(tp$name, tp$args, p$spec$study))) return(NULL)
  rule <- .tpl_rule_missing(p, output_id)
  if (!is.null(rule$text)) rule
}

# ... said on the card: the rule's words, then the arguments it names, each a
# link to its field.  `items`: list(arg, step, field) each, as the empty
# required arguments' are
.tpl_refused_alert <- function(rule, items, t = identity) {
  shiny::div(
    class = "alert alert-warning py-1 small mb-0 w-100 rp-tpl-refused-say", role = "alert",
    shiny::span(class = "badge text-bg-warning me-1", t("to check")),
    .error_view(rule$text, t),
    if (length(items)) shiny::span(class = "ms-1", "(", .noWS = "inside", .tpl_field_links(items, t), ")"))
}

# Arguments as links to their fields: `items` list(arg, step, field) each
.tpl_field_links <- function(items, t = identity) {
  lapply(seq_along(items), function(k) {
    x <- items[[k]]
    shiny::tagList(if (k > 1L) ", ", shiny::tags$a(
      href = "#", class = "alert-link", .noWS = "outside",
      onclick = sprintf("Shiny.setInputValue('tpl_goto_missing', {step: '%s', field: '%s'}, {priority: 'event'}); return false;",
                        x$step, x$field),
      sprintf("%s (%s)", x$arg, t(.step_labels[[x$step]]))))
  })
}

# The language of a translator `t` (the app's, or identity): its ja text of
# the heading's form is another than the English
.t_lang <- function(t) if (identical(t("%s (%s)"), "%s (%s)")) "en" else "ja"

# An argument's short meaning: its definition's own heading (`label:`), else
# the app's, .tpl_doc_labels by its doc or .tpl_arg_labels by its name; NA
# for none
.tpl_arg_short <- function(prm, t = identity) {
  own <- .label_text(prm$label, .t_lang(t))
  if (!is.null(own)) return(own)
  doc <- prm$doc %||% ""
  short <- if (doc %in% names(.tpl_doc_labels)) .tpl_doc_labels[[doc]] else .tpl_arg_labels[prm$name]
  if (is.na(short)) NA_character_ else t(unname(short))
}

# An argument's heading, as its card shows it: "meaning (name)" (the
# meaning .tpl_arg_short()'s; the doc itself when it has none; the name
# alone when it has no doc)
.tpl_arg_heading <- function(prm, t = identity) {
  doc <- prm$doc %||% ""
  prm$doc <- doc
  short <- .tpl_arg_short(prm, t)
  head <- if (!is.na(short)) short else if (nzchar(doc)) t(doc) else ""
  if (nzchar(head)) sprintf(t("%s (%s)"), head, prm$name) else prm$name
}

# An argument's help as its (i) shows it: in the Japanese UI the Japanese
# tflspec gives (`help: {en, ja}`), else the doc through the app's texts;
# "" for none
.tpl_doc_shown <- function(prm, t = identity, lang = "en") {
  if (identical(lang, "ja") && length(prm$doc_ja) && nzchar(prm$doc_ja[1L])) return(prm$doc_ja[1L])
  doc <- prm$doc %||% ""
  if (nzchar(doc)) t(doc) else ""
}

# The required arguments to fill in, as the app says it (#752): each by its
# card's heading, joined by "or" when one of them is enough, and the step
# it is filled in -- "Fill in Continuous variables (continuous) or
# Categorical variables (categorical) in 2 analysis."
.tpl_args_missing_text <- function(template, args, any = FALSE, t = identity) {
  prm <- .tpl_params(template)
  heads <- vapply(args, function(a) .tpl_arg_heading(prm[[a]] %||% list(name = a), t), "")
  secs <- vapply(args, function(a) .tpl_arg_section(template, a, prm), "")
  join <- if (isTRUE(any)) t("%s or %s") else t("%s and %s")
  what <- Reduce(function(x, y) sprintf(join, x, y), unname(heads))
  steps <- paste(unique(vapply(secs, function(s) t(.step_labels[[s]]), "")), collapse = ", ")
  sprintf(t("Fill in %s in %s."), what, steps)
}

# What a template report's empty required arguments say where its preview
# waits for them: tflspec's rule as .tpl_args_missing_text() says it, else
# the names
.tpl_missing_say <- function(miss, t = identity) {
  rule <- attr(miss, "rule")
  if (!is.null(rule)) return(.tpl_args_missing_text(rule$template, rule$args, rule$any, t))
  sprintf(t("Required arguments are empty: %s. The preview waits for them."),
          paste(miss, collapse = ", "))
}

# The note a required-argument error is shown in: one, replaced by the next
# (a save and an Update preview say it once); NULL for any other error
.tpl_args_note <- "tpl_args_missing"
.error_note_id <- function(e) {
  if (inherits(e, "tflspec_template_args_missing")) .tpl_args_note
}

# An error's text on screen, the one way every place says it: tflspec's
# required-argument error as .tpl_args_missing_text() says it, a template's
# rule in the rule's own words, any other as .error_view() does
.error_text <- function(e, t = identity) {
  if (inherits(e, "tflspec_template_args_missing")) {
    r <- .tpl_args_missing_of(e)
    return(.tpl_args_missing_text(r$template, r$args, r$any, t))
  }
  # (a send with no key, 6-6-3-3: the button to press, not R's names)
  if (inherits(e, "tflplanner_ai_api_error") && identical(e$stage, "no_key")) return(.ai_settings_no_key_text(e, t))
  if (inherits(e, "tflplanner_said")) return(do.call(sprintf, c(list(t(e$words)), e$args)))
  if (inherits(e, "tflplanner_template_rows")) return(sprintf(t(.tpl_rows_words), paste(e$output_id, collapse = ", ")))
  if (inherits(e, "tflspec_template_refused")) return(.error_view(.tpl_refused_of(e)$text, t))
  .error_view(conditionMessage(e), t)
}

# A save that stopped, on screen: that nothing was saved (a save that stops
# puts the files back, R/save_journal.R), the report it stopped at and the
# argument as its card's heading names it, then the error.  `p`: the
# planner that was not saved, `was`: as last saved.  `asked`: for the dialog that
# asks whether to go on (.save_held_modal()), which says itself that not all is saved.
.save_refused_text <- function(e, p, was = NULL, t = identity, held = NULL, asked = FALSE) {
  at <- .save_refused_at(conditionMessage(e), p, was)
  # (`held`: this report alone was not saved, .hold_back(); it also says whose
  # error stopped the whole save)
  id <- held %||% at$report %||% e$refused_report
  field <- if (!is.null(at$field)) .tpl_arg_heading(at$field, t)
  lead <- if (is.null(id)) t("Nothing was saved.") else if (asked) {
    if (is.null(field)) sprintf(t("Report %s can't be saved:"), id) else
      sprintf(t("Report %s can't be saved. %s:"), id, field)
  } else if (!is.null(held)) {
    if (is.null(field)) sprintf(t("Report %s was not saved, the rest was:"), id) else
      sprintf(t("Report %s was not saved, the rest was. %s:"), id, field)
  } else if (is.null(field)) {
    sprintf(t("Nothing was saved. Report %s:"), id)
  } else {
    sprintf(t("Nothing was saved. Report %s, %s:"), id, field)
  }
  # (the field named: what is wrong with its value, not the template and the
  # argument once more)
  said <- if (!is.null(at$field)) .arg_error_view(conditionMessage(e), at$field$name, t)
  paste(lead, said %||% .error_text(e, t))
}

# What tflspec says of an argument's value, without the template and the
# argument in front ("template s/t: arg: ...", "who: s/t's arg ..."): NULL
# when the message is none of these
.arg_error_view <- function(msg, arg, t = identity) {
  arg <- gsub("([.])", "\\\\\\1", arg)
  rest <- sub(sprintf("^template [^ :]+: %s: |^([^ ]+: )?[^ ]+'s %s ", arg, arg), "", msg)
  if (identical(rest, msg)) return(NULL)
  .error_by_template(rest, .arg_error_templates, t)
}
# (tflspec's checks of an argument by its type)
.arg_error_templates <- c(
  "is yes or no (true or false); %s gives %s. Write `%s: yes` or `%s: no`.",
  "is a number; %s gives %s. Write a number, `%s: 5`.",
  "is one value (%s); %s gives %s.",
  "is one of %s; %s gives %s.",
  "is a list (%s); %s gives %s. Leave %s out for the template's default, or write !unset for none.",
  "(row %s): %s is needed, the row's id.",
  "(row %s): %s %s is an analysis id of the template (%s); give the row another id.",
  "(row %s): %s %s is in two rows; give each row an id of its own.",
  "(row %s): %s is one of %s; %s gives %s.",
  "%s is a map ({code: text}).")

# The template report whose own reading gives the error `msg` (the ones
# changed since the last save first), and the argument (its param) the
# message names; NULL: none does.
.save_refused_at <- function(msg, p, was = NULL) {
  out <- p$spec$outputs
  ids <- Filter(function(id) !is.null(.tpl_of(p, id)), names(out))
  same <- vapply(ids, function(id) identical(out[[id]], was$spec$outputs[[id]]), NA)
  for (id in c(ids[!same], ids[same])) {
    m <- tryCatch({
      tflspec::tfl_template_to_spec(out[[id]], p$spec$study)
      NULL
    }, error = conditionMessage)
    if (!identical(m, msg)) next
    prm <- .tpl_params(.tpl_of(p, id)$name)
    named <- vapply(prm, function(a) {
      grepl(paste0(": ", a$name, ":"), msg, fixed = TRUE) || grepl(paste0("'s ", a$name, " "), msg, fixed = TRUE)
    }, NA)
    return(list(report = id, field = if (any(named)) prm[[which(named)[1L]]]))
  }
  NULL
}

# The editor step a template's argument is drawn in (#514): "data" (the
# analysis data: which records), "ard" (what is computed), "content" (how it
# is shown) or "page" (the page's titles).  A series template's definition
# says it (its step); a definition with no step, or no definition: "ard".
# Where an argument is drawn only; it is saved as it was, in the report's
# `template: {name, args}`.
.tpl_sections <- c("data", "ard", "content", "page")
.tpl_arg_section <- function(template, argument, prm = .tpl_params(template)) {
  # (a series template's def: its step)
  st <- prm[[argument]]$arg_step
  if (length(st) == 1L && !is.na(st) && st %in% names(.tpl_step_section)) {
    return(.tpl_step_section[[st]])
  }
  "ard"
}

# A template's parameters the card shows: not those it takes from the
# study standard (`hidden`; a KM type's data stage, its look)
.tpl_shown <- function(prm) Filter(function(x) !isTRUE(x$hidden), prm)

# The template's argument of a role (tfl_arg_defs()' `role`, tflspec#1399:
# "population", the report's analysis set -- a best practice of a template,
# no feature of the package; canon 12-21): its name, NULL for none.  The
# argument is a field as any other, drawn from its definition (a pick of
# the study's populations); a template with none has no analysis set, and
# nothing asks for one.
.tpl_role_arg <- function(prm, role = "population") {
  for (x in prm) {
    r <- as.character(unlist(x$def$role))
    if (length(r) == 1L && !is.na(r) && identical(r, role)) return(x$name)
  }
  NULL
}
# ... its parameter (NULL: none)
.tpl_role_param <- function(prm, role = "population") {
  a <- .tpl_role_arg(prm, role)
  if (!is.null(a)) prm[[a]]
}


# The analysis-set flags of a subject-level dataset no population of the
# study says (*FL, its values Y / N): offered beside the study's
# populations, as a join on that flag
.tpl_flags_undefined <- function(adsl, pops = NULL) {
  if (!is.data.frame(adsl)) return(character())
  fl <- grep("FL$", names(adsl), value = TRUE)
  fl <- fl[vapply(fl, function(v) {
    x <- unique(stats::na.omit(as.character(adsl[[v]])))
    length(x) > 0L && all(x %in% c("Y", "N", ""))
  }, NA)]
  said <- paste(as.character(pops$where %||% character()), collapse = " ")
  fl[!vapply(fl, function(v) grepl(paste0("\\b", v, "\\b"), said), NA)]
}

# A report's file with its template's arguments set
.tpl_output <- function(p, output_id, args, name = NULL) {
  o <- p$spec$outputs[[output_id]]
  if (!is.null(name)) o$template$name <- name
  prm <- .tpl_params(o$template$name)
  args <- args[c(intersect(names(prm), names(args)), setdiff(names(args), names(prm)))]
  # (the report's set written where the report's set lives, never `common:`
  # (A2-T, tflspec::tfl_set_report_set()): the report's subjects row, a
  # template's set argument -- .o_set_population();
  # #868.  Every write of this file then goes through the setter,
  # .write_report_population(), which keeps the template's `population`
  # argument the same value: H5).  The set argument is the one of role
  # population; a template with none has no set to write
  a <- .tpl_role_arg(prm)
  if (!is.null(a) && !is.null(args[[a]])) {
    o <- .o_set_population(o, as.character(unlist(args[[a]])), p$spec$study)
  }
  # (the source dataset always in the file, at its default too: tflspec SR1286)
  o$template <- tflspec::.tpl_source_in(.tpl_write_args(o$template, args), p$spec$study)
  o
}

# The study standard's value of a parameter that says where it is
# (its study key, "<verb>.<argument>"): that argument of the verb's
# item in the study's defaults (NULL: none)
.tpl_study_value <- function(study, prm) {
  at <- as.character(prm$study %||% "")[1L]
  if (is.na(at) || !grepl(".", at, fixed = TRUE)) return(NULL)
  fn <- sub("\\..*$", "", at)
  arg <- sub("^[^.]*\\.", "", at)
  # (the study's settings: study.yml `settings:`, the treatment ...)
  if (identical(fn, "settings")) return(study$study$settings[[arg]])
  for (it in study$defaults$content %||% list()) {
    if (identical(it$fn, fn) && !is.null(it$args[[arg]])) return(it$args[[arg]])
  }
  NULL
}

# ---- the page: a template report's steps -----------------------------------------
# A template report is made in the four steps of a code SPEC report (data,
# analysis, content, page: .step_labels); each step's card has the
# arguments whose `step:` is that step, and the template's own card is
# above the steps.  The server says at once whether the report is a
# template report when it changes (rp-tpl-mode, a custom message: sent
# before the flush that draws the report), and the page shows "Loading ..."
# over the steps until that flush is done (rp-report-ready): the report
# before it, or the code SPEC's builder, is never seen in its place.
# `.rp-tpl-only` / `.rp-code-only` are shown by the mode.
# (a step's word in its card's heading: the step's name without its number)
.tpl_step_word <- c(data = "data", ard = "analysis", content = "content", page = "page")

# Whether a report's template puts items of its own in a step (its extends
# chain resolved; the style's cards and the report's own items do not
# count).  A step the template leaves empty gets no template card: it
# starts empty and the report's function cards define it (canon 12-06,
# spec 07-cards 7-1-19).  NA: it cannot be told (the report does not
# resolve yet); the card stays.
# A step with no params of its own has no template card when the template
# puts no items in it (`has_items` FALSE, .tpl_step_has_items()) and none of
# its template items was left out by a `when:` (`conditions`,
# .tpl_conditions(): NULL when none) -- such an item is said on the card
.tpl_step_card_gone <- function(has_items, conditions) {
  identical(has_items, FALSE) && is.null(conditions)
}

.tpl_step_has_items <- function(output, study, part) {
  if (!is.list(output)) return(NA)
  output$content <- list()
  output$data <- NULL
  output$ard <- NULL
  r <- tryCatch(tflspec::tfl_resolve_output(output, study, provenance = TRUE),
                error = function(e) NULL)
  if (is.null(r) || !identical(part, "content") && !part %in% c("data", "ard")) return(NA)
  # (a table's data rows go into its analyses: data and analysis are one)
  if (part %in% c("data", "ard")) return(length(r$data) > 0L || length(r$ard) > 0L)
  x <- r$content
  if (inherits(x, "tfl_r")) return(TRUE)
  any(vapply(x, function(it) {
    f <- it$from
    is.character(f) && length(f) == 1L && !is.na(f) && startsWith(f, "template:")
  }, NA))
}

.tpl_css <- "
body:not(.rp-tpl) .rp-tpl-only, body.rp-tpl .rp-code-only { display: none !important; }
.rp-report-loading { display: none; }
/* (the page's veil, ::after: ::before is the busy ring, which drew this text
   in its own small turning circle, #1203 G8 -- the ring shows over it) */
body.rp-adding::after { content: attr(data-loading); visibility: visible; z-index: 1040;
  background: var(--bs-body-bg, #fff); color: #6c757d; padding: 6rem 2rem; font-size: .95rem; }

body.rp-switching .rp-report-loading, body.rp-choosing .rp-report-loading { display: block; }
body.rp-switching #step ~ .tab-content, body.rp-switching #report_head, #report_head.rp-stale,
body.rp-switching #tpl_head, body.rp-choosing #step ~ .tab-content, body.rp-choosing #report_head,
body.rp-choosing #tpl_head, body.rp-choosing #rp_preview, .rp-old {
  visibility: hidden; }
/* (the page's own cover, R/form_subject.R, when it takes long) */
.rp-choosing-note { display: none; }
body.rp-choosing-long .rp-choosing-note.rp-long, body.rp-choosing-lost .rp-choosing-note.rp-lost { display: block; }
/* a step's card older than the report, until it is drawn (opening the step) */
.rp-due > * { display: none !important; }
.rp-due::before { content: attr(data-loading); color: #6c757d; }
/* an argument at its default reads like any other: its tag says so, no fading;
   only a choice left empty ('(default)', '(not chosen)': no value) stays light */
.selectize-input .item[data-value=''] {
  color: #8a8f98; }
.rp-tpl-arg-from { font-size: .75rem; color: #6b7280; }
.rp-tpl-badge { font-size: .7rem; font-weight: 500; vertical-align: middle; }
.rp-tpl-badge-own { background-color: #ecfdf5; border: 1px solid #a7f3d0; color: #047857; }
.rp-tpl-badge-study { background-color: #eef6ff; border: 1px solid #cfe2ff; color: #1d4ed8; }
.rp-tpl-badge-fallback { background-color: #ffc107; color: #000; }
.rp-tpl-badge-default { background-color: transparent; color: #495057; border: 1px solid #adb5bd; }
.rp-code pre.rp-flow { max-height: none !important; overflow-y: visible; min-height: 0; }
@keyframes rp-card-flash { 0%, 60% { outline-color: rgba(13,110,253,.85); }
  100% { outline-color: rgba(13,110,253,0); } }
.rp-card.rp-card-flash { outline: 3px solid rgba(13,110,253,0); outline-offset: 2px;
  animation: rp-card-flash 1.8s ease-out 1; }
.rp-add-menu .dropdown-menu { max-height: 60vh; overflow-y: auto; }
/* the analysis step of a template report: its card only (the code SPEC's
   definition, its own R program and Update preview are a code report's) */
body.rp-tpl #step_ard > :not(.rp-tpl-only) { display: none !important; }
/* room below the last card: a card added at the end can come to the top */
.rp-builder-cards { padding-bottom: 45vh; }
/* the right pane (SPEC | Code | Result, ARD): it does not scroll itself --
   fitted to the window, sticky -- and in it only the tab shown scrolls (a
   code block, a table inside it grow to their height: one scroll bar) */
@media (min-width: 992px) {
  .rp-b-right { display: flex; flex-direction: column; overflow: hidden !important;
    height: calc(100vh - var(--rp-top, 0px) - 1rem); }
  .rp-split:not(.rp-lay-stack):not(.rp-lay-one) > .rp-tabs {
    height: calc(100vh - var(--rp-top, 0px) - 1rem); }
  .rp-b-right > .rp-tabs { flex: 1 1 auto; }
  .rp-b-right > .rp-tabs, .rp-split:not(.rp-lay-stack):not(.rp-lay-one) > .rp-tabs {
    display: flex; flex-direction: column; min-height: 0; overflow: hidden !important; }
  .rp-b-right > .rp-tabs > .tabbable,
  .rp-split:not(.rp-lay-stack):not(.rp-lay-one) > .rp-tabs > .tabbable {
    display: flex; flex-direction: column; flex: 1 1 auto; min-height: 0; }
  .rp-b-right > .rp-tabs > .tabbable > .tab-content,
  .rp-split:not(.rp-lay-stack):not(.rp-lay-one) > .rp-tabs > .tabbable > .tab-content {
    flex: 1 1 auto; min-height: 0; overflow: hidden; }
  .rp-b-right > .rp-tabs > .tabbable > .tab-content > .tab-pane.active,
  .rp-split:not(.rp-lay-stack):not(.rp-lay-one) > .rp-tabs > .tabbable > .tab-content > .tab-pane.active {
    height: 100%; overflow-y: auto; }
  .rp-b-right .tab-pane pre, .rp-split > .rp-tabs .tab-pane pre { max-height: none; }
  .rp-b-right .tab-pane .dataTables_scrollBody,
  .rp-split > .rp-tabs .tab-pane .dataTables_scrollBody { max-height: none !important; }
}
/* narrow, or the panes one above the other: the page alone scrolls */
@media (max-width: 991.98px) {
  .rp-tabs .tab-pane pre { max-height: none; }
}
.rp-split.rp-lay-stack > .rp-tabs .tab-pane pre, .rp-split.rp-lay-one > .rp-tabs .tab-pane pre {
  max-height: none; }
/* an argument's edit: only the right pane shows it is busy */
html.shiny-busy.rp-user-busy body.rp-tpl:not(.rp-switching)::after { visibility: hidden; }
/* (no busy mark of the pane's own: the page's one, in the middle -- #1234) */
.rp-b-right { position: relative; }
body.rp-tpl .recalculating { opacity: 1 !important; }
body.rp-tpl .rp-tabs .recalculating { opacity: .35 !important; }
.rp-add-menu .dropdown-item.disabled { color: #9ca3af; }
"

.tpl_js <- "
$(document).on('shiny:connected', function() {
  var timer = null;
  // the report head of another report than the one opened: hidden
  function headCheck() {
    var want = document.body.getAttribute('data-rp-id');
    var h = $('#report_head [data-rp-head]');
    $('#report_head').toggleClass('rp-stale', !!want && h.length > 0 && h.attr('data-rp-head') !== want);
  }
  $(document).on('shiny:value', function(e) { if (e.name === 'report_head') setTimeout(headCheck, 0); });
  // (the marks of a card that stays on the page, .tpl_mark())
  Shiny.addCustomMessageHandler('rp-tpl-marks', function(x) {
    // (a late one for a report no longer open: not this card's)
    if (x.id !== document.body.getAttribute('data-rp-id')) return;
    x.marks.forEach(function(m) {
      $('[data-rp-mark=\\'' + m.key + '\\']').each(function() {
        this.innerHTML = m.html;
        if (typeof m.miss === 'boolean') $(this).closest('.rp-tpl-arg-row').toggleClass('rp-tpl-missing', m.miss);
      });
    });
  });
  // (a card the server says is as drawn: left as it is, with the focus in it --
  // a template's, or the analysis form after its own edit was applied)
  $(document).on('shiny:value', function(e) {
    if (!/^(tpl_card|ard_stat_ui$)/.test(e.name)) return;
    var html = (e.value && e.value.html) || '';
    if (/rp-keep/.test(html)) e.preventDefault();
    // (a step not shown with a change to show: what the page has of it is
    // covered until it is drawn, on opening it -- never typed in)
    $(e.target).toggleClass('rp-due', /rp-due/.test(html)).attr('data-loading', document.body.getAttribute('data-loading'));
  });
  $(document).on('shiny:error', function(e) { $(e.target).removeClass('rp-due'); });
  document.body.setAttribute('data-loading', $('.rp-report-loading').first().text() || 'Loading ...');
  // a template report that makes an ARD (body.rp-ard): its analysis
  // step shows the analysis program's parts in its tabs, else the
  // content's (.result_tabs_css)
  function rpArdTabs(on) { $('body').toggleClass('rp-ard', !!on); }
  Shiny.addCustomMessageHandler('rp-ard-tabs', function(x) { rpArdTabs(x.on); });
  // a report being opened: its steps covered (at most 30 s), the busy mark on
  function loading(cls) {
    $('body').addClass(cls + ' rp-switching');
    if (window.rpRingNow) window.rpRingNow();
    clearTimeout(timer);
    timer = setTimeout(function() { $('body').removeClass('rp-switching rp-adding'); }, 30000);
  }
  Shiny.addCustomMessageHandler('rp-tpl-mode', function(x) {
    if (x.id) document.body.setAttribute('data-rp-id', x.id);
    headCheck();
    $('body').toggleClass('rp-tpl', !!x.tpl);
    // (rp-ard-tabs says whether it makes an ARD once the report is known)
    if (!x.tpl) rpArdTabs(false);
    if (x.loading) loading('');
  });
  Shiny.addCustomMessageHandler('rp-tpl-card-show', function(x) {
    setTimeout(function() {
      var c = $('#tpl_card, #tpl_card_lf, #tpl_card_fig').filter(function() {
        return this.offsetParent !== null && $(this).children().length; }).first();
      if (c.length) c[0].scrollIntoView({block: 'start', behavior: 'smooth'});
    }, 150);
  });
  // the new report's dialog: its body scrolls, its OK always in view
  $(document).on('show.bs.modal', function(e) {
    if ($(e.target).find('#modal_id').length) $(e.target).find('.modal-dialog').addClass('modal-dialog-scrollable');
  });
  // OK of a new template report: its steps and Loading ... at the click
  $(document).on('click', '#add_ok', function() {
    // (a template with processing picked: a report of styles only is made
    // as code, no steps to wait for, 2-4-7-3)
    var k = $('input[name=\"modal_type\"]:checked').val() || 'table';
    var sel = $('#modal_tpl_' + k)[0];
    var sz = sel && sel.selectize;
    if (!sz || !sz.items.some(function(v) { return !(sz.options[v] || {}).style; })) return;
    if ($(this).prop('disabled')) return;
    loading('rp-tpl rp-adding');
  });
  // the steps not drawn yet (tpl_parts_open()): asked for one at a time,
  // once the page is idle and its busy mark gone
  var lateT = null, acted = 0;
  ['pointerdown', 'keydown'].forEach(function(k) {
    document.addEventListener(k, function() { acted = Date.now(); }, true);
  });
  Shiny.addCustomMessageHandler('rp-steps-late', function(x) {
    clearInterval(lateT);
    lateT = setInterval(function() {
      var h = document.documentElement.classList;
      if (h.contains('shiny-busy') || h.contains('rp-ring') || $('body').hasClass('rp-switching')) return;
      // (what the person does goes first: a step not asked for is drawn once
      // nothing was pressed or typed for 3 s; one opened is drawn at once)
      if (Date.now() - acted < 3000) return;
      clearInterval(lateT);
      window.rpLate = true;
      Shiny.setInputValue('tpl_step_next', {id: x.id, n: Math.random()}, {priority: 'event'});
    }, 100);
  });
  Shiny.addCustomMessageHandler('rp-report-ready', function(x) {
    clearTimeout(timer);
    setTimeout(function() { $('body').removeClass('rp-switching rp-adding'); }, 50);
  });
  // a card just added: scrolled to and lit for a moment -- once the page
  // is idle (the re-drawn form and its parts in place); the menu's toggle
  // does not take the focus (and the scroll) back
  var wantCard = 0;
  $(document).on('click', '.rp-add-menu .dropdown-item', function() {
    wantCard = Date.now();
    var tg = $(this).closest('.rp-add-menu').find('.dropdown-toggle');
    setTimeout(function() { tg.blur(); }, 0);
  });
  function goCard() {
    setTimeout(function() {
      var c = $('.rp-card.rp-card-new').first();
      if (!c.length) return;
      var first = !c.hasClass('rp-card-flashed');
      var r = c[0].getBoundingClientRect();
      var bar = parseFloat(getComputedStyle(document.documentElement).getPropertyValue('--rp-top')) || 0;
      if (!first && r.top >= bar && r.top < window.innerHeight - 60) return;
      if (first) c.addClass('rp-card-flashed rp-card-flash rp-card-open');
      // (its head in view, below the page's sticky bar -- whichever box
      // scrolls: scroll-margin)
      var bar = parseFloat(getComputedStyle(document.documentElement).getPropertyValue('--rp-top')) || 0;
      c[0].style.scrollMarginTop = (bar + 12) + 'px';
      // (at once: the page's smooth scrolling would be cut short by the
      // drawing still going on)
      rpScrollToEl(c[0], 12);
      if (first) setTimeout(function() { c.removeClass('rp-card-flash'); }, 1900);
    }, 120);
  }
  $(document).on('shiny:idle', function() {
    if (wantCard && Date.now() - wantCard < 6000) goCard(); else wantCard = 0;
  });
});
"

# Where an argument's value comes from -- the one place the card asks (so
# it can later read tflspec's own record, attr(<resolved output>,
# "template")$study): list(from = "own" | "study" | "default", study =
# the study standard's value, NULL none)
.tpl_arg_origin <- function(study, prm, args, filled = NULL) {
  src <- as.character(prm$study %||% NA_character_)[1L]
  if (prm$name %in% names(args)) {
    return(list(from = "own", study = .tpl_study_value(study, prm), source = src))
  }
  # (tflspec >= 0.0.24.9185 says which it filled from the study:
  # attr(<resolved output>, "template")$study, their values in $args)
  if (!is.null(filled) && prm$name %in% filled$study) {
    return(list(from = "study", study = filled$args[[prm$name]], source = src))
  }
  sv <- .tpl_study_value(study, prm)
  list(from = if (!is.null(sv)) "study" else "default", study = sv, source = src)
}

# The badge of one argument: list(kind = "own" | "study" | "fallback" |
# "same" | "default", key = the study's key, for "study"), or NULL (no row: the old
# text).  The report's own value first; then the layer `rows` names (a row
# an argument: param, layer, study_key, effective; NULL: none known): "study: <key>" the study
# standard, "report" the report's analysis set (output.population, kept as
# "study" with no key), "fallback" the default for when the study standard
# is undefined, "default" with a study key a study reference with no value
# (kind "none": no badge, the field says "(none)"), the rest (template,
# default with no key) the template's own.
# `changed`: the arguments the report changes; another it writes is the
# template's default written out (kind "same", 3-3-8).
.tpl_badge_of <- function(a, args, rows, changed = names(args)) {
  if (a %in% names(args) && !a %in% changed) return(list(kind = "same", key = NA_character_))
  if (is.null(rows)) return(NULL)
  r <- rows[rows$param == a, , drop = FALSE]
  if (!nrow(r)) return(NULL)
  ly <- as.character(r$layer[1L])
  if (a %in% names(args)) {
    # (the report's value over a study's: the study's key and value kept for the note)
    if (startsWith(ly, "study:"))
      return(list(kind = "own", key = as.character(r$study_key[1L]), study = r$effective[[1L]]))
    return(list(kind = "own", key = NA_character_))
  }
  if (startsWith(ly, "study:")) return(list(kind = "study", key = as.character(r$study_key[1L])))
  if (identical(ly, "report")) return(list(kind = "report", key = NA_character_))
  if (identical(ly, "fallback")) return(list(kind = "fallback", key = as.character(r$study_key[1L])))
  if (identical(ly, "default")) {
    sk <- if ("study_key" %in% names(r)) as.character(r$study_key[1L]) else NA_character_
    if (length(sk) && !is.na(sk) && nzchar(sk)) return(list(kind = "none", key = sk))
  }
  list(kind = "default", key = NA_character_)
}

# The study key of a field that is a study reference with no value (kind
# "none"), else NULL: its placeholder says "(none)" and its (i) names the key
.tpl_none_key <- function(a, args, rows, changed = names(args)) {
  # (one written out with no value is as good as left out)
  b <- .tpl_badge_of(a, args[names(args) %in% changed], rows)
  if (!is.null(b) && identical(b$kind, "none")) b$key
}

# The (i) text of a field: the doc, and for a study reference with no value
# (`key`) the sentence that says where it would come from
.tpl_info_text <- function(doc, key, t) {
  if (is.null(key) || is.na(key) || !nzchar(key)) return(doc)
  paste(c(if (nzchar(doc)) t(doc), sprintf(t("Uses the study standard's %s when it is defined."), key)),
        collapse = " ")
}

# The mark of a value the report itself gives, one rule for every screen
# that says it (a template's card, the page form): the word of the report's
# kind -- a table's cards say "This table" as the code table's builder
# cards do -- else "This report"; `t` the translator
.report_own_word <- function(kind, t) {
  t(if (is.null(kind) || identical(kind, "table")) "This table" else "This report")
}

# The badge itself, a small pill after the label; `t` the translator,
# `kind` the report's kind (.report_own_word())
.tpl_badge_tag <- function(b, t, kind = "table") {
  if (identical(b$kind, "none")) return(NULL)
  txt <- switch(b$kind,
    own = .report_own_word(kind, t),
    study = sprintf(t("Study standard (%s)"), b$key),
    same = t("Same as the default"),
    report = t("This report's analysis set"),
    fallback = if (!length(b$key) || is.na(b$key[1L])) t("Default when the study standard is undefined") else
      sprintf(t("Default when the study standard (%s) is undefined"), b$key),
    t("Template default"))
  cls <- c(own = "own", study = "study", report = "study", fallback = "fallback")[b$kind]
  shiny::span(class = paste0("badge rounded-pill rp-tpl-badge rp-tpl-badge-",
                             if (is.na(cls)) "default" else cls), txt)
}

# Where an argument's value is from as one short badge (`word`, of class
# rp-tpl-badge-<cls>), its whole words (`full`) its title
.tpl_from_badge <- function(word, cls, full = NULL) {
  shiny::span(class = paste0("badge rounded-pill rp-tpl-badge rp-tpl-badge-", cls),
              title = full, word)
}

# A template argument's field `w` (tpl_widget(), its label's line made with
# a span.rp-tpl-arg-marks) with its controls on that line, at its right
# edge as a card field's (none) and R are: its "(none)" (.tpl_none_wrap()'s
# row, which is put under the control).  Nothing under the label overlaps
# the control.
.tpl_arg_marks_line <- function(w) {
  # (walked by hand: htmltools::tagQuery() took a fifth of the time of
  # drawing a card with many arguments, #1203)
  has <- function(x, cls) {
    k <- if (inherits(x, "shiny.tag")) x$attribs[names(x$attribs) %in% "class"]
    length(k) && cls %in% strsplit(paste(unlist(k), collapse = " "), "[ ]+")[[1L]]
  }
  found <- FALSE
  moved <- list()
  # the controls taken out, and whether the label's line is there
  take <- function(x) {
    if (has(x, "none-row")) {
      moved[[length(moved) + 1L]] <<- x
      return(NULL)
    }
    if (has(x, "rp-tpl-arg-marks")) found <<- TRUE
    over(x, take)
  }
  put <- function(x) {
    if (has(x, "rp-tpl-arg-marks")) return(shiny::tagAppendChildren(x, moved))
    over(x, put)
  }
  over <- function(x, f) {
    if (inherits(x, "shiny.tag")) {
      x$children <- over(x$children, f)
    } else if (is.list(x) && (is.null(attr(x, "class")) || inherits(x, "shiny.tag.list"))) {
      x[] <- lapply(x, f)
    }
    x
  }
  out <- take(shiny::div(class = "rp-tpl-arg-field", w))
  if (found) put(out) else w
}

# The value a report's card draws for an argument (`prm`, its parameter;
# `args`, the report's): its own, else the study's as the card says it
# (.tpl_arg_origin(): what tflspec filled from the study first), else the
# template's default.  A field's value coming back as drawn is no edit: a
# value of the study standard is never written into the report's args by
# the drawing alone (#751 item 2: it would stop following the standard).
.tpl_drawn_value <- function(p, output_id, args, prm) {
  if (prm$name %in% names(args)) return(args[[prm$name]])
  sv <- .tpl_study_value(p$spec$study, prm)
  if (is.null(sv)) {
    og <- .tpl_arg_origin(p$spec$study, prm, args, .tpl_filled(p, output_id))
    if (identical(og$from, "study")) sv <- og$study
  }
  sv %||% prm$default %||% .tpl_series_shown(p$spec$study, .tpl_of(p, output_id)$name, prm)
}

# The text a field of text shows for a value (the card's, tpl_widget());
# NULL: a field that is no text
.tpl_field_text <- function(x, type, prm) {
  switch(type,
         text = .tpl_show(x),
         r = .tpl_r_text(x),
         lines = .tpl_lines_text(x),
         list = .tpl_list_text(x, prm) %||% .tpl_yaml_block(x))
}

# The value a field shows for a `!series` default: the series' own (a
# table's rows show it themselves, light: tpl_widget())
.tpl_series_shown <- function(study, name, prm, ...) {
  if (length(prm$series) && !identical(.tpl_type(prm), "table")) .tpl_series_value(study, name, prm, ...)
}

# A template report as tflspec resolves it (tfl_resolve_output(); NULL when
# it cannot be).  Kept while it, the study and the study's copies of the
# templates are the same (a card's fields each ask it as they come back:
# .tpl_drawn_value()).
.tpl_resolved <- function(p, output_id) .tpl_resolve_kept(p$spec$outputs[[output_id]], p$spec$study)

# ... of a report `o` in `study` (kept also with no copy of the series)
.tpl_resolve_kept <- function(o, study) {
  if (is.null(o)) return(NULL)
  tryCatch(.resolved_kept(o, study, .series_copy_state(study$dir)), error = function(e) NULL)
}

# What tflspec filled in from the study for a template report: the
# template attribute of its resolved output (NULL: none, or an older
# tflspec)
.tpl_filled <- function(p, output_id) {
  a <- attr(.tpl_resolved(p, output_id), "template")
  if (is.null(a$study)) NULL else a
}

# A template report's analysis set, for its data step (#751 item 6): the
# report's own (as its data says it, .o_population()) and the analysis data the template
# makes with the population each has as tflspec resolves it (a template
# row's own, else the report's) -- a data frame id, from, population; NULL
# rows when it cannot be resolved
.tpl_pop_view <- function(p, output_id) {
  pid <- .o_population(p$spec$outputs[[output_id]])
  ad <- .tpl_resolved(p, output_id)$ard$analysis_data
  rows <- if (length(ad)) data.frame(
    id = vapply(ad, function(x) as.character(x$id %||% NA_character_)[1L], ""),
    from = vapply(ad, function(x) as.character(x$from %||% NA_character_)[1L], ""),
    population = vapply(ad, function(x) as.character(x$population %||% pid)[1L], ""),
    stringsAsFactors = FALSE)
  list(population = pid, rows = rows)
}

# Timings of a template report's opening, for a check (#440):
# options(tflplanner.tpl_trace = TRUE) prints each step's time since the
# report was asked for; options(tflplanner.tpl_slow = <seconds>) waits that
# long in each drawing step (a slow machine, to see that no other screen
# is drawn meanwhile)
.tpl_clock <- new.env()
.tpl_trace <- function(step, start = FALSE) {
  if (start) .tpl_clock$t0 <- Sys.time()
  slow <- getOption("tflplanner.tpl_slow", 0)
  if (is.numeric(slow) && slow > 0 && !start) Sys.sleep(slow)
  if (!isTRUE(getOption("tflplanner.tpl_trace"))) return(invisible())
  t0 <- .tpl_clock$t0 %||% Sys.time()
  message(sprintf("[tpl] %6.2f s  %s", as.numeric(difftime(Sys.time(), t0, units = "secs")), step))
}

# The verbs of the study standard's items a template report has, and of any
# the template adds after its call, as its program has them, in their order
# -- the cards shown with the report's own (one card an item, #440).  A
# template with `extends` (demog) has the study's items inside its call
# (`study = list(plan_x = ...)`, tflspec #780), the others as lines after it:
# the resolved output's template record (`$rest`, items not the report's own)
# says the first, the program's lines after the call the second.
.tpl_code_fns <- function(p, output_id) {
  sp <- tryCatch(.code_spec(p), error = function(e) NULL)
  o <- sp$outputs[[output_id]]
  if (is.null(o) || is.null(.tpl_spec_name(o))) return(character())
  res <- .tpl_resolve_kept(o, sp$study)
  code <- tryCatch(tflspec::tfl_content_code(res, study = .content_study(res, sp$study)),
                   error = function(e) character())
  in_call <- vapply(attr(res, "template")$rest %||% list(), function(it) {
    if (is.list(it) && !identical(it$from, "own") && is.character(it$fn) && length(it$fn) == 1L) it$fn else NA_character_
  }, "")
  at <- grep("(tpl_[A-Za-z0-9_]+|tfl_tpl)\\(", code)
  after <- character()
  if (length(at)) {
    rest <- code[seq_along(code) > at[1L]]
    m <- regmatches(rest, regexpr("^\\s*(plan_[A-Za-z0-9_]+)\\(", rest))
    after <- sub("\\($", "", trimws(m))
  }
  # (an item said both ways counts once; a verb the lines repeat stays twice)
  in_call <- in_call[!is.na(in_call)]
  fns <- c(in_call[!in_call %in% after], after)
  # (the study's items inside the call: only the plan verbs, as the lines are)
  fns[grepl("^plan_", fns)]
}
.tpl_spec_name <- function(o) {
  t <- o$template
  if (is.list(t) && !is.null(t$name)) t$name else NULL
}

# The function that makes a template's report, as one name whatever the
# template (#751 item 7; the template's own name is in the card beside it):
# a series template's program is the code tflspec resolves it to,
# tfl_template_resolve()
.tpl_call_name <- function(name) "tfl_template_resolve()"

# A template report made a code one (the template card's "Convert to
# code"): the template's items, with the study's defaults and the report's
# own over them (tflspec::tfl_template_to_spec()), written into the report;
# the planner.  One way: the template is no longer the report's.
.tpl_to_code <- function(p, id) {
  sp <- .code_spec(p)
  o <- sp$outputs[[id]]
  if (is.null(o) || !.names_template(o, sp$study$dir)) {
    stop(sprintf("%s is not a template report.", id), call. = FALSE)
  }
  # (as its file says it: a data step's conditions given as a list are one)
  f <- tempfile("tflplanner-output", fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  tflspec::tfl_write_output(tflspec::tfl_template_to_spec(o, sp$study), f)
  .spec_set_output(p, id, tflspec::tfl_read_output(f))
}

# A card's mark beside a value (the badge of where it is from, the list of
# the required ones empty): no part of the card's form.  A card that stays on
# the page gets the marks that differ by their `key` ("rp-tpl-marks"), so
# the field typed in is not drawn again for its own badge (#1529)
.tpl_mark <- function(key, ...) {
  shiny::tagList(shiny::HTML("<!--rpm-->"),
                 shiny::span(`data-rp-mark` = key, style = "display: contents", ...),
                 shiny::HTML("<!--/rpm-->"))
}

# A card's field with its place marked in the HTML by two comments, so that
# two drawings of the card can be compared but for the field's value
# (.tpl_card_but()).  `state`: what is around the value (its badge, its
# Revert ...), in the first comment.  Only a field that shows its new value
# as the user left it (`type`, .tpl_type()): a card with another edited is
# compared whole
.tpl_arg_plain <- c("text", "number", "flag", "choice", "choices", "var", "vars",
                    "chips", "levels", "pick", "picks", "r", "lines", "list")
.tpl_arg_marked <- function(ui, a, type, state) {
  if (!type %in% .tpl_arg_plain) return(ui)
  shiny::tagList(shiny::HTML(sprintf("<!--rpa:%s:%s-->", a, rlang::hash(state))), ui,
                 shiny::HTML(sprintf("<!--/rpa:%s-->", a)))
}
# A card's HTML without the fields of the arguments `a` (what is around them stays;
# NULL: with all of them), its marks (.tpl_mark()) and which of its folds are
# open: the page's own
.tpl_card_but <- function(html, a = NULL) {
  html <- gsub("(<details[^>]*?) open(=\"[^\"]*\")?(?=[ >])", "\\1", paste(html, collapse = "\n"), perl = TRUE)
  html <- gsub("(?s)<!--rpm-->.*?<!--/rpm-->", "", html, perl = TRUE)
  html <- gsub("rp-tpl-arg-row rp-tpl-missing", "rp-tpl-arg-row ", html, fixed = TRUE)
  for (one in unique(a)) {
    head <- sprintf("<!--rpa:%s:", one)
    from <- regexpr(head, html, fixed = TRUE)
    to <- regexpr(sprintf("<!--/rpa:%s-->", one), html, fixed = TRUE)
    # (the hash is 32 characters)
    if (from > 0L && to > 0L) html <- paste0(substr(html, 1L, from + nchar(head) + 31L), substring(html, to))
  }
  html
}

# Is what a card is drawn from (`was`, `now`: tpl_card_make()'s facts) the
# same but for the values of the arguments `a`?  A value apart, what says how
# its own field is drawn too: given "(none)" or taken out
.tpl_form_same <- function(was, now, a) {
  if (is.null(was)) return(FALSE)
  state <- function(x) lapply(a, function(one) {
    list(.is_unset(x$args[[one]]), is.null(.tpl_none_key(one, x$args, NULL, x$chg)))
  })
  less <- function(x) {
    x$args <- x$args[setdiff(names(x$args), a)]
    x$filled$study[a] <- NULL
    x$chg <- setdiff(x$chg, a)
    x
  }
  identical(state(was), state(now)) && identical(less(was), less(now))
}

# Are two cards, as tags (nothing made HTML yet), the same but for the field
# of the arguments `a`, for the marks and for which folds are open?  TRUE only when their HTML
# would be: everything a field shows -- its value, the choices it offers, its
# badge -- is in its tags.  FALSE is no answer: the HTML says (.tpl_card_but())
.tpl_card_same <- function(x, y, a = NULL) {
  if (identical(x, y)) return(TRUE)
  if (is.function(x) && is.function(y)) return(.tpl_hook_same(x, y))
  if (!is.list(x) || !is.list(y) || length(x) != length(y) || !identical(names(x), names(y)) ||
      !identical(class(x), class(y))) return(FALSE)
  # (the field between its two marks: the marks say what is around it)
  if (!is.null(a) && length(x) == 3L && is.character(x[[1L]]) && identical(x[[1L]], y[[1L]]) &&
      identical(x[[3L]], y[[3L]]) && any(startsWith(x[[1L]][1L], sprintf("<!--rpa:%s:", a)))) return(TRUE)
  if (inherits(x, "shiny.tag") && identical(x$name, "details") && identical(y$name, "details")) {
    x$attribs$open <- NULL
    y$attribs$open <- NULL
    if (length(x$attribs) != length(y$attribs)) return(FALSE)
  }
  if (inherits(x, "shiny.tag")) {
    mark <- x$attribs[["data-rp-mark"]]
    if (!is.null(mark) && identical(mark, y$attribs[["data-rp-mark"]])) return(TRUE)
    x <- .tpl_row_unmarked(x)
    y <- .tpl_row_unmarked(y)
  }
  for (i in seq_along(x)) if (!.tpl_card_same(x[[i]], y[[i]], a)) return(FALSE)
  TRUE
}

# an argument's row without the mark of a required value still empty
.tpl_row_unmarked <- function(x) {
  if (identical(x$attribs$class, "rp-tpl-arg-row rp-tpl-missing")) x$attribs$class <- "rp-tpl-arg-row "
  x
}

# bslib puts functions of its own in a card (its style sheet, the Bootstrap
# version it asks for), made anew at each call: the same when their code and
# the plain values they were made with are.  Another package's: not said
.tpl_hook_same <- function(x, y) {
  ns <- asNamespace("bslib")
  if (is.primitive(x) || is.primitive(y) || !identical(topenv(environment(x)), ns) ||
      !identical(topenv(environment(y)), ns) || !identical(x, y, ignore.environment = TRUE)) return(FALSE)
  made <- function(f) {
    e <- environment(f)
    Filter(is.atomic, mget(sort(ls(e)), envir = e))
  }
  identical(environment(x), environment(y)) || identical(made(x), made(y))
}

# A value a field says that is not its current one but is one a write of it
# replaced within `window` seconds: a field drawn from an older card saying
# its old value back, not an edit.  `past`: data frame of v (the values) and
# t (their times, seconds); `val`, `now` likewise.  (A write's say-back came
# 2-6 s after it when measured; 15 s is the margin; the tests, which run on
# machines that take longer, widen it with option tflplanner.tpl_stale_window.)
.tpl_stale_say <- function(val, past, now,
                           window = getOption("tflplanner.tpl_stale_window",
                                              15)) {
  if (is.null(past) || !nrow(past)) return(FALSE)
  any(past$v == val & now - past$t <= window)
}

# ---- the data view: what the code of the report's data rows makes ---------
#
# A template report's Data tab (#1234), the first of its preview: the code
# that makes the report's data rows, wherever tflspec writes it -- the
# section of its programs (the report's, its ARD's) that assigns the rows'
# ids (.data_rows_code()) -- and the datasets it makes, each with its rows,
# subjects and first rows.  The program is run as it runs, up to the end of
# those sections: in another R, from the study folder.  `sfx`: the kind's
# ("", "_lf", "_fig"; an output id is in the page once).
# A report's output written as its YAML file is (the text; the error's
# message when it cannot be)
.yaml_of_output <- function(x) tryCatch({
  f <- tempfile("tflplanner-tpl", fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  tflspec::tfl_write_output(x, f)
  paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
}, error = function(e) conditionMessage(e))

# A SPEC's YAML text as the SPEC tab shows it (#1290): a key whose value is
# empty -- [], {}, ~, null, '', "" -- left out, and then a key whose items
# were all left out, until none is (the file itself is as written).  A
# list's item is kept (`- x: []`: the list would change)
.yaml_drop_empty <- function(text) {
  l <- strsplit(paste(text, collapse = "\n"), "\n", fixed = TRUE)[[1L]]
  key <- "^( *)[^ #-][^:#]*:"
  ind <- function(x) nchar(sub("^( *).*", "\\1", x))
  repeat {
    drop <- logical(length(l))
    # (a block scalar's lines, `key: |`, are text: never read as keys)
    text_at <- -1L
    for (i in seq_along(l)) {
      if (text_at >= 0L) {
        if (!nzchar(trimws(l[i])) || ind(l[i]) > text_at) next
        text_at <- -1L
      }
      if (grepl(":\\s*[|>][-+0-9]*\\s*$", l[i])) {
        text_at <- ind(l[i])
        next
      }
      if (!grepl(key, l[i])) next
      v <- trimws(sub(paste0(key, "(.*)$"), "\\2", l[i]))
      if (v %in% c("[]", "{}", "~", "null", "''", "\"\"")) {
        drop[i] <- TRUE
      } else if (!nzchar(v)) {
        nx <- which(nzchar(trimws(l)) & seq_along(l) > i)[1L]
        under <- !is.na(nx) && (ind(l[nx]) > ind(l[i]) ||
                                  (ind(l[nx]) == ind(l[i]) && grepl("^ *- ", l[nx])))
        drop[i] <- !under
      }
    }
    if (!any(drop)) break
    l <- l[!drop]
  }
  paste(l, collapse = "\n")
}

# A template report's SPEC, read only (#1290): its file `where`, its YAML
# as written and, when it can be, `expanded` with its template, each with
# a button that copies it (the edits are the cards') -- a step's part in
# its SPEC tab (4-1-2-3), the whole in a dialog (4-1-2-4).  `key`: the
# blocks' ids' end (one per place they are in the page)
.tpl_spec_view <- function(where, written, expanded = NULL, t = tr, key = "") {
  block <- function(id, head, text) shiny::tagList(
    shiny::div(
      class = "d-flex align-items-center gap-2 mt-2 mb-1",
      shiny::h6(class = "small fw-bold m-0", head),
      shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary py-0 rp-copy-pre",
                         `data-copy-pre` = id, `data-copied` = t("Copied"), t("Copy the text"))),
    shiny::div(class = "rp-code", shiny::tags$pre(id = id, class = "small rp-flow", text)))
  shiny::tagList(
    shiny::p(class = "small text-muted mb-1", shiny::code(where), " ",
             t("Read only: a change is made on the cards.")),
    # (its empty keys left out: what is shown is what is copied)
    block(paste0("tpl_spec_written", key), t("As written"), .yaml_drop_empty(written)),
    if (!is.null(expanded)) block(paste0("tpl_spec_expanded", key), t("Expanded (read only)"),
                                  .yaml_drop_empty(expanded)))
}

# A step's part of a template report's SPEC (4-1-2-3): of output `o` as
# written, the template's arguments of the step (.tpl_arg_section()) and
# the report's own items of it; of `expanded` (tfl_template_to_spec()),
# the step's items -- data: its data rows and analysis data; ard: its
# analyses; content: its content and codelists.  Each keeps the report's
# id, kind and label (a YAML file of its own).
.tpl_step_spec <- function(o, expanded, step) {
  keys <- list(data = "data", ard = "ard", content = c("content", "codelists"))[[step]]
  head <- c("id", "kind", "label")
  tp <- o$template
  args <- tp$args
  if (length(args)) {
    sec <- vapply(names(args), function(a) .tpl_arg_section(tp$name, a) %||% NA_character_, "")
    args <- args[sec %in% step]
  }
  u <- unclass(o)
  written <- c(u[intersect(head, names(u))],
               list(template = c(list(name = tp$name), if (length(args)) list(args = args))),
               Filter(length, u[intersect(setdiff(keys, "ard"), names(u))]))
  ex <- NULL
  if (!is.null(expanded)) {
    part <- switch(step,
                   data = c(unclass(expanded)["data"], list(ard = expanded$ard["analysis_data"])),
                   ard = list(ard = expanded$ard["analyses"]),
                   unclass(expanded)[keys])
    part <- Filter(function(v) length(v) && !(is.list(v) && all(vapply(v, is.null, NA))), part)
    ex <- structure(c(unclass(expanded)[intersect(head, names(expanded))], part), class = class(expanded))
  }
  list(written = structure(written, class = class(o)), expanded = ex)
}

# A template report's parts of SPEC | R code | Result (result_tabs_ui(),
# #1290, 4-1-2-3/4-1-2-5) for the data and analysis steps -- the content
# step's are the report's own (.rp-at-content).  SPEC: the step's part of
# the report's SPEC (any step, the server's); R code: the data part, the
# analysis program; Result: the datasets the data part makes, the objects
# the analysis program made -- each one at a time (.tpl_objs_ui()).
# `sfx`: the pane's (a table's "", a listing's "_lf", a figure's "_fig").
.tpl_step_tabs <- function(sfx, lang = "en") {
  o <- function(id) paste0(id, sfx)
  list(
    spec = shiny::div(class = "rp-tpl-only", shiny::uiOutput(o("tpl_step_spec"))),
    code = shiny::tagList(
      shiny::div(class = "rp-at-data",
                 shiny::uiOutput(o("tpl_data_head")),
                 shiny::div(class = "rp-data-code", code_view(o("tpl_data_code"), lang))),
      shiny::div(class = "rp-at-ard",
                 shiny::uiOutput(o("tpl_ard_code_head")),
                 code_view(o("tpl_ard_code"), lang))),
    result = shiny::tagList(
      shiny::div(
        class = "rp-at-data",
        shiny::div(
          class = "d-flex flex-wrap gap-2 align-items-center mb-1",
          shiny::h6(class = "small fw-bold m-0", tr("The datasets it makes", lang)),
          .btn(o("tpl_data_again"), tr("Make them again", lang),
               class = "btn-sm btn-outline-secondary py-0")),
        shiny::uiOutput(o("tpl_data_sets"))),
      shiny::div(class = "rp-at-ard", shiny::uiOutput(o("tpl_ard_pane")))))
}

# The code of a report's data rows in its programs: of `programs` (each its
# lines, in order: the report's, its ARD's), the first one with sections --
# its `# ---- ` headings -- that assign one of the rows' `ids`; the sections
# from the first to the last that do, up to where the report's ARD is read
# (a figure's section goes on with it and the drawing: the next steps', and
# an ARD not made again yet stops them).  `lines`: those; `run`: the
# program up to their end (what they need runs before them); `start`: the
# line of `run` they start at; `program`: its index.  NULL when none
# assigns one.
.data_rows_code <- function(programs, ids) {
  ids <- unique(as.character(ids))
  ids <- ids[!is.na(ids) & nzchar(ids)]
  if (!length(ids)) return(NULL)
  pat <- paste0("^\\s*(", paste(gsub("([.])", "\\\\\\1", ids), collapse = "|"), ")\\s*(<-|=)")
  for (k in seq_along(programs)) {
    l <- as.character(unlist(strsplit(paste(programs[[k]], collapse = "\n"), "\n", fixed = TRUE)))
    h <- grep("^# ---- ", l)
    if (!length(h)) next
    ends <- c(h[-1L] - 1L, length(l))
    hit <- which(vapply(seq_along(h), function(i) any(grepl(pat, l[h[i]:ends[i]], perl = TRUE)), NA))
    if (!length(hit)) next
    a <- h[hit[1L]]
    b <- .data_part_end(l, h[max(hit)], ends[max(hit)], ids)
    while (b > a && !nzchar(trimws(l[b]))) b <- b - 1L
    return(list(lines = l[a:b], run = l[seq_len(b)], start = a, program = k))
  }
  NULL
}

# The last line of the data part in lines `from` to `to` of `l`: the end of
# the statement before the first that reads an ARD (read_ard()) after the
# last that assigns one of `ids`; `to` when none does or they cannot be parsed
.data_part_end <- function(l, from, to, ids) {
  e <- tryCatch(parse(text = l[from:to], keep.source = TRUE), error = function(e) NULL)
  is_row <- vapply(as.list(e), function(x) {
    is.call(x) && as.character(x[[1L]])[1L] %in% c("<-", "=") && is.name(x[[2L]]) && as.character(x[[2L]]) %in% ids
  }, NA)
  if (!any(is_row)) return(to)
  ard <- vapply(as.list(e), function(x) "read_ard" %in% all.names(x), NA)
  cut <- which(ard & seq_along(ard) > max(which(is_row)))
  if (!length(cut)) return(to)
  from - 1L + as.integer(attr(e, "srcref")[[cut[[1L]] - 1L]])[3L]
}

# Whether code `lines` name object `name` (as a whole word, not in a comment)
.code_names <- function(lines, name) {
  code <- sub("#.*$", "", as.character(lines))
  rx <- paste0("(^|[^A-Za-z0-9._])", gsub("([.])", "\\\\\\1", name), "($|[^A-Za-z0-9._])")
  any(grepl(rx, code, perl = TRUE))
}

# The objects a piece of code assigns at its top level (`x <- ...`), in order
.code_targets <- function(lines) {
  m <- regmatches(lines, regexec("^([A-Za-z.][A-Za-z0-9._]*)\\s*(<-|=)", lines))
  unique(vapply(Filter(length, m), `[[`, "", 2L))
}

# The setup files ONE report's code `run` sources, by the paths it sources them
# at (each its lines), as a save would write them now -- the saved ones may be
# older than the study's data.  The study's setup and the helpers; the figures'
# file only when `run` sources it, with this report's packages alone: no other
# figure's program is made (a save, and a run of all, write it for every figure:
# .fig_setup_code()).  `kept`: an environment of the caller's, where the files
# stay until the study, the company's standards or the code options change.
# One that cannot be written: none of them (list()), the saved ones run and the
# save says why.
.report_setup_files <- function(p, meta, output_id, run, kept = new.env(parent = emptyenv())) {
  key <- list(p, meta, company_standards(), .code_context$opts)
  if (!identical(kept$key, key)) {
    kept$key <- key
    kept$files <- list()
  }
  made <- function(name, path, code) {
    if (is.null(kept$files[[name]])) {
      kept$files[[name]] <- tryCatch(stats::setNames(list(.with_study_code(code())), path),
                                     error = function(e) FALSE)
    }
    kept$files[[name]]
  }
  f <- list(
    made("study", .study_setup_path(), function() {
      i <- .study_setup_inputs(p)
      study_setup_code(meta, study = i$study, ard = i$ard, setup = i$setup)
    }),
    made("helpers", .study_helpers_path(), study_helpers_code),
    if (any(grepl(.fig_setup_path(), run, fixed = TRUE))) {
      made(paste("fig", output_id), .fig_setup_path(), function() .fig_setup_code(p, output_id))
    })
  if (any(vapply(f, isFALSE, NA))) list() else do.call(c, f)
}

# The datasets a report's data rows' code makes: `run` (the program up to
# the end of that code) run as the program runs -- in another R, from the
# study folder -- and each data frame `targets` names, as list(rows,
# columns, subjects, head); `error`: why it stopped (the ones made before
# are kept).  `data`: the study's datasets as the app's previews read them
# (by their names in the code, `adtte`), put in before line `at` of `run`
# (where the data rows' code starts) for those the lines before it have
# not made: the study's setup as saved may be older than its data catalog,
# and the preview draws from the catalog's data -- so does this.
# `setup`: the setup files as the app writes them now (a list by the path
# the programs source them at, programs/study_setup.R ...: each its lines),
# sourced in place of the files saved -- what a save would write, the
# figures' packages of fig_setup.R too.
# Started here, not waited for (8-7-7-1): .report_data_glance_end() gives the
# result once .rscript_going(<its> $w) is FALSE.  NULL: nothing to run.
.report_data_glance_start <- function(study, output_id, run, targets, data = list(), at = 1L,
                                      setup = list(), timeout = 120) {
  if (!length(run)) return(NULL)
  tmp <- tempfile("tflplanner-data-")
  dir.create(tmp)
  q <- function(x) encodeString(normalizePath(x, "/", FALSE), quote = "\"")
  if (length(data)) {
    f_data <- file.path(tmp, "data.rds")
    saveRDS(data, f_data)
    put <- paste0(".tfl_pv <- readRDS(", q(f_data), "); for (.n in names(.tfl_pv)) ",
                  "if (!exists(.n, envir = globalenv(), inherits = FALSE)) ",
                  "assign(.n, .tfl_pv[[.n]], envir = globalenv()); rm(.tfl_pv, .n)")
    at <- max(1L, min(as.integer(at), length(run) + 1L))
    run <- append(run, put, after = at - 1L)
  }
  # (the setup files as the app writes them now: the program's source()
  # of one of them reads it)
  setup <- Filter(length, setup)
  map <- if (length(setup)) {
    files <- file.path(tmp, sprintf("setup_%d.R", seq_along(setup)))
    for (i in seq_along(setup)) writeLines(enc2utf8(as.character(setup[[i]])), files[[i]], useBytes = TRUE)
    c(paste0(".tfl_setup_now <- c(", paste(sprintf("%s = %s", encodeString(names(setup), quote = "\""),
                                                    vapply(files, q, "")), collapse = ", "), ")"),
      "source <- function(file, ...) {",
      "  now <- if (is.character(file) && length(file) == 1L) .tfl_setup_now[file] else NA",
      "  base::source(if (!is.na(now)) now else file, ...)",
      "}")
  }
  f_code <- file.path(tmp, "data.R")
  # (the report's id first, as its program has it)
  writeLines(enc2utf8(c(map, .report_id_line(output_id), run)), f_code, useBytes = TRUE)
  f_helpers <- file.path(tmp, "study_helpers.R")
  writeLines(tflspec::tfl_helpers_code(), f_helpers)
  f_out <- file.path(tmp, "out.rds")
  key <- tryCatch(.adata_subject_key(study$planner), error = function(e) "USUBJID")
  vec <- function(x) paste0("c(", paste(encodeString(as.character(x), quote = "\""), collapse = ", "), ")")
  script <- c(
    "suppressPackageStartupMessages(library(rtfreporter))",
    paste0("sys.source(", q(f_helpers), ", envir = globalenv())"),
    ".err <- tryCatch({",
    paste0("  eval(parse(", q(f_code), ", encoding = \"UTF-8\"), envir = globalenv())"),
    "  NULL",
    "}, error = function(e) conditionMessage(e))",
    paste0(".key <- ", encodeString(as.character(key)[1L], quote = "\"")),
    paste0(".obj <- lapply(stats::setNames(nm = ", vec(targets), "), function(n) {"),
    "  x <- get0(n, envir = globalenv(), inherits = FALSE)",
    "  if (!is.data.frame(x)) return(NULL)",
    "  list(rows = nrow(x), columns = ncol(x),",
    "       subjects = if (.key %in% names(x)) length(unique(x[[.key]])) else NA_integer_,",
    "       head = as.data.frame(utils::head(x, 10L)))",
    "})",
    paste0("saveRDS(list(objects = Filter(Negate(is.null), .obj), error = .err), ", q(f_out), ")"))
  w <- tryCatch(.rscript_start(script, study$path, timeout, file = file.path(tmp, "run.R")), error = function(e) {
    unlink(tmp, recursive = TRUE)
    stop(e)
  })
  list(w = w, tmp = tmp, out = f_out)
}

# ... stopped at the session's end: its files gone (the study's data among
# them), no next R started
.report_data_glance_drop <- function(job) {
  try(job$w$p$kill(), silent = TRUE)
  unlink(c(job$tmp, job$w$out, job$w$boot), recursive = TRUE)
}

# ... its result; one still running is stopped
.report_data_glance_end <- function(job) {
  if (is.null(job)) return(list(objects = list(), error = NULL))
  on.exit(unlink(job$tmp, recursive = TRUE), add = TRUE)
  px <- .rscript_end(job$w)
  # (a file cut short by a stop is no result)
  if (isTRUE(px$timeout) || !file.exists(job$out)) {
    why <- .first_error(px$stdout)
    return(list(objects = list(), error = if (is.na(why)) tr("The data part did not run.") else why))
  }
  readRDS(job$out)
}

# A figure's pages: the plots of a list of them (one a page, as its program
# writes them), else the one figure as it is (a patchwork is a list too, and
# one figure)
.fig_page_list <- function(g) {
  if (is.list(g) && !is.object(g) && length(g)) unname(g) else list(g)
}

# The datasets of .report_data_glance() as the data step's result shows
# them: one at a time (.tpl_objs_ui(), `key`), its name, its rows and
# subjects, its first rows; why the code stopped, a note above them
.tpl_data_sets_ui <- function(res, t = tr, key = "data") {
  if (is.null(res)) {
    return(shiny::p(class = "small text-muted", t("The datasets are made when this tab is open, after an edit.")))
  }
  # (being made in the background: the ones made before stay, said so)
  now <- if (isTRUE(res$making)) shiny::p(class = "small text-muted mb-2", t("Making the datasets \u2026"))
  err <- if (!is.null(res$error)) {
    shiny::p(class = "small text-muted rp-data-note mb-2",
             t("The data rows could not be made here:"), " ",
             if (length(res$error) == 1L) res$error else
               shiny::tags$ul(class = "mb-0", lapply(res$error, shiny::tags$li)))
  }
  obj <- res$objects
  if (!length(obj)) {
    return(shiny::tagList(now, err, if (is.null(now)) shiny::p(class = "small text-muted", t("It makes no dataset."))))
  }
  shiny::tagList(now, err, .tpl_objs_ui(key, Map(function(nm, o) .tpl_obj_body(nm, o, t), names(obj), obj), t))
}
