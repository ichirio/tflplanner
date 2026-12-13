# Test-only: a study's own copy of a series, in the layout tflspec reads
#
#   <study>/spec/series/<series>/series.yml
#   <study>/spec/series/<series>/templates/<name>.yml
#
# Making the copy is tflplanner's work (tflplanner::tfl_copy_templates()); the
# tests here only need a study that has one.  This writes no copied.yml,
# because tflspec never reads it.  A file the study has already is kept.

# the template ids "<series>/<name>" the report SPECs of a study name
# (`template: {name: s/t}` anywhere in <spec>/outputs/**.yml)
used_series_templates <- function(study_dir) {
  spec <- dirname(tflspec:::.study_series_root(study_dir))
  files <- list.files(file.path(spec, "outputs"), "[.]yml$", recursive = TRUE, full.names = TRUE)
  found <- character()
  walk <- function(v) {
    if (!is.list(v)) return(invisible())
    tp <- if (!is.null(names(v)) && "template" %in% names(v)) v[["template"]]
    # (one name, or several: [<series>/standard_letter, <series>/standard_table_style])
    nm <- if (is.list(tp)) unlist(tp$name, use.names = FALSE)
    if (is.character(nm) && length(nm) && all(grepl("^[^/]+/[^/]+$", nm))) found <<- c(found, nm)
    for (e in v) walk(e)
    invisible()
  }
  for (f in files) walk(tflspec:::.series_read_yaml(f))
  unique(found)
}

# Copies series.yml (once) and templates into the study.
#   templates  ids "<series>/<name>"; NULL: the ones the reports name (none
#              when `series` is given)
#   series     series names copied whole, every template of each
#   dir        a folder of series, looked in first, as tfl_series_dir() does
# Gives, invisibly, the copied template ids.
copy_series_templates <- function(study_dir, templates = NULL, dir = NULL, series = NULL) {
  root <- tflspec:::.study_series_root(study_dir)
  if (is.null(templates) && is.null(series)) templates <- used_series_templates(study_dir)
  # (a report's several templates, "<series>/<a>+<b>": each one)
  ids <- unlist(lapply(as.character(templates), tflspec:::.tpl_name_parts), use.names = FALSE)
  for (s in series) {
    from <- tflspec::tfl_series_dir(s, dir)
    ids <- c(ids, paste0(s, "/", sub("[.]yml$", "", list.files(file.path(from, "templates"), "[.]yml$"))))
  }
  ids <- unique(ids)
  for (s in unique(c(series, sub("/.*$", "", ids)))) {
    from <- tflspec::tfl_series_dir(s, dir)
    to <- file.path(root, s)
    dir.create(file.path(to, "templates"), recursive = TRUE, showWarnings = FALSE)
    if (!file.exists(file.path(to, "series.yml"))) {
      stopifnot(file.copy(file.path(from, "series.yml"), file.path(to, "series.yml")))
      # (the series' own R functions, R/ beside series.yml (tflspec#1096),
      # with the series.yml that names their package: else study_setup.R
      # attaches the package)
      if (dir.exists(file.path(from, "R"))) stopifnot(file.copy(file.path(from, "R"), to, recursive = TRUE))
      # (the series' part files beside series.yml, as tfl_copy_templates()
      # takes them: canon 12-09, 12-12)
      parts <- file.path(from, .copy_part_files)
      parts <- parts[file.exists(parts)]
      if (length(parts)) stopifnot(all(file.copy(parts, to)))
    }
  }
  # (each template with the definitions it extends: its chain is read in
  # the study's copy, the series closed)
  todo <- ids
  while (length(todo)) {
    id <- todo[[1L]]
    todo <- todo[-1L]
    s <- sub("/.*$", "", id)
    f <- paste0(sub("^.*/", "", id), ".yml")
    src <- file.path(tflspec::tfl_series_dir(s, dir), "templates", f)
    stopifnot(file.exists(src))
    dest <- file.path(root, s, "templates", f)
    if (!file.exists(dest)) stopifnot(file.copy(src, dest))
    # (extends: one name, or a list of them: [a, b])
    p <- sub("^extends:[ ]*", "", grep("^extends:", readLines(src, warn = FALSE), value = TRUE))
    p <- trimws(unlist(strsplit(gsub("[][]", "", p), ",")))
    p <- p[nzchar(p)]
    if (length(p)) todo <- c(todo, paste0(s, "/", p))
  }
  invisible(ids)
}

# A folder of series (<dir>/tflspec_v1/...) for copy_series_templates(dir =):
# the INSTALLED tflspec's tflspec_v1 as it is now (so the part files and the
# templates never drift from tflspec), with the few templates of the committed
# overlay fixtures/ai-init laid over it.  The overlay is what tfl_ai_study_init()
# wrote before plan 23 P4: a standard_table_style whose cards are normalize_ard,
# cells, stub, blanks with a one-line header, and the pages (standard_*,
# small_*) with their one-line header and footer; the golden files keep it.
# Removed when `env` ends.
ai_init_series_dir <- function(env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  to <- file.path(root, "tflspec_v1")
  stopifnot(file.copy(system.file("series", "tflspec_v1", package = "tflspec", mustWork = TRUE),
                      root, recursive = TRUE))
  over <- list.files(testthat::test_path("fixtures", "ai-init", "series", "tflspec_v1", "templates"),
                     full.names = TRUE)
  stopifnot(length(over) > 0L, all(file.copy(over, file.path(to, "templates"), overwrite = TRUE)))
  root
}

# A copy of tflspec_v1 that writes its own page and cards (ai_init_series_dir()),
# the package's other templates beside it.  A study tfl_ai_study_init() makes
# now takes the series' page as copied (canon 582c662)
copy_init_series <- function(study_dir) {
  copy_series_templates(study_dir, series = "tflspec_v1", dir = ai_init_series_dir())
}

# The same series as the study's own copy, whole (spec/series/tflspec_v1)
place_init_series <- function(study_dir) {
  to <- file.path(study_dir, "spec", "series")
  dir.create(to, recursive = TRUE, showWarnings = FALSE)
  stopifnot(file.copy(file.path(ai_init_series_dir(), "tflspec_v1"), to, recursive = TRUE))
  invisible(to)
}

# A temporary folder (removed when `env` ends) that holds the study's copy of
# `series`: a folder tfl_yaml_from_sheets() writes into
series_tempdir <- function(series = "tflspec_v1", env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  copy_series_templates(d, series = series)
  d
}

# Sets values in the `values:` block of the study's copy of a series (a NULL
# removes the key); the rest of the file stays as it is.
set_series_values <- function(study_dir, series, values) {
  f <- file.path(tflspec:::.study_series_root(study_dir), series, "series.yml")
  lines <- readLines(f, warn = FALSE, encoding = "UTF-8")
  at <- grep("^values:", lines)[[1L]]
  top <- which(grepl("^[^[:space:]#]", lines) & seq_along(lines) > at)
  end <- if (length(top)) top[[1L]] - 1L else length(lines)
  cur <- yaml::yaml.load(paste(lines, collapse = "\n"),
                         handlers = tflspec:::.yaml_handlers())$values
  if (is.null(cur)) cur <- list()
  for (k in names(values)) cur[k] <- list(values[[k]])
  cur <- cur[!vapply(cur, is.null, NA)]
  block <- if (length(cur)) c("values:", paste0("  ", strsplit(
    sub("\n$", "", yaml::as.yaml(cur, handlers = list(logical = function(x) structure(tolower(as.character(x)), class = "verbatim")))), "\n")[[1L]])) else "values: {}"
  writeLines(c(lines[seq_len(at - 1L)], block, if (end < length(lines)) lines[(end + 1L):length(lines)]),
             f, useBytes = TRUE)
  invisible(f)
}

# (a test helper: the copy of a series is edited by hand, as a user does)
# Cards a style holds, each modifier with its `id:` (a report's card of the
# same id replaces it: R/tpl_chain.R .cards_over()): its function without
# `plan_`, `_2` ... for a second; a creator takes none
series_card_ids <- function(items) {
  creators <- tflspec:::.tpl_creators()
  seen <- character()
  lapply(items, function(it) {
    if (it$fn %in% creators || !is.null(it[["id"]])) return(it)
    base <- sub("^plan_", "", it$fn)
    k <- sum(seen == base) + 1L
    seen <<- c(seen, base)
    it$id <- if (k == 1L) base else paste0(base, "_", k)
    it
  })
}

# Sets the top-level `key` of the study's copy of a style
# (`<to>/spec/series/<series>/templates/<style>.yml`) to `value`, the rest
# of the file as it is; the file's path, written.  A style the copy has
# not got stops: the copy is tflplanner's (tfl_copy_templates())
series_style_put <- function(to, series, style, key, value) {
  f <- file.path(tflspec:::.study_series_root(to), series, "templates", paste0(style, ".yml"))
  if (!file.exists(f)) {
    stop(sprintf("the study's copy of %s has no %s (%s)", series, style, f), call. = FALSE)
  }
  lines <- readLines(f, warn = FALSE, encoding = "UTF-8")
  at <- grep(paste0("^", key, ":"), lines)
  block <- strsplit(sub("\n$", "", yaml::as.yaml(stats::setNames(list(value), key),
                                                  indent.mapping.sequence = TRUE,
                                                  handlers = tflspec:::.yaml_out_handlers())), "\n")[[1L]]
  if (length(at)) {
    at <- at[[1L]]
    top <- which(grepl("^[^[:space:]#]", lines) & seq_along(lines) > at)
    end <- if (length(top)) top[[1L]] - 1L else length(lines)
    # (a comment above the next key stays with it)
    while (end > at && grepl("^(#|[[:space:]]*$)", lines[end])) end <- end - 1L
    lines <- c(lines[seq_len(at - 1L)], block, if (end < length(lines)) lines[(end + 1L):length(lines)])
  } else {
    lines <- c(lines, block)
  }
  writeLines(enc2utf8(lines), f, useBytes = TRUE)
  f
}

# The study's default cards, as the copied series carries them (plan 23 P4):
# `lines` are what spec/defaults.yml `content: defaults:` held (the item lines
# `- plan_x: {...}`, at any indent), appended to the copy's `<template>.yml`
# `content:` with an `id:` each (the verb's name, numbered when it comes
# twice) but a creator's (normalize_ard, table_plan ...: a creator takes none).
# A card the copy already writes for one of those verbs (the series' look,
# standard_table_style's cells / stub / blanks) is replaced: the lines are the
# study's own cards for them.
set_series_cards <- function(study_dir, lines, series = "tflspec_v1", template = "standard_table_style") {
  f <- file.path(tflspec:::.study_series_root(study_dir), series, "templates", paste0(template, ".yml"))
  stopifnot(file.exists(f))
  lines <- lines[!grepl("^[[:space:]]*(content:|defaults:)[[:space:]]*$", lines)]
  ind <- nchar(sub("[^ ].*$", "", lines[grepl("^[[:space:]]*- ", lines)][1L]))
  items <- list()
  for (l in lines) {
    if (grepl(sprintf("^ {%d}- ", ind), l)) items[[length(items) + 1L]] <- l else
      items[[length(items)]] <- c(items[[length(items)]], l)
  }
  seen <- character()
  out <- unlist(lapply(items, function(it) {
    fn <- regmatches(it[1L], regexpr("[A-Za-z_.]+(?=:)", it[1L], perl = TRUE))
    id <- if (fn %in% seen) paste0(fn, length(seen[seen == fn]) + 1L) else fn
    seen <<- c(seen, fn)
    # (the card at the file's indent, its `id:` beside its verb)
    c(paste0("  ", substring(it, ind + 1L)),
      if (!fn %in% tflspec:::.tpl_creators()) paste0("    id: ", id))
  }))
  fns <- vapply(items, function(it) regmatches(it[1L], regexpr("[A-Za-z_.]+(?=:)", it[1L], perl = TRUE)), "")
  y <- drop_series_cards(readLines(f, warn = FALSE, encoding = "UTF-8"), fns)
  if (!any(grepl("^content:", y))) y <- c(y, "content:")
  writeLines(c(y, out), f, useBytes = TRUE)
  invisible(f)
}

# A template file's lines without its `content:` cards of the verbs `fns`
# (all its cards, and `content:` itself, when `fns` is NULL)
drop_series_cards <- function(y, fns = NULL) {
  at <- match(TRUE, grepl("^content:", y))
  if (is.na(at)) return(y)
  rest <- y[-seq_len(at)]
  n <- match(TRUE, !grepl("^(  |$)", rest))
  if (is.na(n)) n <- length(rest) + 1L
  body <- rest[seq_len(n - 1L)]
  after <- rest[-seq_len(n - 1L)]
  if (is.null(fns)) return(c(y[seq_len(at - 1L)], after))
  grp <- cumsum(grepl("^  - ", body))
  keep <- unlist(lapply(split(body, grp), function(it) {
    keys <- sub("^ *(- )?([A-Za-z_.]+):.*$", "\\2", it[grepl("^ *(- )?[A-Za-z_.]+:", it)])
    if (any(keys %in% fns)) character() else it
  }), use.names = FALSE)
  c(y[seq_len(at)], keep, after)
}

# A study whose copy of the series writes no cards (its standard_table_style's
# look taken away): a report on it is as its template writes it
clear_series_cards <- function(study_dir, series = "tflspec_v1", template = "standard_table_style") {
  f <- file.path(tflspec:::.study_series_root(study_dir), series, "templates", paste0(template, ".yml"))
  stopifnot(file.exists(f))
  writeLines(drop_series_cards(readLines(f, warn = FALSE, encoding = "UTF-8")), f, useBytes = TRUE)
  invisible(f)
}

# Sets the `page:` of the study's copy of a style (`standard` by default) to
# `page` (a list, as a report's page is written); the rest of the file is the
# definition's name and label.
set_series_page <- function(study_dir, page, series = "tflspec_v1", template = "standard_letter") {
  if (!length(page)) page <- stats::setNames(list(), character())
  f <- file.path(tflspec:::.study_series_root(study_dir), series, "templates", paste0(template, ".yml"))
  old <- tflspec:::.series_read_yaml(f)
  y <- list(name = old$name, label = old$label, extends = old$extends, page = page)
  txt <- yaml::as.yaml(Filter(Negate(is.null), y), indent.mapping.sequence = TRUE,
                       handlers = tflspec:::.yaml_out_handlers())
  writeLines(strsplit(sub("[[:space:]]+$", "", txt), "\n")[[1L]], f, useBytes = TRUE)
  invisible(f)
}

# A study (read) of a temporary folder with its copy of tflspec_v1, whose
# `standard` style's `page:` is `page` when it is given, and its study.yml's
# `tokens` / `settings`.  The setup and the programs read the page from the
# copy (plan 23): the tests that said a page in memory say it here.
series_study <- function(page = NULL, tokens = list(), settings = list(), env = parent.frame(),
                         study_id = "S-1", cards = TRUE) {
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  y <- Filter(length, list(study_id = study_id, tokens = tokens, settings = settings))
  write_study_yml(d, strsplit(sub("[[:space:]]+$", "", yaml::as.yaml(y, handlers = tflspec:::.yaml_out_handlers())),
                              "\n")[[1L]])
  copy_series_templates(d, series = "tflspec_v1")
  if (!is.null(page)) set_series_page(d, page)
  if (!cards) clear_series_cards(d)
  tflspec::tfl_read_study_spec(d)
}

# Lays the series copy of the study `from` into the study `to`, file for file.
# A convert writes no series copy (the sheets hold reports only, #1078), so the
# study a round trip is checked against keeps the copy the source had: the
# test gives the look through the copy, as a user edits it.
copy_series_from <- function(from, to) {
  rf <- tflspec:::.study_series_root(from)
  rt <- tflspec:::.study_series_root(to)
  for (f in list.files(rf, recursive = TRUE, all.files = TRUE)) {
    dir.create(dirname(file.path(rt, f)), recursive = TRUE, showWarnings = FALSE)
    file.copy(file.path(rf, f), file.path(rt, f), overwrite = TRUE)
  }
  invisible(rt)
}

# A study whose copy of tflspec_v1 adds a style only there (`compact`, a page
# that extends standard_table_style): the package's series has none of that name, so
# only a reader that looks in the study's copy sees it as a style (spec-v3
# pre-merge review item 11).  Gives the study folder.
local_study_with_style <- function(env = parent.frame()) {
  st <- withr::local_tempdir("sty", .local_envir = env)
  dir.create(file.path(st, "spec", "outputs"), recursive = TRUE)
  writeLines(c("spec_version: 2", "study_id: STY-1"), file.path(st, "study.yml"))
  copy_series_templates(st, series = "tflspec_v1")
  writeLines(c("name: compact", "label: Compact", "extends: [standard_letter, standard_table_style]",
               "page:", "  rtf_style: {font_size_half_points: 14}"),
             file.path(tflspec:::.study_series_root(st), "tflspec_v1", "templates", "compact.yml"))
  st
}
