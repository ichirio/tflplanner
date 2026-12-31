# Step 3 on the YAML spec (#438, step B4 of the "YAML native" plan): a
# page's values read layer by layer from the `page:` maps -- the report's
# own (spec/outputs/<id>.yml) over each definition of its template's chain,
# nearest first (t_summary > style_table, page_standard: the study's
# copy of the series, spec/series/<series>/templates/<name>.yml; PR-3b, the
# study has no page layer of its own, canon 11-29) and the study's tokens
# (study.yml `tokens:`) -- each with where it comes from, and written into
# the one layer's file, only the key changed.

# A target is a report's id, a definition of the study's copy of a series
# ("@<series>/<name>", the Page dialog's: page_standard, page_small,
# style_table ...) or NA (the study's page, `@<series>/page_standard`).  A
# report's edit is its own; a definition's edit goes to the definition of
# its chain the value comes from, page_standard for a key none sets (decision
# 12-03; .pgs_def_target()).  The keys are rtfreporter's: a function, then
# its argument (rtf_page: paper_size), or a band and its line (footer:
# 'last:99': left; a definition's line is in its block `first` or `last`, a
# report's own line is its body, a report's `first:` / `last:` lines change
# the definition's), or tokens and a name.  `!unset` (tflspec::tfl_unset())
# takes away what a layer below says: a line or a token left out, a value
# none.

# The series' page style a study's page is (tflspec's .page_style_default):
# the Page dialog's first definition, a report's page when it names none
.page_style_main <- "page_standard"

# ---- the fields: rtfreporter's functions and the arguments tflspec writes

# The titles' and the footnotes' style (rtf_titles(), rtf_footnotes()): the
# size first, as their cards show it
.pgs_band_fields <- list(
  list(arg = "font_size_half_points", label = "Font size (pt)", kind = "pt"),
  list(arg = "row_height_twips", label = "Row height (twips)", kind = "number", rule = "count"),
  list(arg = "markup", label = "Markup", kind = "choice",
       choices = c("script", "relational", "all", "none")),
  list(arg = "font", label = "Font", kind = "text", choices = c("Courier", "Courier New")),
  list(arg = "align", label = "Alignment", kind = "choice", choices = c("left", "center", "right")))

# One card a function; its fields in the function's order (formals).  kind:
# choice, number, pt (half points shown as points), text, logical, inches
# (twips shown as inches, or fit).  `arg` is the YAML key.  `rule`: what a
# number must be, as rtfreporter's function checks it ("positive": its
# .chk_pos_in(); "count": a whole number, 0 or more, its .check_row_height());
# a "pt" and an "inches" field have theirs by their kind (.pgs_rule()).
.pgs_fields <- list(
  rtf_page = list(
    list(arg = "paper_size", label = "Paper", kind = "choice",
         choices = c("letter", "legal", "A4", "A3", "A5")),
    list(arg = "orientation", label = "Orientation", kind = "choice",
         choices = c("landscape", "portrait")),
    list(arg = "width_in", label = "Width (in)", kind = "number", rule = "positive"),
    list(arg = "height_in", label = "Height (in)", kind = "number", rule = "positive"),
    list(arg = "margin_top_in", label = "Top (in)", kind = "number", rule = "positive"),
    list(arg = "margin_bottom_in", label = "Bottom (in)", kind = "number", rule = "positive"),
    list(arg = "margin_left_in", label = "Left (in)", kind = "number", rule = "positive"),
    list(arg = "margin_right_in", label = "Right (in)", kind = "number", rule = "positive"),
    list(arg = "header_dist_in", label = "Header distance (in)", kind = "number", rule = "positive"),
    list(arg = "footer_dist_in", label = "Footer distance (in)", kind = "number", rule = "positive")),
  # rtf_style()'s shared level (its sections, table: titles: ..., have no
  # fields: kept as the YAML says them)
  rtf_style = list(
    list(arg = "font", label = "Font family", kind = "text", choices = c("Courier", "Courier New")),
    list(arg = "font_size_half_points", label = "Font size (pt)", kind = "pt"),
    list(arg = "row_height_twips", label = "Row height (twips)", kind = "number", rule = "count"),
    list(arg = "cell_padding_left_twips", label = "Cell padding, left (twips)", kind = "number", rule = "count"),
    list(arg = "cell_padding_right_twips", label = "Cell padding, right (twips)", kind = "number", rule = "count"),
    list(arg = "cell_padding_top_twips", label = "Cell padding, top (twips)", kind = "number", rule = "count"),
    list(arg = "cell_padding_bottom_twips", label = "Cell padding, bottom (twips)", kind = "number", rule = "count"),
    list(arg = "markup", label = "Markup", kind = "choice",
         choices = c("script", "relational", "all", "none")),
    list(arg = "color", label = "Text colour", kind = "text"),
    list(arg = "title_format", label = "Titles as", kind = "choice", choices = c("text", "table")),
    list(arg = "footnote_format", label = "Footnotes as", kind = "choice",
         choices = c("table", "text")),
    list(arg = "title_width", label = "Titles' width", kind = "text",
         choices = c("content", "page")),
    list(arg = "footnote_width", label = "Footnotes' width", kind = "text",
         choices = c("content", "page"))),
  rtf_document = list(
    list(arg = "font_table", label = "Font", kind = "font",
         choices = c("Courier", "Courier New")),
    list(arg = "font_lang", label = "Font language", kind = "slots"),
    list(arg = "watermark", label = "Watermark", kind = "text")),
  rtf_tables = list(
    list(arg = "auto_section", label = "Section from the table's name", kind = "logical"),
    list(arg = "section_label_align", label = "Section's alignment", kind = "choice",
         choices = c("left", "center", "right")),
    list(arg = "auto_title", label = "Title from the table's name", kind = "logical"),
    list(arg = "title_label_align", label = "Title's alignment", kind = "choice",
         choices = c("left", "center", "right")),
    list(arg = "page_break", label = "New page", kind = "logical"),
    list(arg = "space_before", label = "Blank lines before", kind = "number", rule = "count"),
    list(arg = "first_rows", label = "Rows on the page before", kind = "number", rule = "rows",
         tip = "How many of the table's rows stand on the page of what is before it; the rest on pages of their own. Only with page_break FALSE."),
    list(arg = "cont_title", label = "Continued title", kind = "text",
         tip = "A line under the titles on the second and later pages of a table, e.g. (continued). Blank: no such line.")),
  rtf_figures = list(
    list(arg = "width_twips", label = "Width (in)", kind = "inches"),
    list(arg = "height_twips", label = "Height (in)", kind = "inches"),
    list(arg = "align", label = "Alignment", kind = "choice", choices = c("left", "center", "right"))),
  rtf_titles = .pgs_band_fields,
  rtf_footnotes = .pgs_band_fields)

# rtf_tables()'s arguments that say where a table starts: fields only where
# they can matter (.page_tables_ui())
.pgs_flow_keys <- c("page_break", "space_before", "first_rows")

# a card's meaning, its title "meaning (function())"
.pgs_cards <- c(rtf_page = "Paper and margins", rtf_style = "Text defaults",
                rtf_document = "Document", rtf_tables = "Table on the page",
                rtf_figures = "Figure size")

# the call each card is in the program (tflspec writes rtf_page()'s
# arguments as rtf_document(page = list(...)))
.pgs_call_names <- c(rtf_page = "(rtf_document(page =))", rtf_style = "(rtf_document(style = rtf_style()))",
                     rtf_document = "(rtf_document())", rtf_tables = "(rtf_tables())",
                     rtf_figures = "(rtf_figures())", rtf_titles = "(rtf_titles())",
                     rtf_footnotes = "(rtf_footnotes())")

.pgs_field <- function(fn, arg) {
  for (f in .pgs_fields[[fn]]) if (identical(f$arg, arg)) return(f)
  NULL
}

# ---- what a field accepts ---------------------------------------------------

.pgs_rule <- function(f) {
  switch(f$kind, pt = "points", inches = "inches", f$rule)
}

# Is the YAML value `v` one the field's function refuses?  (NULL, !unset and
# a field with no rule: no)
.pgs_bad_value <- function(f, v) {
  rule <- .pgs_rule(f)
  if (is.null(rule) || is.null(v) || .pgs_unset(v)) return(FALSE)
  if (rule == "inches" && identical(tolower(as.character(v))[1L], "fit")) return(FALSE)
  if (!is.numeric(v) || length(v) != 1L || !is.finite(v)) return(TRUE)
  switch(rule,
         positive = , inches = v <= 0,
         count = v < 0 || v != round(v),
         rows = v < 1 || v != round(v),
         points = v <= 0 || v != round(v))
}

# Is it a value a template fills in: `{name}` in its own page (f_forest_hr's
# figure width follows its panels)?  Not a value to judge here.
.pgs_filled <- function(a) {
  is.character(a$value) && length(a$value) == 1L && grepl("^[{][A-Za-z_.][A-Za-z0-9_.]*[}]$", a$value) &&
    startsWith(as.character(a$from %||% ""), "def:")
}

# ... and the same of a text typed into the field, as it would be written
.pgs_bad_text <- function(f, text) {
  if (is.null(.pgs_rule(f))) return(FALSE)
  .pgs_bad_value(f, tryCatch(.pgs_value(text, f$kind), error = function(e) NA))
}

.pgs_problem_text <- function(f, t = identity) {
  switch(.pgs_rule(f),
         positive = t("Give a number more than 0 (0.75)."),
         count = t("Give a whole number, 0 or more."),
         points = t("Give a number of points, more than 0 and at most 72."),
         rows = t("Give a whole number, 1 or more."),
         inches = t("Give a number more than 0, or fit."))
}

# The fields of a target's page whose value is not accepted: what its page
# says now (any layer), and the texts typed but not written (`typed`, by
# "<function>:<argument>").  `kind`: the report's (rtf_figures() is a
# figure's call only)
.pgs_problems <- function(sp, target, kind = NULL, typed = list()) {
  if (is.null(sp)) return(list())
  fns <- names(.pgs_fields)
  if (!is.null(kind)) fns <- setdiff(fns, if (identical(kind, "figure")) "rtf_tables" else "rtf_figures")
  out <- list()
  for (fn in fns) {
    for (f in .pgs_fields[[fn]]) {
      if (is.null(.pgs_rule(f))) next
      key <- paste(fn, f$arg, sep = ":")
      v <- typed[[key]]
      a <- if (is.null(v)) .pgs_arg(sp, target, fn, f$arg)
      if (is.null(v) && (.pgs_filled(a) || !.pgs_bad_value(f, a$value))) next
      out[[key]] <- list(fn = fn, field = f, value = v)
    }
  }
  out
}

# ---- reading ---------------------------------------------------------------

# The planner's spec, with the Page tab's unsaved edits (NULL: no planner, or
# one whose files do not read)
.pgs_spec <- function(p) {
  sp <- p$spec
  if (!inherits(sp$study, "tfl_study_spec")) return(NULL)
  # (the Page tab's unsaved edits of the study's style definitions)
  sp$style_edits <- p$style_edits
  sp
}

# ---- the definitions a page comes from -------------------------------------

.pgs_blocks <- c("first", "last")
.pgs_bands <- c("header", "footer", "titles", "footnotes")

# a tflspec function by its name (NULL: this tflspec has none)
.pgs_tflspec_fn <- function(name) {
  get0(name, envir = asNamespace("tflspec"), mode = "function", inherits = FALSE)
}

# The series the study's page comes from: its one copied series (tflspec's
# .report_fold_series()), else tflspec's own (a study not saved, or with no
# copy).  A study that copies several stops (.check_one_series())
.pgs_study_series <- function(st) {
  dir <- if (is.list(st)) st$dir
  if (is.character(dir) && length(dir) == 1L && !is.na(dir) && dir.exists(dir)) {
    .check_one_series(dir)
  }
  f <- .pgs_tflspec_fn(".report_fold_series")
  s <- if (is.function(f) && is.list(st)) tryCatch(f(st), error = function(e) NULL)
  if (is.character(s) && length(s) == 1L && !is.na(s) && nzchar(s)) return(s)
  d <- get0(".style_series_default", envir = asNamespace("tflspec"), inherits = FALSE)
  if (is.character(d) && length(d) == 1L) d else "tflspec_v1"
}

# Whether the study has a copy of the series (spec/series/<series>/series.yml)
.pgs_copied <- function(st, series) {
  dir <- if (is.list(st)) st$dir
  is.character(dir) && length(dir) == 1L && !is.na(dir) &&
    file.exists(tflspec::.series_spec_file(file.path(.copy_root(dir), series)))
}

# The definition a target's page is read from, "<series>/<name>": a
# report's template (a bare name: of the study's series), a definition
# target's own, NA's page_standard
.pgs_def_id <- function(sp, target) {
  ser <- function() .pgs_study_series(sp$study)
  if (is.na(target)) return(paste0(ser(), "/", .page_style_main))
  if (.is_pattern_id(target)) return(substring(target, 2L))
  o <- sp$outputs[[target]]
  nm <- if (is.list(o$template)) o$template$name else o$template
  # (several, [<series>/page_standard, <series>/style_table]: the
  # page is the first's, its page style)
  if (is.list(nm)) nm <- unlist(nm, use.names = FALSE)
  if (is.character(nm) && length(nm) > 1L) nm <- nm[1L]
  # (as tflspec reads them, one name: "<series>/page_standard+style_table")
  if (is.character(nm) && length(nm) == 1L && !is.na(nm) && grepl("+", nm, fixed = TRUE)) {
    nm <- sub("[+].*$", "", nm)
  }
  if (!is.character(nm) || length(nm) != 1L || is.na(nm) || !nzchar(nm)) {
    return(paste0(ser(), "/", .page_style_main))
  }
  if (grepl("/", nm, fixed = TRUE)) return(nm)
  # (a bare name, a template outside the series -- an old study's, which
  # tflspec#1340 retires: the study's page standard)
  paste0(ser(), "/", .page_style_main)
}

.pgs_chain_cache <- new.env(parent = emptyenv())

# A definition's chain as tflspec reads it (.tpl_def(): the study's copy
# when the study has one, else the installed series' -- read only here),
# leaf first, its page stages only: list(id, series, chain (the names), files, pages (each
# definition's own `page:` as written), style (the chain's nearest style),
# copied); NULL when tflspec cannot read it.  Kept while the copy's files
# are the same.
.pgs_chain <- function(st, id) {
  if (!is.character(id) || length(id) != 1L || is.na(id) || !grepl("/", id, fixed = TRUE)) {
    return(NULL)
  }
  series <- sub("/.*$", "", id)
  copied <- .pgs_copied(st, series)
  dir <- if (copied) st$dir
  fs <- if (copied) list.files(tflspec::.series_templates_dir(file.path(.copy_root(dir), series)), full.names = TRUE)
  key <- list(dir, fs, if (length(fs)) file.mtime(fs))
  k <- .pgs_chain_cache[[id]]
  if (!is.null(k) && identical(k$key, key)) return(k$out)
  tf <- .pgs_tflspec_fn(".tpl_def")
  rd <- .pgs_tflspec_fn(".tpl_def_read")
  h <- .pgs_tflspec_fn(".series_handlers")
  def <- if (is.function(tf)) tryCatch(tf(id, dir, tags = "series"), error = function(e) NULL)
  out <- NULL
  if (!is.null(def) && is.function(rd) && is.function(h)) {
    files <- rev(attr(def, "files"))
    chain <- rev(attr(def, "chain"))
    pages <- lapply(files, function(f) tryCatch(rd(f, h())[["page"]], error = function(e) NULL))
    names(pages) <- chain
    # (a page stage only: a definition above the leaf whose own chain folds
    # no page -- a parent of several `extends:` that gives the cards only,
    # style_table, canon 12-07 -- is left out)
    keep <- vapply(seq_along(chain), function(i) {
      i == 1L || !is.null(pages[[i]]) ||
        !is.null(tryCatch(tf(paste0(series, "/", chain[[i]]), dir, tags = "series")[["page"]],
                          error = function(e) NULL))
    }, NA)
    chain <- chain[keep]
    files <- files[keep]
    pages <- pages[keep]
    out <- list(id = id, series = series, chain = chain, files = files, pages = pages,
                style = attr(def, "style") %||% NA_character_, copied = copied)
  }
  assign(id, list(key = key, out = out), envir = .pgs_chain_cache)
  out
}

# A definition's own page now: the Page tab's unsaved edit of it (the
# planner's `style_edits`, carried in the spec by .pgs_spec()), else its file's
.pgs_def_own <- function(sp, ch, nm) {
  k <- paste0(ch$series, "/", nm)
  if (k %in% names(sp$style_edits)) sp$style_edits[[k]] else ch$pages[[nm]]
}

# A band's lines as one map by line: a configuration's lines by block and
# number ("first:1", "last:99"), a report's own body lines by number, its
# `first` / `last` lines by block and number
.pgs_flat_band <- function(m, config) {
  if (.pgs_unset(m) || !is.list(m)) return(m)
  if (is.null(names(m)) && length(m)) names(m) <- seq_along(m)
  out <- list()
  for (k in names(m)) {
    v <- m[[k]]
    if (k %in% .pgs_blocks && is.list(v) && !.pgs_unset(v)) {
      if (is.null(names(v)) && length(v)) names(v) <- seq_along(v)
      for (ln in names(v)) out[paste0(k, ":", ln)] <- list(v[[ln]])
    } else if (config) {
      out[paste0("first:", k)] <- list(v)
    } else {
      out[k] <- list(v)
    }
  }
  out
}
.pgs_flat_page <- function(page, config) {
  if (!is.list(page)) return(list())
  for (b in intersect(.pgs_bands, names(page))) page[b] <- list(.pgs_flat_band(page[[b]], config))
  page
}

# ... and back: the blocks of a configuration's band (each in the order of
# its numbers), a report's body lines and its `first` / `last` lines
.pgs_unflat_band <- function(m, config) {
  if (.pgs_unset(m) || !is.list(m)) return(m)
  out <- list()
  for (k in names(m)) {
    if (grepl("^(first|last):", k)) {
      blk <- sub(":.*$", "", k)
      cur <- out[[blk]] %||% list()
      cur[sub("^[a-z]+:", "", k)] <- list(m[[k]])
      out[[blk]] <- cur
    } else {
      out[k] <- list(m[[k]])
    }
  }
  if (config) {
    for (blk in names(out)) {
      n <- suppressWarnings(as.numeric(names(out[[blk]])))
      out[[blk]] <- out[[blk]][order(is.na(n), n)]
      # (lines 1, 2 ... n: a sequence, as the series' definitions write a block)
      if (identical(names(out[[blk]]), as.character(seq_along(out[[blk]])))) {
        out[[blk]] <- unname(out[[blk]])
      }
    }
  }
  out
}
.pgs_unflat_page <- function(page, config) {
  for (b in intersect(.pgs_bands, names(page))) {
    v <- .pgs_unflat_band(page[[b]], config)
    if (is.list(v) && !.pgs_unset(v) && !length(v)) page[[b]] <- NULL else page[b] <- list(v)
  }
  page
}

# The series of a report's template ("<series>/<name>"), NULL for none
.pgs_series_of <- function(o) {
  nm <- if (is.list(o$template)) o$template$name else o$template
  # (several, one series: the first's)
  nm <- unlist(nm, use.names = FALSE)[1L]
  if (is.character(nm) && length(nm) == 1L && !is.na(nm) && grepl("/", nm, fixed = TRUE)) {
    sub("/.*$", "", nm)
  }
}

# The study's tokens (study.yml `tokens:`)
.pgs_study_tokens <- function(st) {
  tk <- st$study$tokens
  if (is.list(tk)) tk else list()
}

# A chain's definitions as layers, nearest first: def:<name>
.pgs_def_layers <- function(sp, ch) {
  if (is.null(ch)) return(list())
  out <- lapply(ch$chain, function(nm) .pgs_flat_page(.pgs_def_own(sp, ch, nm) %||% list(), TRUE))
  stats::setNames(out, paste0("def:", ch$chain))
}

# The page maps a target's page is put together from, nearest first, named
# by where they are: own, def:<name> (a definition of the chain), study (the
# study's tokens)
.pgs_layers <- function(sp, target) {
  k <- .pgs_layers_kept
  if (!isTRUE(k$on)) return(.pgs_layers_read(sp, target))
  for (e in k$kept) if (identical(e$target, target) && identical(e$sp, sp)) return(e$layers)
  layers <- .pgs_layers_read(sp, target)
  k$kept <- c(k$kept, list(list(sp = sp, target = target, layers = layers)))
  layers
}

# The layers read once while `expr` draws one page's form or sample: each
# field of the form asks for them, and each reading looks at the files of
# the study's copy of its series (0.2 s a form, #1203).  Kept for that one
# drawing only: the next one looks at the files again.
.pgs_layers_kept <- new.env(parent = emptyenv())
.pgs_keep_layers <- function(expr) {
  k <- .pgs_layers_kept
  if (isTRUE(k$on)) return(expr)
  k$on <- TRUE
  on.exit({
    k$on <- FALSE
    k$kept <- NULL
  })
  force(expr)
}

.pgs_layers_read <- function(sp, target) {
  st <- sp$study
  tk <- .pgs_study_tokens(st)
  ch <- .pgs_chain(st, .pgs_def_id(sp, target))
  defs <- .pgs_def_layers(sp, ch)
  if (is.na(target) || .is_pattern_id(target)) {
    # a definition: its own page over its chain's, and the study's tokens
    # (their own file, study.yml) its own here
    out <- c(list(own = if (length(defs)) defs[[1L]] else list()), defs[-1L])
    if (length(tk)) out$own$tokens <- tk
    return(out)
  }
  o <- sp$outputs[[target]]
  out <- list(own = .pgs_flat_page(o$page %||% list(), FALSE))
  # (the report's tokens: its top-level `tokens:`, canon 12-01)
  if (length(o$tokens)) out$own$tokens <- o$tokens
  out <- c(out, defs)
  if (length(tk)) out$study <- list(tokens = tk)
  out
}

.pgs_unset <- function(v) inherits(v, "tfl_unset")

# A value at `path` (keys) in the layers, nearest first: list(value, from,
# unset).  A layer that unsets the key or a map above it says none.
.pgs_find <- function(layers, path) {
  for (k in names(layers)) {
    v <- layers[[k]]
    for (key in path) {
      if (.pgs_unset(v)) break
      v <- if (is.list(v)) v[[key]] else NULL
      if (is.null(v)) break
    }
    if (.pgs_unset(v)) return(list(value = NULL, from = k, unset = TRUE))
    if (!is.null(v)) return(list(value = v, from = k, unset = FALSE))
  }
  list(value = NULL, from = NA_character_, unset = FALSE)
}

# One argument of a target's page: the value and where it comes from, and
# what the layers below its own say (`below`)
.pgs_arg <- function(sp, target, fn, arg) {
  layers <- .pgs_layers(sp, target)
  now <- .pgs_find(layers, c(fn, arg))
  now$below <- .pgs_find(layers[-1L], c(fn, arg))
  now
}

# The file each layer of a target's page is written in (3-14-2-1), by the
# layers' names (.pgs_layers()): a report's own file, each definition's of
# its template's chain as tflspec folds them, study.yml for the tokens; under
# the study's folder by its path there, an installed series' definition by
# its series and name.  A layer with no file yet: not in it.
.pgs_files <- function(sp, target) {
  st <- sp$study
  ch <- .pgs_chain(st, .pgs_def_id(sp, target))
  defs <- if (!is.null(ch)) {
    stats::setNames(lapply(seq_along(ch$chain), function(i) {
      .written_under(st, ch$files[[i]]) %||% paste0(ch$series, "/", ch$chain[[i]])
    }), paste0("def:", ch$chain))
  }
  own <- if (is.na(target) || .is_pattern_id(target)) {
    if (length(defs)) defs[[1L]]
  } else .written_in(st, sp$outputs[[target]]$template$name %||% "")$report(target)
  study <- if (length(st$dir) && file.exists(file.path(st$dir, "study.yml"))) "study.yml"
  Filter(length, c(list(own = own), defs, list(study = study)))
}

# "latin = X | east_asian = Y" (the sheets' way to say a value per script slot)
# as a named list (YAML's map); a text without "=" is as it is
.slots_parse <- function(v) {
  if (length(v) != 1L || !grepl("=", v, fixed = TRUE)) return(v)
  parts <- trimws(strsplit(v, "|", fixed = TRUE)[[1L]])
  parts <- parts[nzchar(parts)]
  kv <- strsplit(parts, "=", fixed = TRUE)
  ok <- vapply(kv, function(x) length(x) >= 2L && nzchar(trimws(x[1L])) &&
                 nzchar(trimws(paste(x[-1L], collapse = "="))), NA)
  if (!all(ok)) {
    stop("A font per script is written latin = Courier New | east_asian = MS Mincho.",
         call. = FALSE)
  }
  stats::setNames(lapply(kv, function(x) trimws(paste(x[-1L], collapse = "="))),
                  vapply(kv, function(x) trimws(x[1L]), ""))
}

# ... and back: a map as "latin = X | east_asian = Y", a text as it is
.slots_show <- function(v) {
  if (is.null(v)) return("")
  if (length(names(v)) && length(v) && all(nzchar(names(v)))) {
    return(paste(names(v), vapply(as.list(v), function(x) as.character(x)[1L], ""),
                 sep = " = ", collapse = " | "))
  }
  as.character(v)[1L]
}

# A value as the form shows it (text)
.pgs_show <- function(v, kind) {
  if (is.null(v)) return("")
  if (identical(kind, "font")) {
    v <- if (is.list(v) && length(v)) v[[1L]]$name %||% "" else v
    return(.slots_show(v))
  }
  if (identical(kind, "slots")) return(.slots_show(v))
  if (identical(kind, "pt")) return(.points(as.character(v)))
  if (identical(kind, "inches")) {
    n <- suppressWarnings(as.numeric(v))
    return(if (is.na(n)) as.character(v) else format(round(n / 1440, 3)))
  }
  if (is.logical(v)) return(if (isTRUE(v)) "TRUE" else "FALSE")
  as.character(v)[1L]
}

# A text typed into a field as the YAML value (NULL: blank; "(none)":
# !unset) -- the sheets' cells as tflspec reads them: TRUE / FALSE,
# numbers, else the text
.pgs_value <- function(v, kind) {
  v <- trimws(v %||% "")
  if (!nzchar(v)) return(NULL)
  if (.is_none_text(v)) return(tflspec::tfl_unset())
  # a family, or a family per script slot: latin = Courier New | east_asian = MS Mincho
  if (identical(kind, "font")) return(list(list(name = .slots_parse(v))))
  if (identical(kind, "slots")) return(.slots_parse(v))
  if (identical(kind, "pt")) {
    hp <- .half_points(v)
    if (is.na(hp)) stop("The size is a number of points (9, 10 ...).", call. = FALSE)
    return(as.integer(hp))
  }
  if (identical(kind, "inches")) {
    if (identical(tolower(v), "fit")) return("fit")
    n <- suppressWarnings(as.numeric(v))
    if (is.na(n) || n <= 0) stop("A size is inches (5.5) or fit.", call. = FALSE)
    return(as.integer(round(n * 1440)))
  }
  if (v %in% c("TRUE", "FALSE")) return(identical(v, "TRUE"))
  n <- suppressWarnings(as.numeric(v))
  if (!is.na(n) && grepl("^-?[0-9.]+$", v)) {
    return(if (n == round(n) && !grepl("[.]", v)) as.integer(n) else n)
  }
  v
}

# a map over a map, as tflspec's resolve puts the layers together
# (.merge_map(): by key; !unset takes the key away; maps recurse)
.pgs_merge <- function(base, over) {
  is_map <- function(x) is.list(x) && !.pgs_unset(x) && length(x) > 0L && !is.null(names(x))
  if (is.null(over) || (is.list(over) && !length(over) && !.pgs_unset(over))) return(base)
  if (!is_map(base) || !is_map(over)) return(over)
  for (k in names(over)) {
    v <- over[[k]]
    if (.pgs_unset(v)) base[k] <- list(v) else
      base[k] <- list(if (is_map(v) && is_map(base[[k]])) .pgs_merge(base[[k]], v) else v)
  }
  base
}

.pgs_text <- function(v) {
  if (is.null(v) || .pgs_unset(v)) return(NA_character_)
  as.character(v)[1L]
}

# A band's lines (header, footer, titles, footnotes) as a target's page
# prints them: line, left, center, right, from (the nearest layer with the
# line), omitted (a line left out: !unset), in the lines' order
.pgs_lines <- function(sp, target, band, below = FALSE) {
  layers <- .pgs_layers(sp, target)
  # (`below`: without the target's own)
  if (below) layers <- layers[-1L]
  keys <- unique(unlist(lapply(layers, function(l) {
    m <- l[[band]]
    if (is.list(m) && !.pgs_unset(m)) names(m)
  })))
  out <- data.frame(line = character(), left = character(), center = character(),
                    right = character(), from = character(), omitted = logical(),
                    stringsAsFactors = FALSE)
  for (ln in keys) {
    f <- .pgs_find(layers, c(band, ln))
    if (is.na(f$from)) next
    # (a band unset above the line: the line is not printed, nothing to say)
    if (f$unset && .pgs_unset(layers[[f$from]][[band]])) next
    cells <- .pgs_line_map(layers, band, ln)
    cell <- function(k) .pgs_text(if (is.list(cells) && !.pgs_unset(cells)) cells[[k]])
    out[nrow(out) + 1L, ] <- list(ln, cell("left"), cell("center"), cell("right"), f$from, f$unset)
  }
  # (in the order the band prints: a configuration's first lines, the body,
  # its last lines)
  rank <- ifelse(startsWith(out$line, "first:"), 1L, ifelse(startsWith(out$line, "last:"), 3L, 2L))
  n <- suppressWarnings(as.integer(sub("^(first|last):", "", out$line)))
  out <- out[order(rank, is.na(n), n, out$line), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# A line of a band as the layers (nearest first) make it: its cells and keys
.pgs_line_map <- function(layers, band, line) {
  .pgs_resolved_list(lapply(layers, function(l) {
    m <- l[[band]]
    if (.pgs_unset(m)) m else if (is.list(m)) m[[line]]
  }))
}

# a line's values in the layers (nearest first) put together, as resolved
.pgs_resolved_list <- function(vals) {
  acc <- NULL
  for (v in rev(vals)) {
    acc <- if (.pgs_unset(v)) NULL else if (is.null(v)) acc else
      if (is.list(v) && !length(v)) list() else if (is.null(acc)) v else .pgs_merge(acc, v)
  }
  acc
}

# The tokens of a target's page: name, value, from, omitted
.pgs_tokens <- function(sp, target, layers = .pgs_layers(sp, target)) {
  keys <- unique(unlist(lapply(layers, function(l) {
    m <- l$tokens
    if (is.list(m) && !.pgs_unset(m)) names(m)
  })))
  out <- data.frame(name = character(), value = character(), from = character(),
                    omitted = logical(), stringsAsFactors = FALSE)
  for (k in keys) {
    f <- .pgs_find(layers, c("tokens", k))
    if (is.na(f$from)) next
    out[nrow(out) + 1L, ] <- list(k, .pgs_text(f$value), f$from, f$unset)
  }
  out
}

# The title a report's own `tokens:` give ({OUTPUT_TITLE}); "" for none
.own_title_token <- function(o) {
  v <- as.character(o$tokens$OUTPUT_TITLE)
  if (length(v) == 1L && !is.na(v)) trimws(v) else ""
}

# A report's tokens with its information ({OUTPUT_LABEL}, {OUTPUT_TITLE},
# {OUTPUT_POPULATION}, {OUTPUT_SECTION}), whether or not a line of its page
# says them, a named character vector: its layers' tokens, its label, its
# analysis set and its section.  `own = FALSE`: what the information is with
# no text of the report's own for it.  The report isn't resolved
.report_info_tokens <- function(x, id, own = TRUE, sp = .pgs_spec(x)) {
  o <- sp$outputs[[id]]
  if (is.null(o)) return(character())
  layers <- .pgs_layers(sp, id)
  if (!own) layers$own$tokens <- layers$own$tokens[!names(layers$own$tokens) %in% .pg_info_items]
  d <- .pgs_tokens(sp, id, layers)
  d <- d[!d$omitted, , drop = FALSE]
  tk <- stats::setNames(as.list(d$value), d$name)
  add <- function(name, v) if (!.is_blank(v) && !name %in% d$name) tk[[name]] <<- v
  pop <- report_population(x, id)
  if (!.is_blank(pop)) add("OUTPUT_POPULATION", .pop_label(x, pop))
  if (own) add("OUTPUT_SECTION", Find(function(e) identical(as.character(e$id), id), sp$study$toc$outputs)$section)
  o$tokens <- tk
  o$page <- list(titles = list(paste0("{", .pg_info_items, "}", collapse = " ")))
  tflspec::tfl_report_tokens(o)
}

# Every page of a spec, and the reports' templates: what step 3's form is
# drawn from (a value that changes when they do)
.pgs_pages <- function(sp) {
  if (is.null(sp)) return(NULL)
  list(sp$study$study$tokens,
       lapply(sp$outputs, function(o) list(o$page, o$tokens, o$template)))
}

# ---- writing ---------------------------------------------------------------

# a map with the value at `path` set (NULL: taken away); maps left empty on
# the way up go too (a line's empty map is a blank line: kept)
.pgs_put <- function(m, path, value) {
  if (!is.list(m) || .pgs_unset(m)) m <- list()
  k <- path[1L]
  if (length(path) == 1L) {
    if (is.null(value)) m[[k]] <- NULL else m[k] <- list(value)
    return(m)
  }
  sub <- .pgs_put(m[[k]], path[-1L], value)
  if (!length(sub)) m[[k]] <- NULL else m[k] <- list(sub)
  m
}

# A target's own page written: the report's file, or the configuration's (a
# set of defaults.yml; Standard: the study's default one) with the study's
# tokens (study.yml), and the view's rows of it made again
.pgs_write <- function(p, target, page) {
  if (!length(page)) page <- NULL
  sp <- p$spec
  sp$style_edits <- p$style_edits
  old <- .pgs_layers(sp, target)$own
  if (identical(page %||% list(), old)) return(p)
  if (!is.na(target) && !.is_pattern_id(target)) {
    o <- sp$outputs[[target]]
    if (is.null(o)) stop("The spec has no report ", target, ".", call. = FALSE)
    # (its tokens are its top-level `tokens:`, not its page's, canon 12-01)
    tk <- page$tokens
    page$tokens <- NULL
    if (!length(page)) page <- NULL
    o["page"] <- list(.pgs_unflat_page(page, FALSE))
    o["tokens"] <- list(if (length(tk)) tk)
    return(.spec_set_output(p, target, o, page_only = TRUE))
  }
  # a definition of the study's copy: the planner's unsaved `style_edits`
  # (the study's save writes them, .style_save_edits()); the tokens are
  # study.yml's
  old_tk <- old$tokens
  old$tokens <- NULL
  new_tk <- page$tokens
  page$tokens <- NULL
  if (!identical(page %||% list(), old)) {
    id <- .pgs_def_id(sp, target)
    ch <- .pgs_chain(sp$study, id)
    if (is.null(ch)) stop("No definition ", id, " (tflspec cannot read it).", call. = FALSE)
    if (!ch$copied) {
      stop("The study has no copy of the series ", ch$series, ": its page is the installed ",
           "series' (read only). Copy the series into the study first.", call. = FALSE)
    }
    own <- .pgs_unflat_page(page, TRUE) %||% list()
    e <- p$style_edits %||% list()
    nm <- sub("^[^/]*/", "", id)
    # (the file's page in the same form: its lines keyed by number, '1':,
    # '2': ..., as a list, #1080)
    file <- .pgs_unflat_page(.pgs_flat_page(ch$pages[[nm]] %||% list(), TRUE), TRUE)
    if (identical(own, file)) e[[id]] <- NULL else e[id] <- list(own)
    p$style_edits <- if (length(e)) e
  }
  if (!identical(new_tk %||% list(), old_tk %||% list())) {
    sp$study$study$tokens <- if (length(new_tk)) new_tk
    sp$text[[.study_file()]] <- .study_yml_tokens_lines(sp$text[[.study_file()]], new_tk)
    sp$style_edits <- NULL
    p$spec <- sp
    p <- .spec_view_study_page(p)
  }
  p
}

# study.yml's lines with its `tokens:` block as `tokens` say it (none: no
# block); a new block follows `settings:`
.study_yml_tokens_lines <- function(lines, tokens) {
  at <- grep("^tokens:", lines)
  pos <- NULL
  if (length(at)) {
    end <- at[1L]
    while (end < length(lines) && grepl("^[ 	]", lines[end + 1L])) end <- end + 1L
    lines <- lines[-(at[1L]:end)]
    pos <- at[1L] - 1L
  } else {
    s <- grep("^settings:", lines)
    if (length(s)) {
      end <- s[1L]
      while (end < length(lines) && grepl("^[ 	]", lines[end + 1L])) end <- end + 1L
      pos <- end
    } else {
      pos <- length(lines)
    }
  }
  if (!length(tokens)) return(lines)
  new <- strsplit(sub("
$", "", yaml::as.yaml(list(tokens = tokens))), "
", fixed = TRUE)[[1L]]
  append(lines, new, after = pos)
}

# One study part's (or several parts') file written from the spec's object
# (`sp$study[[part]]`, changed by the caller), as the lines
# of what changed -- study.yml's keys the writer does not write kept as they are
# (.keep_study_yml_keys()), data.yml and options.yml line by line as toc.yml is,
# every comment as it was (R/study_object.R) -- and the view's study rows of
# every sheet made again from the object (.spec_view_study(): the study row, the setup code, the ARD's datasets,
# populations and study sheets, the tokens), as .spec_view_output() does for a
# report; then the report sheets' study rows (blank and @<configuration>).
.spec_set_study_part <- function(p, part = .study_object_parts) {
  sp <- p$spec
  files <- names(sp$text)
  for (k in part) {
    if (!k %in% .study_object_parts) stop("A study part is study, data or options.", call. = FALSE)
    rel <- if (identical(k, "study")) .study_file() else tflspec::.study_path(k)
    old <- sp$text[[rel]]
    lines <- .study_object_lines(sp$study, k, old = old)
    if (identical(k, "study") && length(old)) lines <- .keep_study_yml_keys(lines, old)
    sp$text[[rel]] <- if (identical(k, "options") && !length(.options_kept(sp$study$options, sp$study$options))) {
      # (no rounding and no company tokens: no options.yml)
      NULL
    } else {
      # (a merge that could not be done writes the new lines whole: the comments of the file
      # before are then copied by the save to spec/.backup/comments-<time>/, which says so,
      # .keep_commented())
      x <- .yaml_lines_changed(lines, old)
      attr(x, "unmerged") <- NULL
      x
    }
  }
  # (the files in the order they were, unless one is new or gone)
  if (!setequal(files, names(sp$text))) sp$text <- sp$text[sort(names(sp$text), method = "radix")]
  p$spec <- sp
  p <- .spec_view_study_page(p)
  .spec_view_study(p)
}

# A study part's file text, as tflspec writes it from the study's spec.
# `old`: the file's text before. For defaults.yml, every top-level block of
# `old` the writer does not write is kept as it was, with its comment lines
# (tfl_write_study_part() writes the layer and the styles only; the others,
# `codelists:`, `adam_meta:`, `figure_style:`, `options:`, `ai:` ..., are read
# by tflspec or written by hand, by tflspec or the AI kit), see
# .keep_study_blocks(); one the writer writes too is the old one.
.study_part_lines <- function(study, part, old = NULL) {
  f <- tempfile("tflplanner-part", fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  tflspec::tfl_write_study_part(study, part, f)
  lines <- readLines(f, encoding = "UTF-8", warn = FALSE)
  if (identical(part, "defaults") && length(old)) {
    lines <- .keep_study_blocks(lines, old, keep = .defaults_stopped(study))
  }
  lines
}

# The writer's own keys of spec/defaults.yml (styles, data, content, page)
# the study's read stopped on (tflspec's attribute `defaults_stopped`): the
# study holds nothing of them to write, so the file's blocks are kept
.defaults_stopped <- function(study) {
  unique(attr(study, "defaults_stopped"))
}

# spec/options.yml with the rounding of `now` and the rest of `spec`'s: the
# company tokens and rtfreporter's and tflspec's `options:` (PR-3a).  NULL:
# nothing to write.
.options_kept <- function(now, spec) {
  x <- c(now["rounding"], spec[setdiff(names(spec), "rounding")])
  x <- x[!vapply(x, function(v) is.null(v) || !length(v), NA)]
  if (length(x)) x
}

# `lines` (the writer's text) with the top-level blocks of `old` that
# `lines` has not, as tflspec's tfl_write_study_part() keeps them over the
# study's own file: the key's line to the next top-level key, the comment
# lines just above the key included (those just above the next key belong to
# that one).  Every block the writer does not write is kept -- the whole
# study's (codelists, adam_meta, figure_style, options, ard_statistics),
# and a key the read stopped on (an old form, a key it does not take).
# The writer's own keys (styles, data, content, page) are its: one
# it did not write is gone (the study has none now), unless `keep` names
# it (the read stopped on it: .defaults_stopped()).
# A block of `old` that `lines` has too, not one of the writer's own keys,
# is the old one: a writer may write it, but `old` (the spec's text) is the newer (an unsaved ADaM
# levels block) and has its comments and form.  The kept blocks keep
# their old order and go before the page sets and the step blocks
# (styles, data, content, page), the whole study's things first (canon
# 11-28 CANON-1); at the end when the writer wrote none of those.
.keep_study_blocks <- function(lines, old, keep = NULL) {
  is_key <- function(x) grepl("^[A-Za-z_][A-Za-z0-9_.-]*:", x)
  key_of <- function(x) sub(":.*$", "", x)
  steps <- c("styles", "data", "content", "page")
  own <- steps
  top <- is_key(old)
  keys <- ifelse(top, key_of(old), NA_character_)
  # (the writer's copies of the old blocks: out, the old ones go back)
  for (k in setdiff(keys[top], own)) lines <- .set_study_block(lines, k)
  skip <- c(key_of(lines[is_key(lines)]), setdiff(own, keep))
  kept <- character()
  for (i in which(top)) {
    if (keys[i] %in% skip) next
    skip <- c(skip, keys[i])
    nxt <- which(top & seq_along(old) > i)
    j <- if (length(nxt)) nxt[1L] - 1L else length(old)
    while (j > i && grepl("^#", old[j])) j <- j - 1L
    from <- i
    while (from > 1L && grepl("^#", old[from - 1L])) from <- from - 1L
    kept <- c(kept, old[from:j])
  }
  if (length(kept)) lines <- .drop_empty_map(lines)
  at <- which(is_key(lines) & key_of(lines) %in% steps)[1L]
  if (is.na(at)) c(lines, kept) else append(lines, kept, after = at - 1L)
}

# The view's study rows of the report sheets (blank output_id) made again
# from the spec: the sheets hold reports only (tflspec#1078), so the study's
# tokens (study.yml `tokens:`) are its only ones; any other is taken away
.spec_view_study_page <- function(p) {
  st <- p$spec$study
  lean <- st
  if (!is.null(lean$defaults)) lean$defaults["content"] <- list(NULL)
  lean$styles <- lapply(lean$styles, function(l) { l["content"] <- list(NULL); l })
  v <- .planner_from_spec(lean, list())
  no_id <- function(d) { d$output_id <- NULL; rownames(d) <- NULL; d }
  for (s in report_sheets()) {
    new <- sheet_rows(v, s, NA_character_)
    old <- sheet_rows(p, s, NA_character_)
    if (!identical(no_id(old), no_id(new))) p <- set_sheet_rows(p, s, NA_character_, no_id(new))
  }
  p
}

# A target's argument set: `value` the YAML value (NULL: back to the
# layers below; !unset: none).  A value the layers below say already is
# no difference: the key goes instead.
.pgs_set_arg <- function(p, target, fn, arg, value) {
  sp <- .pgs_spec(p)
  target <- .pgs_def_target(sp, target, c(fn, arg))
  layers <- .pgs_layers(sp, target)
  below <- .pgs_find(layers[-1L], c(fn, arg))
  if (!is.null(value)) {
    if (.pgs_unset(value) && is.null(below$value)) value <- NULL
    else if (!.pgs_unset(value) && !is.null(below$value) && !below$unset &&
             identical(.pgs_show(value, "text"), .pgs_show(below$value, "text"))) value <- NULL
  }
  page <- .pgs_put(layers$own, c(fn, arg), value)
  .pgs_write(p, target, page)
}

# The rows of a report's `page: layout:` (its objects, placed in order) and
# the layer they come from; NULL with none
.pgs_layout <- function(sp, target) {
  f <- .pgs_find(.pgs_layers(sp, target), "layout")
  ok <- is.list(f$value) && length(f$value) &&
    all(vapply(f$value, function(r) is.list(r) && is.character(r$object), NA))
  if (ok) list(rows = f$value, from = f$from)
}

# One key of an object's row of the layout set (NULL: taken out).  The rows
# are one value: written in the report's own page as a whole, or not at all
# when they are again what the layers below say
.pgs_set_row <- function(p, target, object, arg, value) {
  layers <- .pgs_layers(.pgs_spec(p), target)
  rows <- .pgs_find(layers, "layout")$value
  i <- match(object, vapply(rows, function(r) r$object, ""))
  if (is.na(i)) return(p)
  rows[[i]][[arg]] <- value
  own <- layers$own
  own$layout <- if (!identical(rows, .pgs_find(layers[-1L], "layout")$value)) rows
  .pgs_write(p, target, own)
}

# A line's cells as typed (`parts`: left, center, right) as the target's own value
.pgs_line_value <- function(layers, band, line, parts) {
  if (any(vapply(parts, function(v) .is_none_text(v %||% ""), NA))) return(tflspec::tfl_unset())
  below <- .pgs_line_map(layers[-1L], band, line)
  cells <- list()
  for (k in names(parts)) {
    v <- parts[[k]]
    if (!is.null(v) && !is.na(v) && nzchar(v)) {
      cells[[k]] <- gsub("\r\n", "\n", v, fixed = TRUE)
    } else if (is.list(below) && !is.null(below[[k]]) && !.pgs_unset(below[[k]])) {
      cells[k] <- list(tflspec::tfl_unset())
    }
  }
  cells
}

# A target's own line of a band: its cells (NA or blank: none, a cell the
# layers below say taken away), left out (`omit`), or gone (`drop`: back to
# the layers' line of that number)
.pgs_set_line <- function(p, target, band, line, left = NA, center = NA, right = NA,
                          omit = FALSE, drop = FALSE) {
  sp <- .pgs_spec(p)
  target <- .pgs_def_target(sp, target, c(band, as.character(line)))
  layers <- .pgs_layers(sp, target)
  line <- as.character(line)
  value <- if (drop) NULL else if (omit) tflspec::tfl_unset() else {
    .pgs_line_value(layers, band, line, list(left = left, center = center, right = right))
  }
  own <- layers$own
  m <- own[[band]]
  if (!is.list(m) || .pgs_unset(m)) m <- list()
  # (the line's other keys, its own row_height_twips, stay with its cells)
  if (is.list(value) && !.pgs_unset(value) && is.list(m[[line]]) && !.pgs_unset(m[[line]])) {
    value <- c(value, m[[line]][setdiff(names(m[[line]]), c("left", "center", "right"))])
  }
  if (is.null(value)) m[[line]] <- NULL else m[line] <- list(value)
  own <- if (length(m)) {
    o2 <- own
    o2[band] <- list(m)
    o2
  } else {
    own[[band]] <- NULL
    own
  }
  .pgs_write(p, target, own)
}

# Why line `i` of a band (.pgs_lines()) cannot change places with the one
# above (`by` -1) or below it (1); NULL: it can.  A line's number says where
# it prints and which line of the layers below it covers, so only two lines
# written here, of the same part of the band, change places
.pgs_no_move <- function(d, i, by) {
  part <- function(k) if (grepl(":", d$line[k], fixed = TRUE)) sub(":.*$", "", d$line[k]) else ""
  j <- i + by
  if (!identical(d$from[i], "own")) {
    return("This line is not written here: its number decides its place. Press Change here to move it.")
  }
  if (d$omitted[i]) return("A line left out keeps its number.")
  if (j < 1L || j > nrow(d) || part(j) != part(i)) {
    return("No line to change places with in this part of the band.")
  }
  if (!identical(d$from[j], "own") || d$omitted[j]) {
    return("The line there is not written here (or left out): its number decides its place.")
  }
  NULL
}

# Two lines of a band change places: each number gets what the other printed,
# its cells, height and other keys.  What the line below that number has and
# the moved one has not is taken away, so nothing of it comes through
.pgs_move_line <- function(p, target, band, line, by) {
  sp <- .pgs_spec(p)
  d <- .pgs_lines(sp, target, band)
  i <- match(line, d$line)
  if (is.na(i) || !is.null(.pgs_no_move(d, i, by))) return(p)
  keys <- d$line[c(i, i + by)]
  target <- .pgs_def_target(sp, target, c(band, line))
  layers <- .pgs_layers(sp, target)
  now <- lapply(keys, function(k) .pgs_line_map(layers, band, k))
  own <- layers$own
  for (n in 1:2) {
    v <- now[[3L - n]]
    if (is.list(v)) {
      v <- Filter(Negate(.pgs_unset), v)
      under <- .pgs_line_map(layers[-1L], band, keys[n])
      for (k in setdiff(names(under), names(v))) v[[k]] <- tflspec::tfl_unset()
    }
    own[[band]][keys[n]] <- list(v)
  }
  .pgs_write(p, target, own)
}

# A target's own line's height (NULL: the band's, or the layers' below)
.pgs_set_line_height <- function(p, target, band, line, value) {
  sp <- .pgs_spec(p)
  target <- .pgs_def_target(sp, target, c(band, line))
  own <- .pgs_layers(sp, target)$own
  v <- own[[band]][[line]]
  if (!is.list(v) || .pgs_unset(v)) return(p)
  v$row_height_twips <- value
  own[[band]][line] <- list(v)
  .pgs_write(p, target, own)
}

# A target's whole band: `value` its own lines, !unset (left out), NULL (as
# the layers below have it)
.pgs_set_band <- function(p, target, band, value) {
  own <- .pgs_layers(.pgs_spec(p), target)$own
  own[band] <- if (!is.null(value)) list(value)
  .pgs_write(p, target, own)
}

# A token's text as typed: "(none)" in either language is the token left out
# here (!unset), as a band's cells read it
.pgs_token_value <- function(v) {
  v <- trimws(v %||% "")
  if (.is_none_text(v)) tflspec::tfl_unset() else v
}

# A target's own token (NULL: back to the layers'; !unset: left out)
.pgs_set_token <- function(p, target, name, value) {
  sp <- .pgs_spec(p)
  page <- .pgs_put(.pgs_layers(sp, target)$own, c("tokens", name), value)
  .pgs_write(p, target, page)
}

# ---- the definitions a study-wide edit writes ------------------------------

# The definition a definition target's edit of `path` goes to (decision
# 12-03): the one of its chain the value comes from, else the chain's root
# (standard: a key no definition sets).  A report's target is its own.
.pgs_def_target <- function(sp, target, path) {
  if (!is.na(target) && !.is_pattern_id(target)) return(target)
  ch <- .pgs_chain(sp$study, .pgs_def_id(sp, target))
  if (is.null(ch)) return(target)
  layers <- .pgs_layers(sp, target)
  f <- .pgs_find(layers, path)
  nm <- if (is.na(f$from)) .pgs_page_style(ch) else if (identical(f$from, "own")) {
    ch$chain[[1L]]
  } else sub("^def:", "", f$from)
  paste0("@", ch$series, "/", nm)
}

# The page style of a chain: the definition nearest its root that writes a
# page (page_standard under [page_standard, style_table]; a
# look writes none), else its root
.pgs_page_style <- function(ch) {
  has <- vapply(ch$chain, function(nm) is.list(ch$pages[[nm]]) && length(ch$pages[[nm]]) > 0L, NA)
  pg <- ch$chain[has]
  if (length(pg)) pg[[length(pg)]] else ch$chain[[length(ch$chain)]]
}

# Whether a definition's chain gives a page (a look gives none)
.pgs_has_page <- function(ch) {
  !is.null(ch) && any(vapply(ch$pages, function(x) is.list(x) && length(x) > 0L, NA))
}

# The file a definition is written to (the study's copy) and the reports
# whose page it reaches (their template's chain has it)
.pgs_def_file <- function(sp, def_id) {
  .style_page_file(sp$study$dir %||% "", sub("/.*$", "", def_id), sub("^[^/]*/", "", def_id))
}
.pgs_def_reports <- function(sp, def_id) {
  s <- sub("/.*$", "", def_id)
  nm <- sub("^[^/]*/", "", def_id)
  ids <- names(sp$outputs)
  ids[vapply(ids, function(i) {
    ch <- .pgs_chain(sp$study, .pgs_def_id(sp, i))
    !is.null(ch) && identical(ch$series, s) && nm %in% ch$chain
  }, NA)]
}

# The style definitions of the study's series that give a page
# (tflspec::tfl_styles(): the copy's, else the installed series'),
# page_standard first
.pgs_style_names <- function(sp) {
  s <- .pgs_study_series(sp$study)
  d <- tryCatch(tflspec::tfl_styles(sp$study, s), error = function(e) NULL)
  nm <- if (is.data.frame(d) && "name" %in% names(d)) d$name else character()
  # (the ones that give a page: a look, style_table, gives none)
  nm <- nm[vapply(nm, function(x) .pgs_has_page(.pgs_chain(sp$study, paste0(s, "/", x))), NA)]
  c(intersect(.page_style_main, nm), sort(setdiff(nm, .page_style_main)))
}

# A code report's page style: its template is a page style and a look of
# its series (`template: {name: [<series>/page_standard,
# <series>/style_table]}`); the choice replaces the page style.  A
# report whose template is a layout takes the layout's (none to choose here)
.pgs_set_style <- function(p, id, style) {
  sp <- .pgs_spec(p)
  o <- sp$outputs[[id]]
  if (is.null(o)) stop("The spec has no report ", id, ".", call. = FALSE)
  ch <- .pgs_chain(sp$study, .pgs_def_id(sp, id))
  if (is.null(ch) || !identical(ch$chain[[1L]], ch$style)) {
    stop("The report ", id, " takes its page from its template's style: no style to choose.",
         call. = FALSE)
  }
  if (!style %in% .pgs_style_names(sp)) stop("No style ", style, ".", call. = FALSE)
  # (a style that gives a page: a look gives none)
  sc <- .pgs_chain(sp$study, paste0(ch$series, "/", style))
  if (!.pgs_has_page(sc)) {
    stop("The style ", style, " is no page style: choose one that writes the page.", call. = FALSE)
  }
  tp <- if (is.list(o$template)) o$template else list()
  nm <- unlist(tp$name, use.names = FALSE)
  parts <- if (is.character(nm) && length(nm)) {
    sub("^[^/]*/", "", strsplit(paste(nm, collapse = "+"), "+", fixed = TRUE)[[1L]])
  }
  # (a page style replaces the report's, its look kept:
  # "<series>/<page>+<look>"; a study's style on a page and a look, as
  # compact, is the template alone)
  own <- length(sc$chain) == 1L
  new <- paste0(ch$series, "/", paste(c(style, if (own) parts[-1L]), collapse = "+"))
  if (identical(paste0(ch$series, "/", paste(parts, collapse = "+")), new)) return(p)
  tp$name <- new
  o["template"] <- list(tp)
  .spec_set_output(p, id, o, page_only = TRUE)
}

# The study's copy of its series, made at the user's click (never without
# one, decision 12-03): tfl_copy_templates() of the whole series into the
# saved study's folder
.pgs_copy_series <- function(sp) {
  dir <- sp$study$dir
  if (!is.character(dir) || length(dir) != 1L || is.na(dir) || !dir.exists(dir)) {
    stop("Save the study first: its copy of the series goes into its folder.", call. = FALSE)
  }
  s <- .pgs_study_series(sp$study)
  tfl_copy_templates(dir, series = s)
  invisible(TRUE)
}
