# Step 3 on the YAML spec (#438, step B4 of the "YAML native" plan): a
# page's values read layer by layer from the `page:` maps -- the report's
# own (spec/outputs/<id>.yml) over its page configuration (a style set of
# spec/defaults.yml `styles:`, the report's `style:` or the study's
# default, settings.style; tflspec's PP-1b), the study's page between them
# (spec/defaults.yml `page: defaults:`, what the study changes over every
# set; read only here) and the study's tokens (study.yml `tokens:`) -- each
# with where it comes from, and written into the one layer's file, only the
# key changed.  The sheets' view of that
# layer is made again from the spec, so the screens that read the sheets
# see the same.
#
# A target is a report's id, a page configuration ("@<name>", the screen's
# "pattern") or NA (Standard: the study's default configuration).  A
# configuration is complete: no layer lies under it.  The keys are
# rtfreporter's: a function, then its argument (rtf_page: paper_size), or a
# band and its line (footer: 'last:99': left; a configuration's line is in
# its block `first` or `last`, a report's own line is its body, a report's
# `first:` / `last:` lines change the configuration's), or tokens and a
# name.  `!unset` (tflspec::tfl_unset()) takes away what a layer below says:
# a line or a token left out, a value none.

# ---- the fields: rtfreporter's functions and the arguments tflspec writes

# The titles' and the footnotes' style (rtf_titles(), rtf_footnotes()): the
# size first, as their cards show it
.pgs_band_fields <- list(
  list(arg = "font_size_half_points", label = "Font size (pt)", kind = "pt"),
  list(arg = "row_height_twips", label = "Row height (twips)", kind = "number"),
  list(arg = "markup", label = "Markup", kind = "choice",
       choices = c("script", "relational", "all", "none")),
  list(arg = "font", label = "Font", kind = "text", choices = c("Courier", "Courier New")),
  list(arg = "align", label = "Alignment", kind = "choice", choices = c("left", "center", "right")))

# One card a function; its fields in the function's order (formals).  kind:
# choice, number, pt (half points shown as points), text, logical, inches
# (twips shown as inches, or fit).  `arg` is the YAML key.
.pgs_fields <- list(
  rtf_page = list(
    list(arg = "paper_size", label = "Paper", kind = "choice",
         choices = c("letter", "legal", "A4", "A3", "A5")),
    list(arg = "orientation", label = "Orientation", kind = "choice",
         choices = c("landscape", "portrait")),
    list(arg = "width_in", label = "Width (in)", kind = "number"),
    list(arg = "height_in", label = "Height (in)", kind = "number"),
    list(arg = "margin_top_in", label = "Top (in)", kind = "number"),
    list(arg = "margin_bottom_in", label = "Bottom (in)", kind = "number"),
    list(arg = "margin_left_in", label = "Left (in)", kind = "number"),
    list(arg = "margin_right_in", label = "Right (in)", kind = "number"),
    list(arg = "header_dist_in", label = "Header distance (in)", kind = "number"),
    list(arg = "footer_dist_in", label = "Footer distance (in)", kind = "number")),
  # rtf_style()'s shared level (its sections, table: titles: ..., have no
  # fields: kept as the YAML says them)
  rtf_style = list(
    list(arg = "font", label = "Font family", kind = "text", choices = c("Courier", "Courier New")),
    list(arg = "font_size_half_points", label = "Font size (pt)", kind = "pt"),
    list(arg = "row_height_twips", label = "Row height (twips)", kind = "number"),
    list(arg = "cell_padding_left_twips", label = "Cell padding, left (twips)", kind = "number"),
    list(arg = "cell_padding_right_twips", label = "Cell padding, right (twips)", kind = "number"),
    list(arg = "cell_padding_top_twips", label = "Cell padding, top (twips)", kind = "number"),
    list(arg = "cell_padding_bottom_twips", label = "Cell padding, bottom (twips)", kind = "number"),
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
         choices = c("left", "center", "right"))),
  rtf_figures = list(
    list(arg = "width_twips", label = "Width (in)", kind = "inches"),
    list(arg = "height_twips", label = "Height (in)", kind = "inches"),
    list(arg = "align", label = "Alignment", kind = "choice", choices = c("left", "center", "right"))),
  rtf_titles = .pgs_band_fields,
  rtf_footnotes = .pgs_band_fields)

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

# ---- reading ---------------------------------------------------------------

# The spec with the view's edits in it, made when the planner has none
.pgs_spec <- function(p) {
  if (is.null(p)) return(NULL)
  sp <- tryCatch(.spec_now(.spec_ensure(p)), error = function(e) NULL)
  if (is.null(sp) || !inherits(sp$study, "tfl_study_spec")) NULL else sp
}

# The page maps a target's page is put together from, nearest first, named
# by where they are: own, style:<name>, pattern:<name>, defaults
.pgs_layers <- function(sp, target) {
  lapply(.pgs_layers_as_said(sp, target), .pgs_style_norm)
}

# A page's old rtf_default_format (rtfreporter's, deprecated: rtf_style())
# read as rtf_style's shared level, rtf_style's own keys winning, as
# tflspec reads it (#537).  The own layer is written back so: rtf_style.
.pgs_style_norm <- function(page) {
  old <- if (is.list(page)) page$rtf_default_format
  if (!is.list(old) || .pgs_unset(old) || !length(old)) return(page)
  new <- page$rtf_style
  if (!.pgs_unset(new)) {
    if (!is.list(new)) new <- list()
    for (k in setdiff(names(old), names(new))) new[k] <- list(old[[k]])
    page["rtf_style"] <- list(if (length(new)) new)
  }
  page$rtf_default_format <- NULL
  page
}

# ---- the study's page configurations (a style set of defaults.yml styles:)

.pgs_blocks <- c("first", "last")
.pgs_bands <- c("header", "footer", "titles", "footnotes")

# The name of the study's default configuration: study.yml settings.style,
# else standard (the study's own set of that name, else its series' style;
# tflspec's .style_default_name())
.pgs_default_style <- function(st) {
  nm <- st$study$settings$style
  if (is.character(nm) && length(nm) == 1L && !is.na(nm) && nzchar(nm)) nm else "standard"
}

# The configuration a report uses: its `style:`, else the study's default
.pgs_style_of <- function(sp, id) {
  nm <- sp$outputs[[id]]$style
  if (is.character(nm) && length(nm) == 1L && !is.na(nm) && nzchar(nm)) nm
  else .pgs_default_style(sp$study)
}

# The series' styles the study has no set of its own of (tflspec's
# tfl_styles(), source "series": the style definitions in the series'
# templates folder, the study's copy first); read only here
.pgs_series_style_names <- function(st) {
  d <- tryCatch(tflspec::tfl_styles(st), error = function(e) NULL)
  if (is.null(d)) character() else d$name[d$source == "series"]
}

# A series style's page (read only: its definition's chain folded, tflspec's
# .style_def_page()): `<series>/<style>` names the series, else `series` (the
# report's template's), else tflspec's own series; NULL when there is no
# style of that name
.pgs_series_style_page <- function(st, name, series = NULL) {
  if (is.character(name) && length(name) == 1L && !is.na(name) && grepl("/", name, fixed = TRUE)) {
    series <- sub("/.*$", "", name)
    name <- sub("^[^/]*/", "", name)
  }
  f <- get0(".style_def_page", envir = asNamespace("tflspec"), mode = "function")
  if (!is.function(f)) return(NULL)
  dir <- if (is.list(st)) st$dir
  tryCatch(f(name, series, dir), error = function(e) NULL)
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

# A configuration's page as the layers hold it (.pgs_set_page())
.pgs_cfg_page <- function(st, name, series = NULL) {
  .pgs_flat_page(.pgs_set_page(st, name, series) %||% list(), TRUE)
}

# The page a name gives (tflspec's .tpl_style_set(), without the study's
# page over it): its page set -- the study's own (spec/defaults.yml
# `styles:`), else the style of that name of the report's series (`series`,
# its template's; tflspec's own series when NULL) -- and, for a name with no
# page set (a set of the data or content step only, `<name>: {}`), the
# study's default set's, else the series' standard (canon 11-28 CANON-1: a
# step with no set of the name does nothing)
.pgs_set_page <- function(st, name, series = NULL) {
  .pgs_page_of(st, name, series) %||% .pgs_page_of(st, .pgs_default_style(st), series) %||%
    .pgs_series_style_page(st, "standard", series)
}

# The page set of a name, as .pgs_set_page() looks it up; NULL when none
# has it.  The series is closed: no other series is searched (tflspec).
.pgs_page_of <- function(st, name, series = NULL) {
  own <- if (!grepl("/", name, fixed = TRUE)) st$styles[[name]]
  if (!is.null(own$page)) return(own$page)
  .pgs_series_style_page(st, name, series)
}

# The series of a report's template ("<series>/<name>"), NULL for none
.pgs_series_of <- function(o) {
  nm <- if (is.list(o$template)) o$template$name else o$template
  if (is.character(nm) && length(nm) == 1L && !is.na(nm) && grepl("/", nm, fixed = TRUE)) {
    sub("/.*$", "", nm)
  }
}

# The study's page (spec/defaults.yml `page: defaults:`) as a layer over a
# report's set (`cfg`, its flat page): its keys by line; a block it takes
# away (`footer: {last: !unset}`) takes away each line of that block of the
# set's
.pgs_study_page <- function(st, cfg) {
  pg <- st$defaults$page
  if (!is.list(pg) || !length(pg)) return(list())
  for (b in intersect(.pgs_bands, names(pg))) {
    m <- pg[[b]]
    if (!is.list(m) || .pgs_unset(m)) next
    gone <- names(m)[names(m) %in% .pgs_blocks & vapply(m, .pgs_unset, NA)]
    m[gone] <- NULL
    m <- .pgs_flat_band(m, TRUE)
    below <- names(cfg[[b]])
    for (k in below[sub(":.*$", "", below) %in% gone]) m[k] <- list(tflspec::tfl_unset())
    pg[b] <- list(m)
  }
  pg
}

# The study's tokens (study.yml `tokens:`)
.pgs_study_tokens <- function(st) {
  tk <- st$study$tokens
  if (is.list(tk)) tk else list()
}

.pgs_layers_as_said <- function(sp, target) {
  st <- sp$study
  tk <- .pgs_study_tokens(st)
  if (is.na(target) || .is_pattern_id(target)) {
    # the study's default configuration, or one by its name: complete, and the
    # study's tokens beside it (their own file, study.yml)
    pg <- .pgs_cfg_page(st, if (is.na(target)) .pgs_default_style(st) else substring(target, 2L))
    if (length(tk)) pg$tokens <- tk
    return(list(own = pg))
  }
  o <- sp$outputs[[target]]
  out <- list(own = .pgs_flat_page(o$page %||% list(), FALSE))
  # (the report's tokens: its top-level `tokens:`, canon 12-01)
  if (length(o$tokens)) out$own$tokens <- o$tokens
  nm <- .pgs_style_of(sp, target)
  cfg <- .pgs_cfg_page(st, nm, .pgs_series_of(o))
  # (the study's page over the set, with the study's tokens: the study's
  # layer; tflspec: the set < the study's page < template < report)
  dflt <- .pgs_study_page(st, cfg)
  if (length(tk)) dflt$tokens <- tk
  if (length(dflt)) out$defaults <- dflt
  out[[paste0("style:", nm)]] <- cfg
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
.pgs_lines <- function(sp, target, band) {
  layers <- .pgs_layers(sp, target)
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
    cells <- .pgs_resolved_list(lapply(layers, function(l) {
      m <- l[[band]]
      if (.pgs_unset(m)) m else if (is.list(m)) m[[ln]]
    }))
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
.pgs_tokens <- function(sp, target) {
  layers <- .pgs_layers(sp, target)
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

# Every page of a spec, and the reports' styles: what step 3's form is
# drawn from (a value that changes when they do)
.pgs_pages <- function(sp) {
  if (is.null(sp)) return(NULL)
  list(lapply(sp$study$styles, `[[`, "page"), sp$study$study$tokens, sp$study$study$settings$style,
       lapply(sp$outputs, function(o) list(o$page, o$style)), sp$study$defaults$page)
}

# the page configurations of the study other than its default (defaults.yml
# `styles:`): what the screen calls its page patterns
.pgs_patterns <- function(sp) {
  sort(setdiff(names(sp$study$styles %||% list()), .pgs_default_style(sp$study)))
}

# a report's configuration when it is not the study's default (NA: Standard)
.pgs_pattern_of <- function(sp, id) {
  nm <- .pgs_style_of(sp, id)
  if (identical(nm, .pgs_default_style(sp$study))) NA_character_ else nm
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
  p <- .spec_ensure(p)
  p <- .spec_sync(p, p$spec$meta)
  attr(p, "changed") <- NULL
  if (!length(page)) page <- NULL
  sp <- p$spec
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
  st <- sp$study
  nm <- if (is.na(target)) .pgs_default_style(st) else substring(target, 2L)
  # (a name the study has no page set of: a series' style, or a set of the
  # data or content step only, `<name>: {}` -- its page is not the study's
  # to change here)
  if (is.null(st$styles[[nm]]$page)) {
    if (!is.null(st$styles[[nm]])) {
      stop("The set ", nm, " has no page configuration of its own (defaults.yml styles:): its ",
           "reports take the study's default one's page. Add one to defaults.yml styles: to ",
           "change it here.", call. = FALSE)
    }
    if (!is.null(.pgs_series_style_page(st, nm))) {
      stop("The page configuration ", nm, " is the series' style (its templates/", nm, ".yml): ",
           "give the study a set of that name (defaults.yml styles:) to change it here.",
           call. = FALSE)
    }
    stop("The study has no page configuration ", nm, " (defaults.yml styles:); ",
         "add it first (it is neither one of the study's nor a style of its series).", call. = FALSE)
  }
  old_tk <- old$tokens
  old$tokens <- NULL
  new_tk <- page$tokens
  page$tokens <- NULL
  styles_changed <- !identical(page %||% list(), old)
  # (the set's page only: the study's page, `page: defaults:`, is written
  # back as the study has it)
  if (styles_changed) sp$study$styles[[nm]]["page"] <- list(.pgs_unflat_page(page, TRUE))
  if (!identical(new_tk %||% list(), old_tk %||% list())) {
    sp$study$study$tokens <- if (length(new_tk)) new_tk
    sp$text[[.study_file]] <- .study_yml_tokens_lines(sp$text[[.study_file]], new_tk)
  }
  p$spec <- sp
  if (styles_changed) .spec_set_study_part(p, "defaults") else .spec_view_study_page(p)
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

# One study part's file written from the spec (tflspec::tfl_write_study_part()),
# and the view's study rows (blank and @<configuration>) of the report
# sheets made again from it
.spec_set_study_part <- function(p, part) {
  sp <- p$spec
  rel <- file.path(study_layout()[["spec"]], paste0(part, ".yml"))
  sp$text[[rel]] <- .study_part_lines(sp$study, part, old = sp$text[[rel]])
  sp$text <- sp$text[sort(names(sp$text), method = "radix")]
  p$spec <- sp
  .spec_view_study_page(p)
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

# spec/options.yml as the bridge gives it (`now`: the rounding, the study
# sheet's key) with the rest of the spec's (`spec`): the company tokens and
# rtfreporter's and tflspec's `options:` (PR-3a), which the sheets do not
# hold (canon 12-01).  NULL: nothing to write.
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
# is the old one: a writer may write it -- the bridge writes the study's
# code lists -- but `old` (the spec's text) is the newer (an unsaved ADaM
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
  at <- which(is_key(lines) & key_of(lines) %in% steps)[1L]
  if (is.na(at)) c(lines, kept) else append(lines, kept, after = at - 1L)
}

# A page configuration's one row of the report sheet (output_id only): all
# there is of a configuration with no page rows
.pattern_marker <- function(x, id) {
  d <- .normalize_sheet(x$sheets$report, "report")
  row <- d[0L, , drop = FALSE]
  row[1L, ] <- NA
  row$output_id <- id
  x$sheets$report <- rbind(d, row)
  x
}

# Whether the view has a row of the configuration `id` in any of the sheets
.pattern_in_view <- function(x, id, sheets = .page_sheets) {
  any(vapply(x$sheets[sheets], function(d) any(d$output_id %in% id), NA))
}

# A configuration's name: a letter, then letters, digits or _
.pattern_rx <- "^[A-Za-z][A-Za-z0-9_]*$"

# The view's study rows of the report sheets (the study's default page
# configuration and tokens: blank output_id) made again from the spec
.spec_view_study_page <- function(p) {
  st <- p$spec$study
  lean <- st
  if (!is.null(lean$defaults)) lean$defaults["content"] <- list(NULL)
  lean$styles <- lapply(lean$styles, function(l) { l["content"] <- list(NULL); l })
  v <- .planner_from_spec(lean, list())
  no_id <- function(d) { d$output_id <- NULL; rownames(d) <- NULL; d }
  # (the study's default configuration and tokens are the blank rows; the
  # other configurations have no rows in the sheets)
  for (s in report_sheets()) {
    new <- sheet_rows(v, s, NA_character_)
    old <- sheet_rows(p, s, NA_character_)
    if (!identical(no_id(old), no_id(new))) p <- set_sheet_rows(p, s, NA_character_, no_id(new))
  }
  # (a page configuration is a name on the sheets too: a configuration with
  # nothing that differs from the default rows has one empty row of the report
  # sheet, so a report's pattern cell is known)
  keep <- setdiff(names(st$styles), .pgs_default_style(st))
  for (nm in keep) {
    if (!.pattern_in_view(p, paste0("@", nm))) p <- .pattern_marker(p, paste0("@", nm))
  }
  if (!is.null(p$spec$base)) p$spec$base <- .planner_body(p)
  p
}

# A target's argument set: `value` the YAML value (NULL: back to the
# layers below; !unset: none).  A value the layers below say already is
# no difference: the key goes instead.
.pgs_set_arg <- function(p, target, fn, arg, value) {
  sp <- .pgs_spec(p)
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

# A target's own line of a band: its cells (NA or blank: none, a cell the
# layers below say taken away), left out (`omit`), or gone (`drop`: back to
# the layers' line of that number)
.pgs_set_line <- function(p, target, band, line, left = NA, center = NA, right = NA,
                          omit = FALSE, drop = FALSE) {
  sp <- .pgs_spec(p)
  layers <- .pgs_layers(sp, target)
  line <- as.character(line)
  value <- if (drop) NULL else if (omit) tflspec::tfl_unset() else {
    below <- .pgs_resolved_list(lapply(layers[-1L], function(l) {
      m <- l[[band]]
      if (.pgs_unset(m)) m else if (is.list(m)) m[[line]]
    }))
    parts <- list(left = left, center = center, right = right)
    if (any(vapply(parts, function(v) .is_none_text(v %||% ""), NA))) {
      tflspec::tfl_unset()
    } else {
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
  }
  own <- layers$own
  m <- own[[band]]
  if (!is.list(m) || .pgs_unset(m)) m <- list()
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

# ---- the page configuration a report uses ---------------------------------

# A report's page configuration (NA or "Standard": the study's default): its
# `style:`.  A name the study's styles: or its series' styles have; the
# study's default one is no choice (`style:` goes).
.pgs_set_pattern <- function(p, id, pattern) {
  if (!is.na(pattern) && identical(pattern, "Standard")) pattern <- NA_character_
  sp <- .pgs_spec(p)
  o <- sp$outputs[[id]]
  if (is.null(o)) stop("The spec has no report ", id, ".", call. = FALSE)
  if (!is.na(pattern) && !pattern %in% c(names(sp$study$styles), .pgs_series_style_names(sp$study))) {
    stop("No page configuration ", pattern, ".", call. = FALSE)
  }
  if (!is.na(pattern) && identical(pattern, .pgs_default_style(sp$study))) pattern <- NA_character_
  new <- if (is.na(pattern)) NULL else pattern
  if (identical(o$style, new)) return(p)
  o["style"] <- list(new)
  p <- .spec_ensure(p)
  p <- .spec_sync(p, p$spec$meta)
  .spec_set_output(p, id, o, page_only = TRUE)
}

# A report's `extends` as one line (a map by step: content: none; data: a, b)
.pgs_extends_label <- function(x) {
  if (is.null(x)) return("-")
  if (!is.list(x)) return(paste(x, collapse = ", "))
  paste(sprintf("%s: %s", names(x), vapply(x, paste, "", collapse = ", ")), collapse = "; ")
}

# The reports that use a page configuration
.pgs_pattern_reports <- function(sp, name) {
  ids <- names(sp$outputs)
  ids[vapply(ids, function(i) identical(.pgs_style_of(sp, i), name), NA)]
}

# A configuration's name: a letter, then letters, digits or _; not the
# screen's word for the default.  (A series style's name is allowed: the
# study's own set of that name is the one its reports take, tflspec.)
.pgs_check_name <- function(st, name, what = "A page configuration's") {
  name <- trimws(sub("^@", "", name %||% ""))
  if (!grepl(.pattern_rx, name)) {
    stop(what, " name is a letter, then letters, digits or _ (Compact): not '", name, "'.",
         call. = FALSE)
  }
  if (identical(name, "Standard")) {
    stop("Standard is the study's default configuration here: give the new one another name.",
         call. = FALSE)
  }
  if (name %in% names(st$styles)) stop("There is a page configuration '", name, "' already.", call. = FALSE)
  name
}

# A new page configuration: a copy of the study's default one (a set is
# complete: it shares nothing)
.pgs_add_pattern <- function(p, name) {
  p <- .spec_ensure(p)
  p <- .spec_sync(p, p$spec$meta)
  sp <- p$spec
  name <- .pgs_check_name(sp$study, name)
  base <- sp$study$styles[[.pgs_default_style(sp$study)]]
  # (its page the default set's page as reports take it: the study's own,
  # a series', a built-in one -- complete; the study's page lies over both)
  sp$study$styles[[name]] <- list(page = .pgs_set_page(sp$study, .pgs_default_style(sp$study)),
                                  content = base$content %||% list())
  p$spec <- sp
  .spec_set_study_part(p, "defaults")
}

# A page configuration renamed: its set and the reports that use it
.pgs_rename_pattern <- function(p, name, new) {
  p <- .spec_ensure(p)
  p <- .spec_sync(p, p$spec$meta)
  sp <- p$spec
  if (!name %in% .pgs_patterns(sp)) stop("No page configuration ", name, ".", call. = FALSE)
  new <- .pgs_check_name(sp$study, new)
  used <- .pgs_pattern_reports(sp, name)
  sty <- sp$study$styles
  names(sty)[names(sty) == name] <- new
  sp$study$styles <- sty
  p$spec <- sp
  p <- .spec_set_study_part(p, "defaults")
  for (id in used) {
    o <- p$spec$outputs[[id]]
    o["style"] <- list(new)
    p <- .spec_set_output(p, id, o, page_only = TRUE)
  }
  p
}

# A page configuration no report uses taken away (the study's default one
# stays)
.pgs_remove_pattern <- function(p, name) {
  p <- .spec_ensure(p)
  p <- .spec_sync(p, p$spec$meta)
  sp <- p$spec
  if (!name %in% .pgs_patterns(sp)) stop("No page configuration ", name, ".", call. = FALSE)
  used <- .pgs_pattern_reports(sp, name)
  if (length(used)) {
    stop("The page configuration '", name, "' is used by ", paste(used, collapse = ", "),
         ": choose another for them first.", call. = FALSE)
  }
  sp$study$styles[[name]] <- NULL
  p$spec <- sp
  .spec_set_study_part(p, "defaults")
}
