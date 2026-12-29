# The grids of the content and page steps (#1513, step 8): a grid is DRAWN
# from the reports' SPEC objects -- held nowhere -- and a cell edited in it is
# WRITTEN at its one place in the object of the report it belongs to, by the
# readers and writers the forms use.  Nothing else of the object is touched:
# a cell that did not change writes nothing.
#
# A grid's kind says what one of its rows is:
#   tokens   a value to insert: tokens.<name>
#   lines    a band's line: page.<band>.<line>.<column>
#   page     a report's own page: page.<function>.<argument>, a column
#   report   a report's settings: its page's, its object's, its TOC line's
# the content grids' kinds are R/grid_content.R's

# the grids (the code lists have their own screen)
.grid_sheets <- function() setdiff(c(table_sheets(), report_sheets()), "codelists")

.grid_kind <- function(sheet) {
  if (sheet %in% c("tokens", "page", "report", "variables", "cells", "digits", "columns")) return(sheet)
  if (sheet %in% .pgs_bands) return("lines")
  switch(sheet, tables = , layout = , style = "args", cell_styles = "styles", col_header = "header")
}

# ---- a cell's text and the object's value -----------------------------------

# (a text with a space at its start or end is typed, and shown, in quotes: the
# grid takes the spaces around a cell away)
.grid_cell_text <- function(v) {
  if (is.null(v)) return(NA_character_)
  if (.pgs_unset(v)) return("(none)")
  v <- paste(as.character(v), collapse = " | ")
  if (!is.na(v) && grepl("^\\s|\\s$", v)) paste0("\"", v, "\"") else v
}

# NULL: blank
.grid_cell_value <- function(x) {
  if (is.na(x) || !nzchar(x)) return(NULL)
  if (identical(x, "(none)")) return(tflspec::tfl_unset())
  x <- gsub("\r\n?", "\n", x)
  if (grepl("^\"\\s.*\"$|^\".*\\s\"$", x)) substr(x, 2L, nchar(x) - 1L) else x
}

# a cell of a line's column as the object holds it
.grid_line_value <- function(col, x) {
  v <- .grid_cell_value(x)
  if (col == "row_height_twips" && is.character(v)) v <- .pgs_value(v, "number")
  v
}

# ---- tokens -----------------------------------------------------------------

.grid_frame <- function(sheet, id, cols) {
  d <- .empty_sheet(sheet)
  if (!length(cols[[1L]])) return(d)
  d[seq_along(cols[[1L]]), ] <- NA_character_
  d$output_id <- rep(id, length(cols[[1L]]))
  for (k in names(cols)) d[[k]] <- unname(cols[[k]])
  d
}

.grid_tokens_frame <- function(id, tokens) {
  .grid_frame("tokens", id, list(
    name = as.character(names(tokens)),
    value = vapply(tokens, function(v) {
      # (a token given as empty: a row with a blank value)
      x <- .grid_cell_text(v)
      if (identical(x, "")) NA_character_ else x
    }, "")))
}

.grid_tokens_put <- function(own, was, now) {
  for (name in union(was$name, now$name)) {
    i <- match(name, was$name)
    j <- match(name, now$name)
    if (!is.na(i) && !is.na(j) && identical(was$value[i], now$value[j])) next
    own <- .pgs_put(own, c("tokens", name),
                    if (!is.na(j)) .grid_cell_value(now$value[j]) %||% "")
  }
  own
}

# ---- a band's lines ----------------------------------------------------------

# A report's own lines of a band (.pgs_flat_band()'s keys: "1", "first:1",
# "last:99") in the order they print
.grid_line_order <- function(keys) {
  rank <- ifelse(startsWith(keys, "first:"), 1L, ifelse(startsWith(keys, "last:"), 3L, 2L))
  num <- sub("^(first|last):", "", keys)
  n <- rep(NA_integer_, length(num))
  whole <- grepl("^[0-9]{1,9}$", num)
  n[whole] <- as.integer(num[whole])
  keys[order(rank, is.na(n), n, keys)]
}

# The number a line is shown by: its own; a line of a block (`first:`,
# `last:`) by the number the study's page configuration gives it
.grid_line_numbers <- function(sp, id, band, keys) {
  block <- grepl("^(first|last):", keys)
  out <- sub("^(first|last):", "", keys)
  if (any(block)) {
    ch <- .pgs_chain(sp$study, .pgs_def_id(sp, id))
    cfg <- Reduce(.pgs_merge, lapply(rev(ch$chain), function(nm) .pgs_def_own(sp, ch, nm)[[band]]),
                  accumulate = FALSE, list())
    nums <- .pgs_tflspec_fn(".cfg_numbers")(.pgs_tflspec_fn(".page_config_band")(cfg, band, "the page configuration") %||% list())
    for (i in which(block)) {
      blk <- sub(":.*$", "", keys[i])
      out[i] <- as.character(nums[[blk]][[out[i]]] %||% out[i])
    }
  }
  out
}

.grid_line_cols <- c("left", "center", "right", "row_height_twips")

# rows, with the object's key of each as the attribute `keys`
.grid_lines_frame <- function(sp, id, band) {
  m <- .pgs_flat_page(sp$outputs[[id]]$page %||% list(), FALSE)[[band]]
  if (!is.list(m) || .pgs_unset(m) || !length(m)) {
    return(structure(.empty_sheet(band), keys = character()))
  }
  keys <- .grid_line_order(names(m))
  cell <- function(col) vapply(keys, function(k) {
    l <- m[[k]]
    # (a line left out: "(none)" in its first cell)
    if (.pgs_unset(l)) return(if (col == "left") "(none)" else NA_character_)
    .grid_cell_text(l[[col]])
  }, "")
  cols <- c(list(line = .grid_line_numbers(sp, id, band, keys)),
            stats::setNames(lapply(.grid_line_cols, cell), .grid_line_cols))
  structure(.grid_frame(band, id, cols), keys = keys)
}

.grid_lines_put <- function(own, band, keys, was, now) {
  m <- own[[band]]
  if (!is.list(m) || .pgs_unset(m)) m <- list()
  i_was <- match(now$line, was$line)
  gone <- which(!was$line %in% now$line)
  new <- which(is.na(i_was))
  # (a line's number typed over: the row in its place, its line with all it holds)
  renamed <- intersect(gone, new)
  for (i in renamed) {
    i_was[i] <- i
    names(m)[names(m) == keys[i]] <- now$line[i]
    keys[i] <- now$line[i]
  }
  for (i in setdiff(gone, renamed)) m[[keys[i]]] <- NULL
  blank <- stats::setNames(list(), character())
  now_keys <- ifelse(is.na(i_was), now$line, keys[i_was])
  for (j in seq_len(nrow(now))) {
    k <- now_keys[j]
    i <- i_was[j]
    old <- function(col) if (is.na(i)) NA_character_ else was[[col]][i]
    changed <- Filter(function(col) !identical(old(col), now[[col]][j]), .grid_line_cols)
    if (!length(changed) && !is.na(i)) next
    line <- m[[k]]
    # (a line left out that gets a cell is a line again; one typed "(none)" alone is left out)
    if (!is.list(line) || .pgs_unset(line)) line <- blank
    for (col in changed) {
      v <- .grid_line_value(col, now[[col]][j])
      if (is.null(v)) line[[col]] <- NULL else line[col] <- list(v)
    }
    m[k] <- list(if (length(line) == 1L && .pgs_unset(line[[1L]]) && identical(names(line), "left"))
      tflspec::tfl_unset() else line)
  }
  # (rows moved: the lines in the grid's order)
  common <- now_keys[!is.na(i_was)]
  if (!identical(common, keys[keys %in% common])) {
    m <- m[c(intersect(now_keys, names(m)), setdiff(names(m), now_keys))]
  }
  if (length(m)) own[[band]] <- m else own[[band]] <- NULL
  own
}

# ---- a report's page ----------------------------------------------------------

# column -> <function>.<argument> of the report's own `page:`
.grid_page_places <- function() {
  cols <- setdiff(sheet_columns("page"), c("output_id", "note", "page_more"))
  fns <- vapply(cols, function(col) {
    if (col %in% c("font", "font_lang")) "rtf_document" else
      if (is.null(.pgs_field("rtf_page", col))) "rtf_style" else "rtf_page"
  }, "")
  stats::setNames(paste(fns, ifelse(cols == "font", "font_table", cols), sep = "."), cols)
}

# A place's function, argument and how its cell is read: the form's kind of
# the field (a half-point column holds half points, not the form's points)
.grid_place <- function(place) {
  fn <- sub("[.].*$", "", place)
  arg <- sub("^[^.]*[.]", "", place)
  kind <- .pgs_field(fn, arg)$kind %||% "text"
  list(fn = fn, arg = arg, kind = if (identical(kind, "pt")) "number" else kind)
}

# A column's cell as the report's own page says it (NA: it does not)
.grid_page_cell <- function(page, at) {
  v <- if (is.list(page[[at$fn]])) page[[at$fn]][[at$arg]]
  # (a call -- a watermark's look, rtf_watermark() -- is no cell: page_more)
  if (is.null(v) || inherits(v, "tfl_call")) return(NA_character_)
  if (.pgs_unset(v)) return("(none)")
  if (at$kind %in% c("font", "slots", "inches")) .pgs_show(v, at$kind) else .grid_cell_text(v)
}

# `page` with a column's cell typed: the form's value of the text
.grid_page_cell_put <- function(page, at, text) {
  v <- if (!is.na(text) && nzchar(text)) {
    f <- .pgs_field(at$fn, at$arg)
    if (at$kind == "inches" && .pgs_bad_text(f, text)) .stop_said(.pgs_problem_text(f))
    .pgs_value(text, at$kind)
  }
  # (a font: the family of the table's first font, its other keys kept)
  if (at$kind == "font" && !is.null(v) && !.pgs_unset(v)) {
    font <- page[[at$fn]][[at$arg]]
    if (is.list(font) && length(font) && !.pgs_unset(font)) {
      font[[1L]]$name <- v[[1L]]$name
      v <- font
    }
  }
  .pgs_put(page, c(at$fn, at$arg), v)
}

.grid_page_frame <- function(sp, id) {
  page <- sp$outputs[[id]]$page %||% list()
  at <- lapply(.grid_page_places(), .grid_place)
  cells <- vapply(at, function(a) .grid_page_cell(page, a), "")
  more <- .grid_page_more_text(.grid_page_more(page, at))
  if (all(is.na(cells)) && is.na(more)) return(.empty_sheet("page"))
  .grid_frame("page", id, c(as.list(cells), list(page_more = more)))
}

# What of a report's own page no column says (bands, the report's own keys
# apart): list(<function> = list(<argument> = value))
.grid_page_more <- function(page, at) {
  said <- vapply(at, function(a) paste(a$fn, a$arg), "")
  out <- list()
  for (fn in setdiff(names(page), c(.pgs_bands, "report"))) {
    for (arg in names(page[[fn]])) {
      v <- page[[fn]][[arg]]
      # (a font table of one font is the font column's; a call the column cannot say stays here)
      if (paste(fn, arg) %in% said && !inherits(v, "tfl_call") &&
          !(arg == "font_table" && length(v) > 1L)) next
      if (fn == "rtf_figures" && arg %in% c("width_twips", "height_twips")) next
      out[[fn]][arg] <- list(v)
    }
  }
  out
}

# (as YAML, by the functions that write and read the reports' files)
.grid_page_more_text <- function(more) {
  if (!length(more)) return(NA_character_)
  sub("\n$", "", yaml::as.yaml(.pgs_tflspec_fn(".calls_out")(more), indent.mapping.sequence = TRUE,
                               handlers = .pgs_tflspec_fn(".yaml_out_handlers")()))
}

.grid_page_more_read <- function(text) {
  if (is.na(text) || !nzchar(trimws(text))) return(list())
  more <- tryCatch(yaml::yaml.load(text, handlers = .pgs_tflspec_fn(".yaml_handlers")()),
                   error = function(e) .stop_said("page_more is not YAML: %s", conditionMessage(e)))
  if (!is.list(more) || is.null(names(more))) .stop_said("page_more is <function>: {<argument>: value}.")
  .pgs_tflspec_fn(".calls_in")(more)
}

# `page` with the cells of one row that differ (`was`, NULL: no row before)
.grid_page_put <- function(page, was, now) {
  places <- .grid_page_places()
  at <- lapply(places, .grid_place)
  cell <- function(d, col) if (is.null(d) || !nrow(d)) NA_character_ else d[[col]][1L]
  if (!identical(cell(was, "page_more"), cell(now, "page_more"))) {
    old <- .grid_page_more(page, at)
    for (fn in names(old)) for (arg in names(old[[fn]])) page <- .pgs_put(page, c(fn, arg), NULL)
    new <- .grid_page_more_read(cell(now, "page_more"))
    for (fn in names(new)) for (arg in names(new[[fn]])) page <- .pgs_put(page, c(fn, arg), new[[fn]][[arg]])
  }
  for (col in names(places)) {
    if (identical(cell(was, col), cell(now, col))) next
    page <- .grid_page_cell_put(page, at[[col]], cell(now, col))
  }
  page
}

# ---- a report's settings ------------------------------------------------------

# the report grid's columns that are the page's
.grid_report_places <- c(
  auto_section = "rtf_tables.auto_section", section_align = "rtf_tables.section_label_align",
  auto_title = "rtf_tables.auto_title", title_align = "rtf_tables.title_label_align",
  title_font_size_half_points = "rtf_titles.font_size_half_points",
  footnote_font_size_half_points = "rtf_footnotes.font_size_half_points",
  watermark = "rtf_document.watermark", page_break = "rtf_tables.page_break",
  space_before = "rtf_tables.space_before", first_rows = "rtf_tables.first_rows",
  cont_title = "rtf_tables.cont_title", figure_width_in = "rtf_figures.width_twips",
  figure_height_in = "rtf_figures.height_twips", ard_source = "report.ard_source")

.grid_report_place <- function(col) {
  at <- .grid_place(.grid_report_places[[col]])
  if (col %in% c("figure_width_in", "figure_height_in")) at$kind <- "inches"
  at
}

# (columns no report's file has a place for: shown blank, and grey)
.grid_no_place <- c(pattern = "pattern", extends = "extends")

.grid_own_style <- function(o) {
  if (!inherits(o$content, "tfl_r")) .builder_args(o$content, "plan_style")
}

.grid_report_frame <- function(p, sp, id) {
  o <- sp$outputs[[id]]
  page <- o$page %||% list()
  e <- .toc_entries(p)[[id]]
  text <- function(v) if (is.null(v)) NA_character_ else paste(unclass(v), collapse = "\n")
  cells <- vapply(names(.grid_report_places), function(col)
    .grid_page_cell(page, .grid_report_place(col)), "")
  name <- if (is.list(o$template)) o$template$name else o$template
  object <- if (!identical(o$data$object, "ard")) o$data$object
  off <- function(band) if (.pgs_unset(page[[band]])) "FALSE" else NA_character_
  more <- c(
    type = text(o$kind), template = .grid_cell_text(unlist(name)),
    file = text(e$file), program = text(e$program),
    table_font_size_half_points = .grid_cell_text(.grid_own_style(o)$font_size_half_points %||%
                                                    page$report$table_font_size_half_points),
    page_header = off("header"), page_footer = off("footer"),
    data_code = text(if (identical(o$data$source, "code")) o$data$code),
    content_code = text(if (inherits(o$content, "tfl_r")) o$content),
    ard_object = text(object),
    treatment = .grid_group_of(p, id)$value,
    population_label = text(o$tokens$OUTPUT_POPULATION))
  cells <- c(cells, more)
  cells <- c(cells, note = text(o$note))
  cols <- setdiff(sheet_columns("report"), "output_id")
  .grid_frame("report", id, stats::setNames(lapply(cols, function(col)
    if (col %in% names(cells)) cells[[col]] else NA_character_), cols))
}

# One report's settings as edited: each cell that differs, at its place
.grid_report_put <- function(p, id, was, now) {
  # (the row taken away: its settings; what the report is stays)
  if (!nrow(now)) {
    now <- was
    now[, setdiff(names(now), c("output_id", "type", "template"))] <- NA_character_
  }
  if (nrow(now) > 1L) .stop_said("The settings of %s are one row.", id)
  changed <- Filter(function(col) !identical(was[[col]], now[[col]]), names(now))
  typed <- function(col) if (!is.na(now[[col]]) && nzchar(now[[col]])) now[[col]]
  for (col in intersect(changed, names(.grid_no_place))) {
    if (!is.null(typed(col))) .stop_said("A report has no %s: its template names its page and look.", col)
  }
  sp <- .pgs_spec(p)
  o <- sp$outputs[[id]]
  own <- .pgs_flat_page(o$page %||% list(), FALSE)
  if (length(o$tokens)) own$tokens <- o$tokens
  for (col in intersect(changed, names(.grid_report_places))) {
    own <- .grid_page_cell_put(own, .grid_report_place(col), typed(col) %||% NA_character_)
  }
  for (col in intersect(changed, c("page_header", "page_footer"))) {
    band <- sub("page_", "", col)
    off <- identical(toupper(typed(col) %||% ""), "FALSE")
    if (off) own[[band]] <- tflspec::tfl_unset() else
      if (.pgs_unset(own[[band]])) own[[band]] <- NULL
  }
  if ("population_label" %in% changed) {
    own <- .pgs_put(own, c("tokens", "OUTPUT_POPULATION"), typed("population_label"))
  }
  figure <- identical(o$kind, "figure")
  if ("table_font_size_half_points" %in% changed && figure) {
    own <- .pgs_put(own, c("report", "table_font_size_half_points"), typed("table_font_size_half_points"))
  }
  p <- .pgs_write(p, id, own)
  if (any(c("type", "template", "ard_object") %in% changed)) {
    p <- .report_object_put(p, id, function(o) {
      if ("type" %in% changed) {
        if (is.null(typed("type"))) .stop_said("The report %s needs a type.", id)
        o$kind <- typed("type")
      }
      if ("template" %in% changed) {
        name <- trimws(strsplit(typed("template") %||% "", "|", fixed = TRUE)[[1L]])
        name <- name[nzchar(name)]
        if (!length(name)) .stop_said("The report %s needs a template.", id)
        if (!is.list(o$template)) o$template <- list()
        o$template$name <- name
      }
      if ("ard_object" %in% changed) o$data["object"] <- list(typed("ard_object"))
      o
    }, content = FALSE)
  }
  if ("table_font_size_half_points" %in% changed && !figure) {
    args <- .grid_own_style(.spec_output(p, id)) %||% list()
    v <- typed("table_font_size_half_points")
    args$font_size_half_points <- if (!is.null(v)) .pgs_value(v, "number")
    p <- .spec_set_items(p, id, list(list(fn = "plan_style", args = args, drop_empty = TRUE)))
  }
  for (step in c("data", "content")) {
    col <- paste0(step, "_code")
    if (col %in% changed) p <- set_step_code(p, id, step, typed(col) %||% NA_character_)
  }
  if ("treatment" %in% changed) p <- .grid_treatment_put(p, id, typed("treatment"))
  if ("note" %in% changed) {
    p <- .report_object_put(p, id, function(o) {
      o$note <- typed("note")
      o
    }, content = FALSE)
  }
  for (key in intersect(c("file", "program"), changed)) {
    p <- .set_toc_key(p, key, stats::setNames(list(typed(key)), id))
  }
  p
}

# ---- drawing ---------------------------------------------------------------

# The reports a grid's filter shows: "" every report, NA the study's own
# rows, an id that report
.grid_ids <- function(sp, p, target) {
  if (identical(target, "")) return(intersect(output_ids(p), names(sp$outputs)))
  if (is.na(target)) character() else intersect(target, names(sp$outputs))
}

.grid_report_rows <- function(p, sp, id, sheet) {
  o <- sp$outputs[[id]]
  switch(.grid_kind(sheet),
         args = .grid_args_frame(sheet, o, id),
         variables = .grid_variables_frame(p, o, id),
         cells = .grid_cells_frame(o, id),
         digits = .grid_digits_frame(o, id),
         columns = .grid_columns_frame(o, id),
         styles = .grid_styles_frame(o, id),
         header = .grid_header_frame(o, id),
         tokens = .grid_tokens_frame(id, sp$outputs[[id]]$tokens %||% list()),
         lines = .grid_lines_frame(sp, id, sheet),
         page = .grid_page_frame(sp, id),
         report = .grid_report_frame(p, sp, id))
}

# the study's own rows (no report): its values to insert
.grid_study_frame <- function(sp, sheet) {
  if (.grid_kind(sheet) == "tokens") .grid_tokens_frame(NA_character_, .pgs_study_tokens(sp$study))
}

# The rows one grid shows, from the objects: `target` as sheet_rows()'s
# output_id
# The rows a grid draws: the object's, then the typed rows it cannot hold
.grid_rows <- function(p, sheet, target = "") {
  if (is.null(p$spec)) return(sheet_rows(p, sheet, target))
  d <- .grid_object_rows(p, .pgs_spec(p), sheet, target)
  kept <- .kept_rows(p, sheet, target)
  note <- .kept_is_note(sheet, kept, d)
  d <- rbind(.note_fill(sheet, d, kept[note, , drop = FALSE]), kept[!note, , drop = FALSE])
  attr(d, "keys") <- NULL
  rownames(d) <- NULL
  d
}

# the rows the objects hold
.grid_object_rows <- function(p, sp, sheet, target) {
  do.call(rbind, c(
    list(.empty_sheet(sheet)),
    if (identical(target, "") || is.na(target)) list(.grid_study_frame(sp, sheet)),
    lapply(.grid_ids(sp, p, target), function(id) .grid_report_rows(p, sp, id, sheet))))
}

# ---- writing ---------------------------------------------------------------

# What a row must say to be placed; a row lacking it is kept by the grid
# until it has it (with every report shown, also its report).  A report's one
# row (page, report, tables, style, layout) has only its report to say.
.grid_row_incomplete <- function(kind, rows) {
  blank <- function(cols) Reduce(`&`, lapply(rows[cols], is.na), rep(TRUE, nrow(rows)))
  switch(kind,
         tokens = is.na(rows$name),
         lines = is.na(rows$line),
         variables = is.na(rows$variable),
         cells = is.na(rows$template) & (is.na(rows$row) | blank(c("digits", "signif"))),
         digits = is.na(rows$statistic),
         columns = is.na(rows$column),
         styles = blank(c("bold", "italic", "underline", "align", "indent_twips", "color", "background")),
         header = is.na(rows$line),
         rep(FALSE, nrow(rows)))
}

# The rows of a grid as edited, written into the objects.  `rows`: what the
# grid holds now.  Returns list(p =, pending =): `pending`, the rows that
# cannot be placed yet (no report, no key), which the grid keeps.
.grid_write <- function(p, sheet, target, rows) {
  before <- p <- .spec_ensure(p)
  rows <- .drop_blank_rows(as.data.frame(rows, stringsAsFactors = FALSE))
  if (!identical(target, "")) rows$output_id <- rep(target, nrow(rows))
  rows <- .normalize_sheet(rows, sheet)
  sp <- .pgs_spec(p)
  # (compared as the grid sends rows back: trimmed, "" as blank)
  kept <- .kept_rows(p, sheet, target)
  rownames(kept) <- NULL
  was <- .grid_object_rows(p, sp, sheet, target)
  # (the kept rows drawn as rows of their own; the others are notes of `was`)
  note <- .kept_is_note(sheet, kept, was)
  held <- kept[!note, , drop = FALSE]
  was <- .normalize_sheet(.note_fill(sheet, was, kept[note, , drop = FALSE]), sheet)
  numbered <- FALSE
  if (.grid_kind(sheet) == "lines") {
    n <- .grid_number_lines(rows, names(sp$outputs))
    numbered <- !identical(n$line, rows$line)
    rows <- n
  }
  none <- is.na(rows$output_id)
  # (the study's own rows are its values to insert: those drawn with no
  # report -- with every report shown, a row typed without its report yet is
  # not one of them)
  study <- if (.grid_kind(sheet) != "tokens") rep(FALSE, nrow(rows)) else
    none & if (identical(target, "")) rows$name %in% was$name[is.na(was$output_id)] else TRUE
  off <- sheet %in% .kept_bands &
    rows$output_id %in% Filter(function(id) .kept_band_off(sp, id, sheet), names(sp$outputs))
  unplaced <- off | .grid_row_incomplete(.grid_kind(sheet), rows) |
    !(study | rows$output_id %in% names(sp$outputs))
  new <- rbind(rows[unplaced, , drop = FALSE],
               if (sheet != "report") .note_rows(sheet, rows[!unplaced & rows$output_id %in% names(sp$outputs), , drop = FALSE]))
  rownames(new) <- NULL
  if (!identical(new, kept)) p <- .kept_set(p, sheet, target, new)
  # (a note of a row the object holds is in no object, but the report's own)
  bare <- function(d) if (sheet == "report") d else d[names(d) != "note"]
  rows <- rows[!unplaced, , drop = FALSE]
  if (identical(target, "") || is.na(target)) {
    p <- .grid_write_study(p, sheet, was[is.na(was$output_id), , drop = FALSE],
                           rows[is.na(rows$output_id), , drop = FALSE])
  }
  for (id in unique(c(.grid_ids(sp, p, target), rows$output_id[!is.na(rows$output_id)]))) {
    a <- was[.is_id(was$output_id, id), , drop = FALSE]
    b <- rows[.is_id(rows$output_id, id), , drop = FALSE]
    rownames(a) <- rownames(b) <- NULL
    if (!identical(bare(a), bare(b))) p <- .grid_put(p, sheet, id, a, b)
  }
  moved <- sheet == "report" &&
    !identical(p$kept[.kept_bands], before$kept[.kept_bands])
  list(p = p, numbered = numbered, moved = moved)
}

# A line typed without its number is the report's next one (a line's number
# is its place in the file: there is none without); one that is no number is
# refused
.grid_number_lines <- function(rows, ids) {
  bad <- rows$line[!is.na(rows$line) & !grepl("^[0-9]+$", rows$line)]
  if (length(bad)) .stop_said("A line's number is a whole number, not %s.", bad[1L])
  for (i in which(is.na(rows$line) & rows$output_id %in% ids)) {
    n <- as.integer(rows$line[.is_id(rows$output_id, rows$output_id[i])])
    rows$line[i] <- as.character(max(0L, n, na.rm = TRUE) + 1L)
  }
  rows
}

.grid_write_study <- function(p, sheet, was, now) {
  if (.grid_kind(sheet) != "tokens") return(p)
  for (name in union(was$name, now$name)) {
    i <- match(name, was$name)
    j <- match(name, now$name)
    if (!is.na(i) && !is.na(j) && identical(was$value[i], now$value[j])) next
    p <- set_study_token(p, name, if (!is.na(j)) if (is.na(now$value[j])) "" else now$value[j])
  }
  p
}

# One report's rows of one grid, as they were and as they are: the cells that
# differ written into its object
.grid_put <- function(p, sheet, id, was, now) {
  switch(.grid_kind(sheet),
         report = return(.grid_report_put(p, id, was, now)),
         args = return(.grid_args_put(p, sheet, id, was, now)),
         variables = return(.grid_variables_put(p, id, was, now)),
         cells = return(.grid_cells_put(p, id, was, now)),
         digits = return(.grid_digits_put(p, id, was, now)),
         columns = return(.grid_columns_put(p, id, was, now)),
         styles = return(.grid_styles_put(p, id, was, now)),
         header = return(.grid_header_put(p, id, was, now)))
  sp <- .pgs_spec(p)
  o <- sp$outputs[[id]]
  own <- .pgs_flat_page(o$page %||% list(), FALSE)
  if (length(o$tokens)) own$tokens <- o$tokens
  own <- switch(.grid_kind(sheet),
                tokens = .grid_tokens_put(own, was, now),
                lines = .grid_lines_put(own, sheet, attr(.grid_lines_frame(sp, id, sheet), "keys"), was, now),
                page = {
                  if (nrow(now) > 1L) .stop_said("The page of %s is one row.", id)
                  .grid_page_put(own, was, now)
                })
  .pgs_write(p, id, own)
}
