# The page sheets' helpers: what step 3's form and the sheets-side readers
# use to read and set a report's rows of the report half's sheets (report,
# page, header, footer, titles, footnotes, tokens): each value with where it
# comes from -- the report's own rows or Standard's (the blank rows).

.page_sheets <- c("report", "page", "header", "footer", "titles",
                  "footnotes", "tokens")

# A page configuration's id on the sheets and in the page dialog: "@<name>"
.is_pattern_id <- function(id) !is.na(id) & startsWith(id, "@")

# One cell of a one-row sheet (report, page): the row of `output_id` (NA:
# Standard's, "@name": a page configuration's).  NA or "": none -- the row is made
# for a value and goes when it says nothing.
.set_row_value <- function(x, sheet, col, value, output_id) {
  d <- .normalize_sheet(x$sheets[[sheet]], sheet)
  if (is.na(value) || !nzchar(trimws(value))) value <- NA_character_
  i <- if (is.na(output_id)) which(is.na(d$output_id)) else
    which(!is.na(d$output_id) & d$output_id == output_id)
  if (!length(i)) {
    if (is.na(value)) return(x)
    row <- d[0L, , drop = FALSE]
    row[1L, ] <- NA
    row$output_id <- output_id
    d <- if (is.na(output_id)) rbind(row, d) else rbind(d, row)
    i <- if (is.na(output_id)) 1L else nrow(d)
  }
  d[[col]][i[1L]] <- value
  rest <- setdiff(names(d), "output_id")
  # (a report's row of the report sheet is its kind's: kept even when empty)
  if (!identical(sheet, "report") && all(is.na(unlist(d[i[1L], rest])))) {
    d <- d[-i[1L], , drop = FALSE]
  }
  rownames(d) <- NULL
  x$sheets[[sheet]] <- d
  x
}

# The rows of one output_id: a report's, a page configuration's ("@name"), Standard's (NA)
.is_id <- function(ids, id) if (is.na(id)) is.na(ids) else !is.na(ids) & ids == id

# The bands whose study lines are the study's copy of its series
.study_bands <- c("header", "footer", "titles", "footnotes")

# A band's lines of the study's look -- its copy of its series' `standard`
# page (the sheets hold reports only, tflspec#1078: no study rows) -- as
# the band's sheet rows with a blank output_id, numbered as tflspec's
# sheets number them (.cfg_numbers(): first from 1, last ending at 99).  The
# copy as saved (the Page tab's unsaved edits not yet in it).  None when
# the planner has no spec to read it from.  `series`: a report's own
# (.report_series()); NULL, the study's one (a study of several: a stop,
# unless their lines are the same, .study_band_same()).
.study_band_rows <- function(x, band, series = NULL) {
  out <- .normalize_sheet(NULL, band)
  if (!band %in% .study_bands) return(out)
  sp <- .pgs_spec(x)
  if (is.null(sp)) return(out)
  if (is.null(series)) {
    all <- .pgs_series_all(sp$study)
    if (length(all) > 1L) {
      return(.study_band_same(lapply(all, function(s) .study_band_rows(x, band, s)), all))
    }
    series <- all
  }
  fn <- function(n) .tflspec_fn(n)
  rows <- tryCatch({
    cb <- fn(".page_config_band")(fn(".study_default_page")(sp$study, series)[[band]], band,
                                  "the page configuration") %||% list()
    # (the fixed lines' numbers come from the configuration alone: first
    # from 1, last ending at 99 -- tflspec#1116; the reports' own lines do
    # not move them)
    nums <- fn(".cfg_numbers")(cb)
    r <- list()
    for (blk in c("first", "last")) {
      lines <- cb[[blk]]
      if (!is.list(lines) || inherits(lines, "tfl_unset")) next
      for (k in names(lines)) {
        cells <- lines[[k]]
        txt <- function(cn) {
          if (inherits(cells, "tfl_unset")) return(if (cn == "left") "(none)" else NA_character_)
          v <- if (is.list(cells)) cells[[cn]]
          if (is.character(v) && length(v) == 1L) v else NA_character_
        }
        r[[length(r) + 1L]] <- data.frame(
          output_id = NA_character_, line = as.character(nums[[blk]][[k]] %||% k),
          left = txt("left"), center = txt("center"), right = txt("right"),
          stringsAsFactors = FALSE)
      }
    }
    if (length(r)) do.call(rbind, r)
  }, error = function(e) NULL)
  if (is.null(rows)) return(out)
  .normalize_sheet(rows, band)
}

# What the study's series each say (`each`, one a series), when it is the same;
# else a stop: what is asked of the whole study at once -- a TOC taken in, a
# title every report's header prints -- has no one answer
.study_band_same <- function(each, series) {
  if (length(unique(each)) == 1L) return(each[[1L]])
  stop(structure(class = c("tflplanner_several_series", "error", "condition"), list(
    message = sprintf(paste("The study's series %s have different page headers, footers or titles: this reads them for",
                            "all its reports at once. Keep them the same in the series, or add the reports",
                            "one by one from their templates."), paste(series, collapse = ", ")),
    call = NULL)))
}

# A band's study lines: the sheet's rows with a blank output_id (a view
# made before tflspec#1078, or one built in memory), else the study's copy
# of its series (.study_band_rows())
.study_band <- function(x, band, series = NULL) {
  d <- x$sheets[[band]]
  d <- if (is.null(d)) NULL else d[is.na(d$output_id), , drop = FALSE]
  if (NROW(d)) d else .study_band_rows(x, band, series)
}

# The levels a report's page is read from, nearest first: its own rows,
# then Standard's (a report has no page pattern: its page configuration is
# its style:, read from the spec; Standard: its own only)
.page_levels <- function(x, output_id) {
  if (is.na(output_id)) return(c(own = NA_character_))
  c(own = output_id, standard = NA)
}

.rows_of <- function(d, id) {
  if (is.null(d)) return(NULL)
  if (is.na(id)) d[is.na(d$output_id), , drop = FALSE] else
    d[!is.na(d$output_id) & d$output_id == id, , drop = FALSE]
}

# A one-row sheet's value for a report, and where it comes from:
# "own" or "standard" (NA: none says it)
page_value_from <- function(x, sheet, col, output_id) {
  lv <- .page_levels(x, output_id)
  for (k in names(lv)) {
    r <- .rows_of(x$sheets[[sheet]], lv[[k]])
    v <- if (NROW(r) && !is.null(r[[col]])) r[[col]][1L] else NA
    if (!is.na(v) && nzchar(trimws(v))) return(list(value = v, from = k))
  }
  list(value = NA_character_, from = NA_character_)
}

# What a report inherits for one cell: the value without its own row's,
# and where it comes from (.inherited_from)
.inherited_from <- function(x, sheet, col, output_id) {
  lv <- .page_levels(x, output_id)[-1L]
  for (k in names(lv)) {
    r <- .rows_of(x$sheets[[sheet]], lv[[k]])
    v <- if (NROW(r) && !is.null(r[[col]])) r[[col]][1L] else NA
    if (!is.na(v) && nzchar(trimws(v))) return(list(value = v, from = k))
  }
  list(value = NA_character_, from = NA_character_)
}
.inherited_value <- function(x, sheet, col, output_id) {
  .inherited_from(x, sheet, col, output_id)$value
}

# Set a report's own cell; the value Standard gives
# already is no difference: the own cell is cleared instead
set_page_cell <- function(x, sheet, col, output_id, value) {
  if (!is.na(value) && nzchar(trimws(value)) &&
      identical(trimws(value), trimws(.inherited_value(x, sheet, col, output_id) %||% ""))) {
    value <- NA_character_
  }
  .set_row_value(x, sheet, col, value, output_id)
}

# A band's lines (header, footer, titles, footnotes) for a report, as its
# page prints them, nearest level first: line, left, center, right, from
# ("own" / "standard"), and `omitted` (a "(none)" line: the
# line of that number a level below is not printed)
page_lines_from <- function(x, sheet, output_id) {
  d <- .normalize_sheet(x$sheets[[sheet]], sheet)
  lv <- .page_levels(x, output_id)
  out <- d[0L, , drop = FALSE]
  out$from <- character()
  for (k in names(lv)) {
    r <- .rows_of(d, lv[[k]])
    r <- r[!r$line %in% out$line, , drop = FALSE]
    if (nrow(r)) {
      r$from <- rep(k, nrow(r))
      out <- rbind(out, r)
    }
  }
  txt <- function(v) ifelse(is.na(v), "", trimws(v))
  out$omitted <- txt(out$left) == "(none)" | txt(out$center) == "(none)" |
    txt(out$right) == "(none)"
  n <- suppressWarnings(as.integer(out$line))
  out <- out[order(is.na(n), n, out$line), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# A report's own line of a band: set (its text), left out ("(none)"), or
# gone (back to Standard's line of that number)
# (the sheets' form of it; set_page_line() of R/page_api.R is the one the
# Page tab calls, on the spec)
.set_page_line_sheet <- function(x, sheet, output_id, line, left = NA, center = NA,
                                right = NA) {
  d <- .normalize_sheet(x$sheets[[sheet]], sheet)
  mine <- .is_id(d$output_id, output_id) & d$line %in% line
  row <- d[0L, , drop = FALSE]
  row[1L, ] <- NA
  row$output_id <- output_id
  row$line <- as.character(line)
  row$left <- left
  row$center <- center
  row$right <- right
  if (any(mine)) {
    d[which(mine)[1L], c("left", "center", "right")] <- row[1L, c("left", "center", "right")]
  } else {
    d <- rbind(d, row)
  }
  rownames(d) <- NULL
  x$sheets[[sheet]] <- d
  x
}

# The tokens a report's page has, nearest level first: name, value, from
page_tokens_from <- function(x, output_id) {
  d <- .normalize_sheet(x$sheets$tokens, "tokens")
  lv <- .page_levels(x, output_id)
  out <- d[0L, c("name", "value"), drop = FALSE]
  out$from <- character()
  for (k in names(lv)) {
    r <- .rows_of(d, lv[[k]])
    r <- r[!trimws(r$name) %in% out$name, c("name", "value"), drop = FALSE]
    if (nrow(r)) {
      r$from <- rep(k, nrow(r))
      out <- rbind(out, r)
    }
  }
  rownames(out) <- NULL
  out
}

# A report's own token value (NA: back to Standard's)
set_page_token <- function(x, output_id, name, value) {
  d <- .normalize_sheet(x$sheets$tokens, "tokens")
  mine <- .is_id(d$output_id, output_id) & trimws(d$name) == name
  if (is.na(value)) {
    d <- d[!mine, , drop = FALSE]
  } else if (any(mine)) {
    d$value[which(mine)[1L]] <- value
  } else {
    d <- rbind(d, .normalize_sheet(data.frame(output_id = output_id, name = name,
                                              value = value), "tokens"))
  }
  rownames(d) <- NULL
  x$sheets$tokens <- d
  x
}
