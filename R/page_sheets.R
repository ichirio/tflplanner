# The page sheets' helpers: what step 3's form and the sheets-side readers
# use to read and set a report's rows of the report half's sheets (report,
# page, header, footer, titles, footnotes, tokens): each value with where it
# comes from -- the report's own rows or Standard's (the blank rows).

.page_sheets <- c("report", "page", "header", "footer", "titles",
                  "footnotes", "tokens")

# A page configuration's id on the sheets and in the page dialog: "@<name>"
.is_pattern_id <- function(id) !is.na(id) & startsWith(id, "@")

# The rows of one output_id: a report's, a page configuration's ("@name"), Standard's (NA)
.is_id <- function(ids, id) if (is.na(id)) is.na(ids) else !is.na(ids) & ids == id

# The bands whose study lines are the study's copy of its series
.study_bands <- c("header", "footer", "titles", "footnotes")

# A band's lines of the study's look -- its copy of its series' `standard`
# page (the sheets hold reports only, tflspec#1078: no study rows) -- as
# the band's sheet rows with a blank output_id, numbered as tflspec's
# sheets number them (.cfg_numbers(): first from 1, last ending at 99).  The
# copy as saved (the Page tab's unsaved edits not yet in it).  None when
# the planner has no spec to read it from.
.study_band_rows <- function(x, band) {
  out <- .normalize_sheet(NULL, band)
  if (!band %in% .study_bands) return(out)
  sp <- .pgs_spec(x)
  if (is.null(sp)) return(out)
  fn <- function(n) .tflspec_fn(n)
  rows <- tryCatch({
    cb <- fn(".page_config_band")(fn(".study_default_page")(sp$study)[[band]], band,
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

# A band's study lines: the sheet's rows with a blank output_id (a view
# made before tflspec#1078, or one built in memory), else the study's copy
# of its series (.study_band_rows())
.study_band <- function(x, band) {
  d <- x$sheets[[band]]
  d <- if (is.null(d)) NULL else d[is.na(d$output_id), , drop = FALSE]
  if (NROW(d)) d else .study_band_rows(x, band)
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
