# The study's tokens: words every report's header, footer, titles and
# footnotes may say ({COMPANY}, {ANALYSIS_TYPE} ...), kept as the tokens
# sheet's study rows (a blank output_id) and written once for every report
# (programs/study_setup.R's page section).  A report's own ({OUTPUT_TITLE} ...)
# are its rows of the same sheet.  The study's fields ({STUDY_ID},
# {STUDY_TITLE} ...) are tflspec's, from study.yml (canon 12-01): no rows.

# the study's words the study tab sets, in the order it shows them
.study_token_names <- c("COMPANY", "ANALYSIS_TYPE")

# A study token's value (NA: none)
study_token <- function(x, name) {
  d <- x$sheets$tokens
  if (is.null(d) || !nrow(d)) return(NA_character_)
  i <- which(is.na(d$output_id) & trimws(d$name) == name)
  if (length(i)) d$value[i[1L]] else NA_character_
}

# The study's font and size: the page of its copy of its series' `standard`
# (the Page tab's study edit: rtf_document's font_table and font_lang,
# rtf_style's font_size_half_points), written once for every report as
# options() in programs/study_setup.R's page section
# (tflspec::tfl_report_setup_code()).  The sheets hold reports only
# (tflspec#1078): the page sheet has no study row.  By the page sheet's
# column: its function, argument and how the field shows it.
.study_page_args <- list(
  font = c("rtf_document", "font_table", "font"),
  font_lang = c("rtf_document", "font_lang", "slots"),
  font_size_half_points = c("rtf_style", "font_size_half_points", "half"))

# The font is said in two places, and the study's setup takes `rtf_style:
# font` over `rtf_document: font_table` (tflspec's .report_setup_lines():
# the look option wins; the old defaults.yml `options:` move to it): the
# field is the one the setup uses -- `rtf_style: font` when the study's
# page says it, else `font_table`.  An edit goes to that same place.
.study_page_args_of <- function(x, col, sp = .pgs_spec(x)) {
  a <- .study_page_args[[col]]
  if (is.null(a) || !identical(col, "font") || is.null(sp)) return(a)
  sf <- tryCatch(.pgs_find(.pgs_layers(sp, NA_character_), c("rtf_style", "font")),
                 error = function(e) NULL)
  if (!is.null(sf) && !is.null(sf$value) && !isTRUE(sf$unset)) c("rtf_style", "font", "slots") else a
}

# One of them as the page sheet's column says it (the size in half-points).
# NA: none (rtfreporter's own, Courier 9 pt), or a planner with no spec to
# read it from.
study_page_value <- function(x, col) {
  a <- .study_page_args[[col]]
  if (is.null(a)) return(NA_character_)
  sp <- .pgs_spec(x)
  if (is.null(sp)) return(NA_character_)
  a <- .study_page_args_of(x, col, sp)
  v <- tryCatch(.pgs_find(.pgs_layers(sp, NA_character_), a[1:2])$value, error = function(e) NULL)
  if (is.null(v) || .pgs_unset(v)) return(NA_character_)
  s <- if (identical(a[[3L]], "half")) as.character(v)[1L] else .pgs_show(v, a[[3L]])
  if (length(s) != 1L || is.na(s) || !nzchar(s)) NA_character_ else s
}

# Set one of them (NA or "": none) in the study's copy of its series (the
# Page tab's unsaved edits, which the study's save writes: .pgs_set_arg())
set_study_page_value <- function(x, col, value) {
  a <- .study_page_args[[col]]
  if (is.null(a)) {
    stop("The study's page has no ", col, " of its own here: set it in the Page tab.", call. = FALSE)
  }
  a <- .study_page_args_of(x, col)
  v <- if (length(value) != 1L || is.na(value) || !nzchar(trimws(value))) NULL else
    if (identical(a[[3L]], "half")) {
      n <- suppressWarnings(as.integer(trimws(value)))
      if (is.na(n)) stop("The size is a number of half-points (18, 20 ...).", call. = FALSE)
      n
    } else .pgs_value(value, a[[3L]])
  if (is.null(v) && is.na(study_page_value(x, col))) return(x)
  .pgs_set_arg(x, NA_character_, a[[1L]], a[[2L]], v)
}

# A value of the page sheet: the study's row (`output_id` NA) or a
# report's own (the report's row: step 3's font and size).  NA: none.
page_value <- function(x, col, output_id = NA_character_) {
  d <- x$sheets$page
  if (is.null(d) || !nrow(d) || is.null(d[[col]])) return(NA_character_)
  i <- .page_row(d, output_id)
  if (length(i)) d[[col]][i[1L]] else NA_character_
}

# Set one (NA or "": none): only that cell changes; a row made for it
# (the study's first, a report's last), a row left with nothing goes
set_page_value <- function(x, col, value, output_id = NA_character_) {
  d <- .normalize_sheet(x$sheets$page, "page")
  if (is.na(value) || !nzchar(trimws(value))) value <- NA_character_
  i <- .page_row(d, output_id)
  if (!length(i)) {
    if (is.na(value)) return(x)
    row <- d[0L, , drop = FALSE]
    row[1L, ] <- NA
    row$output_id <- output_id
    study <- is.na(output_id)
    d <- if (study) rbind(row, d) else rbind(d, row)
    i <- if (study) 1L else nrow(d)
  }
  d[[col]][i[1L]] <- value
  rest <- setdiff(names(d), "output_id")
  if (all(is.na(unlist(d[i[1L], rest])))) d <- d[-i[1L], , drop = FALSE]
  rownames(d) <- NULL
  x$sheets$page <- d
  x
}

.page_row <- function(d, output_id) {
  if (is.na(output_id)) which(is.na(d$output_id)) else
    which(!is.na(d$output_id) & d$output_id == output_id)
}

# points (9, 10.5) as half-points ("18", "21"); NA when not a size
.half_points <- function(pt) {
  v <- suppressWarnings(as.numeric(pt))
  if (length(v) != 1L || is.na(v) || v <= 0 || v > 72) return(NA_character_)
  as.character(as.integer(round(v * 2)))
}

# half-points as points ("18" -> "9", "21" -> "10.5"); "" for none
.points <- function(hp) {
  v <- suppressWarnings(as.numeric(hp))
  if (length(v) != 1L || is.na(v)) return("")
  format(v / 2)
}

# Set a study token (NA or "": the key is taken away): study.yml's `tokens:`,
# only that key's line changes (R/study_object.R)
set_study_token <- function(x, name, value) {
  .spec_set_study_value(x, c("tokens", name), value)
}

# A field's label with the token it fills, small and pale after it (fixed,
# not translated): for the study's words a header or footer can say.
with_token <- function(label, token) {
  # (no token: the label alone)
  if (is.null(token) || is.na(token)) return(label)
  shiny::tagList(label, shiny::span(
    class = "text-muted ms-1 fw-normal",
    style = "font-family: monospace; font-size: .8em;",
    sprintf("{%s}", token)))
}

# The tokens tflspec makes of the study's fields (STUDY_ID, STUDY_TITLE ...,
# canon 12-01): never a row of the tokens sheet.  A study made before kept
# copies of them there (study.yml `tokens:`), which tflspec now stops on
# (a study token may not shadow a field): the save drops them.
# (the fields marked `token: true` in tflspec's list, tfl_study_fields())
.study_field_tokens <- function() {
  f <- tflspec::tfl_study_fields()
  f$token_name[f$token]
}
# A field's token name ({STUDY_TITLE} for title), NULL when the field
# makes none
.study_field_token <- function(key) {
  f <- tflspec::tfl_study_fields()
  v <- f$token_name[f$key == key & f$token]
  if (length(v)) v[[1L]]
}
# study.yml's lines without the field copies under `tokens:` (each with the lines
# of its value), and without `tokens:` itself when nothing is left under it
.study_field_token_lines_out <- function(lines) {
  at <- grep("^tokens:[[:space:]]*(#.*)?$", lines)[1L]
  if (is.na(at)) return(lines)
  end <- at
  while (end < length(lines) && grepl("^([ ]|$)", lines[end + 1L])) end <- end + 1L
  i <- seq_len(end - at) + at
  key <- paste0("^  [\"']?(", paste(.study_field_tokens(), collapse = "|"), ")[\"']?[[:space:]]*:")
  gone <- integer()
  for (k in i[grepl(key, lines[i])]) {
    j <- k
    while (j < end && grepl("^   ", lines[j + 1L])) j <- j + 1L
    gone <- c(gone, k:j)
  }
  if (!length(gone)) return(lines)
  if (all(!grepl("^  [^ #]", lines[setdiff(i, gone)]))) gone <- c(at, gone)
  lines[-gone]
}
.study_field_tokens_out <- function(x) {
  # (the study's object: each copy's key taken out of study.yml's `tokens:`)
  for (name in intersect(names(x$spec$study$study$tokens), .study_field_tokens())) {
    x <- .spec_set_study_value(x, c("tokens", name), NULL)
  }
  # (tflspec's reader leaves such a copy out of the object: its line is the
  # file's alone, and goes from the text the save writes)
  text <- x$spec$text[[.study_file()]]
  if (length(text)) x$spec$text[[.study_file()]] <- .study_field_token_lines_out(text)
  # (a planner with no spec -- one read from a state of an earlier version,
  # write_spec() -- is written from its sheets: the rows go there)
  d <- x$sheets$tokens
  if (!is.null(x$spec) || is.null(d) || !nrow(d)) return(x)
  gone <- is.na(d$output_id) & trimws(d$name) %in% .study_field_tokens()
  if (!any(gone)) return(x)
  d <- d[!gone, , drop = FALSE]
  rownames(d) <- NULL
  x$sheets$tokens <- d
  x
}
