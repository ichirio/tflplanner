# A study-wide page edit (PR-3b: a study has no page layer of its own): it
# writes the `page:` block of a style definition in the study's copy of a
# series, <study>/spec/series/<series>/templates/<style>.yml (page_standard,
# page_small ...; copied by tfl_copy_templates()).  The
# Page tab keeps its unsaved edits in the planner's `style_edits`
# ("<series>/<style>" -> the page), as the series card keeps `series_edits`
# (R/srv_series.R), and the study's save writes them (.save_yaml_spec(),
# .style_save_edits()).  Only the `page:` block changes: the definition's
# comments and other keys are the study's or the series author's.

# The copied definition file of a style (it may not exist)
.style_page_file <- function(study_dir, series, style) {
  tflspec::.series_template_file(file.path(.copy_root(study_dir), series), style)
}

.style_page_check_style <- function(style, fn) {
  if (!is.character(style) || length(style) != 1L || is.na(style) || !grepl(.copy_name_re, style)) {
    shown <- if (is.character(style) && length(style) == 1L) style else deparse(style)[1L]
    stop(fn, ": style \"", shown, "\" is not a style name (lower-case letters, digits and _, ",
         "starting with a letter).", call. = FALSE)
  }
  invisible(style)
}

# The YAML tags a definition's page may hold, kept as the attribute "tag"
# (yaml::as.yaml() writes it back as the tag); yes / no read as the text
# they are, true / false as logicals -- as tflspec reads a definition, so a
# page read here and written again means the same to tflspec
.style_page_handlers <- function() {
  tags <- c("series", "study", "fixed", "unset", "r", "arg")
  tagged <- function(t) function(x) structure(if (is.null(x)) "" else x, tag = paste0("!", t))
  keep <- function(x) {
    x <- as.character(x)
    if (tolower(x) %in% c("true", "false")) return(identical(tolower(x), "true"))
    x
  }
  c(stats::setNames(lapply(tags, tagged), tags), list(`bool#yes` = keep, `bool#no` = keep))
}

# A page as yaml::as.yaml() is to write it: a single TRUE / FALSE as true /
# false (as.yaml()'s own is yes / no, which tflspec reads as a text); a
# value tflspec's reader made (tfl_unset, a !series ref ...) as its tag
# (.series_value_out()); a list's own attributes (its tag) kept.  A text
# needs nothing: as.yaml() quotes one that would read as another type
# ("yes", "1", "~") or as a tag ("!unset").
.style_page_out <- function(v) {
  if (is.object(v) && !inherits(v, "verbatim")) return(.series_value_out(v))
  if (is.logical(v) && length(v) == 1L && !is.na(v) && is.null(names(v))) {
    return(structure(if (v) "true" else "false", class = "verbatim"))
  }
  if (is.list(v)) {
    a <- attributes(v)
    out <- lapply(v, function(x) if (is.null(x)) x else .style_page_out(x))
    attributes(out) <- a
    return(out)
  }
  v
}

# The lines of a `page:` block for `page` (none for NULL or an empty list),
# the block's sequences indented under their keys as the series' files are
.style_page_lines <- function(page) {
  if (is.null(page) || (is.list(page) && !length(page) && is.null(attr(page, "tag")))) {
    return(character())
  }
  y <- yaml::as.yaml(list(page = .style_page_out(page)), indent.mapping.sequence = TRUE)
  strsplit(sub("\n$", "", y), "\n", fixed = TRUE)[[1L]]
}

# The lines of a definition with its top-level `page:` block replaced by
# `new` (no lines: the block removed); a file with no `page:` gets it at its
# end.  The block is the `page:` line and the lines after it up to the next
# line that starts at the left edge (a key, a comment there); blank lines
# at its end stay, so the next key keeps its space above it.  `key`: another
# top-level block the same way (`content:`, .spec_set_study_cells()); a
# sequence written at the left edge (`- id: ...`) is the block's too.
.style_page_block_set <- function(lines, new, key = "page") {
  at <- grep(paste0("^", key, ":([[:space:]]|$)"), lines)
  if (!length(at)) {
    if (!length(new)) return(lines)
    return(c(lines, new))
  }
  at <- at[[1L]]
  top <- which(grepl("^[^[:space:]-]", lines) & seq_along(lines) > at)
  to <- if (length(top)) top[[1L]] - 1L else length(lines)
  while (to > at && !nzchar(trimws(lines[[to]]))) to <- to - 1L
  append(lines[-(at:to)], new, after = at - 1L)
}

# Write a page into the `page:` block of the study's copy of a style
# definition (`page`: a named list; NULL or an empty list removes the
# block).  The rest of the file as it is: its comments, its key order, its
# line ends (CRLF or LF).  Then tflspec reads the definition again, so a
# page it cannot read stops here (the file put back as it was).  The file,
# invisibly.
.style_page_set <- function(study_dir, series, style, page) {
  fn <- ".style_page_set()"
  study_dir <- .copy_check_dir(study_dir, fn)
  .copy_check_name(series, fn)
  .style_page_check_style(style, fn)
  id <- paste0(series, "/", style)
  if (!dir.exists(file.path(.copy_root(study_dir), series))) {
    stop(fn, ": series ", series, " is not copied into the study. Copy the style into it first: ",
         .copy_hint(study_dir, id), ".", call. = FALSE)
  }
  f <- .style_page_file(study_dir, series, style)
  if (!file.exists(f)) {
    stop(fn, ": the style ", id, " is not copied into the study (no ", f, "). Copy it first: ",
         .copy_hint(study_dir, id), ".", call. = FALSE)
  }
  ok <- is.null(page) || !is.null(attr(page, "tag")) ||
    (is.list(page) && (!length(page) || (!is.null(names(page)) && all(nzchar(names(page))))))
  if (!ok) stop(fn, ": `page` is a named list (the page's keys), or NULL.", call. = FALSE)
  raw <- readBin(f, "raw", file.size(f))
  crlf <- any(raw == as.raw(13L))
  lines <- readLines(f, warn = FALSE, encoding = "UTF-8")
  lines <- .style_page_block_set(lines, .style_page_lines(page))
  con <- file(f, open = "wb")
  writeLines(enc2utf8(lines), con, sep = if (crlf) "\r\n" else "\n", useBytes = TRUE)
  close(con)
  # (the copy still reads as a definition, its chain too, as tflspec reads
  # the study's copy; a tflspec without the chain reader: not checked)
  rd <- get0(".tpl_def", envir = asNamespace("tflspec"), mode = "function", inherits = FALSE)
  if (is.function(rd)) {
    tryCatch(rd(id, study_dir), error = function(e) {
      writeBin(raw, f)
      stop(fn, ": the page written makes ", f, " a definition tflspec cannot read, so it is ",
           "not written: ", conditionMessage(e), call. = FALSE)
    })
  }
  invisible(f)
}

# The `page:` block of the study's copy of a style definition, as written
# there (its `extends:` chain not folded; tags kept as the attribute "tag"):
# NULL when the definition has none, or the study has no copy of it
.style_page_get <- function(study_dir, series, style) {
  f <- .style_page_file(study_dir, series, style)
  if (!file.exists(f)) return(NULL)
  y <- yaml::read_yaml(f, handlers = .style_page_handlers())
  if (is.list(y)) y[["page"]]
}

# The Page tab's unsaved page edits (a planner's `style_edits`:
# "<series>/<style>" -> the page) written into the study's copies of the
# styles, by the study's save: the files written (file, status), as
# save_study() lists them
.style_save_edits <- function(root, edits) {
  files <- data.frame(file = character(), status = character(), stringsAsFactors = FALSE)
  for (k in names(edits)) {
    id <- .copy_tpl_id(k, ".style_save_edits()")
    f <- .style_page_file(root, id[["series"]], id[["template"]])
    if (file.exists(f)) {
      # (comments typed into the page block, which is written without any: the
      # file is kept, and said, as a report's; those tflspec ships are no one's)
      was <- readLines(f, warn = FALSE, encoding = "UTF-8")
      ours <- tflspec::.series_template_file(system.file("series", id[["series"]], package = "tflspec"),
                                             id[["template"]])
      shipped <- if (file.exists(ours)) readLines(ours, warn = FALSE, encoding = "UTF-8")
      now <- .style_page_block_set(was, .style_page_lines(edits[[k]]))
      if (length(setdiff(.yaml_comments(was), .yaml_comments(c(now, shipped))))) {
        .keep_commented_file(root, substring(f, nchar(root) + 2L))
      }
    }
    .style_page_set(root, id[["series"]], id[["template"]], edits[[k]])
    files[nrow(files) + 1L, ] <- list(.style_page_file(root, id[["series"]], id[["template"]]), "written")
  }
  files
}
