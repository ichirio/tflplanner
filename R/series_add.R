# Adding templates to a series from another series (tflplanner spec 4-4-9,
# PS-14; canon 12-04): a company's series, started from the series base
# (tflspec::tfl_series_base()), takes tflspec's templates as they come, one
# by one.  Only what the series has not is added; nothing it has is
# changed.  What was added is recorded in the series' copied.yml (the
# study copy's form, R/series_copy.R): where from, when, its md5.

#' Add templates to a series from another series
#'
#' `tfl_series_add_templates()` adds templates of a series (`from`, e.g.
#' tflspec's own `tflspec_v1`) to another series' folder (`to`, e.g. a
#' company's series, started with [tflspec::tfl_series_base()]).  Only
#' what `to` has not is added; nothing it has is changed or overwritten:
#'
#' - each template asked for, and each template its `extends:` chain names;
#'   a template `to` has is left as it is: `"same"` when it is the
#'   source's, `"kept_differs"` (with a warning) when it is not,
#' - each value (`values:` of `series.yml`, and its `descriptions:` line)
#'   an added template reads with `!series <key>` that `to` has not, from
#'   `from`'s `series.yml`,
#' - each of `from`'s R functions (`R/`) an added template calls that `to`
#'   has not, and its `export()` line when `to` has a `NAMESPACE` (only
#'   when `to`'s `series.yml` names its `package:`).
#'
#' Each added file is recorded in `to`'s `copied.yml` (beside its
#' `series.yml`): the source folder, when, and the file's md5.
#'
#' When a source changes later (a new tflspec), nothing is copied again:
#' `tfl_series_template_status()` lists the added files whose source
#' changed (and those changed in `to`), `tfl_series_template_diff()` shows
#' a file against its source now, and the company copies the change into
#' its series by hand.
#'
#' @param to The folder of the series to add to: the one holding
#'   `series.yml`, or an R package's source holding `inst/series.yml`.
#' @param from The name of the series to add from, found in the series
#'   folders ([tflspec::tfl_series_dir()]).
#' @param templates The names of `from`'s templates to add; `NULL` for all.
#' @param dir A folder (or folders) of series, looked in first for `from`.
#' @param template A file of `to` added from another series: a template's
#'   name, or `"R/<file>.R"`.
#' @return `tfl_series_add_templates()`: a data frame, one row an item --
#'   `kind` (`"template"`, `"value"`, `"function"`), `name`, `status`
#'   (`"added"`, `"same"`, `"kept_differs"`, `"not_added"`) and `why`
#'   (what needed it, or why it was not added).
#'   `tfl_series_template_status()`: a data frame, one row an added file --
#'   `kind`, `name`, `file`, `from`, `copied_at`, `status` (`"same"`,
#'   `"source_changed"`, `"edited"`, `"both_changed"`, `"source_missing"`).
#'   `tfl_series_template_diff()`: the lines of the file against its source
#'   now, each with `" "`, `"-"` (the file's only) or `"+"` (the source's
#'   only).
#' @seealso [tflspec::tfl_series_base()], [tfl_copy_templates()] (a
#'   study's copy)
#' @examples
#' d <- file.path(tempfile("series"), "acme_v1")
#' tflspec::tfl_series_base(d, "acme_v1")
#' unlink(file.path(d, "inst", "templates", "km_1.yml"))
#' tfl_series_add_templates(d, "tflspec_v1", templates = "km_1")
#' tfl_series_template_status(d)
#' unlink(dirname(d), recursive = TRUE)
#' @export
tfl_series_add_templates <- function(to, from = "tflspec_v1", templates = NULL, dir = NULL) {
  fn <- "tfl_series_add_templates()"
  tg <- .add_target(to, fn)
  .copy_check_name(from, fn)
  src <- .copy_find(from, dir)
  if (is.null(src)) .copy_no_series(fn, from, dir)
  if (identical(src$path, tg$ydir)) stop(fn, ": `to` is the series `from` itself.", call. = FALSE)
  have <- sub("[.]yml$", "", list.files(file.path(src$path, "templates"), pattern = "[.]yml$"))
  if (is.null(templates)) templates <- have
  templates <- unique(templates)
  if (!is.character(templates) || anyNA(templates)) {
    stop(fn, ": `templates` is template names of series ", from, ".", call. = FALSE)
  }
  bad <- setdiff(templates, have)
  if (length(bad)) {
    stop(fn, ": series ", from, " has no template ", paste(bad, collapse = ", "), ".", call. = FALSE)
  }
  entries <- .copied_read(tg$root, tg$s)
  rows <- list()
  row <- function(kind, name, status, why) {
    rows[[length(rows) + 1L]] <<- data.frame(kind = kind, name = name, status = status, why = why,
                                             stringsAsFactors = FALSE)
  }

  # the templates, and the parents their extends: chains name
  added <- character()
  todo <- stats::setNames(rep("asked for", length(templates)), unique(templates))
  done <- character()
  while (length(todo)) {
    t <- names(todo)[[1L]]
    why <- todo[[1L]]
    todo <- todo[-1L]
    if (t %in% done) next
    done <- c(done, t)
    f <- file.path(src$path, "templates", paste0(t, ".yml"))
    dest <- file.path(tg$ydir, "templates", paste0(t, ".yml"))
    if (!file.exists(dest)) {
      entries[[paste0("templates/", t, ".yml")]] <- .copied_copy(f, dest, src, template = t)
      added <- c(added, t)
      row("template", t, "added", why)
    } else {
      row("template", t, if (identical(.copy_md5(dest), .copy_md5(f))) "same" else "kept_differs", why)
    }
    # (every parent of a list, each once; a parent the series does not have is skipped)
    for (p in .copy_extends_of(f)) {
      if (!(p %in% c(done, names(todo))) && file.exists(file.path(src$path, "templates", paste0(p, ".yml")))) {
        todo[[p]] <- paste0("extended by ", t)
      }
    }
  }
  srcs <- if (length(added)) file.path(src$path, "templates", paste0(added, ".yml")) else character()

  # the !series values the added templates read
  need <- .add_series_keys(srcs, added)
  sy <- .copy_yaml_read(file.path(src$path, "series.yml")) %||% list()
  ty <- .copy_yaml_read(tg$yml) %||% list()
  new_v <- list()
  new_d <- list()
  for (k in names(need)) {
    if (k %in% names(ty$values)) next
    if (!(k %in% names(sy$values))) {
      row("value", k, "not_added", paste0("series ", from, " has no value ", k, " (read by ", need[[k]], ")"))
      next
    }
    new_v[k] <- list(sy$values[[k]])
    if (!is.null(sy$descriptions[[k]]) && !(k %in% names(ty$descriptions))) new_d[[k]] <- sy$descriptions[[k]]
    row("value", k, "added", paste0("read by ", need[[k]]))
  }
  if (length(new_v)) {
    lines <- readLines(tg$yml, warn = FALSE, encoding = "UTF-8")
    lines <- .add_yml_block(lines, "values", new_v, fn)
    if (length(new_d)) lines <- .add_yml_block(lines, "descriptions", new_d, fn)
    con <- file(tg$yml, open = "wb")
    writeLines(enc2utf8(lines), con, sep = "\n", useBytes = TRUE)
    close(con)
  }

  # the series' R functions the added templates call
  rdir <- .copy_r_dir(src$path)
  fns <- if (!is.null(rdir)) .copy_r_files(rdir) else character()
  used <- .add_fns_used(srcs, added, sub("[.][Rr]$", "", basename(fns)))
  pkg <- .copy_names_package(tg$yml)
  exports <- character()
  for (f in fns[sub("[.][Rr]$", "", basename(fns)) %in% names(used)]) {
    nm <- sub("[.][Rr]$", "", basename(f))
    dest <- file.path(tg$rdir, basename(f))
    if (!pkg) {
      row("function", nm, "not_added", paste0("called by ", used[[nm]], "; the series.yml of `to` names ",
                                               "no package: (write package: <name> first)"))
    } else if (!file.exists(dest)) {
      entries[[.copy_r_key(f)]] <- .copied_copy(f, dest, src)
      exports <- c(exports, nm)
      row("function", nm, "added", paste0("called by ", used[[nm]]))
    } else {
      row("function", nm, if (identical(.copy_md5(dest), .copy_md5(f))) "same" else "kept_differs",
          paste0("called by ", used[[nm]]))
    }
  }
  ns <- file.path(tg$top, "NAMESPACE")
  if (length(exports) && file.exists(ns)) {
    have_ns <- readLines(ns, warn = FALSE)
    add_ns <- setdiff(sprintf("export(%s)", exports), have_ns)
    if (length(add_ns)) writeLines(c(have_ns, add_ns), ns)
  }

  if (length(added) || length(exports)) .copied_write(tg$root, tg$s, entries)
  out <- if (length(rows)) do.call(rbind, rows) else
    data.frame(kind = character(), name = character(), status = character(), why = character(),
               stringsAsFactors = FALSE)
  kept <- out$name[out$status == "kept_differs"]
  if (length(kept)) {
    warning(fn, ": not overwritten (", to, " has its own, different from ", from, "'s): ",
            paste(kept, collapse = ", "), ".", call. = FALSE)
  }
  out
}

#' @rdname tfl_series_add_templates
#' @export
tfl_series_template_status <- function(to, dir = NULL) {
  fn <- "tfl_series_template_status()"
  tg <- .add_target(to, fn)
  entries <- .copied_read(tg$root, tg$s)
  rows <- list()
  for (key in sort(names(entries))) {
    x <- .add_entry(tg, entries, key, dir)
    rows[[length(rows) + 1L]] <- data.frame(
      kind = if (.copy_is_r_key(key)) "function" else "template",
      name = .copied_key_name(key), file = normalizePath(x$copy, winslash = "/", mustWork = FALSE),
      from = x$source, copied_at = as.character(entries[[key]]$at %||% NA_character_),
      status = .add_state(x$copy, x$source, as.character(entries[[key]]$md5 %||% NA_character_)),
      stringsAsFactors = FALSE)
  }
  if (length(rows)) return(do.call(rbind, rows))
  data.frame(kind = character(), name = character(), file = character(), from = character(),
             copied_at = character(), status = character(), stringsAsFactors = FALSE)
}

#' @rdname tfl_series_add_templates
#' @export
tfl_series_template_diff <- function(to, template, dir = NULL) {
  fn <- "tfl_series_template_diff()"
  tg <- .add_target(to, fn)
  if (!is.character(template) || length(template) != 1L || is.na(template)) {
    stop(fn, ": `template` is one template's name, or \"R/<file>.R\".", call. = FALSE)
  }
  key <- if (.copy_is_r_key(template)) template else paste0("templates/", template, ".yml")
  entries <- .copied_read(tg$root, tg$s)
  if (is.null(entries[[key]])) {
    stop(fn, ": ", template, " was not added from another series (it is not in ",
         .copied_path(tg$root, tg$s), ").", call. = FALSE)
  }
  x <- .add_entry(tg, entries, key, dir)
  if (is.na(x$source) || !file.exists(x$source)) {
    stop(fn, ": the source of ", template, " is missing (", x$source, ").", call. = FALSE)
  }
  rd <- function(f) if (file.exists(f)) readLines(f, warn = FALSE, encoding = "UTF-8") else character()
  c("--- series", "+++ source", .line_diff(rd(x$copy), rd(x$source)))
}

# ---- helpers ------------------------------------------------------------------

# The series folder `to`: list(yml: its series.yml, ydir: that file's
# folder, top: `to`, root/s: copied.yml's place (root/s/copied.yml), rdir:
# where its R/ is)
.add_target <- function(to, fn) {
  if (!is.character(to) || length(to) != 1L || is.na(to) || !dir.exists(to)) {
    stop(fn, ": `to` is the folder of a series.", call. = FALSE)
  }
  top <- normalizePath(to, winslash = "/", mustWork = TRUE)
  ydir <- if (file.exists(file.path(top, "series.yml"))) top else
    if (file.exists(file.path(top, "inst", "series.yml"))) file.path(top, "inst") else
    stop(fn, ": ", to, " has no series.yml (nor inst/series.yml).", call. = FALSE)
  list(yml = file.path(ydir, "series.yml"), ydir = ydir, top = top,
       root = dirname(ydir), s = basename(ydir),
       rdir = file.path(if (identical(ydir, top)) top else dirname(ydir), "R"))
}

# An entry of copied.yml: the file in the series (`copy`) and its source
# now (the source series found again by its name, else the folder it was
# copied from)
.add_entry <- function(tg, entries, key, dir) {
  e <- entries[[key]]
  folder <- e$from$folder
  now <- if (!is.null(folder)) .copy_find(.copy_series_folder(folder)$name, dir)
  path <- if (!is.null(now)) now$path else folder
  r <- .copy_is_r_key(key)
  source <- if (is.null(path)) NA_character_ else if (r) .copy_r_source(path, key) else
    file.path(path, "templates", paste0(e$from$template %||% .copied_key_name(key), ".yml"))
  copy <- if (r) file.path(tg$rdir, sub("^R/", "", key)) else file.path(tg$ydir, key)
  list(copy = copy, source = source)
}

.add_state <- function(copy, source, md5) {
  st <- .copied_state(copy, source, md5)
  if (identical(st, "study_changed")) "edited" else st
}

# a file's lines, its comments taken off (a template's text, read as text:
# its tags are not YAML a plain read knows)
.add_code_lines <- function(f) {
  x <- readLines(f, warn = FALSE, encoding = "UTF-8")
  x <- x[!grepl("^\\s*#", x)]
  sub("\\s+#.*$", "", x)
}

# the keys the templates' `!series <key>` read: key -> "t1, t2"
.add_series_keys <- function(files, names) {
  out <- list()
  for (i in seq_along(files)) {
    m <- regmatches(.add_code_lines(files[[i]]),
                    gregexpr("!series\\s+([A-Za-z_][A-Za-z0-9_]*)", .add_code_lines(files[[i]])))
    for (k in unique(sub("^!series\\s+", "", unlist(m)))) out[[k]] <- c(out[[k]], names[[i]])
  }
  lapply(out, paste, collapse = ", ")
}

# the functions (by name) the templates name: name -> "t1, t2"
.add_fns_used <- function(files, names, fns) {
  out <- list()
  for (i in seq_along(files)) {
    txt <- paste(.add_code_lines(files[[i]]), collapse = "\n")
    for (f in fns) {
      if (grepl(paste0("(^|[^A-Za-z0-9_.])", f, "([^A-Za-z0-9_.]|$)"), txt, perl = TRUE)) {
        out[[f]] <- c(out[[f]], names[[i]])
      }
    }
  }
  lapply(out, paste, collapse = ", ")
}

# series.yml's lines with `items` (key: value) added at the end of its
# top-level block `block:` (made at the end of the file when it has none);
# its other lines as they are
.add_yml_block <- function(lines, block, items, fn) {
  body <- unlist(lapply(names(items), function(k) {
    y <- sub("\n$", "", yaml::as.yaml(stats::setNames(list(items[[k]]), k)))
    paste0("  ", strsplit(y, "\n", fixed = TRUE)[[1L]])
  }))
  i <- grep(paste0("^", block, ":"), lines)
  if (!length(i)) return(c(lines, paste0(block, ":"), body))
  i <- i[[1L]]
  rest <- trimws(sub("#.*$", "", sub(paste0("^", block, ":"), "", lines[[i]])))
  if (identical(rest, "{}")) {
    lines[[i]] <- paste0(block, ":")
  } else if (nzchar(rest)) {
    stop(fn, ": the series.yml's `", block, ":` is written on one line; write it as a block ",
         "(one key a line) to add to it.", call. = FALSE)
  }
  nxt <- which(seq_along(lines) > i & grepl("^[^ \t#]", lines))
  end <- if (length(nxt)) nxt[[1L]] - 1L else length(lines)
  while (end > i && grepl("^(#.*|\\s*)$", lines[[end]])) end <- end - 1L
  append(lines, body, after = end)
}
