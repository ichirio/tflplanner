# The add-report dialog's template list as a tree (spec 2-4-7-1, 2-4-7-1-1,
# 2-4-7-1-2; canon 12-14): two kinds of template -- the page and look
# styles (no processing: a page style holds a page only, a content style
# content cards or a figure's style), and the templates with processing,
# shown by kind as the tree of the processing template each extends (its
# `extends:` less the styles).  The list of a kind: the "Page and look"
# heading (every page style; the content styles of that kind) and the
# kind's heading; templates of no kind and no parent under "Other".  A
# template with two processing parents, a parent not found, or parents
# that go round is not hidden: it is marked, under its first parent (or at
# the top of its heading when none is found).  No shiny here (canon 1.43).

# Every template a study may use, a row each: name ("<series>/<t>", or a
# tflspec template's own name), label, style ("page", "content" or NA for
# a template with processing), kinds (a list: the kinds of its blocks and
# cards, none for none), parents (a list: the names its `extends:` gives
# that are no style, in the order written).  `dir`: the study whose
# series copies are listed (NULL: the installed series).  `of`: one
# template's name -- only it and what it extends, up to the top, are read
# (every file of a series takes seconds the first time).
.tpl_tree_rows <- function(dir = NULL, lister = NULL, of = NULL) {
  if (is.null(lister)) lister <- if (is.null(dir)) .tpl_series_lister() else .tpl_copied_lister(dir)
  s <- if (is.function(lister)) tryCatch(lister(), error = function(e) NULL)
  rows <- list()
  if (is.data.frame(s) && nrow(s)) {
    s <- s[!duplicated(s$name), , drop = FALSE]
    for (i in seq_len(nrow(s))) {
      files <- sort(list.files(tflspec::.series_templates_dir(s$path[[i]]), "\\.yml$", full.names = TRUE))
      names(files) <- paste0(s$name[[i]], "/", sub("\\.yml$", "", basename(files)))
      todo <- if (is.null(of)) names(files) else intersect(of, names(files))
      done <- character()
      files_key <- if (length(files)) .tpl_files_key(dirname(files[[1L]]))
      while (length(todo)) {
        nm <- todo[[1L]]
        h <- .tpl_tree_head(nm, files[[nm]], dir, files_key)
        rows[[length(rows) + 1L]] <- h
        done <- c(done, nm)
        todo <- todo[-1L]
        if (!is.null(of)) {
          up <- ifelse(grepl("/", h$extends, fixed = TRUE), h$extends, paste0(s$name[[i]], "/", h$extends))
          todo <- setdiff(intersect(c(todo, up), names(files)), done)
        }
      }
    }
  }
  # (the series' templates only: no registered ones, tflspec#1340 B1)
  if (!length(rows)) {
    return(data.frame(name = character(), label = character(), style = character(),
                      kinds = I(list()), parents = I(list())))
  }
  out <- data.frame(name = vapply(rows, `[[`, "", "name"),
                    label = vapply(rows, `[[`, "", "label"),
                    style = vapply(rows, `[[`, "", "style"))
  out$kinds <- I(lapply(rows, `[[`, "kinds"))
  # (a parent's name in the template's own series; a style is no parent)
  styles <- out$name[!is.na(out$style)]
  out$parents <- I(lapply(rows, function(r) {
    if (!length(r$extends)) return(character())
    ser <- if (grepl("/", r$name, fixed = TRUE)) sub("/.*$", "", r$name) else ""
    p <- ifelse(grepl("/", r$extends, fixed = TRUE) | !nzchar(ser), r$extends, paste0(ser, "/", r$extends))
    p[!p %in% styles]
  }))
  out
}

# One series template's row (.tpl_tree_rows()): its definition as tflspec
# reads it (the chain folded: its kinds, whether it is a style), its own
# file's `extends:`.  A chain tflspec cannot read (a parent not found, a
# chain that goes round): the file alone.  Kept by .tpl_files_key().
.tpl_tree_head <- function(name, file, dir = NULL, files_key = .tpl_files_key(dirname(file))) {
  key <- paste("tree", name, file, files_key, dir %||% "")
  hit <- .tpl_head_cache[[key]]
  if (!is.null(hit)) return(hit)
  ns <- asNamespace("tflspec")
  rd <- get0(".tpl_def", envir = ns, mode = "function")
  en <- get0(".tpl_extends_names", envir = ns, mode = "function")
  ki <- get0(".tpl_kind_items", envir = ns, mode = "function")
  rf <- get0(".series_read_yaml", envir = ns, mode = "function")
  own <- if (is.function(rf)) tryCatch(rf(file), error = function(e) NULL)
  if (!is.list(own)) own <- list()
  ext <- if (is.function(en)) en(own[["extends"]]) else unlist(own[["extends"]])
  ext <- as.character(ext[vapply(ext, function(e) is.character(e) && length(e) == 1L, NA)])
  y <- if (is.function(rd)) tryCatch(rd(name, dir), error = function(e) NULL)
  stem <- sub("^.*/", "", name)
  if (is.list(y)) {
    kinds <- as.character(attr(y, "kinds"))
    is_style <- identical(attr(y, "style"), stem)
  } else {
    k <- if (is.function(ki)) tryCatch(ki(own, ""), error = function(e) NULL)
    kinds <- if (is.data.frame(k) && nrow(k)) {
      Reduce(intersect, strsplit(k$kinds, "|", fixed = TRUE))
    } else character()
    is_style <- length(own) > 0L && all(names(own) %in% c("name", "label", "extends", "page", "content", "figure_style")) &&
      any(c("page", "content", "figure_style") %in% names(own))
  }
  style <- NA_character_
  if (is_style) {
    # (a page style holds a page only; a content style its kind's look)
    look <- any(c("content", "figure_style") %in% names(own))
    style <- if (look) "content" else "page"
    if (look && !length(kinds) && !is.null(own[["figure_style"]])) kinds <- "figure"
  }
  lab <- own[["label"]]
  h <- list(name = name, style = style, kinds = kinds, extends = ext,
            label = if (is.character(lab) && length(lab) == 1L && !is.na(lab)) trimws(lab) else "")
  assign(key, h, envir = .tpl_head_cache)
  h
}

# The template a kind's list is opened with: the kind's usual one
# (.tpl_list_first: t_summary, f_km, l_records), else the first that is
# no sample ("sample_*": a series' example is never the choice made for
# the user, tflplanner#1203 G8), else the first; "" for none
.tpl_tree_first <- function(names, kind) {
  if (!length(names)) return("")
  short <- sub("^.*/", "", names)
  at <- c(which(short %in% .tpl_list_first[[kind]]), which(!startsWith(short, "sample_")), 1L)
  names[[at[[1L]]]]
}

# The templates picked in the add-report dialog (spec 2-4-7: one or more,
# in the order picked): `name`, the one name tflspec reads for them,
# "<series>/<a>+<b>" (its .tpl_name_in(); the report's file writes the
# list), and `error`, tflspec's when they cannot go together -- two series,
# or steps that overlap, the step and both names (2-4-7-2); NULL for none.
# `study_dir`: the study whose copies are read.
.tpl_pick <- function(v, study_dir = NULL) {
  v <- as.character(unlist(v %||% character(), use.names = FALSE))
  v <- v[!is.na(v) & nzchar(v)]
  if (!length(v)) return(list(name = NULL, error = NULL))
  if (length(v) == 1L) return(list(name = v, error = NULL))
  nm <- tryCatch(.tflspec_fn(".tpl_name_in")(v), error = function(e) e)
  if (inherits(nm, "error")) return(list(name = NULL, error = conditionMessage(nm)))
  err <- tryCatch({
    if (is.null(study_dir)) tflspec::tfl_arg_defs(template = nm) else {
      tflspec::tfl_arg_defs(template = nm, study_dir = study_dir)
    }
    NULL
  }, error = function(e) conditionMessage(e))
  list(name = nm, error = err)
}

# Why the templates picked cannot go together, in the screen's words
# (2-4-7-2): from tflspec's error (.tpl_pick()) -- the two templates and
# the step both set, or the series they come from; the error itself kept
# behind its toggle.  `t`: the translator.
.tpl_pick_error_text <- function(err, t) {
  m <- regmatches(err, regexec("names ([A-Za-z0-9_]+) and ([A-Za-z0-9_]+), and both set the ([a-z_]+) step", err))[[1L]]
  if (length(m) == 4L) {
    step <- c(analysis = "ard")[m[[4L]]]
    if (is.na(step)) step <- m[[4L]]
    lab <- if (step %in% names(.step_labels)) t(.step_labels[[step]]) else m[[4L]]
    return(sprintf(t("%s and %s both set the step %s: they cannot be picked together."), m[[2L]], m[[3L]], lab))
  }
  s <- regmatches(err, regexec("it names (.+)\\.$", err))[[1L]]
  if (length(s) == 2L) {
    return(sprintf(t("The templates picked come from two series (%s): pick them from one series."), s[[2L]]))
  }
  t("These templates cannot be picked together.")
}

# A report's template name as the screens show it (2-4-7-1-4, 2-4-7-4): no
# series, several joined by " + " ("page_small + style_table")
.tpl_name_shown <- function(name) gsub("+", " + ", sub("^[^/]*/", "", name), fixed = TRUE)

# The layout template a report template is made on (spec 2-4-5): the last
# one with processing of the chain of its `extends:`, up from `name`; NULL
# for a layout itself, a style, several templates, or a chain that has two
# parents, is not found or goes round (the add dialog marks those).
.tpl_layout_of <- function(name, rows = .tpl_tree_rows(of = name)) {
  seen <- name
  repeat {
    at <- match(seen[[length(seen)]], rows$name)
    if (is.na(at)) return(NULL)
    up <- rows$parents[[at]]
    if (!length(up)) break
    if (length(up) > 1L || up %in% seen) return(NULL)
    seen <- c(seen, up)
  }
  if (length(seen) > 1L) seen[[length(seen)]]
}

# The list of one kind of report (spec 2-4-7-1): a row a line, in the order
# shown -- group (the kind, "other", then "page_look" at the bottom: the
# templates with processing above, the styles last, 2-4-7-1), name, label,
# depth (0 at the heading), path (the names from the top, "a > b"), warn
# (NA, or why it is marked: "parents", "missing", "cycle"), parent (the
# first parent's name written, NA for none), selectable (every line: a
# style too, alone or with others, 2-4-7), by_name (the line's place in
# its heading in name order, 2-4-7-1-3: the list shown either way).
.tpl_tree <- function(kind, rows = .tpl_tree_rows()) {
  none <- data.frame(group = character(), name = character(), label = character(),
                     depth = integer(), path = character(), warn = character(),
                     parent = character(), selectable = logical(), by_name = integer())
  if (!nrow(rows)) return(none)
  stem <- function(n) sub("^[^/]*/", "", n)
  # page and look: the page styles, the content styles of this kind
  st <- rows[!is.na(rows$style), , drop = FALSE]
  st <- st[st$style == "page" | vapply(st$kinds, function(k) kind %in% k, NA), , drop = FALSE]
  st <- st[order(st$style != "page", st$name), , drop = FALSE]
  look <- if (nrow(st)) {
    data.frame(group = "page_look", name = st$name, label = st$label, depth = 0L,
               path = stem(st$name), warn = NA_character_, parent = NA_character_, selectable = TRUE,
               by_name = seq_len(nrow(st)))
  } else none
  # processing templates: a kind of no template is its parent's
  pr <- rows[is.na(rows$style), , drop = FALSE]
  if (!nrow(pr)) return(look)
  first <- vapply(pr$parents, function(p) if (length(p)) p[[1L]] else NA_character_, "")
  kinds_of <- function(i, seen = character()) {
    k <- pr$kinds[[i]]
    if (length(k)) return(k)
    j <- match(first[[i]], pr$name)
    if (is.na(j) || pr$name[[i]] %in% seen) return(character())
    kinds_of(j, c(seen, pr$name[[i]]))
  }
  ks <- lapply(seq_len(nrow(pr)), kinds_of)
  # (a parent's chain that comes back to the template)
  goes_round <- function(i) {
    seen <- pr$name[[i]]
    j <- match(first[[i]], pr$name)
    while (!is.na(j)) {
      if (pr$name[[j]] %in% seen) return(TRUE)
      seen <- c(seen, pr$name[[j]])
      j <- match(first[[j]], pr$name)
    }
    FALSE
  }
  warn <- rep(NA_character_, nrow(pr))
  for (i in seq_len(nrow(pr))) {
    if (length(pr$parents[[i]]) > 1L) warn[[i]] <- "parents"
    if (!is.na(first[[i]]) && is.na(match(first[[i]], pr$name))) warn[[i]] <- "missing"
    if (goes_round(i)) warn[[i]] <- "cycle"
  }
  # the heading's tree: roots (no parent, a parent not in this heading or
  # not found, a chain that goes round), then each one's children
  tree_of <- function(at, group) {
    if (!length(at)) return(none)
    par <- first[at]
    par[!par %in% pr$name[at] | warn[at] %in% "cycle"] <- NA_character_
    out <- list()
    walk <- function(n, depth, path) {
      i <- at[match(n, pr$name[at])]
      p <- c(path, stem(n))
      out[[length(out) + 1L]] <<- data.frame(
        group = group, name = n, label = pr$label[[i]], depth = depth,
        path = paste(p, collapse = " > "), warn = warn[[i]], parent = stem(first[[i]]),
        selectable = TRUE, by_name = NA_integer_)
      kids <- sort(pr$name[at][par %in% n])
      for (k in kids) walk(k, depth + 1L, p)
    }
    tops <- pr$name[at][is.na(par)]
    for (r in sort(tops)) walk(r, 0L, character())
    d <- do.call(rbind, out)
    # (in name order: by the name without its series, then the series)
    d$by_name <- order(order(tolower(stem(d$name)), d$name))
    d
  }
  in_kind <- which(vapply(ks, function(k) kind %in% k, NA))
  other <- which(!lengths(ks))
  rbind(tree_of(in_kind, kind), tree_of(other, "other"), look)
}
