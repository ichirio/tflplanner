# A report names one template or several (canon 12-08): `template: name:`
# lists templates of one series whose steps do not overlap, applied in the
# order written (the rule of several `extends:`).  The new-report dialog
# picks them (spec 2-4-7); the report head names them (2-4-5).

# The study's copy of each template a name holds (one, or several:
# "<series>/<a>+<b>")
.tpl_copy_files <- function(dir, name) {
  vapply(.tpl_name_parts(name), function(n) .tpl_copy_file(dir, n), "", USE.NAMES = FALSE)
}

# A report's several templates (canon 12-08): `template: name:` lists them,
# applied in the order written, only when their steps do not overlap.
# tflspec keeps them as one name, "<series>/<a>+<b>"; .tpl_join() makes it
# from the names picked (in the picked order), .tpl_name_parts() gives them
# back.  One name stays as it is.  Names of two series, or one twice: the
# engine's error.
.tpl_join <- function(names) {
  names <- as.character(unlist(names, use.names = FALSE))
  if (length(names) <= 1L) return(names)
  f <- get0(".tpl_name_in", envir = asNamespace("tflspec"), mode = "function")
  if (is.function(f)) return(f(names))
  ser <- unique(sub("/.*$", "", names))
  if (length(ser) != 1L) stop("the templates are of one series: ", paste(names, collapse = ", "), call. = FALSE)
  paste0(ser, "/", paste(sub("^[^/]*/", "", names), collapse = "+"))
}
.tpl_name_parts <- function(name) {
  name <- as.character(unlist(name, use.names = FALSE))
  if (length(name) != 1L || is.na(name) || !grepl("^[^/]+/.*[+]", name)) return(name)
  paste0(sub("/.*$", "", name), "/", strsplit(sub("^[^/]*/", "", name), "+", fixed = TRUE)[[1L]])
}

# Why the templates picked for a report cannot go together (NULL: they
# can): tflspec's own message -- of two series, one twice, or steps that
# overlap ("... both set the page step ...").  `dir` the study whose copies
# are read.
.tpl_pick_problem <- function(names, dir = .tpl_study_dir()) {
  names <- as.character(unlist(names, use.names = FALSE))
  if (length(names) < 2L) return(NULL)
  nm <- tryCatch(.tpl_join(names), error = function(e) e)
  if (inherits(nm, "error")) return(conditionMessage(nm))
  r <- tryCatch(if (is.null(dir)) tflspec::tfl_arg_defs(template = nm) else
    tflspec::tfl_arg_defs(template = nm, study_dir = dir), error = function(e) e)
  if (inherits(r, "error")) conditionMessage(r)
}

# The new-report dialog's template choices (.tpl_list(styles = TRUE)): the
# templates, the page styles (the page step only) and the content styles
# (the other styles: content, figure_style), each a group (`groups` their three
# headings, translated); `label` a name's line.  A group of one is still a
# group (a list), an empty one left out.
.tpl_pick_choices <- function(tp, label, groups) {
  one <- function(n) as.list(stats::setNames(n, vapply(n, label, "", USE.NAMES = FALSE)))
  style <- if (is.null(tp$style)) rep(FALSE, nrow(tp)) else tp$style
  page <- style & (if (is.null(tp$steps)) is.na(tp$kind) else tp$steps %in% "page")
  ch <- stats::setNames(list(one(tp$name[!style]), one(tp$name[page]), one(tp$name[style & !page])), groups)
  ch[lengths(ch) > 0L]
}

# The report head's line of its templates (spec 2-4-5): "Report template:
# X (layout: <series>/Y)", several in their order with " + " between.  The
# layout is a series template's parent that is no style (a page style or a
# look is not named); a registered template's, tflspec's list's.  `dir` the
# study whose copies are read, `t` the translator.
.tpl_head_text <- function(name, dir, t) {
  reg <- NULL
  one <- function(n) {
    lay <- if (.tpl_is_series(n)) {
      f <- if (!is.null(dir)) .tpl_copy_file(dir, n)
      ext <- if (!is.null(f) && file.exists(f)) .copy_extends_of(f)
      lay <- if (length(ext)) paste0(sub("/.*$", "", n), "/", ext) else character()
      lay[!vapply(lay, function(x) .tpl_names_style(x, dir), NA)]
    } else {
      if (is.null(reg)) reg <<- tryCatch(tflspec::tfl_templates(), error = function(e) data.frame())
      v <- if ("layout" %in% names(reg)) reg$layout[match(n, reg$name)] else NA
      v[!is.na(v)]
    }
    short <- if (.tpl_is_series(n)) sub("^[^/]*/", "", n) else n
    if (length(lay)) sprintf(t("%s (layout: %s)"), short, paste(lay, collapse = ", ")) else short
  }
  paste0(t("Report template"), ": ", paste(vapply(.tpl_name_parts(name), one, "", USE.NAMES = FALSE),
                                          collapse = " + "))
}

# A name as the template card's choice shows it: several "a + b"
.tpl_name_shown <- function(name) paste(.tpl_name_parts(name), collapse = " + ")

# Whether the study holds its own copy of a series template "<series>/<name>"
# (a name of no series: TRUE, it is no copy); of several ("<series>/<a>+<b>"),
# a copy of each
.tpl_is_copied <- function(dir, name) {
  if (!is.character(name) || length(name) != 1L || !grepl("^[^/]+/[^/]+$", name)) return(TRUE)
  !is.null(dir) && all(file.exists(.tpl_copy_files(dir, name)))
}

# Whether a series template name is a style definition of the study's copy
# of its series (tflspec's .tpl_is_style_name()); FALSE for a tflspec
# without it
.tpl_names_style <- function(name, study_dir) {
  f <- get0(".tpl_is_style_name", envir = asNamespace("tflspec"), mode = "function")
  is.function(f) && isTRUE(tryCatch(f(name, study_dir), error = function(e) FALSE))
}

# the steps a template sets, in the order a report runs them (canon 12-08)
.tpl_steps <- c("data", "analysis", "content", "page", "figure_style")
