# ============================================================================
#  The objects a report's analysis program makes (#1290)
# ----------------------------------------------------------------------------
#  The result of a template report's data and analysis steps shows one
#  object the step's program makes at a time -- the ARD or any other: a
#  dataset of its data section, an analysis's own ARD -- chosen from a
#  list.  The analysis program runs once, at Trial run (fetch_ard(),
#  run_ard()); there each object is glanced at in the R that ran it: a
#  data frame's first rows, anything else as it prints, cut at a size.  A
#  pick only shows another one, in the browser (8-7-7: one wait).
#
#    .analysis_object_names() the objects a program's code leaves, in order
#    .glance_lines()          the R that glances at them where they were made
#    .ard_objects_kept()      what Trial run kept for a report
#    .tpl_obj_body()          one object as the result shows it
#    .tpl_objs_ui()           the objects, one at a time
# ============================================================================

# (the rows and printed lines of an object kept: what the pane shows of it)
.glance_rows <- 50L
.glance_text_lines <- 200L

# The objects a program's code leaves at its top level, in the order it
# first makes them: not its helper functions' section (`# ---- the
# functions the program calls`), nor the report's id line.  `ard` first.
.analysis_object_names <- function(code) {
  l <- as.character(unlist(strsplit(paste(code, collapse = "\n"), "\n", fixed = TRUE)))
  h <- grep("^# ---- ", l)
  sec <- if (length(h)) findInterval(seq_along(l), h) else rep(0L, length(l))
  fns <- if (length(h)) which(grepl("^# ---- the functions", l[h])) else integer()
  keep <- !sec %in% fns
  m <- regmatches(l, regexec("^([A-Za-z.][A-Za-z0-9._]*)\\s*(<-|=)", l))
  nm <- vapply(m, function(x) if (length(x)) x[[2L]] else NA_character_, "")
  nm <- unique(nm[keep & !is.na(nm)])
  nm <- setdiff(nm, "report_id")
  c(intersect("ard", nm), setdiff(nm, "ard"))
}

# The R that glances at the objects `names` of environment `env` (an R
# expression, as text) and saves them in file `out`: a list by name, each
# list(kind = "data", class, rows, columns, head) for a data frame, else
# list(kind = "text", class, text, more); an object not there, or a
# function, left out.  Never an error: a glance that fails leaves none.
.glance_lines <- function(env, names, out) {
  vec <- paste0("c(", paste(encodeString(as.character(names), quote = "\""), collapse = ", "), ")")
  c(
    "tryCatch({",
    paste0("  .tfl_g <- lapply(stats::setNames(nm = ", vec, "), function(n) {"),
    paste0("    x <- get0(n, envir = ", env, ", inherits = FALSE)"),
    "    if (is.null(x) || is.function(x)) return(NULL)",
    "    tryCatch(if (is.data.frame(x)) {",
    paste0("      list(kind = \"data\", class = class(x), rows = nrow(x), columns = ncol(x), ",
           "head = as.data.frame(utils::head(x, ", .glance_rows, "L)))"),
    "    } else {",
    "      txt <- utils::capture.output(print(x))",
    paste0("      list(kind = \"text\", class = class(x), text = utils::head(txt, ", .glance_text_lines,
           "L), more = length(txt) > ", .glance_text_lines, "L)"),
    "    }, error = function(e) NULL)",
    "  })",
    paste0("  saveRDS(Filter(Negate(is.null), .tfl_g), ", encodeString(normalizePath(out, "/", FALSE), quote = "\""), ")"),
    "  rm(.tfl_g)",
    "}, error = function(e) NULL)")
}

# What Trial run kept of a report's analysis objects (fetch_ard()):
# the list .glance_lines() saved, NULL when none was kept
.ard_objects_kept <- function(study, output_id, home = tflplanner_home()) {
  f <- sub("[.]rds$", "_objects.rds", .meta_file(study, output_id, home))
  if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL)
}

# A glanced data frame as the pane shows it: a list column's values as
# their text, numbers to 4 significant digits
.glance_df_view <- function(d) {
  d <- as.data.frame(d)
  d[] <- lapply(d, function(v) {
    if (is.list(v)) v <- vapply(v, function(z) paste(format(z), collapse = ", "), "")
    if (is.numeric(v)) signif(v, 4) else v
  })
  d
}

# One object of a step's result: a data frame's size and first rows (a
# data part's dataset: with its subjects, .report_data_glance(); an
# analysis program's: its class, .glance_lines()), anything else as it
# prints; NULL `x`: not kept (no Trial run since)
.tpl_obj_body <- function(name, x, t = tr) {
  if (is.null(x)) {
    return(shiny::p(class = "small text-muted", sprintf(t("Trial run shows %s."), name)))
  }
  cls <- if (length(x$class)) paste0(" (", paste(x$class, collapse = ", "), ")")
  if (identical(x$kind, "text")) {
    return(shiny::tagList(
      shiny::p(class = "small text-muted mb-1", sprintf(t("%s (%s), as it prints:"), name,
                                                        paste(x$class, collapse = ", "))),
      shiny::div(class = "rp-code", shiny::tags$pre(class = "small", paste(x$text, collapse = "\n"))),
      if (isTRUE(x$more)) shiny::p(class = "small text-muted",
                                   sprintf(t("Only its first %s lines are shown."), .glance_text_lines))))
  }
  rows <- format(x$rows, big.mark = ",")
  n <- if (is.null(x$subjects) || is.na(x$subjects)) sprintf(t("%s rows"), rows) else
    sprintf(t("%s rows, %s subjects"), rows, format(x$subjects, big.mark = ","))
  h <- if (identical(x$kind, "data")) .glance_df_view(x$head) else x$head
  # (the cells as one text: a tag for each of a wide dataset's took seconds)
  row <- function(x, tag) {
    x <- lapply(x, function(v) paste0("<", tag, ">", htmltools::htmlEscape(v), "</", tag, ">", recycle0 = TRUE))
    paste0("<tr>", do.call(paste0, unname(x)), "</tr>", recycle0 = TRUE)
  }
  cells <- lapply(h, function(v) {
    v <- if (is.factor(v)) as.character(v) else v
    out <- format(v, trim = TRUE)
    out[is.na(v)] <- ""
    out
  })
  shiny::div(
    class = "rp-data-set mb-3",
    shiny::div(class = "small mb-1", shiny::code(name), " ", shiny::span(class = "text-muted", paste0(n, cls))),
    shiny::div(
      class = "rp-data-head",
      shiny::tags$table(
        class = "table table-sm table-striped small mb-0",
        shiny::tags$thead(shiny::HTML(row(as.list(names(h)), "th"))),
        shiny::tags$tbody(shiny::HTML(if (length(h)) row(cells, "td"))))))
}

# A step's objects (`bodies`, by name: what each shows), one at a time: a
# list above them picks the one shown, in the browser -- nothing is run
# (.result_tabs_js: rp-obj-pick; the pick kept by `key` as the result is
# drawn again).  `note`: a line beside the list.
.tpl_objs_ui <- function(key, bodies, t = tr, note = NULL) {
  nm <- names(bodies)
  shiny::div(
    class = "rp-objs", `data-key` = key,
    shiny::div(
      class = "rp-obj-bar d-flex flex-wrap align-items-center gap-2 mb-2 small",
      shiny::tags$label(class = "m-0 text-nowrap",
                        with_tip(t("Object"), t("What this step's program made the last time it ran. Choosing one only changes what is shown: nothing runs again."))),
      shiny::tags$select(class = "form-select form-select-sm rp-obj-pick", `aria-label` = t("Object"),
                         lapply(nm, function(n) shiny::tags$option(value = n, n))),
      if (!is.null(note)) shiny::span(class = "text-muted", note)),
    lapply(seq_along(nm), function(i) shiny::div(
      class = "rp-obj", `data-obj` = nm[[i]], style = if (i > 1L) "display: none", bodies[[i]])))
}
