# ============================================================================
#  The objects a report's analysis program makes (#1290)
# ----------------------------------------------------------------------------
#  The analysis step of a template report shows one object its analysis
#  program makes -- the ARD or any other: a dataset of its data section, an
#  analysis's own ARD -- chosen from a list.  The program runs once, at
#  Update preview (fetch_ard(), run_ard()); there each object is glanced
#  at in the R that ran it: a data frame's first rows, anything else as it
#  prints, cut at a size.  A pick only shows another one (8-7-7: one wait).
#
#    .analysis_object_names() the objects a program's code leaves, in order
#    .object_code()           the lines of a program that make an object
#    .glance_lines()          the R that glances at them where they were made
#    .ard_objects_kept()      what Update preview kept for a report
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

# The lines of a program's code that make `name`: each top-level statement
# that assigns it and, in its section of the program (`# ---- `), those of
# the objects it is made from (.ard_change from .ard_change_1), in the
# program's order, blank-line separated.  The whole code for `ard`, the
# program's result; character() when no statement makes it.
.object_code <- function(code, name) {
  l <- as.character(unlist(strsplit(paste(code, collapse = "\n"), "\n", fixed = TRUE)))
  if (identical(name, "ard")) return(l)
  ex <- tryCatch(parse(text = l, keep.source = TRUE), error = function(e) NULL)
  if (is.null(ex)) return(character())
  refs <- attr(ex, "srcref")
  lhs <- vapply(ex, function(e) {
    if (is.call(e) && (identical(e[[1L]], as.name("<-")) || identical(e[[1L]], as.name("="))) &&
        is.name(e[[2L]])) as.character(e[[2L]]) else NA_character_
  }, "")
  h <- grep("^# ---- ", l)
  sec <- findInterval(vapply(refs, `[[`, 1L, 1L), h)
  take <- which(lhs %in% name)
  if (!length(take)) return(character())
  repeat {
    used <- unique(unlist(lapply(ex[take], function(e) all.names(e[[3L]]))))
    more <- setdiff(which(lhs %in% used & sec %in% sec[take]), take)
    if (!length(more)) break
    take <- c(take, more)
  }
  out <- lapply(refs[sort(take)], function(r) c(as.character(r), ""))
  l <- unlist(out)
  l[-length(l)]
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

# What Update preview kept of a report's analysis objects (fetch_ard()):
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

# The analysis step's result pane for an object other than the ARD: its
# size and first rows (the rows themselves the DT `table_id`), or how it
# prints; NULL `x`: not kept (no Update preview since)
.tpl_obj_ui <- function(name, x, table_id, t = tr) {
  if (is.null(x)) {
    return(shiny::p(class = "small text-muted", sprintf(t("Update preview to see %s."), name)))
  }
  cls <- paste(x$class, collapse = ", ")
  if (identical(x$kind, "data")) {
    return(shiny::tagList(
      shiny::p(class = "small text-muted mb-1",
               sprintf(t("%s: %s rows, %s columns (%s); the first %s rows."), name,
                       format(x$rows, big.mark = ","), x$columns, cls, min(x$rows, .glance_rows))),
      shiny::div(class = "rp-resize", DT::DTOutput(table_id, height = "auto", fill = FALSE))))
  }
  shiny::tagList(
    shiny::p(class = "small text-muted mb-1", sprintf(t("%s (%s), as it prints:"), name, cls)),
    shiny::div(class = "rp-code", shiny::tags$pre(class = "small", paste(x$text, collapse = "\n"))),
    if (isTRUE(x$more)) shiny::p(class = "small text-muted",
                                 sprintf(t("Only its first %s lines are shown."), .glance_text_lines)))
}
