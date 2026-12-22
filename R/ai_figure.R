# ============================================================================
#  A study's figures in the AI flow: a figure request's answer (a figure
#  design, tfl_ai_parse(task = "figure")) as the figure's report file, and
#  the figure drawn by tfl_ai_run()
# ----------------------------------------------------------------------------
#  The report file keeps the design's layers as content items
#  (`km_curve: {...}`), `plot:` and `template:`; its data steps and
#  statistics are written as the report's data rows and analysis items
#  (tflspec::tfl_fig_content_from_design()), the form tflspec reads.
# ============================================================================

# The figure design of an answer as its report file (a tfl_output).
.ai_fig_output <- function(design, id, ctx) {
  if (inherits(design, "tfl_ai_tpl_figure")) return(.ai_tpl_fig_output(design, id, ctx))
  y <- unclass(design)
  # (its data steps and statistics as data rows and analysis items; the
  # report's analysis set on its subjects row, which the other rows take
  # their subjects from)
  pop <- ctx$population$id
  dd <- if (length(y$data) || length(y$stats) || length(pop)) {
    tflspec::tfl_fig_content_from_design(list(data = y$data, stats = y$stats, layers = list()),
                                         population = if (length(pop)) pop)
  }
  data <- dd$data
  ard <- if (length(dd$analysis)) list(analyses = dd$analysis)
  content <- lapply(y$layers %||% list(), function(l) {
    tflspec::tfl_item(l$layer %||% "layer", l[setdiff(names(l), "layer")])
  })
  ttl <- ctx$titles %||% character()
  # (its template: the design's when it names one of the series, else its
  # kind's style of the study's series; a design's preset name is not a
  # report's template -- as tfl_convert_book() writes it, plan 23 P10, P11)
  tpl <- if (tflspec::.conv_is_tpl_spec(y$template)) y$template else
    list(name = paste0(ctx$series %||% tflspec::.style_series_default, c("/page_standard", "/style_figure")))
  o <- tflspec::tfl_output(id, kind = "figure", label = if (length(ttl)) ttl[1L] else NA_character_,
                  data = data, ard = ard, content = content, template = tpl, page = list(),
                  study = ctx$study_dir)
  for (k in c("ggplot2_version", "plot", "plots", "compose")) {
    if (length(y[[k]])) o[[k]] <- y[[k]]
  }
  .ai_fig_titles(o, ttl, ctx$study_dir)
}

# A figure draft's titles (#1195): its `label:` is the first; `page:
# titles` only where the study's header does not print the report's titles
# itself (study.yml's titles_in_header, as the prompts' examples drop
# theirs: .ai_drop_page_titles()) -- or they would print twice
.ai_fig_titles <- function(o, ttl, study_dir = NULL) {
  if (length(ttl) && !length(.ai_prompt_titles_in_header(study_dir))) o$page$titles <- as.list(ttl)
  o
}

# A figure answer as a table answer's shape: its report file under
# `outputs`, its assumptions -- for the checks per report and the files'
# writing (.ai_unpack_table()).
.ai_fig_as_files <- function(a, ids, ctx) {
  id <- a$output_id %||% ids[1L]
  if (!identical(id, ids[1L])) {
    return(list(error = sprintf("the answer is for %s, not %s: its header's output_id", id, ids[1L])))
  }
  o <- tryCatch(.ai_fig_output(a$design, id, ctx), error = function(e) e)
  if (inherits(o, "error")) {
    return(list(error = paste("its design could not be written as the report file:",
                              tflspec::.ai_one_line(conditionMessage(o)))))
  }
  rows <- a$assumption_rows
  if (!is.null(rows) && nrow(rows)) rows$output_id[is.na(rows$output_id)] <- id
  structure(list(task = "table", outputs = stats::setNames(list(o), id),
                 assumption_rows = rows), class = "tfl_ai_answer")
}

# The figure's code lists as its resolved path has them: its own
# (tfl_report_codelists(), for this report only)
.ai_fig_codelists <- function(st, id, rows) {
  tflspec::tfl_report_codelists(st, outputs = tflspec::tfl_read_outputs(".", skip_bad = TRUE)[id], rows = rows)
}

# A figure of the study drawn as tflplanner draws it: the report file back
# as its design (tfl_sheets_from_yaml()), its program
# (tfl_fig_design_code()), the datasets it reads from spec/data.yml; the
# PNG where the program saves it, under the study's output path.  The plot,
# for the report's RTF.  Run in the study folder.
.ai_fig_draw <- function(st, id, out_dir) {
  sh <- tflspec::tfl_sheets_from_yaml(".", templates = "expand")
  fd <- sh$figures[[id]]
  if (is.null(fd)) tflspec::.ard_stop(sprintf("%s has no figure design in its report file.", id))
  args <- c(list(data = fd$data %||% list(), stats = fd$stats %||% list(),
                 plot = fd$plot %||% list(), layers = fd$layers %||% list()),
            fd[setdiff(names(fd), c("data", "stats", "plot", "layers"))])
  args <- args[names(args) %in% names(formals(tflspec::tfl_fig_design))]
  design <- do.call(tflspec::tfl_fig_design, args)
  # the report's subjects (its analysis set, its data's `population:`), made as
  # its program's data part makes them; the datasets it reads joined to them
  sj <- .ai_fig_subjects(st, id, sh)
  if (!is.null(sj)) attr(design, "subjects") <- sj$subjects
  code <- tflspec::tfl_fig_design_code(design, id, setup = TRUE, save = TRUE, name = "fig",
                              codelists = .ai_fig_codelists(st, id, sh$table$codelists))
  reads <- unique(toupper(c(attr(code, "reads") %||% character(),
                            if (!is.null(sj)) sj$subjects$dataset)))
  # (its packages around it, none attached)
  env <- new.env(parent = tflspec::.fig_pkg_env(attr(code, "libs")))
  ds <- st$data$datasets %||% list()
  have <- toupper(vapply(ds, function(z) z$dataset %||% NA_character_, ""))
  for (r in reads) {
    i <- match(r, have)
    if (is.na(i)) tflspec::.ard_stop(sprintf("%s reads %s, which spec/data.yml does not list.", id, r))
    tflspec::.data_file_must_exist(r, ds[[i]]$path, ".")
    assign(tolower(r), tflspec::.ai_read_adam(ds[[i]]$path, r, st), envir = env)
  }
  code <- as.character(code)
  # the PNG under the study's output path, as the RTF's
  code <- sub(sprintf('file.path("output", "%s.png")', id),
              sprintf('file.path("%s", "%s.png")', out_dir, id), code, fixed = TRUE)
  # after the study's figure setup (theme_tfl(), the palettes, the days in
  # a month), as the program runs after programs/tfl/fig_setup.R
  code <- c(tflspec::tfl_fig_setup_code(), if (!is.null(sj)) sj$code, tflspec::.fig_strip_library(code))
  # (the study's helpers when the code calls one: set_levels() of the code lists,
  # order_levels() of the arms, tte_time() of a time to event, fmt_num() of a number)
  if (tflspec::.calls_helper(code)) eval(parse(text = tflspec::tfl_helpers_code()), env)
  suppressMessages(suppressWarnings(eval(parse(text = code), env)))
  fig <- get("fig", envir = env, inherits = FALSE)
  .ai_fig_nothing_drawn(fig, id)
  list(plot = fig, png = file.path(out_dir, paste0(id, ".png")))
}

# A drawn figure's subjects (A2): its report's analysis set made as the
# program's data part makes it (.fig_output_subjects(), the one function
# every way a figure is made uses), from the datasets the draw reads (the
# study's setup has read them: no file read here); NULL only when the
# report has none.  A set whose subjects cannot be made -- none of the
# study's, the study's ARD definition not made -- stops, as the report's
# program does (no figure of every subject)
.ai_fig_subjects <- function(st, id, sh) {
  o <- tflspec::tfl_read_outputs(".", skip_bad = TRUE)[[id]]
  if (is.null(o)) return(NULL)
  old <- options(tflspec.study_setup = TRUE)
  on.exit(options(old), add = TRUE)
  tflspec::.fig_output_subjects(o, st, "the figure's draw", sheets = sh)
}

# A figure that draws nothing -- its data empty after its steps (a
# parameter the data does not have, an analysis set that keeps no subject,
# a filter that keeps no record) -- stops with why, rather than an empty
# page no one notices
.ai_fig_nothing_drawn <- function(fig, id) {
  b <- tryCatch(suppressMessages(suppressWarnings(ggplot2::ggplot_build(fig))),
                error = function(e) NULL)
  if (is.null(b) || !length(b$data)) return(invisible(FALSE))
  n <- vapply(b$data, function(d) if (is.data.frame(d)) nrow(d) else 0L, 1L)
  if (all(n == 0L)) {
    tflspec::.ard_stop(sprintf(paste(
      "%s: the figure draws nothing -- its data has no rows after its steps (the",
      "parameter, the analysis set, a filter keeps no record): check them"), id))
  }
  invisible(TRUE)
}
