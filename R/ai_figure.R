# ============================================================================
#  A study's figures in the AI flow: a figure request's answer (a template
#  report, tfl_ai_parse(task = "figure")) as the figure's report file, and
#  the figure drawn by tfl_ai_run()
# ----------------------------------------------------------------------------
#  A figure is a template report, as a table is: its `template:` (the
#  template's name, its arguments beside `name:`), its own `data:` rows only
#  where they add to or change the template's, and its own `content:`
#  items.  It is drawn as its program draws it: the resolved report's
#  content run on the datasets its data rows read (tfl_content_run()).
# ============================================================================

# The answer's report (a tfl_output, .ai_read_figure()) as the request's
# report file: its id, its label the request's first title, the request's
# analysis set where the template reads it, its titles
.ai_fig_output <- function(o, id, ctx) {
  ttl <- ctx$titles %||% character()
  pop <- ctx$population$id
  o$id <- id
  if (length(ttl)) o$label <- ttl[1L]
  # (the request's set where the template reads it, A2-T: its set argument
  # unless the answer gives one; a template with none: the report's
  # subjects row, as every report's)
  if (length(pop) && is.na(tflspec::.tpl_set_arg(o))) {
    o <- tryCatch(tflspec::tfl_set_report_set(o, pop), error = function(e) .o_set_population(o, pop))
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
  if (is.null(a$report)) return(list(error = "its report could not be read"))
  o <- tryCatch(.ai_fig_output(a$report, id, ctx), error = function(e) e)
  if (inherits(o, "error")) {
    return(list(error = paste("its report file could not be written:",
                              tflspec::.ai_one_line(conditionMessage(o)))))
  }
  rows <- a$assumption_rows
  if (!is.null(rows) && nrow(rows)) rows$output_id[is.na(rows$output_id)] <- id
  structure(list(task = "table", outputs = stats::setNames(list(o), id),
                 assumption_rows = rows), class = "tfl_ai_answer")
}

# A figure report, drawn in the study folder as its program draws it: the
# datasets its resolved data rows read (and its ARD when it has analyses),
# its content run (tfl_content_run()), the PNG under the study's output path
.ai_fig_draw <- function(st, o, out_dir) {
  ds <- st$data$datasets %||% list()
  have <- .ai_study_datasets(st)
  data <- list()
  for (r in .ai_fig_reads(tflspec::tfl_resolve_output(o, st))) {
    i <- match(r, have)
    if (is.na(i)) tflspec::.ard_stop(sprintf("%s reads %s, which spec/data.yml does not list.", o$id, r))
    tflspec::.data_file_must_exist(r, ds[[i]]$path, ".")
    data[[tolower(r)]] <- tflspec::.ai_read_adam(ds[[i]]$path, r, st)
  }
  if (length(o$ard$analyses %||% list())) {
    data$ard <- suppressMessages(tflspec::tfl_build_ard(st, dir = ".", output_id = o$id, save = FALSE))
  }
  .local_study_rounding(st)
  # (its subjects: the report's analysis set, made from the study, A2)
  fig <- suppressMessages(suppressWarnings(tflspec::tfl_content_run(o, data, study = st)))
  .ai_fig_nothing_drawn(fig, o$id)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  png <- file.path(out_dir, paste0(o$id, ".png"))
  ggplot2::ggsave(png, fig, width = 9, height = 5, dpi = 72)
  list(plot = fig, png = png)
}

# The datasets a resolved report's data rows read: their `from`, not a
# row's id (another row reads those), upper case
.ai_fig_reads <- function(ro) {
  rows <- Filter(is.list, ro$data %||% list())
  ids <- vapply(rows, function(a) as.character(a$id %||% NA_character_)[1L], "")
  froms <- vapply(rows, function(a) as.character(a$from %||% NA_character_)[1L], "")
  unique(toupper(froms[!is.na(froms) & !froms %in% ids]))
}

# The datasets a study lists (spec/data.yml), upper case
.ai_study_datasets <- function(st) {
  ds <- st$data$datasets %||% list()
  toupper(vapply(ds, function(z) z$dataset %||% NA_character_, ""))
}

# A figure that draws nothing -- its data empty after its rows (a
# parameter the data does not have, an analysis set that keeps no subject,
# a condition that keeps no record) -- stops with why, rather than an empty
# page no one notices
.ai_fig_nothing_drawn <- function(fig, id) {
  b <- tryCatch(suppressMessages(suppressWarnings(ggplot2::ggplot_build(fig))),
                error = function(e) NULL)
  if (is.null(b) || !length(b$data)) return(invisible(FALSE))
  n <- vapply(b$data, function(d) if (is.data.frame(d)) nrow(d) else 0L, 1L)
  if (all(n == 0L)) {
    tflspec::.ard_stop(sprintf(paste(
      "%s: the figure draws nothing -- its data has no rows after its data rows (the",
      "parameter, the analysis set, a condition keeps no record): check them"), id))
  }
  invisible(TRUE)
}
