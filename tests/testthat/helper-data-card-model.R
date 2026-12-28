# The helpers of test-data-card-model.R

dd_out <- function(id, kind, body) {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(c("spec_version: 3", paste("id:", id), paste("kind:", kind), paste("label:", id), body), f)
  tflspec::tfl_read_output(f)
}
dd_listing <- function(rows) {
  dd_out("L-1", "listing", c("template:", "  name: tflspec_v1/l_records", "  population: SAF", "  from: ADAE",
                             "  sort: [USUBJID, AESEQ]", "  columns:", "    - {vars: USUBJID, label: Subject, width: 30}",
                             "data:", rows))
}
dd_table <- function(rows) {
  dd_out("T-1", "table", c("template:", "  name: tflspec_v1/t_summary", "  population: SAF", "  by: TRT01A",
                           "  continuous: [AGE]", "data:", rows))
}
dd_figure <- function(rows) {
  dd_out("F-1", "figure", c("template:", "  name: tflspec_v1/f_km", "  population: SAF", "  param: OS",
                            "  by: TRT01A", "data:", rows))
}
# a fresh sample study holding report `o`
dd_study <- function(sid, o, env = parent.frame()) {
  home <- local_home(env)
  suppressMessages(create_sample_study(run = FALSE, home = home, study_id = sid))
  s <- open_study(sid)
  s$planner <- .spec_add_output(s$planner, o, label = o$id, population = "SAF")
  invisible(suppressMessages(save_study(s)))
}
# the report's SPEC as the study's file holds it (bytes, by lines)
dd_file <- function(sid, id) {
  s <- open_study(sid)
  f <- list.files(s$path, paste0("^", id, "[.]yml$"), recursive = TRUE, full.names = TRUE)
  f <- f[grepl("outputs", f)]
  readLines(f[[1L]], warn = FALSE)
}
# the report as the model holds it after the study is opened again
dd_model <- function(sid, id) open_study(sid)$planner$spec$outputs[[id]]

# open the report on its data step, run `edit(session, output)`, save
dd_session <- function(sid, id, edit = function(session, output) NULL, save = TRUE) {
  shiny::testServer(server_for(sid), {
    open_report(session, id, nav = "make", step = "data")
    tpl_reopen(session, id)
    session$flushReact()
    edit(session, output)
    if (save) session$setInputs(save = 1L)
  })
}
dd_draw <- function(session, output) {
  h <- paste(as.character(output$tpl_card_data$html), collapse = "")
  session$flushReact()
  h
}
# a table field's rows as drawn
dd_rows <- function(h, fid) {
  st <- sent_value(h, fid)
  if (is.null(st)) return(NULL)
  lapply(jsonlite::fromJSON(st, simplifyVector = FALSE)$rows, function(r) as.character(unlist(r)))
}
# a table field set to `rows` (a list of c(name, value)), as the page sends it
dd_send <- function(session, h, fid, rows) {
  st <- jsonlite::fromJSON(sent_value(h, fid), simplifyVector = FALSE)
  st$rows <- rows
  do.call(session$setInputs, stats::setNames(list(as.character(jsonlite::toJSON(st, auto_unbox = TRUE))), fid))
}
# the lines of `x` apart from the blocks of the top-level keys `keys`
dd_without <- function(x, keys) {
  out <- character()
  skip <- FALSE
  for (l in x) {
    if (grepl("^[a-z_]+:", l)) skip <- sub(":.*$", "", l) %in% keys
    if (!skip) out <- c(out, l)
  }
  out
}

# the card of data row `id` in the drawn cards (its id: tpl_dc<n>)
dd_cid <- function(h, id) {
  ids <- sub('^id="(.*)__id"$', "\\1", regmatches(h, gregexpr('id="tpl_dc[0-9]+__id"', h))[[1L]])
  hit <- ids[vapply(ids, function(i) identical(shown_value(h, paste0(i, "__id")), id), NA)]
  if (length(hit)) hit[[1L]]
}
# the step drawn anew, as when the report is opened again
dd_redraw <- function(session, output, id) {
  tpl_reopen(session, id)
  dd_draw(session, output)
}
