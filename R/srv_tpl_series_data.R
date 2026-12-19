# app_server(): a series template report's data -- the data card's part
# (tflplanner#1218 item 3).  Run in app_server()'s environment
# (.srv_part()); what it makes is copied back there (.srv_keep()).
#
# A report on a series template ("<series>/<template>") takes its data from
# the template's arguments (from, subject_from, param, where ...) and its
# analysis set as `data: {population: <id>}`, nothing else: tflspec (v3)
# stops on a data map with any other key -- `steps:` above all
# (tflspec .tr_report_set()).  The data card writes no steps for it
# (.tpl_own_data() is FALSE for a series template); a report whose file
# has them (an old template's, switched; one written by hand) is told on
# the card, and Move to the arguments writes what the steps say as the
# template's arguments, the rest taken out, both said.

# Whether a template name is a series template's ("<series>/<template>")
.tpl_is_series <- function(name) {
  is.character(name) && length(name) == 1L && !is.na(name) && grepl("^[^/]+/[^/]+$", name)
}

# The keys of a report's data map a series template report does not take
# (all but `population`); none for data rows (a list by id) or no data
.tpl_data_extra <- function(data) {
  if (!is.list(data) || !length(data) || is.null(names(data))) return(character())
  setdiff(names(data), "population")
}

# What the card says of a series template report's data, and where to set it
.tpl_series_data_says <- function(t = identity) {
  t("A series template report takes its data from the template's arguments (from, param, where ... in this step) and its analysis set (data: population) only: no data steps.")
}

# The report's data map moved to its template's arguments (`o` the
# report's tfl_output, `prm` its template's parameters): the steps the
# card's fields can say -- the dataset read, the parameter, a filter, the
# report's own join of subjects -- to `from`, `param`, `where`,
# `subject_from` / `subject_where` where the template has them; the data
# left `population:` only.  list(output, args: the arguments to set,
# dropped: what no argument says, as the YAML it was)
.tpl_series_data_move <- function(o, prm) {
  extra <- .tpl_data_extra(o$data)
  out <- list(output = o, args = list(), dropped = list())
  if (!length(extra)) return(out)
  f <- .tpl_steps_fields(o$data$steps)
  said <- identical(extra, "steps") && f$fields
  if (said) {
    left <- list()
    put <- function(a, v, what) {
      if (!nzchar(v)) return()
      if (a %in% names(prm)) out$args[[a]] <<- v else left[[what]] <<- v
    }
    put("from", f$dataset, "read")
    put("param", f$param, "param")
    put("where", f$filter, "filter")
    # (a join of the report's own -- no analysis set of the study: the
    # subjects kept; the set's join goes, the data's population says it)
    if (f$join && is.na(.o_population(o))) {
      if (!identical(toupper(f$join_dataset), tflspec::.subject_data())) {
        put("subject_from", f$join_dataset, "join")
      }
      put("subject_where", f$join_where, "join")
    }
    if (length(left)) out$dropped <- list(steps = left)
  } else {
    out$dropped <- o$data[extra]
  }
  o$data <- if (!is.null(o$data$population)) o$data["population"]
  out$output <- o
  out
}

.srv_tpl_series_data <- function() {
  # the card's block, at the top of the data step's arguments: the data
  # the report's file has that the template does not take, and the move
  tpl_series_data_block <- function(id) {
    o <- rv$p$spec$outputs[[id]]
    tp <- .tpl_of(rv$p, id)
    if (is.null(tp) || !.tpl_is_series(tp$name)) return(NULL)
    extra <- .tpl_data_extra(o$data)
    if (!length(extra)) return(NULL)
    mv <- .tpl_series_data_move(o, .tpl_params(tp$name))
    show <- function(x) paste(vapply(names(x), function(a) sprintf("%s: %s", a, .tpl_show(x[[a]])), ""),
                              collapse = ", ")
    shiny::div(
      class = "alert alert-warning py-1 small",
      shiny::div(class = "fw-semibold", .tpl_series_data_says(t)),
      shiny::div(sprintf(t("The report's data has %s: the report does not build until they are moved."),
                         paste(extra, collapse = ", "))),
      shiny::tags$pre(class = "small mb-1", yaml::as.yaml(list(data = o$data[extra]))),
      if (length(mv$args)) shiny::div(sprintf(t("To the arguments: %s"), show(mv$args))),
      if (length(mv$dropped)) shiny::div(
        t("Taken out (no argument of the template says it):"),
        shiny::tags$pre(class = "small mb-1", yaml::as.yaml(mv$dropped))),
      .btn("tpl_data_to_args", t("Move to the arguments"), class = "btn-sm btn-outline-primary",
           title = t("Writes what the steps say as the template's arguments; the report's data keeps its analysis set (population) only.")))
  }
  shiny::observeEvent(input$tpl_data_to_args, {
    id <- current()
    tp <- .tpl_of(rv$p, id %||% "")
    if (is.null(tp) || !.tpl_is_series(tp$name)) return()
    mv <- .tpl_series_data_move(rv$p$spec$outputs[[id]], .tpl_params(tp$name))
    p2 <- guarded({
      p <- .spec_in_step(rv$p)
      p$spec$outputs[[id]] <- mv$output
      o <- .tpl_output(p, id, utils::modifyList(tp$args %||% list(), mv$args))
      if (.report_is_full(p, id)) o <- tflspec::tfl_report_params(o, p$spec$study, params = "full")
      .write_report_population(p, id, output = o)
    })
    if (is.null(p2)) return()
    rv$p <- p2
    rv$bver <- rv$bver + 1L
    rv$status_ver <- rv$status_ver + 1L
    tpl_ver(tpl_ver() + 1L)
    bump()
    notify(paste0(
      if (length(mv$args)) sprintf(t("To the arguments: %s"), paste(names(mv$args), collapse = ", ")) else
        t("No argument set."),
      if (length(mv$dropped)) paste0(" ", sprintf(t("Taken out: %s"), paste(names(mv$dropped), collapse = ", ")))),
      if (length(mv$dropped)) "warning" else "message")
  })
  .srv_keep(environment())
}
