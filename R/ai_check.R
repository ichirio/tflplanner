# ============================================================================
#  AI-assisted drafting: the checks and the repair prompt
# ----------------------------------------------------------------------------
#  No new validation language: an answer is checked by the readers and the
#  checks a user's own spec goes through (tfl_read_toc(), the report
#  reader and the template's checks), in the study's context, so its problems are
#  the ones the user would get on save.
# ============================================================================

#' Check a drafting answer in its context
#'
#' Runs tflspec's own checks on a read answer ([tfl_ai_parse()]), with the
#' study's context ([tfl_ai_context()]), and adds their problems to the
#' answer's.  Errors block applying the answer; warnings do not.
#'
#' * `toc`: the rows are written to a temporary `.csv` and read back with
#'   [tfl_read_toc()] (its errors -- a row with no output id but other
#'   cells filled, an id twice -- become problems on their rows); a kind
#'   it had to guess, and a row with no id it passes over as a heading,
#'   are warnings; a column outside the context's `toc_fields` is an
#'   error.
#' * `table`: each report against the schema -- a key a report file does
#'   not have, a content function that is not a table's, an argument the
#'   function does not have ([tfl_schema_check()], an error here: the AI's
#'   invention), a value of the wrong type, a required argument missing; its
#'   `analysis:` fields and method; the analysis sets of `spec/data.yml` (with
#'   `study_dir`); with the context's `datasets` (the ADaM summary), every
#'   dataset and variable an analysis names (made by `derive` or `add`
#'   aside); a report asked for and missing.  Then the answer is put in a
#'   copy of the study folder and its ARD program ([tfl_ard_code()]) and
#'   each table's code ([tfl_content_code()]) are written: what fails there
#'   is a problem too.  Nothing is run.
#' * `figure`: the template report -- its template and arguments against
#'   the study's series (a template it does not have, an argument the
#'   template does not take, a required one missing are errors; one not
#'   among the context's `templates` a warning); then, with the study
#'   (`study_dir`), the report resolved and its program written: what fails
#'   there is a problem too.  An `output_id` other than the context's is an
#'   error.
#'
#' * The drafts' R, first: an answer read from the AI's draft files
#'   ([tfl_ai_collect_answers()] sets its `draft_files`) has the R of those
#'   files checked with [tfl_ai_check_r()]: a function a draft may not
#'   call (the table `inst/ai/r_allowlist.csv`, listed in
#'   `ai/AGENTS.md`) is an error whose `where` is the report and the place
#'   of the R (`T-14-3-1 R data$adae_sub$where`), and no other check reads
#'   the drafts until it is fixed.  An answer not read from draft files is
#'   not checked so.
#'
#' @param answer A `tfl_ai_answer` ([tfl_ai_parse()]).
#' @param context The [tfl_ai_context()] the prompt was made with; `NULL`
#'   for none (only what needs no context is checked).
#' @return A data frame of the problems: `where` (`toc row 2 field type`,
#'   `template`, `outputs[1] T-14-1-1 content` ...), `problem`, `severity` (`error` or
#'   `warning`); no rows when there are none.
#' @seealso [tfl_ai_repair_prompt()] to send them back.
#' @examples
#' answer <- c(
#'   "```yaml",
#'   "tflspec_ai: {task: toc, version: 1}",
#'   "toc:",
#'   "- {output_id: T-14-1-1, type: table, title: Demographics}",
#'   "- {output_id: T-14-1-1, type: tbl, title: Disposition}",
#'   "- {output_id: L-16-2-1, type: list, title: Deaths}",
#'   "assumptions: []",
#'   "```")
#' tfl_ai_check(tfl_ai_parse(answer, "toc"), tfl_ai_context("toc"))
#' @export
tfl_ai_check <- function(answer, context = NULL) {
  if (!inherits(answer, "tfl_ai_answer")) {
    tflspec::.ard_stop("tfl_ai_check(): `answer` is a tfl_ai_answer (tfl_ai_parse()).")
  }
  if (!is.null(context)) {
    if (!inherits(context, "tfl_ai_context")) {
      tflspec::.ard_stop("tfl_ai_check(): `context` is a tfl_ai_context().")
    }
    if (!identical(context$task, answer$task)) {
      tflspec::.ard_stop(sprintf(
        "tfl_ai_check(): the context is for the %s task; the answer is %s.",
        context$task, answer$task
      ))
    }
  }
  p <- answer$problems
  # the drafts' R (the files read as the drafts, `draft_files`: 6-4-1-5):
  # a function they may not call is an error (6-4-1-4), and nothing else
  # reads the drafts until it is fixed -- but a card or method named that
  # is no function at all (a misspelt card), which the checks below say
  # better: its row joins theirs
  ra <- .ai_problems()
  if (length(answer$draft_files)) {
    rows <- .ai_r_allow_rows(answer$draft_files, context$study_dir)
    ra <- .ai_r_allow_problems(rows)
    if (any(!.ai_r_allow_unknown(rows))) {
      p <- rbind(p, ra)
      rownames(p) <- NULL
      return(p[!duplicated(p), , drop = FALSE])
    }
  }
  more <- switch(answer$task,
    toc = if (!is.null(answer$sheets)) .ai_check_toc(answer, context),
    figure = if (!is.null(answer$report)) {
      .ai_check_figure(answer, context)
    },
    table = if (!is.null(answer$header)) {
      .with_study_catalogs(context$study_dir, .ai_check_table(answer, context))
    }
  )
  p <- rbind(p, more %||% .ai_problems(), ra)
  p <- p[!duplicated(p), , drop = FALSE]
  rownames(p) <- NULL
  p
}

# ---- toc --------------------------------------------------------------------

.ai_check_toc <- function(answer, context) {
  p <- .ai_problems()
  d <- answer$sheets$toc
  if (!nrow(d)) return(.ai_problem(p, "toc", "has no rows"))
  filled <- names(d)[vapply(d, function(v) any(!is.na(v)), NA)]
  allowed <- context$toc_fields
  for (f in setdiff(filled, allowed %||% tflspec::.toc_fields)) {
    rows <- which(!is.na(d[[f]]))
    p <- .ai_problem(p, sprintf("toc row %d field %s", rows, f), sprintf(
      "is not a column of this TOC; its columns are %s",
      paste(allowed, collapse = ", ")
    ))
  }
  if (!"output_id" %in% filled) {
    return(.ai_problem(p, "toc", "no row has an output_id"))
  }
  keep <- filled[filled %in% tflspec::.toc_fields]
  csv <- tempfile(fileext = ".csv")
  on.exit(unlink(csv), add = TRUE)
  tflspec::.csv_write(d[keep], csv, na = "")
  map <- stats::setNames(as.list(keep), keep)
  # a blank row is not a row of the file: the file's rows by the answer's
  rows <- which(rowSums(!is.na(d[keep])) > 0L)
  sp <- tryCatch(tflspec::tfl_read_toc(csv, map = map), error = function(e) e)
  if (inherits(sp, "error")) {
    return(rbind(p, .ai_toc_error(conditionMessage(sp), d, rows)))
  }
  # a row with no id that says one thing at most is a heading to the reader
  for (i in which(is.na(d$output_id) & rowSums(!is.na(d[keep])) > 0L)) {
    p <- .ai_problem(p, sprintf("toc row %d field output_id", i), paste(
      "has no output_id: read as a section heading and left out; give the",
      "report its number, or put the heading in `section`"
    ), "warning")
  }
  for (id in attr(sp, "guessed")) {
    i <- which(d$output_id == id)[1L]
    tp <- sp$report$type[sp$report$output_id == id]
    p <- .ai_problem(p, sprintf("toc row %d field type", i), sprintf(
      "%s is not table, figure or listing; read as %s",
      if (is.na(d$type[i])) "blank" else sQuote(d$type[i], FALSE), tp
    ), "warning")
  }
  p
}

# tfl_read_toc()'s error as problems on the answer's rows.
.ai_toc_error <- function(msg, d, rows) {
  msg <- sub("^tfl_read_toc\\(\\): ", "", msg)
  first <- trimws(strsplit(msg, "\n", fixed = TRUE)[[1L]][1L])
  if (grepl("have no output id", msg, fixed = TRUE)) {
    n <- as.integer(strsplit(sub("^row\\(s\\) ([0-9, ]+) .*$", "\\1", first),
                             ",\\s*")[[1L]])
    at <- rows[n - 1L]
    return(.ai_problems(
      sprintf("toc row %d field output_id", at),
      "has no output_id but other cells filled", "error"
    ))
  }
  if (grepl("given twice", msg, fixed = TRUE)) {
    ids <- d$output_id[duplicated(d$output_id) & !is.na(d$output_id)]
    at <- which(d$output_id %in% ids)
    return(.ai_problems(
      sprintf("toc row %d field output_id", at),
      paste(sQuote(d$output_id[at], FALSE), "is given twice"), "error"
    ))
  }
  .ai_problems("toc", first, "error")
}

# ---- figure -----------------------------------------------------------------

# A figure answer (a template report, .ai_read_figure()): the request's
# figure, the template's name and arguments (a figure of its own items names
# its kind's style, as a table does: no template of the catalog's, its items
# checked as they are -- .ai_answer_template()), and the report resolved in
# the study and its program written
.ai_check_figure <- function(answer, context) {
  p <- .ai_problems()
  want <- context$output_id
  if (!is.null(want) && !is.null(answer$output_id) && !identical(answer$output_id, want)) {
    p <- .ai_problem(p, "tflspec_ai", sprintf("the answer is for %s; the prompt asked for %s",
                                              answer$output_id, want))
  }
  tp <- answer$report$template
  if (is.null(tp)) return(p)
  nm <- .ai_scalar_text(tp$name)
  own <- !is.null(nm) && tflspec::.tpl_is_style_name(nm, context$study_dir)
  tpp <- if (own) .ai_problems() else
    .ai_check_template(tp, "", kinds = "figure", study_dir = context$study_dir)
  tpp$where <- trimws(tpp$where)
  # (the templates the request offers, when it names them)
  if (!own && !is.null(nm) && length(context$templates) && !nm %in% context$templates) {
    tpp <- .ai_problem(tpp, "template", sprintf("%s is not one of the templates offered (%s)",
                                                nm, paste(context$templates, collapse = ", ")), "warning")
  }
  p <- rbind(p, tpp)
  if (any(tpp$severity == "error") || is.null(context$study_dir)) return(p)
  st <- tryCatch(tflspec::tfl_read_study_spec(context$study_dir), error = function(e) e)
  if (inherits(st, "error")) return(p)
  o <- .ai_fig_output(answer$report, want %||% answer$output_id %||% "F-1", context)
  # (said above, not again by the resolve)
  ro <- NULL
  r <- tryCatch(withCallingHandlers({
    ro <- tflspec::tfl_resolve_output(o, st)
    suppressMessages(tflspec::tfl_content_code(ro, template = "items"))
    NULL
  }, tfl_plot_key_unused = function(w) invokeRestart("muffleWarning")),
  error = function(e) tflspec::.ai_one_line(conditionMessage(e)))
  if (!is.null(r)) return(.ai_problem(p, "template", paste("could not be written:", r)))
  # (the datasets its data rows read: the study's, or its program stops)
  have <- .ai_study_datasets(st)
  miss <- setdiff(.ai_fig_reads(ro), have)
  if (length(have) && length(miss)) {
    p <- .ai_problem(p, if (length(o$data)) "data" else "template", sprintf(
      "reads %s, which spec/data.yml does not list (its datasets: %s)",
      paste(miss, collapse = ", "), paste(have, collapse = ", ")))
  }
  p
}

# ---- the repair prompt ------------------------------------------------------

#' The prompt that sends an answer's problems back
#'
#' One user turn for the same chat: the problems of an answer as a table,
#' the schema of the parts they are in (only those: the chat already has
#' the first prompt), and the request to return the whole block again,
#' corrected.  Paste it as the next message of the chat; in API mode it is
#' the next user message of the conversation.
#'
#' @param answer A `tfl_ai_answer` ([tfl_ai_parse()]).
#' @param problems The problems to send: by default those of
#'   [tfl_ai_check()] with `context`.
#' @param context The [tfl_ai_context()] of the prompt, for the checks.
#' @return The prompt, one string of class `tfl_ai_text`.
#' @examples
#' answer <- c("```yaml",
#'             "tflspec_ai: {task: toc, version: 1}",
#'             "toc:",
#'             "- {output_id: T-14-1-1, title: Demographics, colour: red}",
#'             "```")
#' tfl_ai_repair_prompt(tfl_ai_parse(answer, "toc"))
#' @export
tfl_ai_repair_prompt <- function(answer, problems = NULL, context = NULL) {
  if (!inherits(answer, "tfl_ai_answer")) {
    tflspec::.ard_stop(paste(
      "tfl_ai_repair_prompt(): `answer` is a tfl_ai_answer",
      "(tfl_ai_parse())."
    ))
  }
  problems <- problems %||% tfl_ai_check(answer, context)
  ok <- is.data.frame(problems) &&
    all(c("where", "problem") %in% names(problems))
  if (!ok) {
    tflspec::.ard_stop(paste(
      "tfl_ai_repair_prompt(): `problems` is a data frame with `where` and",
      "`problem`."
    ))
  }
  if (!nrow(problems)) {
    tflspec::.ard_stop(paste(
      "tfl_ai_repair_prompt(): the answer has no problems to send back."
    ))
  }
  if (is.null(problems$severity)) problems$severity <- "error"
  problems <- problems[order(problems$severity != "error"), , drop = FALSE]
  task <- answer$task
  parts <- .ai_problem_parts(problems$where, task)
  schema <- if (length(parts)) {
    paste0("\nThe schema of ", paste(parts, collapse = ", "), ":\n\n",
           .ai_schema(task, parts, context$study_dir), "\n")
  } else {
    ""
  }
  syntax <- any(problems$where %in% c("block", "answer"))
  # (a function a draft may not call: the list it may, 6-4-1-6)
  r_allow <- any(.ai_r_allow_is(problems$where))
  fmt <- if (is.na(answer$format)) "yaml" else answer$format
  fill <- list(
    problems = paste(.ai_md_table(problems[c("severity", "where", "problem")]),
                     collapse = "\n"),
    schema = schema,
    format_rules = if (syntax) paste0("\n", .ai_format_rules(fmt)) else "",
    r_allow = if (r_allow) paste0(
      "\nA problem `<report> R <place>` names a function the draft's R may not call and where ",
      "the R is (`data$adae_sub$where`). Rewrite that R with the functions the list in ",
      "`ai/AGENTS.md` (*R functions a draft may use*) allows -- or with a template or a card -- ",
      "and nothing else.\n") else ""
  )
  .ai_text(sub("\n+$", "", .ai_fill(.ai_prompt_file("repair"), fill)))
}

# The schema parts the problems are in: `toc` for a toc; for a figure the
# parts named first in `where` (`template`, `data`, `content`).
.ai_problem_parts <- function(where, task) {
  if (task == "table") return(.ai_problem_parts_table(where))
  if (task == "toc") {
    return(if (any(grepl("^toc\\b", where))) "toc" else character())
  }
  parts <- .ai_schema_parts(task)
  hit <- sub("^([A-Za-z]+).*$", "\\1", where)
  parts[parts %in% hit]
}
