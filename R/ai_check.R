# ============================================================================
#  AI-assisted drafting: the checks and the repair prompt
# ----------------------------------------------------------------------------
#  No new validation language: an answer is checked by the readers and the
#  checks a user's own spec goes through (tfl_read_toc(),
#  tfl_check_fig_design()), in the study's context, so its problems are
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
#' * `figure`: [tfl_check_fig_design()] on the design (with `adam`, the
#'   data-aware checks too: the variables and PARAMCDs it names); an
#'   `output_id` other than the context's is an error; a template not
#'   known, or not among the context's `templates`, and a dataset not in
#'   the context's `datasets` are warnings.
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
#' @param adam `figure`: the study's data ([tfl_read_adam()]), for the
#'   checks that look into it; `NULL` for none.
#' @return A data frame of the problems: `where` (`toc row 2 field type`,
#'   `layers[3] point field size` ...), `problem`, `severity` (`error` or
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
tfl_ai_check <- function(answer, context = NULL, adam = NULL) {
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
    figure = if (!is.null(answer$design)) {
      .ai_check_figure(answer, context, adam)
    },
    table = if (!is.null(answer$header)) .ai_check_table(answer, context)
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

.ai_check_figure <- function(answer, context, adam) {
  p <- .ai_problems()
  design <- answer$design
  if (inherits(design, "tfl_ai_tpl_figure")) return(.ai_check_tpl_figure(answer, context))
  want <- context$output_id
  other <- !is.null(answer$output_id) && !identical(answer$output_id, want)
  if (!is.null(want) && other) {
    p <- .ai_problem(p, "tflspec_ai", sprintf(
      "the answer is for %s; the prompt asked for %s", answer$output_id, want
    ))
  }
  tp <- design$template
  if (!is.null(tp)) {
    ok <- context$templates %||% tflspec::tfl_fig_templates()$template
    if (!tp %in% ok) {
      p <- .ai_problem(p, "template", sprintf(
        "%s is not one of the templates offered", sQuote(tp, FALSE)
      ), "warning")
    }
  }
  if (!is.null(context$datasets)) {
    known <- unique(context$datasets$dataset)
    named <- .ai_fig_datasets(design)
    for (i in seq_len(nrow(named))) {
      if (!toupper(named$dataset[i]) %in% c(known, "DF")) {
        p <- .ai_problem(p, paste(named$part[i], "field dataset"), sprintf(
          "%s is not among the datasets given (%s)", named$dataset[i],
          paste(known, collapse = ", ")
        ), "warning")
      }
    }
  }
  chk <- tryCatch(tflspec::tfl_check_fig_design(design, adam = adam),
                  error = function(e) e)
  if (inherits(chk, "error")) {
    return(.ai_problem(p, "design", paste(
      "could not be checked:", conditionMessage(chk)
    )))
  }
  if (nrow(chk)) {
    p <- rbind(p, .ai_problems(
      ifelse(is.na(chk$field) | !nzchar(chk$field), chk$part,
             paste(chk$part, "field", chk$field)),
      chk$problem, "error"
    ))
  }
  rbind(p, .ai_fig_required(design$data, design[c("layers", "plot", "plots")], context))
}

# What defines a figure, as a table's (10/24): its analysis set and, for a
# dataset of parameters (PARAMCD), the shell's parameter (a param step, a
# condition on PARAMCD) -- or the figure is by the parameter (PARAM in a
# layer or the plot: a facet, a colour).  The analysis set is the report's
# (its data's `population:`, the context's `population`: A2): its program
# joins the records the figure reads to its subjects, so a figure that
# reads a dataset with no set is no report -- a warning, the set to be
# asked, not guessed -- and a step that keeps the set's rows by the
# records' own columns (a variable of its condition: `flag: SAFFL`) is an
# error, the step to be removed (.step_keeps_population(), tfl_check_spec()'s
# rule and message too).
.ai_fig_required <- function(steps, rest = list(), context = NULL) {
  p <- .ai_problems()
  steps <- Filter(is.list, steps %||% list())
  if (!length(steps)) return(p)
  txt <- function(x) paste(unlist(lapply(x, function(v) as.character(unlist(v)))), collapse = " ")
  kind <- vapply(steps, function(s) as.character(s$step %||% ""), "")
  reads <- toupper(unlist(lapply(steps[kind %in% c("read", "join")], function(s) s$dataset)))
  conds <- txt(lapply(steps[!kind %in% c("read", "survfit", "summary", "summary_by")], function(s)
    s[intersect(names(s), c("expr", "where", "variable", "code"))]))
  # the analysis set: the report's (the context's), read by nothing else
  # (an id, a label or a condition: a set the report names)
  pop <- context$population
  recs <- any(vapply(steps[kind == "read"], function(s) !is.null(s[["dataset"]]) && is.null(s[["data"]]), NA))
  if (!is.null(context) && recs && !length(pop)) {
    p <- .ai_problem(p, "data", paste(
      "reads subjects' records and the report has no analysis set: it is the report's",
      "(its data's `population:`, its TOC row's), whose subjects the program joins the records",
      "to; if the shell names one the TOC does not, ask it in a question -- do not guess"),
      "warning")
  }
  # a step that keeps the set's rows by a variable of its condition: an
  # error, the one rule of tfl_check_spec() (.step_keeps_population()) on
  # the report's set (the context's: the only set the AI's check knows)
  if (is.list(pop) && !is.null(pop$where)) {
    rp <- as.character(unlist(pop$id %||% pop$label %||% "the report's"))[1L]
    look <- list(list(id = rp, where = pop$where))
    for (k in seq_along(steps)) {
      keep <- tflspec::.step_keeps_population(steps[[k]], look)
      if (is.null(keep)) next
      p <- .ai_problem(p, sprintf("data[%d] %s", k, kind[k]), tflspec::.step_keeps_population_text(k, keep, rp))
    }
  }
  # a dataset of parameters: kept to the shell's, or the figure by it
  bds <- if (!is.null(context$datasets)) {
    unique(context$datasets$dataset[context$datasets$variable %in% "PARAMCD"])
  } else c("ADTTE", "ADLB", "ADVS", "ADEG", "ADRS", "ADPC", "ADPP", "ADTR", "ADQS", "ADEX")
  par_rx <- "\\bPARAM(CD|N)?\\b"
  on_par <- "param" %in% kind || grepl(par_rx, conds, perl = TRUE) ||
    grepl(par_rx, txt(rest), perl = TRUE)
  hit <- intersect(reads, bds)
  if (length(hit) && !on_par) {
    p <- .ai_problem(p, "data", sprintf(paste(
      "reads %s, a dataset of parameters (PARAMCD), but keeps no parameter: add the shell's",
      "(`{step: param, value: <PARAMCD>}`), or draw by PARAM for a figure of them all;",
      "if the shell does not say which, ask it in a question -- do not guess"),
      paste(hit, collapse = ", ")))
  }
  p
}

# The datasets a design reads: part, dataset.
.ai_fig_datasets <- function(design) {
  rows <- list()
  for (s in "data") {
    for (i in seq_along(design[[s]])) {
      pc <- design[[s]][[i]]
      if (!is.null(pc$dataset) && length(pc$dataset) == 1L) {
        rows[[length(rows) + 1L]] <- data.frame(
          part = sprintf("%s[%d] %s", s, i, pc$step %||% ""),
          dataset = as.character(pc$dataset), stringsAsFactors = FALSE
        )
      }
    }
  }
  # (the report's data rows, each from its dataset)
  dr <- attr(design, "data_rows", exact = TRUE)
  for (i in seq_along(dr)) {
    if (length(dr[[i]]$from) == 1L) {
      rows[[length(rows) + 1L]] <- data.frame(
        part = sprintf("data[%d] %s", i, dr[[i]]$id %||% ""),
        dataset = as.character(dr[[i]]$from), stringsAsFactors = FALSE
      )
    }
  }
  if (length(rows)) do.call(rbind, rows) else
    data.frame(part = character(), dataset = character())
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
           .ai_schema(task, parts), "\n")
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
# pieces named (`layers[2] point field size` -> point), or the whole section
# when the piece is not known (`unknown layer`); `plot.add[1]` -> plot.
.ai_problem_parts <- function(where, task) {
  if (task == "table") return(.ai_problem_parts_table(where))
  if (task == "toc") {
    return(if (any(grepl("^toc\\b", where))) "toc" else character())
  }
  re <- "^(template|data|plot|layers)(\\[[0-9]+\\] ([A-Za-z0-9_.]+))?.*$"
  hit <- grepl(re, where)
  sec <- sub(re, "\\1", where[hit])
  pc <- sub(re, "\\3", where[hit])
  known <- unique(tflspec::tfl_fig_parts()$piece)
  whole <- unique(sec[!nzchar(pc) | !pc %in% known])
  out <- c(whole, unique(pc[nzchar(pc) & pc %in% known & !sec %in% whole]))
  parts <- .ai_schema_parts(task)
  c(parts[parts %in% out], setdiff(out, parts))
}
