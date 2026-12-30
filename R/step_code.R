# A report's steps of its own code (the user-program design, 2026-10-12;
# C:/Yrepo/_archive/user-program-per-step-design-2026-10-12.md).  A report
# is a table, a listing or a figure; its data step and its content step are
# each the definition (the GUI) or the user's own R -- the report sheet's
# data_code and content_code (tflspec): a step whose code is not blank is
# that code.  The code follows rules the program relies on
# (tflspec::tfl_check_code()): the datasets it reads are the report's own
# (its row of the report list, `datasets`; the program reads them first, by
# their names in lower case), its ARD is `ard` when the report reads one,
# and the data step leaves `data` (a figure: `df`), the content step
# `content`.

#' A report's own code for a step
#'
#' A report's data step and its content step are each the definition (the
#' GUI) or the report's own R: `step_code()` is that code (`NA`: the
#' definition makes the step), kept in the report sheet's `data_code` /
#' `content_code` (see [tflspec::tfl_check_code()] for the rules the code
#' follows).  `report_datasets()` are the datasets the report registers --
#' the ones a step of its own code reads (the program reads them first, by
#' their names in lower case).
#'
#' @param x A `tflplanner`.
#' @param output_id A report.
#' @param step `"data"` or `"content"`.
#' @param code The code, or `NA` / `""` (the definition makes the step).
#' @param datasets Dataset names (`"ADSL"`, `"ADVS"`).
#' @return `step_code()`: the code or `NA`; `report_datasets()`: the
#'   names; the setters: `x`.
#' @examples
#' p <- add_output(new_planner(series = "tflspec_v1"), "F-1", type = "figure")
#' p <- set_report_datasets(p, "F-1", c("ADSL", "ADVS"))
#' p <- set_step_code(p, "F-1", "content",
#'                    "content <- ggplot2::ggplot(advs) + ggplot2::geom_point()")
#' step_code(p, "F-1", "content")
#' report_datasets(p, "F-1")
#' @export
step_code <- function(x, output_id, step = c("data", "content")) {
  step <- match.arg(step)
  r <- x$sheets$report
  cn <- paste0(step, "_code")
  v <- if (!is.null(r) && cn %in% names(r)) {
    r[[cn]][match(output_id, r$output_id)]
  } else NA_character_
  v <- v %||% NA_character_
  if (is.na(v) || !nzchar(trimws(v))) NA_character_ else v
}

#' @rdname step_code
#' @export
set_step_code <- function(x, output_id, step = c("data", "content"), code) {
  step <- match.arg(step)
  code <- as.character(code %||% NA_character_)[1L]
  if (!is.na(code)) {
    code <- sub("\n+$", "", gsub("\r\n?", "\n", code))
    if (!nzchar(trimws(code))) code <- NA_character_
  }
  # (a report with its SPEC: the code is its object's, the rows made from it)
  y <- .report_object_put(x, output_id, function(o) .object_step_code(o, step, code))
  if (!is.null(y)) return(y)
  r <- x$sheets$report
  cn <- paste0(step, "_code")
  if (!cn %in% names(r)) r[[cn]] <- rep(NA_character_, nrow(r))
  i <- which(!is.na(r$output_id) & r$output_id == output_id)
  if (!length(i)) {
    if (is.na(code)) return(x)
    r[nrow(r) + 1L, ] <- NA_character_
    i <- nrow(r)
    r$output_id[i] <- output_id
  }
  r[[cn]][i] <- code
  x$sheets$report <- r
  x
}

#' @rdname step_code
#' @export
report_datasets <- function(x, output_id) {
  .split_bar(x$outputs$datasets[match(output_id, x$outputs$output_id)] %||% NA)
}

#' @rdname step_code
#' @export
set_report_datasets <- function(x, output_id, datasets) {
  i <- match(output_id, x$outputs$output_id)
  if (is.na(i)) stop("No report ", output_id, ".", call. = FALSE)
  ds <- unique(toupper(trimws(as.character(datasets))))
  ds <- ds[!is.na(ds) & nzchar(ds)]
  # (a report with its SPEC: its line of the TOC's file)
  if (!is.null(x$spec)) return(.set_toc_key(x, "datasets", stats::setNames(list(if (length(ds)) as.list(ds)), output_id)))
  x$outputs$datasets[i] <- if (length(ds)) paste(ds, collapse = " | ") else NA_character_
  x
}

# Is the step the report's own code?
.is_code_step <- function(x, output_id, step) !is.na(step_code(x, output_id, step))

# Does a report's own code of `step` have its ARD (`ard`) in reach?  A
# figure's as its ARD source says.  A table's content code: when the data
# before it makes `ard` (the report's ARD read by the program, or the data
# step's own code leaving it).  A table's data step of its own code
# makes its data itself (its ARD, when it has one, is what its definition's
# data step reads); a listing has none.
.code_reads_ard <- function(x, output_id, type = report_info(x, output_id)$type,
                            step = "data") {
  if (identical(type, "figure")) return(!identical(.fig_ard_source(x, output_id)$kind, "none"))
  identical(type, "table") && identical(step, "content") && .data_part_makes_ard(x, output_id)
}

# Does what runs before a table's content code assign `ard`?  A data step of
# its own code is given no ARD, so only its code can; else the data part of
# the program as written.  TRUE when it cannot be told (the program is not
# made, or the code does not read as R: U01 says so)
.data_part_makes_ard <- function(x, output_id) {
  tryCatch({
    code <- step_code(x, output_id, "data")
    if (is.na(code)) code <- .with_study_code(.report_program(x, output_id, part = "data"))
    "ard" %in% .tflspec_fn(".code_assigned")(parse(text = code, keep.source = FALSE))
  }, error = function(e) TRUE)
}

# A step's code checked against the rules (tflspec::tfl_check_code()): the
# review's rows (U01-U05)
.check_step_code <- function(x, output_id, step) {
  code <- step_code(x, output_id, step)
  if (is.na(code)) return(NULL)
  tflspec::tfl_check_code(code, step, report_info(x, output_id)$type,
                          datasets = report_datasets(x, output_id),
                          catalog = x$ard$datasets$dataset,
                          # (worked out only for code that says `ard`)
                          ard = grepl("\\bard\\b", code) &&
                            .code_reads_ard(x, output_id, step = step),
                          output_id = output_id)
}

# The review's rows of every report's own code (U01-U05)
.rules_step_code <- function(x) {
  ids <- x$outputs$output_id
  rows <- list()
  for (id in ids) for (step in c("data", "content")) {
    r <- tryCatch(.check_step_code(x, id, step), error = function(e) NULL)
    if (NROW(r)) rows[[length(rows) + 1L]] <- r
  }
  .review_bind(rows)
}

# ---- the screen of a step of the report's own code ------------------------

# The rules a step of the report's own code follows (the help the switch
# opens; the ja guide says the same).  What the review checks of them:
# tflspec::tfl_check_code() (U01-U05).
.code_rules <- c(
  "Register the datasets it reads (above the data step's code). The program reads them first, by their names in lower case (adsl, advs); the code does not read files itself (readRDS(), read_xpt() ...).",
  "Its ARD through the report: a table's ARD definition or the ARD taken in, a figure's ARD source (step %s). This report's ARD rows are `ard`; the code does not read ard.rds itself.",
  "Each step leaves what the next one reads: the data step `data` (a figure: `df`; a table may leave `ard`, normalized for it), the content step `content` -- a table plan, a data frame, rtftable pages, a ggplot or rtfplot, or a list of them.",
  "Code inside the definition stays there: a table's or a listing's rework, a figure's code step or code layer. R program makes the whole step your code.",
  "No library(): the study's setup attaches its packages (the figures': ggplot2, patchwork, dplyr and those of its designs); call others as pkg::fn().",
  "No side effects: it writes no files and does not change the session (setwd(), options()); the program writes the report.",
  "One report: it does not read another report's outputs. Another report's ARD comes through the ARD source.")

# The rules, as the help dialog shows them
.code_rules_ui <- function(t = identity) {
  # (`name`: code)
  coded <- function(x) shiny::HTML(gsub("`([^`]+)`", "<code>\\1</code>", htmltools::htmlEscape(x)))
  shiny::tagList(
    shiny::tags$ol(class = "small", lapply(.code_rules, function(r) shiny::tags$li(coded(
      # (the rule that names the ARD step does so by its number)
      if (grepl("%s", r, fixed = TRUE)) sprintf(t(r), .step_no("ard")) else t(r))))),
    shiny::p(class = "small text-muted",
             coded(t("The code is checked as you write it (under the code) and in Check: a dataset it reads that is not registered, nothing left for the next step, files read or packages attached, `ard` where the report reads none (rules U01-U05)."))))
}

# A step's code: its editor and its check (left), the program and its run
# (right).  `prefix` dc (the data step) or cc (the content step).
code_step_ui <- function(prefix, t = identity, lang = "en") {
  step <- if (identical(prefix, "dc")) "data" else "content"
  bslib::layout_columns(
    col_widths = bslib::breakpoints(sm = 12, lg = c(6, 6)),
    bslib::card(
      bslib::card_header(with_tip(
        if (identical(step, "data")) t("Your code: the data") else t("Your code: the content"),
        if (identical(step, "data")) t("It leaves `data` (a figure: `df`). The rules: at the top of this step.")
        else t("It leaves `content`. The rules: at the top of this step."))),
      # its height to the window (.rp-code-step, the app's style)
      shiny::div(class = "rp-code rp-code-step",
                 shiny::textAreaInput(paste0(prefix, "_code"), NULL, rows = 12,
                                      width = "100%", resize = "vertical",
                                      placeholder = if (identical(step, "data"))
                                        "df <- advs |> dplyr::filter(PARAMCD == \"SYSBP\")" else
                                          "content <- ggplot2::ggplot(df) + ggplot2::geom_line()")),
      shiny::uiOutput(paste0(prefix, "_check"))),
    result_tabs_ui(
      paste0(prefix, "_right"), lang = lang, selected = "result",
      spec = shiny::p(class = "small text-muted",
                      t("This step is its code, on the left: the definition does not make it.")),
      code = code_view(paste0("program_", prefix), lang),
      result = shiny::tagList(
        shiny::div(class = "d-flex gap-2 align-items-center mb-1",
                   .btn(paste0(prefix, "_run"), t("Run the code"), class = "btn-sm btn-outline-primary"),
                   help_tip(t("Runs the report's program up to its report in a fresh R process from the study folder, as its official run will, and shows what it left: the first table page, the first figure."))),
        shiny::div(style = "overflow-x: auto;", shiny::uiOutput(paste0(prefix, "_result"))))))
}

# ---- the program's lines around a step of the report's own code ----------

# The datasets the report registers, read; a figure's subjects (its
# analysis set's, with its analysis data: the code reads them by name,
# `adsl_sub`); and its ARD as `ard` when it reads one
.code_inputs <- function(x, output_id) {
  ds <- report_datasets(x, output_id)
  sj <- if (identical(report_info(x, output_id)$type, "figure")) {
    .code_subjects_lines(x, output_id, .adata_rows(x, output_id)$data_id)
  }
  ard <- if (.code_reads_ard(x, output_id)) .code_ard_lines(x, output_id)
  c(if (length(ds)) c(
      paste0("# the report's data: ", paste(ds, collapse = ", "), " (data catalog)"),
      unlist(lapply(ds, function(d) .read_dataset_lines(x, d))), ""),
    sj,
    ard)
}

# A figure's subjects: the subjects of the report's analysis set (the
# object <dataset>_sub) and its analysis data `adata`, made before its own
# code as its program makes them -- tflspec's lines (its report program's
# .rp_fig_subjects(), .rp_fig_subjects_lines(): the ARD programs' data
# part), not a rule of the app's.  NULL when the report has no set (or a
# tflspec without them).
.code_subjects_lines <- function(x, output_id, adata = character()) {
  pop <- report_population(x, output_id)
  if (is.na(pop) || is.null(x$ard)) return(NULL)
  ns <- asNamespace("tflspec")
  make <- get0(".rp_fig_subjects", envir = ns, mode = "function", inherits = FALSE)
  lines <- get0(".rp_fig_subjects_lines", envir = ns, mode = "function", inherits = FALSE)
  if (is.null(make) || is.null(lines)) return(NULL)
  adata <- as.character(adata %||% character())
  # (the report as tflspec's program reads its set: its data's population)
  ctx <- list(report = list(id = output_id, output = list(data = list(population = pop))),
              shared = list(ard = structure(x$ard, class = "tfl_ard_spec")))
  lines(make(ctx, data = adata), adata)
}

# this report's ARD rows as `ard`: a figure's as a designed figure's
# (its own, a table's, or taken in -- with the definition it was made
# from, which the report records); else taken in, or the study ARD's
.code_ard_lines <- function(x, output_id) {
  if (identical(report_info(x, output_id)$type, "figure")) {
    a <- .fig_ard_lines(x, output_id)
    return(if (length(a)) a)
  }
  imp <- .ard_import_of(x, output_id)
  src <- .fig_ard_source(x, output_id)
  of <- if (identical(src$kind, "table")) src$id else output_id
  a <- if (!is.null(imp)) .imported_ard_code(imp, output_id) else
    .fill_template("table_data", x, of)
  if (is.na(a)) return(NULL)
  c(paste0("# this report's ARD (`ard`)",
           if (!identical(of, output_id)) paste0(": ", of, "'s")),
    .code_block(a), "")
}

# ---- a study of an earlier version ------------------------------------------

.old_state_words <- paste0("The study %s was made by an earlier version of tflplanner, in a form this version ",
                           "does not read. Make it again with this version. Its files are as they were.")

# The saved state of a study whose reports still have the report list's `data_code`, the
# type `user` or a figures row (before 0.0.2.9206) is not read: nothing of it is changed
.stop_old_state <- function(ps, study_id) {
  has <- function(x) any(!is.na(x) & nzchar(trimws(x)))
  txt <- function(x) as.character(unlist(lapply(x, function(v) v %||% NA_character_)))
  if (has(txt(ps$outputs$data_code)) || "user" %in% tolower(txt(ps$sheets$report$type)) ||
      has(txt(ps$lf$figures$output_id))) {
    .stop_said(.old_state_words, study_id)
  }
  invisible()
}
