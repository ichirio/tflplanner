# The checks a set of definition files passes before it is taken in
# (#274): on open when the files changed outside tflplanner, and on import
# before anything is changed.  Besides what the readers check (sheets,
# columns, values, ids), every cell that holds R is parsed, tflspec's own
# checks run (the ARD definition, each figure design), and the programs of
# the reports the change touches are written -- in memory -- and parsed.
# Errors stop the files being taken in; warnings are shown, and do not.

# The cells that hold R: the part they are in, the sheet, the column, and
# how the cell is R -- an expression, `NAME = expression` pieces between
# `|`, a function's arguments, or a program
.code_cells <- data.frame(
  part = c(rep("ard", 10), "sheet", "sheet", "lf", "outputs", "outputs"),
  sheet = c("datasets", "populations", "populations", "analysis_data",
            "analysis_data", "analysis_data", "analyses", "analyses",
            "analyses", "analyses", "cells", "cell_styles", "listings",
            "outputs", "outputs"),
  column = c("derive", "where", "derive", "where", "derive", "code",
             "where", "args", "post", "code", "when", "where", "where",
             "data_code", "process_code"),
  kind = c("pieces", "expr", "pieces", "expr", "pieces", "program", "expr",
           "args", "pieces", "program", "expr", "expr", "expr", "program",
           "program"),
  stringsAsFactors = FALSE)

# A data row's `where` of more than one condition: tflspec's sheet has them as
# a YAML list in the cell.  The conditions; NULL for a cell that is no list
.cell_list <- function(txt) {
  if (!grepl("^\\s*\\[.*\\]\\s*$", txt)) return(NULL)
  v <- tryCatch(yaml::yaml.load(txt), error = function(e) NULL)
  if (is.list(v) || is.character(v)) as.character(unlist(v))
}
# ... and the cell as one condition: a list's joined by `&`, as R reads each
# (its comments left out, an "or" or an `if` in brackets); NA when it has
# none.  A cell that is no list, or has an item that is not R: as it is
.where_text <- function(txt) {
  x <- if (length(txt) == 1L && !is.na(txt)) .cell_list(txt)
  if (is.null(x)) return(txt)
  e <- tryCatch(lapply(x[!is.na(x)], function(v) as.list(parse(text = v, keep.source = FALSE))),
                error = function(err) NULL)
  if (is.null(e)) return(txt)
  e <- unlist(e, recursive = FALSE)
  if (!length(e)) return(NA_character_)
  paste(vapply(e, function(v) {
    d <- deparse1(v)
    open <- length(e) > 1L && is.call(v) &&
      as.character(v[[1L]])[1L] %in% c("|", "||", "if", "function", "~", "?")
    if (open) paste0("(", d, ")") else d
  }, ""), collapse = " & ")
}

# Does R read it?  NULL, or the parser's message
.parse_problem <- function(txt, kind = "expr") {
  if (is.na(txt) || !nzchar(trimws(txt))) return(NULL)
  try_parse <- function(x) tryCatch({
    parse(text = x, keep.source = FALSE)
    NULL
  }, error = function(e) sub("^<text>:", "", conditionMessage(e)))
  if (identical(kind, "args")) return(try_parse(paste0("f(", txt, "\n)")))
  # (a data row's conditions, a YAML list in the cell: each is R of its own)
  if (identical(kind, "expr")) {
    for (x in .cell_list(txt) %||% txt) if (!is.null(msg <- try_parse(x))) return(msg)
    return(NULL)
  }
  if (!identical(kind, "pieces")) return(try_parse(txt))
  # pieces between `|`: a `|` inside an expression (a logical or) is part
  # of it, so pieces are joined until what is joined reads
  bits <- strsplit(txt, "|", fixed = TRUE)[[1L]]
  acc <- character()
  last <- NULL
  for (b in bits) {
    acc <- c(acc, b)
    last <- try_parse(paste(acc, collapse = "|"))
    if (is.null(last)) acc <- character()
  }
  if (length(acc)) last else NULL
}

# ... as list(line, message): `line` NULL when the code ends before it is whole;
# NULL: it reads
.parse_at <- function(text) {
  msg <- .parse_problem(text, "program")
  if (is.null(msg)) return(NULL)
  # ("2:6: words", or "words (<text>:2:6)")
  at <- "^([0-9]+):[0-9]+: *| *[(]<[a-z]+>:([0-9]+):[0-9]+[)]"
  msg <- sub("\n.*", "", msg)
  line <- as.integer(paste(regmatches(msg, regexec(at, msg))[[1L]][-1L], collapse = ""))
  # (code that ends too early: R names a line after the last one, or the string not closed)
  open <- line > lengths(strsplit(text, "\n", fixed = TRUE)) || grepl("INCOMPLETE_STRING", msg, fixed = TRUE)
  list(line = if (!open) line, message = sub(at, "", msg))
}

# Which file of the YAML spec a sheet's cells are in: a report's own file
# (spec/outputs/<id>.yml), the data catalog's (spec/data.yml) or the study
# defaults' (spec/defaults.yml)
.sheet_file <- function(part, sheet, ard_file = NULL, output_id = NA_character_) {
  sp <- study_layout()[["spec"]]
  if (identical(part, "ard") && sheet %in% c("datasets", "populations", "study")) {
    return(tflspec::.study_path("data"))
  }
  if (length(output_id) == 1L && !is.na(output_id) && nzchar(output_id)) {
    return(file.path(tflspec::.study_path("outputs"), paste0(output_id, ".yml")))
  }
  # (the ARD definition as a whole: the catalog's file)
  if (identical(part, "ard")) return(tflspec::.study_path("data"))
  tflspec::.study_path("defaults")
}

.problem_rows <- function(file, sheet, row, column, message,
                          severity = "error") {
  n <- length(message)
  data.frame(file = rep_len(as.character(file), n),
             sheet = rep_len(as.character(sheet), n),
             row = rep_len(as.character(row), n),
             column = rep_len(as.character(column), n),
             severity = rep_len(severity, n),
             message = as.character(message), stringsAsFactors = FALSE)
}

# Every R cell of a study's definition, parsed; the rows of `outputs` only
# (NULL: every row)
.check_code_cells <- function(p, outputs = NULL, ard_file = .ard_json) {
  out <- .problem_rows(character(), character(), character(), character(),
                       character())
  if (!is.null(outputs)) p <- .planner_of_reports(p, outputs)
  for (i in seq_len(nrow(.code_cells))) {
    cc <- .code_cells[i, ]
    d <- switch(cc$part,
                ard = p$ard[[cc$sheet]],
                sheet = p$sheets[[cc$sheet]],
                lf = (p$lf %||% .empty_lf())[[cc$sheet]],
                outputs = p$outputs)
    if (is.null(d) || !nrow(d) || !cc$column %in% names(d)) next
    for (r in seq_len(nrow(d))) {
      msg <- .parse_problem(d[[cc$column]][r], cc$kind)
      if (is.null(msg)) next
      sheet <- if (cc$part == "outputs") .planner_sheet else cc$sheet
      out <- rbind(out, .problem_rows(
        .sheet_file(cc$part, cc$sheet, ard_file,
                    if ("output_id" %in% names(d)) d$output_id[r] else NA_character_), sheet,
        # the row as a spreadsheet shows it (the header is row 1); the
        # JSON's row, its place in the sheet
        if (cc$part == "ard" && ard_file == .ard_json) r else r + 1L, cc$column,
        paste("R cannot read it:", trimws(msg))))
    }
  }
  out
}

# A figure design's R pieces (data_code, layer_code, a derive or filter
# expression, an `!r` value), parsed
.check_fig <- function(id, d, p = NULL) {
  f <- file.path(study_layout()[["spec"]], "outputs", paste0(id, ".yml"))
  out <- .problem_rows(character(), character(), character(), character(),
                       character())
  walk <- function(x, path) {
    if (is.list(x)) {
      nm <- names(x) %||% rep("", length(x))
      for (k in seq_along(x)) {
        key <- if (nzchar(nm[k])) nm[k] else paste0("[", k, "]")
        walk(x[[k]], if (nzchar(path)) paste0(path, if (nzchar(nm[k])) "." else "", key) else key)
      }
    } else if (is.character(x) && length(x) == 1L) {
      leaf <- sub("^.*[.]", "", path)
      code <- inherits(x, "tfl_r") ||
        leaf %in% c("code", "layer_code", "data_code", "expr", "where",
                    "condition", "derive")
      if (code) {
        msg <- .parse_problem(x, if (leaf == "derive") "pieces" else "program")
        if (!is.null(msg)) out <<- rbind(out, .problem_rows(
          f, "", "", path, paste("R cannot read it:", trimws(msg))))
      }
    }
  }
  walk(unclass(d), "")
  # a figure drawn by a content function's card (`- km_curves: {...}`): the
  # design has no layers to check; the card's arguments must be the model's
  # and the function's, and the card the content alone.  tflspec says (the
  # report's `figure` part): its message, as the program's stop.
  if (!is.null(.fig_card_name(d)) && !is.null(p)) {
    r <- tryCatch({
      # the report as the study has it (its data steps too)
      y <- .code_output(p, id)
      o <- .code_content(y)
      suppressMessages(suppressWarnings(
        tflspec::tfl_content_code(o, study = .content_study(o, y$study))))
    }, error = function(e) e)
    if (inherits(r, "error")) {
      out <- rbind(out, .problem_rows(f, "", "", "figure", conditionMessage(r)))
    }
  }
  out
}

# A figure report's objects its program's data part makes before its
# design's lines: its data rows' and its analysis items' ids
.fig_made_objects <- function(o) {
  ids <- c(vapply(o$data %||% list(), function(r) if (is.list(r)) as.character(r$id %||% NA) else NA_character_, ""),
           vapply(o$ard$analyses %||% list(), function(a) as.character(a$id %||% NA), ""))
  ids <- unique(ids[!is.na(ids)])
  if (length(ids)) ids
}

# The figures' ARDs (#293): the source each names, and the design's ARD
# pieces against the rows that source has (a study read from its files)
.check_fig_ards <- function(s, ids) {
  p <- s$planner
  out <- .problem_rows(character(), character(), character(), character(), character())
  for (id in ids) {
    if (!identical(report_info(p, id)$type, "figure")) next
    pr <- tryCatch(.fig_ard_problems(s, id), error = function(e) NULL)
    if (is.null(pr) || !nrow(pr)) next
    # the source: the report sheet's; a piece: the design's file
    out <- rbind(out, .problem_rows(
      ifelse(pr$part == "ard", .sheet_file("report", "", output_id = id),
             file.path(study_layout()[["spec"]], "outputs", paste0(id, ".yml"))),
      ifelse(pr$part == "ard", "report", ""), "",
      ifelse(pr$part == "ard", "ard_source", paste(pr$part, pr$field)),
      paste0(id, ": ", pr$problem), pr$severity))
  }
  out
}

# The programs of the reports `outputs` written (in memory) and parsed: the
# report program, and the ARD program when the report makes an ARD.  `whole`:
# the ARD definition of every report is read, of `outputs` alone else (only
# they changed: another's fault is not theirs, the Check screen says it)
.check_programs <- function(p, outputs, ard_file = .ard_json, whole = TRUE) {
  out <- .problem_rows(character(), character(), character(), character(),
                       character())
  spec <- NULL
  a <- (if (whole) p else .planner_of_reports(p, outputs))$ard
  if (!is.null(a) && nrow(a$analyses)) {
    spec <- tryCatch(.ard_spec(a), error = function(e) {
      out <<- rbind(out, .problem_rows(.sheet_file("ard", "", ard_file), "", "", "",
        paste0("The ARD definition does not hold, so saving writes no ARD ",
               "program: ", conditionMessage(e))))
      NULL
    })
  }
  # (a figure whose items are only values and models has no ARD program)
  ard_ids <- if (is.null(spec)) character() else .ard_report_ids(p)
  for (id in intersect(outputs, output_ids(p))) {
    # (kept: a save of the study as read writes this one)
    code <- tryCatch(.program_code_last(p, id), error = function(e) e)
    if (inherits(code, "error")) {
      # (the report named in the message: the row and column are a cell's)
      out <- rbind(out, .problem_rows(.sheet_file("outputs", "", output_id = id), "", "", "",
        paste0(id, ": the report's program cannot be written: ", conditionMessage(code))))
    } else {
      msg <- .parse_problem(paste(code, collapse = "\n"), "program")
      if (!is.null(msg)) out <- rbind(out, .problem_rows(
        .sheet_file("outputs", "", output_id = id), "", "", "",
        paste0(id, ": the report's program does not read as R: ", trimws(msg))))
    }
    if (!is.null(spec) && id %in% ard_ids) {
      code <- tryCatch(ard_program_code(.with_figures(spec, p), id, codelists = .study_codelists(p, id)),
                       error = function(e) e)
      if (inherits(code, "error")) {
        out <- rbind(out, .problem_rows(.sheet_file("ard", "", ard_file, id), "analyses", "", "",
          paste0(id, ": the ARD program cannot be written: ", conditionMessage(code))))
      } else {
        msg <- .parse_problem(paste(code, collapse = "\n"), "program")
        if (!is.null(msg)) out <- rbind(out, .problem_rows(
          .sheet_file("ard", "", ard_file, id), "analyses", "", "",
          paste0(id, ": the ARD program does not read as R: ", trimws(msg))))
      }
    }
  }
  out
}

# All of it, for a study read from its files: R cells, figure designs, the
# programs of `outputs` (NULL: every report; `whole`: .check_programs()')
.check_spec <- function(s, outputs = NULL, whole = TRUE) {
  p <- s$planner
  af <- attr(s, "ard_file") %||% .ard_json
  ids <- outputs %||% output_ids(p)
  figs <- intersect(names(p$fig_designs %||% list()), ids)
  out <- rbind(.check_code_cells(p, outputs, af),
               do.call(rbind, c(list(.problem_rows(character(), character(),
                                                   character(), character(),
                                                   character())),
                                lapply(figs, function(f) .check_fig(f, .fig_list(p, f), p)))),
               .check_programs(p, ids, af, whole),
               .check_fig_ards(s, ids))
  rownames(out) <- NULL
  unique(out)
}
