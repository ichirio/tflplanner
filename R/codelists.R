# A report's code lists.  A code list is a report's (tflspec: every row of
# the codelists sheet names its report): the same treatment arm may print
# one way in one table and another way in the next.  Code lists flow
# company -> study -> report only (canon 11-29): a report refers to the
# study's list (`list:`) or has a list of its own, typed or read from a
# file; nothing copies the company standards into one report.  One
# editor (the grid of a report's rows, the variables it uses or all, a
# file read in), in one card at the top of the report's data step
# (R/srv_codelists.R): the program puts them on the data where it is made.

# The variables a report uses, for its code lists: what its ARD analyses
# read (by, strata, variables), the columns its analysis data, datasets and
# populations derive, what its table shows (tables rows / cols, the
# variables sheet).  A superset is fine: it only narrows the grid.
# The note for a study that still has spec/codelists.yml (tflspec no longer
# reads it; its message goes to the console only): the English text, or NULL.
.old_codelists_note <- function(path) {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) return(NULL)
  if (!file.exists(file.path(path, "spec", "codelists.yml"))) return(NULL)
  "spec/codelists.yml is not read: a code list is now a report's or a layer's. Its rows have no effect; the file is left as it is."
}

#' A report's code lists: copy one in
#'
#' A code list is a report's: every row of the `codelists` sheet names its
#' report.  `import_codelist()` copies another report's code lists into
#' one (all, or those of some variables); `standard_codelists()` gives the
#' company standards' (their `codelists` sheet: one row a value, `set`
#' naming each list), for [set_codelist()]; given a `study`, the lists of
#' its copies of the series first, then the workbook's of other names.  The rows copied are the
#' report's own: nothing ties them to where they came from.
#'
#' @param x A `tflplanner`.
#' @param from_output The report copied from.
#' @param output_id The report copied into.
#' @param variables Only these variables' code lists; `NULL` for all.
#' @return The `tflplanner`.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: the sample study and its data)
#' s <- create_sample_study(run = FALSE)
#' # the code list of RACE in one report is copied into another
#' p <- import_codelist(s$planner, "14.1.3", "14.1.2", variables = "RACE")
#' sum(p$sheets$codelists$output_id %in% "14.1.2")
#' }
#' options(old)
#' @export
import_codelist <- function(x, from_output, output_id, variables = NULL) {
  src <- sheet_rows(x, "codelists", from_output)
  if (!is.null(variables)) {
    miss <- setdiff(variables, src$variable)
    if (length(miss)) {
      stop("Report '", from_output, "' has no code list of ",
           paste(sQuote(miss), collapse = ", "), ".", call. = FALSE)
    }
    src <- src[src$variable %in% variables, , drop = FALSE]
  }
  if (!nrow(src)) {
    stop("Report '", from_output, "' has no code lists to copy.", call. = FALSE)
  }
  set_codelist(x, output_id, src)
}

#' @rdname import_codelist
#' @noRd
standard_codelists <- function(sets = NULL, home = tflplanner_home(),
                               std = company_standards(home), study = NULL) {
  cl <- std$codelists
  none <- .builtin_standards()$codelists[0L, ]
  if (is.null(cl) || !nrow(cl)) cl <- none
  cl$set[is.na(cl$set)] <- cl$variable[is.na(cl$set)]
  # (a study's series lists first, the workbook's of other names after:
  # 10-1-8, the series is the source)
  if (!is.null(study)) {
    sr <- .series_codelist_rows(study, none)
    cl <- .sheet_rbind("codelists", sr, cl[!cl$set %in% sr$set, , drop = FALSE])
  }
  if (!is.null(sets)) cl <- cl[cl$set %in% sets, , drop = FALSE]
  rownames(cl) <- NULL
  cl
}

# The code lists a study has from its copies of the series (tflspec's
# study$codelists, the names its attribute "from" says are a series'), as
# rows of the standards' codelists sheet (`like`: its columns): set and
# variable the list's name, its codes in order, their labels.  A name the
# study's defaults.yml has is the study's own, not here.  `study`: a study
# (create_study(), open_study()).
.series_codelist_rows <- function(study, like) {
  cl <- study$planner$spec$study$codelists
  if (is.null(attr(cl, "from")) && !is.null(study$path)) {
    cl <- tryCatch(tflspec::tfl_read_study_spec(study$path)$codelists, error = function(e) NULL)
  }
  from <- attr(cl, "from")
  if (is.null(from) || !length(cl)) return(like)
  nm <- names(cl)[!from[names(cl)] %in% "study"]
  rows <- lapply(nm, function(k) {
    d <- .study_codelist_shown(cl, k)
    r <- like[rep(NA_integer_, nrow(d)), , drop = FALSE]
    r$set <- k
    r$variable <- k
    r[names(d)] <- d
    r$order <- as.character(seq_len(nrow(d)))
    r
  })
  do.call(.sheet_rbind, c(list("codelists", like), rows))
}

# The company standards' code lists a new installation has: CDISC's usual
# ones (a company puts its own in the standards workbook)
.builtin_codelists <- function() {
  one <- function(var, values, labels, note = NA_character_) {
    data.frame(set = var, variable = var, value = values, label = labels,
               order = as.character(seq_along(values)), under = NA_character_,
               note = note, stringsAsFactors = FALSE)
  }
  rbind(
    one("SEX", c("F", "M", "U"), c("Female", "Male", "Unknown")),
    one("RACE", c("WHITE", "BLACK OR AFRICAN AMERICAN", "ASIAN",
                  "AMERICAN INDIAN OR ALASKA NATIVE",
                  "NATIVE HAWAIIAN OR OTHER PACIFIC ISLANDER", "MULTIPLE",
                  "NOT REPORTED", "UNKNOWN"),
        c("White", "Black or African American", "Asian",
          "American Indian or Alaska Native",
          "Native Hawaiian or Other Pacific Islander", "Multiple",
          "Not Reported", "Unknown")),
    one("ETHNIC", c("HISPANIC OR LATINO", "NOT HISPANIC OR LATINO",
                    "NOT REPORTED", "UNKNOWN"),
        c("Hispanic or Latino", "Not Hispanic or Latino", "Not Reported",
          "Unknown")),
    one("AESEV", c("MILD", "MODERATE", "SEVERE"), c("Mild", "Moderate", "Severe")),
    one("AESER", c("Y", "N"), c("Serious", "Not serious")),
    one("AEREL", c("NOT RELATED", "UNLIKELY RELATED", "POSSIBLY RELATED",
                   "PROBABLY RELATED", "RELATED"),
        c("Not related", "Unlikely related", "Possibly related",
          "Probably related", "Related"),
        "the sponsor's terms: edit to the company's"),
    one("AEOUT", c("RECOVERED/RESOLVED", "RECOVERING/RESOLVING",
                   "NOT RECOVERED/NOT RESOLVED",
                   "RECOVERED/RESOLVED WITH SEQUELAE", "FATAL", "UNKNOWN"),
        c("Recovered/resolved", "Recovering/resolving",
          "Not recovered/not resolved", "Recovered/resolved with sequelae",
          "Fatal", "Unknown")),
    one("EOSSTT", c("COMPLETED", "DISCONTINUED", "ONGOING"),
        c("Completed", "Discontinued", "Ongoing")))
}

# -- the editor ------------------------------------------------------------

# Its controls, the grid and the help; `prefix` names its inputs and
# outputs (one editor per place)
.codelist_editor_ui <- function(prefix, t) {
  p <- function(x) paste0(prefix, "_", x)
  shiny::tagList(
    shiny::div(
      class = "d-flex flex-wrap gap-3 align-items-center mb-1",
      shiny::div(class = "small",
                 shiny::checkboxInput(p("all"), t("Every variable, not only those this report uses"),
                                      FALSE)),
      shiny::uiOutput(p("hidden"), inline = TRUE),
      shiny::uiOutput(p("refs"), inline = TRUE)),
    rhandsontable::rHandsontableOutput(p("hot")),
    shiny::tags$details(
      class = "small mt-2",
      shiny::tags$summary(t("Read a file into this report")),
      shiny::fileInput(
        p("file"), t("A code list (xlsx / csv: variable, value, label, order, under)"),
        accept = c(".xlsx", ".csv"), width = "100%",
        buttonLabel = t("Browse..."), placeholder = t("No file selected"))),
    shiny::tags$details(
      class = "rp-help mt-2",
      shiny::tags$summary(t("Column help")),
      DT::DTOutput(p("help"))))
}

# The editor's server: `report()` the report, `vars()` the variables to show
# (all with the box ticked).  The app's helpers come in as arguments.
# (No copy from the company standards or another report: code lists flow
# company -> study -> report only, canon 11-29.)
.codelist_editor_server <- function(input, output, session, prefix, rv, report,
                                    vars, t, notify, guarded, bump, read_grid,
                                    grids_drawn, has_study) {
  p <- function(x) paste0(prefix, "_", x)
  key <- shiny::reactive(paste(prefix, report() %||% "", isTRUE(input[[p("all")]]),
                               rv$ver, sep = "|"))
  shown <- function(d) {
    if (isTRUE(input[[p("all")]])) return(rep(TRUE, nrow(d)))
    d$variable %in% vars() | is.na(d$variable) | is.na(d$value)
  }
  output[[p("hot")]] <- rhandsontable::renderRHandsontable({
    shiny::req(has_study(), !is.null(report()))
    key()
    d <- shiny::isolate(.cl_grid_rows(rv, report()))
    d <- d[shown(d), , drop = FALSE]
    d$output_id <- NULL
    grids_drawn()
    ch <- .std_choices("codelists")
    # (the study's lists -- its series' among them -- before the company's
    # words: 10-1-8)
    ch$variable <- unique(c(vars(), names(shiny::isolate(rv$p)$spec$study$codelists), ch$variable))
    # (`list` right after `variable`: seen without scrolling; a figure's
    # colours and shapes are not shown: .codelist_carry() keeps them)
    d <- d[c(intersect(c("variable", "list"), names(d)),
             setdiff(names(d), c("variable", "list", .sheet_optional("codelists"))))]
    # (a list that is one of the study's -- its `list` cell -- is shown,
    # read only: R/codelist_refs.R; the `list` column is not set here)
    .grid(d, "codelists", key(), ch, read_only = "list",
          read_only_rows = which(d$variable %in% .cl_ref_vars(d)))
  })
  output[[p("refs")]] <- shiny::renderUI({
    shiny::req(has_study(), !is.null(report()))
    rv$ver
    d <- sheet_rows(rv$p, "codelists", report())
    d <- d[shown(d), , drop = FALSE]
    refs <- .cl_ref_vars(d)
    if (!length(refs)) return(NULL)
    cells <- vapply(refs, function(v) d$list[d$variable %in% v][1L], "")
    shiny::span(class = "small text-muted",
                sprintf(t("The study's lists, read only: %s. Change them in spec/defaults.yml (codelists:)."),
                        paste(mapply(.cl_ref_line, refs, cells, MoreArgs = list(t = t)),
                              collapse = ", ")))
  })
  output[[p("hidden")]] <- shiny::renderUI({
    shiny::req(has_study(), !is.null(report()))
    rv$ver
    if (isTRUE(input[[p("all")]])) return(NULL)
    d <- sheet_rows(rv$p, "codelists", report())
    n <- length(unique(d$variable[!shown(d)]))
    if (!n) return(NULL)
    shiny::span(class = "small text-muted",
                sprintf(t("(%d more variables' code lists: tick the box to see them)"), n))
  })
  shiny::observeEvent(input[[p("hot")]], {
    h <- input[[p("hot")]]
    if (is.null(h$changes$changes) &&
        !h$changes$event %in% c("afterCreateRow", "afterRemoveRow")) return()
    if (.grid_old(h, key(), notify, t)) return()
    d <- read_grid(h)
    id <- report()
    if (is.null(d) || is.null(id)) return()
    old <- .cl_grid_rows(rv, id)
    keep <- old[!shown(old), , drop = FALSE]
    keep$output_id <- NULL
    d <- .drop_blank_rows(as.data.frame(d, stringsAsFactors = FALSE))
    # the grid drawn again (another report) sends its rows back with no edit:
    # rows the sheet already has are not written -- a write puts the planner
    # out of step with its spec, and the next sync converts the whole spec
    shown_now <- old[shown(old), , drop = FALSE]
    shown_now$output_id <- NULL
    d <- .codelist_carry(d, shown_now, .sheet_optional("codelists"))
    # (what the grid cannot change -- a study's list, the `list` column --
    # put back, and said; the grid drawn again from the report)
    d <- .cl_refs_keep(d, shown_now)
    kept <- attr(d, "kept")
    attr(d, "kept") <- NULL
    if (length(kept)) {
      notify(.cl_refs_kept_text(kept, t, id), "warning")
      bump()
    }
    if (identical(.normalize_sheet(d, "codelists"), .normalize_sheet(shown_now, "codelists"))) return()
    cand <- guarded(.spec_put_codelists(rv$p, id, .cl_take_rows(rv, id, rbind(keep, d[names(keep)]))))
    if (!is.null(cand) &&
        !identical(cand$sheets$codelists, rv$p$sheets$codelists)) rv$p <- cand
  })
  output[[p("help")]] <- DT::renderDT(
    .help_table("codelists"), rownames = FALSE,
    options = list(dom = "t", paging = FALSE, ordering = FALSE))
  # a file's code list, into this report
  shiny::observeEvent(input[[p("file")]], {
    f <- input[[p("file")]]
    id <- report()
    if (is.null(f) || !has_study() || is.null(id)) return()
    ext <- tolower(tools::file_ext(f$name))
    path <- f$datapath
    if (!identical(tolower(tools::file_ext(path)), ext)) {
      file.copy(path, p2 <- paste0(path, ".", ext))
      path <- p2
    }
    rows <- guarded(read_codelist(path))
    if (is.null(rows)) return()
    p2 <- guarded(set_codelist(rv$p, id, rows))
    if (is.null(p2)) return()
    rv$p <- p2
    bump()
    notify(sprintf(t("%d values of %d variables read into %s's code lists."),
                   nrow(rows), length(unique(rows$variable)), id))
  })
  invisible(NULL)
}

# The editor in a dialog, the card's "All code lists...":
# `open(vars, title)` shows the code lists of those variables (all with the
# box ticked); `done()` runs when it is closed (what reads the code lists
# draws again)
.codelist_dialog_server <- function(input, output, session, prefix, rv, report, t,
                                    notify, guarded, bump, read_grid, grids_drawn,
                                    has_study, done = function() NULL) {
  p <- function(x) paste0(prefix, "_", x)
  vars <- shiny::reactiveVal(character())
  title <- shiny::reactiveVal("")
  show <- function() {
    shiny::showModal(shiny::modalDialog(
      title = shiny::isolate(title()), size = "l", easyClose = FALSE,
      shiny::p(class = "small text-muted",
               t("This report's code lists: each variable's values, their order and what they become in the data (the label). The program puts them on the data where it is made (set_levels()): in the ARD, a listing's or a figure's data each listed column is a factor in the list's order, its values the labels. A value no record has is counted 0; a value the list does not have stops the program. A table's order is the list's unless the variables sheet says another (levels).")),
      .codelist_editor_ui(prefix, t),
      footer = .btn(p("done"), t("Close"), class = "btn-primary")))
  }
  .codelist_editor_server(input, output, session, prefix, rv, report = report,
                                vars = vars, t = t, notify = notify, guarded = guarded,
                                bump = bump, read_grid = read_grid,
                                grids_drawn = grids_drawn, has_study = has_study)
  shiny::observeEvent(input[[p("done")]], {
    shiny::removeModal()
    done()
  })
  set <- function(v, heading) {
    vars(unique(v[!is.na(v) & nzchar(v)]))
    title(heading)
  }
  # open: the editor
  list(open = function(v, heading) {
    set(v, heading)
    show()
  })
}

# -- a study of the old format ---------------------------------------------

# A study made before analysis data and code lists were a report's: their
# rows without a report.  There is no migration (tflspec stops on them):
# the app says so once, in words, and step 1 says why it is empty.
.old_format <- function(p) {
  old <- function(d) {
    if (is.null(d) || !nrow(d)) return(FALSE)
    if (!"output_id" %in% names(d)) return(TRUE)
    rest <- d[setdiff(names(d), "output_id")]
    filled <- rowSums(!is.na(rest) & as.matrix(rest) != "") > 0
    any(filled & (is.na(d$output_id) | !nzchar(trimws(d$output_id))))
  }
  c(if (old(p$ard$analysis_data)) "analysis_data",
    if (old(p$sheets$codelists)) "codelists")
}

.old_format_msg <- paste(
  "This study is in an old format: its analysis data and code lists are the whole study's, not a report's.",
  "Make it again from the sample, or make a new study.")
.old_format_line <- "An old format: the analysis data have no report. Make the study again from the sample, or make a new study."

# A drag list's levels with the text their code list prints (faint), named
# by the value, which the list gives back; the values as they are when the
# code list says nothing of them
.levels_with_labels <- function(values, variable, codelists) {
  # (each named by its value: a drag list sends back its items' names, and
  # values with blank names -- as some reach here -- came back blank, written
  # as a levels card of blanks at each opening, the study unsaved, #1204)
  if (!length(values)) return(character())
  values <- stats::setNames(as.character(values), as.character(values))
  if (is.null(codelists) || !nrow(codelists)) return(values)
  cl <- codelists[!is.na(codelists$variable) & codelists$variable == variable, , drop = FALSE]
  lab <- cl$label[match(values, cl$value)]
  if (all(is.na(lab) | lab == values)) return(values)
  stats::setNames(lapply(seq_along(values), function(i) shiny::span(
    values[i],
    if (!is.na(lab[i]) && !identical(lab[i], values[i]))
      shiny::span(class = "text-muted small ms-1", lab[i]))), values)
}

# -- the card of a report's code lists -----------------------------------

# A variable's values in its code list's order (`cl`: a report's rows of
# the codelists sheet), as the ARD program makes them: each its label,
# else its value -- tflspec's order for plan_levels(); none when the
# report has no list of it
.codelist_order <- function(cl, variable) {
  if (is.null(cl) || !nrow(cl) || !"variable" %in% names(cl)) return(character())
  r <- cl[!is.na(cl$variable) & cl$variable == variable & !is.na(cl$value), , drop = FALSE]
  if (!nrow(r)) return(character())
  o <- suppressWarnings(as.numeric(r$order %||% rep(NA, nrow(r))))
  r <- r[order(is.na(o), o, seq_len(nrow(r))), , drop = FALSE]
  lab <- r$label %||% rep(NA_character_, nrow(r))
  unique(ifelse(is.na(lab) | !nzchar(lab), r$value, lab))
}

# The code lists of `vars` (a report's rows of the codelists sheet), each a
# line of what it makes of the data: "F -> Female, M -> Male" (a value the
# list prints as it is, alone); list(variable, text), in the lists' order
.codelist_lines <- function(cl, vars = NULL) {
  if (is.null(cl) || !nrow(cl)) return(list())
  cl <- cl[!is.na(cl$variable) & !is.na(cl$value), , drop = FALSE]
  if (!is.null(vars)) cl <- cl[cl$variable %in% vars, , drop = FALSE]
  lapply(split(cl, factor(cl$variable, levels = unique(cl$variable))), function(r) {
    o <- suppressWarnings(as.numeric(r$order))
    r <- r[order(is.na(o), o, seq_len(nrow(r))), , drop = FALSE]
    lab <- ifelse(is.na(r$label) | r$label == r$value, "",
                  paste0(" \u2192 ", r$label))
    # (`ref`: the study's list it refers to, or NULL)
    cell <- if ("list" %in% names(r)) trimws(as.character(r$list))[1L] else NA_character_
    ref <- if (!is.na(cell) && nzchar(cell)) .cl_ref_name(cell)
    list(variable = r$variable[1L], text = paste0(r$value, lab, collapse = ", "),
         ref = ref)
  })
}

# The values of `data` (a data frame, or a list of them) its code lists do
# not have, by variable (the variables with a list that the data has; a
# blank is no value): a named list of character vectors, only those with some
.codelist_missing <- function(cl, data) {
  if (is.null(cl) || !nrow(cl) || is.null(data)) return(list())
  if (is.data.frame(data)) data <- list(data)
  out <- list()
  for (v in intersect(unique(cl$variable[!is.na(cl$variable)]),
                      unlist(lapply(data, names)))) {
    x <- unlist(lapply(data, function(d) {
      x <- d[[v]]
      as.character(if (is.factor(x)) levels(droplevels(x)) else x)
    }))
    x <- unique(x[!is.na(x) & nzchar(x)])
    miss <- setdiff(x, cl$value[cl$variable == v])
    if (length(miss)) out[[v]] <- sort(miss)
  }
  out
}

# The rows of `data` a condition (R, as the definition writes it) keeps:
# what the code lists meet, for their warning.  A condition that cannot be
# read on these rows (a column made later, R of its own): all the rows.
.rows_where <- function(data, where) {
  where <- .where_text(where)
  if (is.null(data) || is.null(where) || !length(where) || is.na(where) ||
      !nzchar(trimws(where))) return(data)
  k <- tryCatch(eval(parse(text = where, keep.source = FALSE)[[1L]], data, baseenv()),
                error = function(e) NULL)
  if (!is.logical(k) || length(k) != nrow(data)) return(data)
  data[k %in% TRUE, , drop = FALSE]
}

# A template report's analysis data (`rows`: its resolved
# ard$analysis_data): the datasets they are made from
.tpl_row_datasets <- function(rows) {
  ids <- vapply(rows, function(r) as.character(r$id %||% NA)[1L], "")
  from <- vapply(rows, function(r) as.character(r$from %||% NA)[1L], "")
  toupper(unique(from[!is.na(from) & !from %in% ids]))
}

# ... and the rows each keeps (`data(dataset)`: a dataset's rows): those of
# the data it is made from, its analysis set's (`sets`: the study's) and its
# condition's, of the subjects it is kept to.  A list of data frames.  As the
# program puts the lists on: not a row others are made from, nor a column a
# row makes or gives its own levels (its values are not the dataset's)
.tpl_kept_data <- function(rows, sets, data) {
  ids <- vapply(rows, function(r) as.character(r$id %||% NA)[1L], "")
  kept <- function(i, seen) {
    r <- rows[[i]]
    seen <- c(seen, i)
    at <- function(id) {
      k <- match(as.character(id %||% NA)[1L], ids)
      if (!is.na(k) && !k %in% seen) k
    }
    from <- as.character(r$from %||% NA)[1L]
    if (is.na(from)) return(NULL)
    d <- if (!is.null(at(from))) kept(at(from), seen) else data(toupper(from))
    if (is.null(d)) return(NULL)
    set <- match(as.character(r$population %||% NA)[1L], sets$population_id)
    if (!is.na(set)) d <- .rows_where(d, sets$where[set])
    d <- .rows_where(d, if (length(r$where)) paste(as.character(r$where), collapse = " & "))
    s <- if (!is.null(at(r$subjects_in))) kept(at(r$subjects_in), seen)
    key <- "USUBJID"
    if (!is.null(s) && key %in% names(s) && key %in% names(d)) d <- d[d[[key]] %in% s[[key]], , drop = FALSE]
    d
  }
  from <- vapply(rows, function(r) as.character(r$from %||% NA)[1L], "")
  words <- function(x) unlist(regmatches(x, gregexpr("[A-Za-z.][A-Za-z0-9._]*", x)))
  made <- words(unlist(lapply(rows, function(r) {
    r <- r[c("derive", "then", "levels")]
    c(names(unlist(r)), as.character(unlist(r)))
  })))
  Filter(Negate(is.null), lapply(which(!ids %in% from), function(i) {
    d <- kept(i, integer())
    d[setdiff(names(d), made)]
  }))
}

# `values` added to a report's code list of `variable`, after its others,
# each printing as itself: the planner
.codelist_add_values <- function(x, output_id, variable, values) {
  old <- sheet_rows(x, "codelists", output_id)
  o <- suppressWarnings(as.numeric(old$order[old$variable %in% variable]))
  start <- if (any(!is.na(o))) max(o, na.rm = TRUE) else
    sum(old$variable %in% variable)
  set_codelist(x, output_id, data.frame(
    variable = variable, value = values, label = values,
    order = as.character(start + seq_along(values)), stringsAsFactors = FALSE))
}

# The study's own lists the report takes by a column's name until it writes its
# own (SR1546: spec/defaults.yml `codelists:`, the rows .study_codelists() flags
# `open` -- kept, so no report is resolved to draw the card): list(variable,
# text, rows), in the study's order.  A report with a list of its own for the
# column, a data row's `levels:` for it, or a define list on it, has none.
.codelist_held_lines <- function(p, output_id) {
  cl <- .study_codelists(p, output_id)
  if (is.null(cl)) return(list())
  held <- cl[cl$open %in% TRUE, , drop = FALSE]
  lapply(split(held, factor(held$variable, unique(held$variable))), function(d) {
    value <- d$value
    label <- d$label
    lab <- ifelse(is.na(label) | label == value, "", paste0(" \u2192 ", label))
    list(variable = d$variable[1L], text = paste0(value, lab, collapse = ", "),
         rows = data.frame(variable = d$variable[1L], value = value,
                           label = ifelse(is.na(label), value, label),
                           order = as.character(seq_along(value)), stringsAsFactors = FALSE))
  })
}

# The card of a report's code lists: every list it has, what the program
# makes of the column's values (.codelist_lines()) -- a click opens that
# column's values and labels in a grid right below (one grid at a time) --
# a column without one to start a list for, the values the data has that a
# list does not, each with a button that adds them.  `ids`: the inputs and
# outputs (pick, new, close, detail, hot, edit, add); `open`: the column
# whose grid is open; `others`: the report's columns without a list;
# `tip`: what the card says of the lists.
.codelist_part_ui <- function(lines, missing, t, ids, tip, open = NULL,
                              others = character(), held = list()) {
  pick_js <- function(v) sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'})",
                                 ids[["pick"]], encodeString(v, quote = "'"))
  shiny::div(
    class = "rp-b-card mb-2",
    shiny::div(
      class = "d-flex flex-wrap gap-2 align-items-center",
      shiny::h6(class = "mb-0", with_tip(
        shiny::span(t("This report's code lists"), shiny::span(class = "text-muted fw-normal", " (codelists)")),
        paste(tip, t("A value with no arrow prints as it is."),
              t("Click a column to edit its values and labels.")))),
      .btn(ids[["edit"]], t("All code lists..."), class = "btn-sm btn-link py-0 ms-auto")),
    if (length(lines)) shiny::tags$table(
        class = "table table-sm table-hover small mb-0 mt-1 rp-cl-list",
        shiny::tags$tbody(lapply(lines, function(l) {
          on <- identical(l$variable, open)
          shiny::tags$tr(
            class = if (on) "table-active", style = "cursor: pointer;",
            title = if (is.null(l$ref)) t("Click to edit this code list") else t("Click to view (read only)"),
            onclick = pick_js(l$variable),
            shiny::tags$td(class = "fw-semibold text-nowrap",
                           shiny::span(class = "text-muted me-1", if (on) "\u25be" else "\u25b8"),
                           l$variable,
                           if (!is.null(l$ref)) shiny::span(
                             class = "badge text-bg-light border fw-normal ms-1",
                             sprintf(t("study list: %s"), l$ref))),
            shiny::tags$td(l$text))
        }))),
    # the study's lists the report takes by a column's name: they hold until the
    # report has a list of its own (one click writes it, to change it)
    if (length(held)) shiny::tags$table(
      class = "table table-sm small mb-0 mt-1 rp-cl-held",
      shiny::tags$tbody(lapply(held, function(l) shiny::tags$tr(
        shiny::tags$td(class = "fw-semibold text-nowrap", l$variable,
                       shiny::span(class = "badge text-bg-light border fw-normal ms-1",
                                   t("study list"))),
        shiny::tags$td(class = "text-muted", l$text),
        shiny::tags$td(class = "text-end text-nowrap", shiny::tags$button(
          type = "button", class = "btn btn-sm btn-outline-primary py-0",
          title = t("The report keeps its own copy of this list, which you can change; the study's list is no longer used here."),
          onclick = sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'})",
                            ids[["own"]], encodeString(l$variable, quote = "'")),
          t("Write it in this report"))))))),
    # one for another column (the card stays low where there is none yet)
    shiny::div(
      class = "d-flex flex-wrap gap-2 align-items-center mt-1",
      if (length(others)) shiny::div(
        class = "rp-cl-new", style = "width: 17rem; max-width: 100%;",
        shiny::selectizeInput(ids[["new"]], NULL, c("", others), width = "100%",
                              options = list(placeholder = t("A code list for another column...")))),
      if (!length(lines) && !length(held)) shiny::span(
        class = "small text-muted",
        t("No code list yet: the values print as the data has them."))),
    lapply(names(missing), function(v) shiny::div(
      class = "alert alert-warning small py-1 px-2 mb-0 mt-1 d-flex flex-wrap gap-2 align-items-center",
      shiny::span(sprintf(t("%s: the data has values its code list does not (the program would stop): %s"),
                          v, paste(missing[[v]], collapse = ", "))),
      shiny::tags$button(
        type = "button", class = "btn btn-sm btn-outline-primary py-0",
        onclick = sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'})",
                          ids[["add"]], encodeString(v, quote = "'")),
        t("Add them to the list")))))
}

# The open column's grid: its values, labels and order (and `under`, when
# .codelist_shows_under()), written back to the report's code list of that
# column as they are edited
.codelist_detail_ui <- function(variable, t, ids, under = FALSE, ref = NULL) {
  shiny::div(
    class = "border rounded p-2 mb-2 bg-body-tertiary",
    shiny::div(
      class = "d-flex align-items-center gap-2",
      shiny::strong(class = "small", sprintf(t("Code list of %s"), variable)),
      shiny::div(class = "ms-auto",
                 .btn(ids[["close"]], t("Close"), class = "btn-sm btn-outline-secondary py-0"))),
    shiny::div(class = "small text-muted mb-1",
               if (!is.null(ref)) {
                 sprintf(t("The study's list %s, read only. Change it in spec/defaults.yml (codelists:)."), ref)
               } else {
                 shiny::tagList(
                   t("value: as the data has it; label: what it prints as (blank: itself); order: its place"),
                   if (under) paste0(" ", t("under: the value one level out it sits under (a nested count: shown with 0 when no subject has it)")))
               }),
    rhandsontable::rHandsontableOutput(ids[["hot"]]))
}

# Whether the open column's grid shows `under` (a nested count's inner
# value: its parent's value, for complete_hierarchy()): when a value of
# the column has one, or the column is an inner term of the report's
# hierarchical analysis.  Hidden, it is kept as it is.
.codelist_shows_under <- function(x, output_id, variable) {
  cl <- sheet_rows(x, "codelists", output_id)
  u <- cl$under[!is.na(cl$variable) & cl$variable == variable]
  any(!is.na(u) & nzchar(u)) ||
    variable %in% utils::tail(.analysis_hierarchy(x, output_id), -1L)
}

# Its server: `vars()` the place's columns, `data()` its data (or NULL),
# `title()` the dialog's; `dialog` a .codelist_dialog_server() (every code
# list of the report).  Adding the values a list lacks adds them
# to this report's list, each printing as itself.  Draws the open column's
# grid (`ids[["detail"]]`, `ids[["hot"]]`).  Gives list(missing = the
# reactive of those values, open = the open column's reactiveVal).
.codelist_part_server <- function(input, output, rv, report, ids, vars, data, title,
                                  dialog, t, notify, guarded, bump, has_study,
                                  read_grid, grids_drawn) {
  missing <- shiny::reactive({
    shiny::req(has_study(), report())
    .codelist_missing(sheet_rows(rv$p, "codelists", report()), data())
  })
  open <- shiny::reactiveVal(NULL)
  # another report: nothing open
  shiny::observeEvent(report(), open(NULL), ignoreNULL = FALSE)
  # a click on the open one closes it
  shiny::observeEvent(input[[ids[["pick"]]]], {
    v <- input[[ids[["pick"]]]]
    open(if (identical(v, open())) NULL else v)
  })
  shiny::observeEvent(input[[ids[["new"]]]], {
    v <- input[[ids[["new"]]]]
    if (!.is_blank(v)) open(v)
  })
  shiny::observeEvent(input[[ids[["close"]]]], open(NULL))
  output[[ids[["detail"]]]] <- shiny::renderUI({
    v <- open()
    shiny::req(has_study(), report(), v)
    cl <- sheet_rows(shiny::isolate(rv$p), "codelists", report())
    cell <- if ("list" %in% names(cl)) trimws(as.character(cl$list[cl$variable %in% v]))[1L] else NA_character_
    .codelist_detail_ui(v, t, ids, under = .codelist_shows_under(
      shiny::isolate(rv$p), report(), v),
      ref = if (!is.na(cell) && nzchar(cell)) .cl_ref_name(cell))
  })
  key <- shiny::reactive(paste(ids[["hot"]], report() %||% "", open() %||% "",
                               rv$ver, sep = "|"))
  output[[ids[["hot"]]]] <- rhandsontable::renderRHandsontable({
    v <- open()
    shiny::req(has_study(), report(), v)
    key()
    grids_drawn()
    p <- shiny::isolate(rv$p)
    d <- shiny::isolate(.cl_grid_rows(rv, report()))
    # (one of the study's lists: shown with its `list` cell, read only)
    ref <- v %in% .cl_ref_vars(d)
    # (the line over the grid names the study's list: no `list` column)
    cols <- c("value", "label", "order",
              if (.codelist_shows_under(p, report(), v)) "under")
    d <- d[d$variable %in% v, cols, drop = FALSE]
    h <- .grid(d, "codelists", key(), list(), read_only = if (ref) cols else character(),
               spare = if (ref) 0L else 1L)
    # (all its columns in view in a narrow window: a long value wraps)
    rhandsontable::hot_cols(h, colWidths = c(value = 110, label = 100, order = 45, under = 90)[cols])
  })
  shiny::observeEvent(input[[ids[["hot"]]]], {
    h <- input[[ids[["hot"]]]]
    if (is.null(h$changes$changes) &&
        !h$changes$event %in% c("afterCreateRow", "afterRemoveRow")) return()
    if (.grid_old(h, key(), notify, t)) return()
    d <- read_grid(h)
    id <- report()
    v <- open()
    if (is.null(d) || is.null(id) || is.null(v)) return()
    d <- .drop_blank_rows(as.data.frame(d, stringsAsFactors = FALSE))
    old <- .cl_grid_rows(rv, id)
    # (one of the study's lists: read only -- nothing taken in, and said
    # when the grid had changed it; drawn again from the report)
    if (v %in% .cl_ref_vars(old)) {
      was <- old[old$variable %in% v, , drop = FALSE]
      was$output_id <- NULL
      d$variable <- rep(v, nrow(d))
      d$list <- rep(was$list[1L], nrow(d))
      if (length(attr(.cl_refs_keep(d, was), "kept"))) {
        notify(.cl_refs_kept_text(v, t, id), "warning")
        bump()
      }
      return()
    }
    keep <- old[!old$variable %in% v, , drop = FALSE]
    keep$output_id <- NULL
    mine <- data.frame(variable = rep(v, nrow(d)), stringsAsFactors = FALSE)
    # a column the grid does not show (under): each value's as it was
    was <- old[old$variable %in% v, , drop = FALSE]
    for (cn in setdiff(names(keep), "variable")) {
      mine[[cn]] <- if (cn %in% names(d)) as.character(d[[cn]]) else
        was[[cn]][match(as.character(d$value), was$value)]
    }
    # the column's rows where they were (a new list after the others)
    at <- which(old$variable %in% v)
    n_before <- if (length(at)) at[1L] - 1L else nrow(keep)
    rows <- rbind(keep[seq_len(n_before), , drop = FALSE], mine[names(keep)],
                  keep[setdiff(seq_len(nrow(keep)), seq_len(n_before)), , drop = FALSE])
    cand <- guarded(.spec_put_codelists(rv$p, id, .cl_take_rows(rv, id, rows)))
    if (!is.null(cand) &&
        !identical(cand$sheets$codelists, rv$p$sheets$codelists)) rv$p <- cand
  })
  # the study's list the report takes by the column's name, written in the report: the
  # report's own list then holds, as it is edited (SR1546)
  shiny::observeEvent(input[[ids[["own"]]]], {
    v <- input[[ids[["own"]]]]
    id <- report()
    shiny::req(has_study(), id, v)
    l <- .codelist_held_lines(rv$p, id)[[v]]
    shiny::req(l)
    p2 <- guarded(set_codelist(rv$p, id, l$rows))
    if (is.null(p2)) return()
    rv$p <- p2
    bump()
    open(v)
    notify(sprintf(t("%s's code list of %s: written in this report from the study's list; change it here."), id, v))
  })
  shiny::observeEvent(input[[ids[["add"]]]], {
    v <- input[[ids[["add"]]]]
    miss <- missing()[[v]]
    shiny::req(length(miss), report())
    p2 <- guarded(.codelist_add_values(rv$p, report(), v, miss))
    if (is.null(p2)) return()
    rv$p <- p2
    bump()
    open(v)
    notify(sprintf(t("%s's code list of %s: %s added, each printing as itself (edit their text in the grid)."),
                   report(), v, paste(miss, collapse = ", ")))
  })
  shiny::observeEvent(input[[ids[["edit"]]]], {
    shiny::req(has_study(), report())
    dialog$open(vars(), title())
  })
  list(missing = missing, open = open)
}

# The ids of the card's inputs and outputs, from its stem (`rep_cl`) and
# its dialog's prefix (`cl21`)
.codelist_part_ids <- function(stem, prefix, edit = paste0(prefix, "_open")) {
  c(edit = edit, add = paste0(stem, "_add"),
    pick = paste0(stem, "_pick"), new = paste0(stem, "_new"),
    close = paste0(stem, "_close"), detail = paste0(stem, "_detail"),
    hot = paste0(stem, "_hot"), own = paste0(stem, "_own"))
}

# The place's columns that have no code list yet (to start one)
.codelist_others <- function(cl, vars) {
  setdiff(vars[!is.na(vars) & nzchar(vars)], cl$variable)
}

# Under an analysis's own filter: it reads the data after the code lists
# are put on, so a listed column is compared with its labels -- said, with
# the report's listed columns and one example (SEX == "Female")
.where_labels_note <- function(cl, t) {
  cl <- cl[!is.na(cl$variable) & !is.na(cl$value), , drop = FALSE]
  if (!nrow(cl)) return(NULL)
  lab <- ifelse(is.na(cl$label), cl$value, cl$label)
  v <- unique(cl$variable)
  # the example: a value its list changes (SEX's F, as "Female")
  i <- which(lab != cl$value)[1L]
  if (is.na(i)) i <- 1L
  shiny::div(
    class = "form-text small mt-n1 mb-2",
    sprintf(t("A column with a code list (%s) is compared with its labels here, as the ARD has them: e.g. %s, not %s."),
            paste(v, collapse = ", "),
            sprintf("%s == %s", cl$variable[i], encodeString(lab[i], quote = "\"")),
            sprintf("%s == %s", cl$variable[i], encodeString(cl$value[i], quote = "\""))))
}
