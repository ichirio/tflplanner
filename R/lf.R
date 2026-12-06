# Listings and figures.
#
# A listing is defined like a table, in rows: which data (a dataset of the
# study's catalog -- SDTM or ADaM -- and a condition), in which order, over
# how many rows a page, and its columns (rtfreporter's listing_col(): the
# variables stacked in a column, the header, the width, whether a repeated
# value is printed once).  Its program reads the data, reworks it with the
# report's data code when it has one, and lays it out with
# rtfreporter::listing_spec() / as_rtftables().  The code is written by
# tflspec::tfl_listing_code(); the rows are kept and edited here.  The
# listing sheets (`listings`, `listing_cols`) are tflspec's listing
# definition -- their columns, reading and checking are tflspec's
# (tfl_listing_spec(), tfl_read_listing_spec()); only `figures` is ours.
#
# A figure names the datasets it reads; its program reads them and writes
# the RTF, and the plot in between -- ggplot2 -- is the report's data code,
# written by hand (it leaves `plot`, or `content`).

.lf_sheet_names <- c("listings", "listing_cols", "figures")
# figures: the datasets a figure written by hand reads; also a user-code
# report's, and whether that one reads its ARD (`ard`, TRUE / blank)
.lf_figure_cols <- c("output_id", "datasets", "ard")

.empty_lf <- function() {
  c(unclass(tflspec::tfl_listing_spec()),
    list(figures = as.data.frame(stats::setNames(
      replicate(length(.lf_figure_cols), character(), simplify = FALSE),
      .lf_figure_cols), stringsAsFactors = FALSE)))
}

.normalize_lf_sheet <- function(d, sheet) {
  if (sheet != "figures") {
    return(tflspec::tfl_listing_spec(stats::setNames(list(d), sheet),
                                     check = FALSE)[[sheet]])
  }
  cols <- .lf_figure_cols
  d <- as.data.frame(d, stringsAsFactors = FALSE)
  out <- lapply(cols, function(c) {
    v <- if (c %in% names(d)) as.character(d[[c]]) else
      rep(NA_character_, nrow(d))
    v <- trimws(v)
    v[!is.na(v) & !nzchar(v)] <- NA
    v
  })
  out <- as.data.frame(stats::setNames(out, cols), stringsAsFactors = FALSE)
  out <- out[rowSums(!is.na(out[setdiff(cols, "output_id")])) > 0, ,
             drop = FALSE]
  rownames(out) <- NULL
  out
}

#' A listing's or figure's definition
#'
#' `lf_rows()` gives a report's rows of `listings`, `listing_cols` or
#' `figures`; `set_lf_rows()` puts them back, edited.  `listing_types()`
#' are the listing types of the company standards (rtfreporter's).
#'
#' @param x A `tflplanner`.
#' @param sheet `listings`, `listing_cols` or `figures`.
#' @param output_id The report.
#' @param rows The rows, edited.
#' @return `lf_rows()`: a data frame; `set_lf_rows()`: the `tflplanner`;
#'   `listing_types()`: a data frame (`type`, `label`, `note`).
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: the sample study and its data)
#' s <- create_sample_study(run = FALSE)
#' rows <- lf_rows(s$planner, "listings", "L-16-2-7")
#' rows[, c("output_id", "type", "dataset", "max_rows")]
#' # change a row and put it back
#' rows$max_rows <- 30
#' p <- set_lf_rows(s$planner, "listings", "L-16-2-7", rows)
#' lf_rows(p, "listings", "L-16-2-7")$max_rows
#' }
#' options(old)
#' @export
lf_rows <- function(x, sheet, output_id) {
  d <- (x$lf %||% .empty_lf())[[sheet]]
  d[!is.na(d$output_id) & d$output_id == output_id, , drop = FALSE]
}

#' @rdname lf_rows
#' @export
set_lf_rows <- function(x, sheet, output_id, rows) {
  if (is.null(x$lf)) x$lf <- .empty_lf()
  rows <- .drop_blank_rows(as.data.frame(rows, stringsAsFactors = FALSE))
  rows$output_id <- rep(output_id, nrow(rows))
  rows <- .normalize_lf_sheet(rows, sheet)
  d <- x$lf[[sheet]]
  mine <- !is.na(d$output_id) & d$output_id == output_id
  at <- if (any(mine)) which(mine)[1L] - 1L else nrow(d)
  rest <- d[!mine, , drop = FALSE]
  before <- sum(!mine[seq_len(at)])
  d <- rbind(rest[seq_len(before), , drop = FALSE], rows,
             rest[setdiff(seq_len(nrow(rest)), seq_len(before)), ,
                  drop = FALSE])
  rownames(d) <- NULL
  x$lf[[sheet]] <- d
  x
}

# How many of a listing's settings the listing sheets' columns cannot say:
# its items in content_more and its columns' other arguments (more), kept as
# YAML (tflspec >= 0.0.24.9226) and written back as they are
.lf_more_count <- function(x, output_id) {
  n_yaml <- function(v) {
    v <- v[!is.na(v) & nzchar(trimws(v))]
    sum(vapply(v, function(s) {
      y <- tryCatch(yaml::yaml.load(s), error = function(e) NULL)
      if (is.null(y)) 1L else length(y)
    }, 1L))
  }
  l <- lf_rows(x, "listings", output_id)
  cl <- lf_rows(x, "listing_cols", output_id)
  c(items = if (!is.null(l$content_more)) n_yaml(l$content_more) else 0L,
    columns = if (!is.null(cl$more)) sum(!is.na(cl$more) & nzchar(trimws(cl$more))) else 0L)
}
# A listing with items its sheets cannot say (`page_by` ...: a template
# listing converted to code has them) after an edit of its sheets: the
# spec takes the edit in, so its program and preview are the content with
# the edit, not the sheets' code without those items (.is_template_listing())
.lf_follow_content <- function(p, output_id) {
  if (is.null(p$spec) || !.lf_more_count(p, output_id)[["items"]]) return(p)
  p <- .spec_sync(p, p$spec$meta)
  attr(p, "changed") <- NULL
  p
}
.lf_more_note <- function(x, output_id, t = identity) {
  n <- .lf_more_count(x, output_id)
  if (!sum(n)) return(NULL)
  shiny::div(class = "small text-muted mb-1",
             sprintf(t("%d settings the sheet cannot say (kept): %d of the listing's (content_more), %d of its columns (more). Edit them in the report's YAML."),
                     sum(n), n[["items"]], n[["columns"]]))
}

#' @rdname lf_rows
#' @noRd
listing_types <- function() company_standards()$listing_types

# the lines that read one dataset of the catalog into an object named
# after it (adsl, adae ...), with its derived columns
.read_dataset_lines <- function(x, dataset) {
  tflspec::tfl_read_data_code(x$ard$datasets, dataset)
}

# A designed figure's lines (#293), as the Plot Designer shows them: the
# study's figure setup sourced, then the design's code -- its
# `# ---- data ----` and `# ---- plot ----` -- and the figure checks (the
# report's program: tflspec::tfl_report_program())
.fig_design_lines <- function(x, output_id, design, source = TRUE) {
  c(if (source) c(.fig_source_lines(), ""),
    .fig_design_plot(design, output_id, codelists = .fig_codelists(x, output_id), x = x))
}

# A figure's code lists: its own rows, and -- a figure printing a table's
# numbers (ard_source table:<id>) -- that table's for the variables it has
# none of: the figure shows its arms in the table's order and colours
.fig_codelists <- function(x, output_id) {
  cl <- .study_codelists(x)
  src <- .fig_ard_source(x, output_id)
  if (is.null(cl) || !identical(src$kind, "table")) return(cl)
  tb <- cl[cl$output_id %in% src$id & !cl$variable %in%
             cl$variable[cl$output_id %in% output_id], , drop = FALSE]
  if (!nrow(tb)) return(cl)
  tb$output_id <- output_id
  rbind(cl, tb)
}

.fig_source_lines <- function() {
  c("# the figure style of the company standards, the figures' packages, and the figure checks",
    sprintf("source(%s)", encodeString(file.path(study_layout()[["programs_tfl"]],
                                                 .fig_setup_file), quote = "\"")))
}

#' The rows of a listing, as they will print
#'
#' Runs a listing's data part (`data_lines()`) from the study folder and
#' gives its first pages, for a preview.
#'
#' @param study An `rtfstudy`.
#' @param output_id The listing.
#' @return A list of `rtftable` pages.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: it runs the listing's data part)
#' s <- create_sample_study(run = FALSE)
#' # runs the listing's data part in a fresh R process
#' pages <- preview_listing(s, "L-16-2-7")
#' length(pages)
#' }
#' options(old)
#' @export
preview_listing <- function(study, output_id) {
  # a template listing whose definition does not hold: that, as one message
  if (.is_template_listing(study$planner, output_id)) {
    sp <- .code_spec(study$planner)
    tryCatch(tflspec::tfl_resolve_output(sp$outputs[[output_id]], sp$study),
             error = function(e) stop(sprintf(tr("The definition of %s does not hold: %s"),
                                              output_id, conditionMessage(e)), call. = FALSE))
  }
  code <- data_lines(study$planner, output_id, todo = FALSE)
  if (is.null(code)) stop("The listing has no data yet.", call. = FALSE)
  code <- c(.report_id_line(output_id), code)
  owd <- setwd(study$path)
  on.exit(setwd(owd), add = TRUE)
  e <- new.env(parent = .helpers_env(asNamespace("rtfreporter")))
  # the study's setup first, as the program runs it (its packages, setup
  # code, helpers: tflspec#1038), then the data part; the app's options as
  # they were afterwards (the setup sets the study's)
  opts <- .source_study_setup(e)
  on.exit(.restore_options(opts), add = TRUE)
  eval(parse(text = code, encoding = "UTF-8"), envir = e)
  # a template listing: the template's content on its records, as its
  # program plans it
  if (.is_template_listing(study$planner, output_id)) {
    return(.preview_content_pages(study$planner, output_id, as.data.frame(e$data)))
  }
  content <- e$content
  if (inherits(content, "rtftable")) content <- list(content)
  content
}

.lf_file <- "listing_figure_spec.xlsx"

# A preview's first step: the study's setup (programs/study_setup.R, as the
# saved study has it) sourced into `env`, from the study folder (the
# working folder), as a program sources it before its data part; nothing
# when the study has none yet.  The options as they were before, for
# .restore_options().
.source_study_setup <- function(env) {
  before <- options()
  f <- .study_setup_path()
  if (file.exists(f)) source(f, local = env, encoding = "UTF-8")
  invisible(before)
}

# The options as they were (`before`, options()): those changed since set
# back, and those the study's setup adds (the reports', tflspec's, the
# rounding cards uses) unset -- not a package's own, set as it loaded
.restore_options <- function(before) {
  now <- options()
  same <- intersect(names(before), names(now))
  back <- before[same[!vapply(same, function(k) identical(before[[k]], now[[k]]), TRUE)]]
  added <- setdiff(names(now), names(before))
  added <- added[grepl("^(rtfreporter|tflspec|tflplanner)[.]", added) |
                   added == "cards.round_type"]
  options(c(back, stats::setNames(rep(list(NULL), length(added)), added)))
  invisible(NULL)
}

# the line a preview run in a fresh R starts its code with: the same
.source_study_setup_line <- function(env = ".e") {
  f <- encodeString(.study_setup_path(), quote = "\"")
  sprintf("if (file.exists(%s)) source(%s, local = %s, encoding = \"UTF-8\")", f, f, env)
}

# the workbook, written with the study when it defines a listing or figure
# `was`: the listings and figures the file holds when it is known (the last
# save's, its fingerprint unchanged): compared with, not read (#274)
.save_lf <- function(p, root, was = NULL) {
  lf <- p$lf %||% .empty_lf()
  f <- file.path(root, study_layout()[["spec"]], .lf_file)
  out <- data.frame(file = character(), status = character(),
                    stringsAsFactors = FALSE)
  if (!sum(vapply(lf, nrow, 1L)) && !file.exists(f)) return(out)
  old <- if (!is.null(was)) {
    stats::setNames(lapply(.lf_sheet_names, function(sh)
      .normalize_lf_sheet(was[[sh]], sh)), .lf_sheet_names)
  } else if (file.exists(f)) tryCatch(stats::setNames(lapply(.lf_sheet_names,
    function(sh) .normalize_lf_sheet(.read_sheet_text(f, sh), sh)),
    .lf_sheet_names), error = function(e) NULL)
  new <- stats::setNames(lapply(.lf_sheet_names, function(sh)
    .normalize_lf_sheet(lf[[sh]], sh)), .lf_sheet_names)
  if (identical(old, new)) {
    out[1L, ] <- list(f, "unchanged")
  } else {
    writexl::write_xlsx(new, f)
    out[1L, ] <- list(f, "written")
  }
  out
}
