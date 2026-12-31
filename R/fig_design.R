# A figure report's picture: its size on the page and its preview.
#
# A figure is a report like a table: a template report (tflspec_v1/f_km
# ...) or a report of its own code, made in the same input screen.  Its
# preview runs the report's own program -- its data part and the plot it
# draws -- on the study's data, at its size on the page.

# the folder of the old figure files beside the spec (spec/figures/<id>.yml)
.fig_design_dir <- "figures"

# A figure report's list as the sheets carry it (`p$fig_designs`, by id:
# tflspec's sheets `figures`, tfl_sheets_from_spec() -- a figure of items:
# its template, data rows and content, read back by tfl_yaml_from_sheets()),
# kept as it is; NULL when the report has none
.fig_list <- function(x, output_id) {
  (x$fig_designs %||% list())[[output_id]]
}

# ... set (NULL drops it)
.set_fig_list <- function(x, output_id, d) {
  if (is.null(x$fig_designs)) x$fig_designs <- list()
  x$fig_designs[[output_id]] <- if (!is.null(d)) .fig_norm(unclass(d))
  x
}

# a list as kept: nothing unset, numbers as doubles, lists of single
# values as vectors -- the same, whether made here or read back from JSON
# or YAML
.fig_norm <- function(x) {
  if (is.list(x)) {
    x <- x[!vapply(x, function(v) is.null(v) || (is.atomic(v) && length(v) == 1L &&
                                                 (is.na(v) || identical(v, ""))), logical(1))]
    x <- lapply(x, .fig_norm)
    if (!is.null(names(x)) || !length(x)) return(x)
    scalar <- vapply(x, function(v) is.atomic(v) && length(v) == 1L, logical(1))
    if (all(scalar)) return(unlist(x))
    return(x)
  }
  if (is.integer(x)) as.numeric(x) else x
}

# The lists in the study's state (JSON): R code in one (tflspec::tfl_r(),
# YAML's `!r`) as JSON keeps it, list(`!r` = "code"), the code again when
# it is read
.fig_r_to_state <- function(x) {
  if (inherits(x, "tfl_r")) return(list(`!r` = as.character(x)[1L]))
  if (is.list(x)) {
    a <- attributes(x)
    x[] <- lapply(x, .fig_r_to_state)
    attributes(x) <- a
  }
  x
}
.fig_r_from_state <- function(x) {
  if (!is.list(x)) return(x)
  if (identical(names(x), "!r") && length(x) == 1L) return(tflspec::tfl_r(x[[1L]]))
  a <- attributes(x)
  x[] <- lapply(x, .fig_r_from_state)
  attributes(x) <- a
  x
}

.fig_designs_from_state <- function(x) {
  if (!length(x)) return(list())
  lapply(.fig_r_from_state(x), .fig_norm)
}

# A figure report's size on its page (tflspec::tfl_fig_page_size()): its
# report row's figure_width_in / figure_height_in -- inches, fit (the
# page's body), or blank: the figure's own size (.fig_native_size())
.fig_size_of <- function(x, output_id, fit = FALSE) {
  sp <- .spec_object_last(x, c(table_sheets(), report_sheets()),
                          unique(c(.study_keys$table, .study_keys$report)))
  # (`fit`: as wide as the page's body, whatever its own width)
  if (fit) sp$report$figure_width_in[sp$report$output_id %in% output_id] <- "fit"
  native <- .fig_native_size(x, output_id)
  tryCatch(tflspec::tfl_fig_page_size(sp, output_id, native = native),
           error = function(e) list(width_in = native[1L], height_in = native[2L],
                                    mode = c(width = "native", height = "native")))
}

# A figure's own size (inches): the size rtfreporter draws a plot at
# (6.5 x 4.5), for every figure; its report row says another
# (.fig_size_of())
.fig_native_size <- function(x, output_id) {
  c(6.5, 4.5)
}

# the dots per inch a figure is drawn at
.fig_dpi <- 300

# the size said in words (the program's comment, the sample's caption)
.fig_size_words <- function(sz, t = identity) {
  m <- sz$mode %||% c(width = "native", height = "native")
  w <- if (all(m == "native")) t(" (its own size)") else
    if (all(m == "fit")) t(" (the page's body)") else ""
  sprintf(t("%s x %s in%s"), sz$width_in, sz$height_in, w)
}

# the study's data, read as its programs read it
.study_data <- function(study, datasets) {
  x <- study$planner
  owd <- setwd(study$path)
  on.exit(setwd(owd), add = TRUE)
  # (the read lines use the study's helpers: blank_as_na())
  e <- new.env(parent = .helpers_env(globalenv()))
  out <- list()
  for (d in datasets) {
    code <- .read_dataset_lines(x, d)
    # a dataset that cannot be read (no file yet) is left out; readRDS()
    # warns before it fails, quietly here
    r <- tryCatch(suppressWarnings({
      eval(parse(text = code, encoding = "UTF-8"), envir = e)
      get(make.names(tolower(d)), envir = e)
    }), error = function(err) NULL)
    if (is.data.frame(r)) out[[toupper(d)]] <- r
  }
  out
}

#' Draw a figure report
#'
#' Runs the figure's program -- its data part, which draws the figure: a
#' template report's from its cards, a report of its own code from that
#' code -- on the study's data, as the official run will (the PNG in a
#' temporary folder, so nothing of the study changes), and gives the PNG at
#' its size on the page (step 4, Page and output) with the figure checks.
#'
#' @param study An `rtfstudy`.
#' @param output_id The figure.
#' @param max_px For the screen: at most this many pixels wide (the PNG is
#'   drawn at a lower dpi, same size); `NULL` draws it as saved.
#' @return A list: `png` (the file, `NULL` when it failed), `size` (its
#'   `width`, `height`, `units` and `dpi`), `problems` (the figure's ARD
#'   source), `warnings` (the figure checks and the plot's own warnings),
#'   `error` (`NULL` or the message), `code` (the program's lines run),
#'   `objects` (what the report's data rows made, each in short: see
#'   below).
#'
#'   `objects` is a list by the ids of the report's data rows and analysis
#'   items, each a list: `class`; for a data frame `rows`, `columns` and
#'   `head` (its first 6 rows), for anything else `text` (the first lines
#'   it prints).  Those made before an error are there.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (about 10 seconds: it makes the sample study, its ARD and the figure)
#' s <- save_study(create_sample_study(run = FALSE))
#' update_study_ard(s, "14.1.1")  # the ARD the figure reads
#' p <- preview_figure(s, "14.2.1")
#' p$png      # the picture, in a temporary folder
#' p$size     # its size on the page
#' }
#' options(old)
#' @export
preview_figure <- function(study, output_id, max_px = NULL) {
  .preview_figure(study, output_id, max_px)
}

# preview_figure(): the ARD it prints from is the study ARD's rows as they
# are (.fig_ard_rows()).  One way for every figure: the report's program,
# its data part, leaves the figure -- `content` (a template report's cards,
# a report of its own code), or `plot`
.preview_figure <- function(study, output_id, max_px = NULL) {
  # its size on the page (step 3)
  sz <- .fig_size_of(study$planner, output_id)
  # a preview for the screen: that size, fewer dots (much faster); the
  # size reported is still the saved one
  dpi <- .fig_dpi
  if (!is.null(max_px) && sz$width_in * dpi > max_px) dpi <- max(72, floor(max_px / sz$width_in))
  problems <- data.frame(part = character(), field = character(), problem = character(),
                         stringsAsFactors = FALSE)
  # its ARD: the rows of its source, in `ard`; their problems
  src <- tryCatch(.fig_ard_source(study$planner, output_id), error = function(e) list(kind = "none"))
  ap <- tryCatch(.fig_ard_problems(study, output_id), error = function(e) NULL)
  if (NROW(ap)) problems <- rbind(problems, ap[c("part", "field", "problem")])
  ard <- tryCatch(.fig_ard_rows(study, output_id), error = function(e) NULL)
  tmp <- tempfile("tflplanner-fig-")
  dir.create(tmp)
  owd <- setwd(tmp)
  on.exit(setwd(owd), add = TRUE)
  e <- new.env(parent = .helpers_env(globalenv()))
  # (the program's setup sets the study's options -- warn, the rounding,
  # the tokens: the app's as they were afterwards, as preview_listing()
  # leaves them)
  opts <- options()
  on.exit(.restore_options(opts), add = TRUE)
  # the days in a month ... as the study's setup sets them
  u <- .study_time_units(study$path)
  for (k in names(u)) assign(k, u[[k]], envir = e)
  warns <- character()
  # the report's own program, its data part (the data rows: their objects,
  # the fits and values of its analysis items, the figure), run from the
  # study folder; the ARD it reads is the preview's
  dl <- tryCatch(.with_study_code(.report_program(study$planner, output_id, part = "data", todo = FALSE)),
                 error = function(e) e)
  err <- if (inherits(dl, "error")) {
    paste(tr("The figure's program could not be written:"), conditionMessage(dl))
  } else if (!length(dl)) {
    tr("The figure has no program yet: choose its template or write its code in the content step.")
  }
  if (inherits(dl, "error")) dl <- character()
  # (kept up to the line that draws it at its size: made below, at the preview's)
  k <- grep("^(content|plot) <- fig_sized[(]", dl)
  if (length(k)) dl <- dl[seq_len(k[1L] - 1L)]
  # an ARD the program reads that has no rows yet (not made, or a run that
  # stopped half way): said so, not as the first statistic it misses
  no_ard <- if (src$kind %in% c("own", "table") && !NROW(ard) &&
                any(grepl("read_ard(", dl, fixed = TRUE))) {
    sprintf(tr("The ARD of %s has no rows yet: make it (step %s, or an official run in Runs)."),
            src$id, .step_no("ard"))
  }
  grDevices::pdf(NULL)
  dev <- grDevices::dev.cur()
  on.exit(if (dev %in% grDevices::dev.list()) grDevices::dev.off(dev),
          add = TRUE)
  if (is.null(err)) {
    ard_now <- ard
    assign("read_ard", function(...) ard_now, envir = e)
    assign("ard_fingerprint", function(...) NA_character_, envir = e)
    setwd(study$path)
    err <- tryCatch({
      withCallingHandlers(suppressMessages(eval(parse(text = dl, encoding = "UTF-8"), envir = e)),
                          warning = function(w) {
                            warns <<- c(warns, conditionMessage(w))
                            invokeRestart("muffleWarning")
                          })
      NULL
    }, error = function(err0) conditionMessage(err0), finally = setwd(tmp))
  }
  # (the figure it leaves: `content`, else `plot`)
  fig <- if (is.null(err)) {
    Find(function(g) inherits(g, "ggplot"),
         lapply(c("content", "plot"), get0, envir = e, inherits = FALSE))
  }
  if (is.null(err) && is.null(fig)) {
    err <- tr("The figure's program draws no figure (`content` or `plot`, a ggplot).")
  }
  png <- NULL
  if (is.null(err)) {
    # (the program's own figure, as it draws it: saved here at the
    # preview's size, for the checks and the PNG)
    err <- tryCatch({
      dir.create("output", showWarnings = FALSE)
      fp <- file.path("output", paste0(output_id, ".png"))
      ggplot2::ggsave(fp, fig, width = sz$width_in, height = sz$height_in, dpi = dpi, units = "in")
      png <- normalizePath(file.path(tmp, fp), winslash = "/")
      NULL
    }, error = function(err0) conditionMessage(err0))
  }
  if (!is.null(err) && !is.null(no_ard)) err <- paste(no_ard, err)
  if (is.null(err)) {
    chk <- tryCatch({
      w <- character()
      withCallingHandlers(tflspec::tfl_check_fig(fig, quiet = TRUE),
                          warning = function(w0) {
                            w <<- c(w, conditionMessage(w0))
                            invokeRestart("muffleWarning")
                          })
      w
    }, error = function(err0) character())
    warns <- c(warns, chk)
  }
  warns <- unique(warns[!grepl("was built under R version", warns)])
  size <- if (!is.null(png)) {
    list(width = sz$width_in, height = sz$height_in, units = "in", dpi = .fig_dpi)
  }
  list(png = png, size = size, problems = problems, warnings = warns,
       error = err, code = dl,
       # (the ARD's own problems and the rows they were read from)
       ard_problems = ap, ard_rows = ard,
       objects = .fig_objects_glance(e, tryCatch({
         sp <- .code_spec(study$planner)
         .report_object_ids(tflspec::tfl_resolve_output(sp$outputs[[output_id]], sp$study))
       }, error = function(e) character())))
}

# The objects a report's data leave, by the ids of its (resolved) data rows
# and analysis items, in their order
.report_object_ids <- function(o) {
  ids_of <- function(x) {
    if (!is.list(x) || !length(x) || !is.null(names(x))) return(character())
    unlist(lapply(Filter(is.list, x), function(r) as.character(r[["id"]] %||% character())[1L]))
  }
  unique(c(ids_of(o[["data"]]), ids_of(o[["ard"]][["analysis_data"]]), ids_of(o[["analysis"]])))
}

# Each object in short, as the preview keeps it (not the object: a data
# frame's first rows, the first lines anything else prints)
.fig_objects_glance <- function(env, names) {
  names <- names[vapply(names, exists, NA, envir = env, inherits = FALSE)]
  lapply(stats::setNames(names, names), function(nm) {
    x <- get(nm, envir = env, inherits = FALSE)
    if (is.data.frame(x)) {
      return(list(class = "data frame", rows = nrow(x), columns = names(x),
                  head = as.data.frame(utils::head(x, 6L))))
    }
    out <- tryCatch(utils::capture.output(print(x)), error = function(e) conditionMessage(e))
    list(class = class(x)[1L], text = utils::head(out, 12L))
  })
}
