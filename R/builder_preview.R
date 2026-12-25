# The table builder's ARD card summary and the preview of the table as it
# will print.  Split from builder.R (no code change).

# The ARD's line (ard_card_summary()): folded, its small table when
# opened and, with `all`, the whole normalized ARD on a button
# (ard_card_all) -- above a code report's tabs, in a template report's
# analysis result (#1290: the ARD itself below, no button)
.ard_card_ui <- function(card, t = tr, all = TRUE) {
  if (is.null(card$rows)) return(shiny::div(class = "rp-ard-card text-muted", card$line))
  r <- card$rows
  shiny::tags$details(
    class = "rp-ard-card",
    shiny::tags$summary(card$line),
    shiny::tags$table(
      shiny::tags$thead(shiny::tags$tr(lapply(
        t(c("Role", "Variable", "Kind", "Levels / statistics", "Label")), shiny::tags$th))),
      shiny::tags$tbody(lapply(seq_len(nrow(r)), function(i) shiny::tags$tr(
        shiny::tags$td(r$role[i]), shiny::tags$td(shiny::tags$code(r$variable[i])),
        shiny::tags$td(r$kind[i]), shiny::tags$td(r$detail[i]),
        shiny::tags$td(if (is.na(r$label[i])) "" else r$label[i]))))),
    if (all) .btn("ard_card_all", t("Show the whole normalized ARD"),
                  class = "btn-sm btn-outline-secondary mb-1"))
}

# What a report's ARD holds, as the builder's card says it (#343): `meta`
# is ard_info()'s (the keys, the variables and their statistics, when it
# was read); `page_by`: the layout's page variables.  `line`: the one-line
# summary; `rows`: role, variable, kind, the levels or statistics, the
# label (NULL with no meta).  `tr`: the app's translation.
ard_card_summary <- function(meta, page_by = character(), tr = function(x) x) {
  if (is.null(meta) || (!length(meta$by) && !NROW(meta$variables))) {
    return(list(line = tr("ARD: not made yet (Update preview makes it)"),
                rows = NULL))
  }
  cut <- function(x, k) if (length(x) > k) c(utils::head(x, k), "\u2026") else x
  levels_of <- function(l) {
    l <- as.character(l)
    if (!length(l)) return("")
    sprintf(tr("%d levels: %s"), length(l), paste(cut(l, 4L), collapse = ", "))
  }
  by <- meta$by
  hier <- setdiff(meta$hierarchy %||% character(), page_by)
  v <- meta$variables
  if (is.null(v)) v <- data.frame(variable = character(), kind = character())
  v <- v[!v$variable %in% c(by, hier, page_by), , drop = FALSE]
  n_cat <- sum(v$kind %in% "categorical")
  n_con <- sum(v$kind %in% "continuous")
  st <- unique(stats::na.omit(as.character(meta$stats %||% character())))
  when <- meta$fetched %||% NULL
  parts <- c(
    if (length(by)) sprintf(tr("columns %s (%s groups)"), paste(by, collapse = " \u00d7 "),
                            paste(lengths(meta$keys[by]), collapse = " \u00d7 ")),
    if (length(page_by)) sprintf(tr("pages %s"), paste(page_by, collapse = ", ")),
    if (length(hier)) sprintf(tr("rows %s"), paste(hier, collapse = " \u203a ")),
    # a hierarchy table with no analysis variable says nothing of them
    if (nrow(v) || !length(hier))
      sprintf(tr("%d variables (%d categorical, %d continuous)"), nrow(v), n_cat, n_con),
    if (length(st)) sprintf(tr("statistics %s"), paste0(
      paste(utils::head(st, 6L), collapse = ", "), if (length(st) > 6L) " \u2026")),
    if (!is.null(when) && !all(is.na(when)))
      sprintf(tr("read %s"), format(as.POSIXct(when), "%m/%d %H:%M")))
  line <- paste0("ARD: ", paste(parts, collapse = " | "))
  row <- function(role, var, kind, detail, label = NA_character_) {
    data.frame(role = role, variable = var, kind = kind, detail = detail,
               label = label, stringsAsFactors = FALSE)
  }
  lab <- function(x) {
    if (!"label" %in% names(v)) return(NA_character_)
    l <- v$label[match(x, v$variable)]
    if (is.na(l) || identical(l, x)) NA_character_ else l
  }
  rows <- c(
    lapply(by, function(k) row(tr("column"), k, tr("group"), levels_of(meta$keys[[k]]))),
    lapply(page_by, function(k) row(tr("page split"), k, tr("group"), levels_of(meta$keys[[k]]))),
    lapply(hier, function(k) row(tr("row: hierarchy"), k, tr("hierarchy"),
                                 levels_of(meta$keys[[k]]))),
    lapply(seq_len(nrow(v)), function(i) {
      cont <- identical(v$kind[i], "continuous")
      det <- if (cont) gsub(" | ", ", ", v$stats[i] %||% "", fixed = TRUE) else
        levels_of(.split_list(v$levels[i] %||% NA_character_))
      row(tr("row: variable"), v$variable[i],
          tr(if (cont) "continuous" else "categorical"), det, lab(v$variable[i]))
    }))
  list(line = line, rows = do.call(rbind, rows))
}

# ------------------------------------------------------------ preview

#' The table as it will print
#'
#' Plans the report's table from the definition as it stands (saved or
#' not) and the report's normalized data, and gives its pages -- what
#' [tflspec::tfl_report()] lays out -- or an HTML rendering of them.
#'
#' With a study's spec, the definition is the report resolved -- its
#' template chain and the study's copy of its series (its stub, cells,
#' blanks, columns and column header) -- planned as its program plans it
#' ([tflspec::tfl_content_run()], without its data steps: `data` is
#' normalized); a planner with no spec plans it from its sheets.
#'
#' @param x An `tflplanner`.
#' @param output_id The report.
#' @param data Its normalized data (`ard_data()`).
#' @return A list of `rtftable` pages.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: it writes the study's spec files)
#' s <- create_sample_study(run = FALSE)
#' s <- save_study(s)
#' invisible(update_study_ard(s, "T-14-1-1"))  # the report's ARD, made by its program
#' ard <- rtfreporter::normalize_ard(study_ard(s, "T-14-1-1"))
#' pages <- preview_pages(s$planner, "T-14-1-1", ard)
#' head(pages[[1]]$data)
#' }
#' options(old)
#' @export
preview_pages <- function(x, output_id, data) {
  # a planner with a spec: the report as its program plans it (#964)
  r <- .preview_spec_output(x, output_id)
  if (!is.null(r)) return(.preview_spec_pages(r, data))
  # (no spec -- a new study not yet saved, the company standards: the sheets)
  sheets <- lapply(x$sheets[table_sheets()], function(d) {
    d <- d[is.na(d$output_id) | d$output_id == output_id, , drop = FALSE]
    if (all(is.na(d$note))) d$note <- NULL
    d
  })
  st <- x$study["rounding"]
  sheets$study <- if (!is.na(st)) st
  sheets$codelists <- .codelists_of_reports(sheets$codelists)
  spec <- tflspec::tfl_table_spec(sheets)
  plan <- rtfreporter::plan_cells(tflspec::tfl_table_plan(data, spec, output_id),
                                  notes = FALSE)
  .preview_plan_pages(plan)
}

# A table's plan as the preview's pages: what plan_apply() lays out, with
# what the column header's tokens hold here (attr "header_tokens": the
# builder's insert chips) and the populations a header's {n} can say (attr
# "n_candidates", for the builder's choice)
.preview_plan_pages <- function(plan) {
  res <- suppressMessages(rtfreporter::plan_apply(plan))
  # a plan with no layout gives its table, not pages: one page of it
  if (is.data.frame(res)) {
    res <- list(structure(list(data = res, col_header = list(names(res)),
                               blank_rows = integer()),
                          class = "rtftable"))
  }
  if (inherits(res, "rtftable")) res <- list(res)
  attr(res, "header_tokens") <- tryCatch(rtfreporter::plan_header_tokens(plan),
                                         error = function(e) NULL)
  attr(res, "n_candidates") <- tryCatch(rtfreporter::plan_n_candidates(plan),
                                        error = function(e) NULL)
  res
}

# The report as the preview of its table plans it when the planner has a
# spec (.code_spec(): a view ahead of it bridged): resolved on its template
# chain and the study's copy of its series -- its stub, its cells, its
# blanks, its columns and column header are the series' since tflspec#1078,
# no study row of the sheets -- with its data steps left out
# (normalize_ard(), the Rework, its own data code): the preview's `data` is
# the normalized data, as tflspec writes the plan of a table normalized in
# its data part.  NULL -- the sheets plan it -- with no spec, a report the
# spec has not, or a content of its own code.  A definition that does not
# hold stops, with tflspec's words.
.preview_spec_output <- function(x, output_id) {
  sp <- tryCatch(.code_spec(x), error = function(e) NULL)
  o <- sp$outputs[[output_id]]
  if (is.null(o) || !identical(o$kind, "table") || inherits(o$content, "tfl_r")) return(NULL)
  r <- .resolved_last(o, sp$study)
  if (!is.list(r$content) || inherits(r$content, "tfl_r")) return(NULL)
  r$content <- Filter(function(it) !is.list(it) ||
                        !identical(sub("^.*::", "", it$fn %||% ""), "normalize_ard"), r$content)
  r$data$steps <- NULL
  r$data$code <- NULL
  # (the study's rounding: its programs' setup option, no item of the report)
  attr(r, "preview_study") <- sp$study
  r
}

# The study's rounding for what the calling function runs, as its programs'
# setup sets it (`rtfreporter.rounding` and `cards.round_type`), put back
# when the caller ends: the screen's numbers are the RTF's (`rounding: sas`
# gives 15 of 48 as 31.3, R's rule 31.2).  No study spec: nothing is set.
.local_study_rounding <- function(study, env = parent.frame()) {
  if (!is.list(study)) return(invisible(NULL))
  old <- tryCatch(tflspec::.study_rounding_option(study), error = function(e) NULL)
  if (length(old)) withr::defer(options(old), envir = env)
  invisible(old)
}

# Its pages: the content run on the normalized data
# (tflspec::tfl_content_run()), under the study's rounding
.preview_spec_pages <- function(r, data) {
  .local_study_rounding(attr(r, "preview_study"))
  plan <- suppressMessages(tflspec::tfl_content_run(r, data))
  res <- .preview_plan_pages(plan)
  # (no column header of its own: the columns' names, as the RTF prints them)
  for (i in seq_along(res)) {
    if (is.null(res[[i]]$col_header)) res[[i]]$col_header <- list(names(res[[i]]$data))
  }
  res
}

# The table's data for the preview from its ARD as read (ard_raw(), #428):
# normalized here with normalize_ard()'s arguments as the report's item
# says them now -- the overall row, the hierarchy, the stack -- so a change
# of them shows without making the ARD again.  The same call the program
# writes (its plan's pipe); NULL when the report has no such item.
.preview_normalized <- function(x, output_id, ard) {
  its <- builder_items(x, output_id)
  it <- Filter(function(i) identical(i$fn, "normalize_ard"), its)
  args <- if (length(it)) it[[1L]]$args %||% list() else list()
  txt <- tflspec::tfl_args_to_r("normalize_ard", args)
  call <- if (length(txt) && nzchar(txt)) paste0("rtfreporter::normalize_ard(.ard, ", txt, ")") else
    "rtfreporter::normalize_ard(.ard)"
  eval(parse(text = call), envir = list2env(list(.ard = ard), parent = baseenv()))
}

# The insert chips' labels: a token and what it holds here
# ("{n} = 86 / 84 / 84"); the token alone when the preview has not said
header_token_labels <- function(choices, tokens = NULL) {
  if (is.null(tokens) || !nrow(tokens)) return(stats::setNames(choices, choices))
  lab <- vapply(choices, function(tk) {
    k <- match(tk, tokens$token)
    # ({n} under two column variables: another number on each line)
    if (is.na(k) || !isTRUE(tokens$resolved[k]) || (tk == "{n}" && "{col2}" %in% choices)) return(tk)
    v <- unlist(tokens$values[[k]], use.names = FALSE)
    v <- v[!is.na(v)]
    if (!length(v)) return(tk)
    if (length(v) > 4L) v <- c(utils::head(v, 4L), "\u2026")
    paste(tk, "=", paste(v, collapse = " / "))
  }, "")
  stats::setNames(choices, lab)
}

# The lines of a report's header / titles / footnotes / footer: its own,
# and the study defaults for the lines it has not (by line number).
.page_lines <- function(x, sheet, output_id) {
  # the report's own over its pattern's over Standard's; a "(none)" line
  # prints nothing (the line of that number below is left out)
  d <- page_lines_from(x, sheet, output_id)
  d <- d[!d$omitted, setdiff(names(d), c("from", "omitted")), drop = FALSE]
  rownames(d) <- NULL
  d
}

# The lines of a band as the report will print them: the report's own over
# its template's chain and the study's copy of its series, from the spec the
# program is written from (.pgs_lines(), as step 4's form reads them; the
# sheets hold reports only, so .page_lines() alone has no template's header).
# Without a study spec, the sheets' (.page_lines())
.page_sample_lines <- function(x, sheet, output_id) {
  sp <- tryCatch(.code_spec(x), error = function(e) NULL)
  if (!is.null(sp$outputs[[output_id]])) {
    sp$style_edits <- x$style_edits
    d <- tryCatch(.pgs_lines(sp, output_id, sheet), error = function(e) NULL)
    if (!is.null(d)) return(d[!d$omitted, c("line", .toc_cells), drop = FALSE])
  }
  .page_lines(x, sheet, output_id)
}

# A page's sample in HTML: each line in three parts (left, centre, right),
# the {PLACEHOLDERS} filled as a first page would have them.
.page_sample_html <- function(x, output_id, study_id, body, program = "",
                              root = NULL) {
  # the report's tokens, as its program gives them ({OUTPUT_LABEL} ...;
  # the study's, {STUDY_ID} {COMPANY} ..., from its spec: canon 12-01)
  tok <- tryCatch(tflspec::tfl_report_tokens(
    .spec_object_last(x, c(table_sheets(), report_sheets()),
                      unique(c(.study_keys$table, .study_keys$report))),
    output_id, study = if (inherits(x$spec$study, "tfl_study_spec")) x$spec$study),
    error = function(e) character())
  # (with a study spec, as the report's program gives them: the study's page
  # and the template's chain say some -- {COMPANY}, {OUTPUT_LABEL} ...)
  run <- tryCatch({
    sp <- .code_spec(x)
    r <- .resolved_last(sp$outputs[[output_id]], sp$study)
    tflspec::tfl_report_tokens(r, study = sp$study)
  }, error = function(e) NULL)
  if (length(run)) tok <- c(run, tok[!names(tok) %in% names(run)])
  # a study with no STUDY_ID token: its id, as before
  if (is.na(tok["STUDY_ID"]) || !nzchar(tok[["STUDY_ID"]])) {
    tok <- tok[names(tok) != "STUDY_ID"]
  }
  rx <- "\\{[A-Z][A-Z0-9_]*\\}"
  # the page's heading ({PAGE_HEADING}) depends on the data, so the sample shows
  # none: a title line of only that is left out, as an empty one is
  tok[["PAGE_HEADING"]] <- ""
  # a line whose tokens are all empty, the rest blanks or brackets, is not
  # printed (rtfreporter's drop_empty_rows)
  empty <- function(cells) {
    txt <- paste(cells[!is.na(cells)], collapse = " ")
    m <- regmatches(txt, gregexpr(rx, txt))[[1L]]
    nm <- substr(m, 2L, nchar(m) - 1L)
    length(m) && all(nm %in% names(tok)) && !any(nzchar(trimws(tok[nm]))) &&
      !nzchar(gsub("[][[:space:]<>():;,.|/-]", "", gsub(rx, "", txt)))
  }
  prog <- .preview_program(program, root)
  fill <- function(s) {
    if (is.na(s)) return("")
    for (k in names(tok)) s <- gsub(paste0("{", k, "}"), tok[[k]], s, fixed = TRUE)
    s <- gsub("{PAGE}", "1", s, fixed = TRUE)
    s <- gsub("{TOTAL_PAGES}", "N", s, fixed = TRUE)
    s <- gsub("{STUDY_ID}", study_id, s, fixed = TRUE)
    # the longer tokens first: {PROGRAM_FULL} is never read as {PROGRAM}
    s <- gsub("{PROGRAM_FULL}", prog[["full"]], s, fixed = TRUE)
    s <- gsub("{PROGRAM_NAME}", prog[["name"]], s, fixed = TRUE)
    s <- gsub("{PROGRAM_DIR}", prog[["dir"]], s, fixed = TRUE)
    s <- gsub("{PROGRAM}", program %||% "", s, fixed = TRUE)
    s <- gsub("{DATETIME}", format(Sys.time(), "%Y-%m-%d %H:%M"), s, fixed = TRUE)
    s <- gsub("{output_id}", output_id, s, fixed = TRUE)
    s
  }
  block <- function(sheet, cls) {
    d <- .page_sample_lines(x, sheet, output_id)
    for (k in .toc_cells) if (!k %in% names(d)) d[[k]] <- rep(NA_character_, nrow(d))
    d <- d[!vapply(seq_len(nrow(d)), function(i)
      empty(unlist(d[i, .toc_cells])), NA), , drop = FALSE]
    if (!nrow(d)) return(NULL)
    lapply(seq_len(nrow(d)), function(i) htmltools::div(
      class = paste("rp-page-line", cls),
      htmltools::span(class = "l", fill(d$left[i])),
      htmltools::span(class = "c", fill(d$center[i])),
      htmltools::span(class = "r", fill(d$right[i]))))
  }
  land <- .preview_landscape(x, output_id)
  htmltools::div(
    class = paste("rp-page", if (land) "rp-landscape" else "rp-portrait"),
    htmltools::tags$style(htmltools::HTML("
      .rp-page { border: 1px solid #ccc; padding: .6rem .8rem; font-size: .7rem;
                 font-family: 'Courier New', monospace; background: #fff; }
      .rp-page-wrap { overflow-x: auto; max-width: 100%; }
      .rp-page-wrap .rp-page { box-sizing: border-box; }
      .rp-page-wrap .rp-page-body { overflow-x: visible; }
      .rp-page-full .rp-page { zoom: 1 !important; }
      .rp-page.rp-landscape { width: 60rem; }
      .rp-page.rp-portrait { width: 46rem; }
      .rp-page-line { display: grid; grid-template-columns: 1fr auto 1fr; gap: .5rem; }
      .rp-page-line .c { text-align: center; } .rp-page-line .r { text-align: right; }
      .rp-page-body { margin: .5rem 0; overflow-x: auto; }
      .rp-page-foot { border-top: 1px solid #ddd; margin-top: .4rem; padding-top: .2rem; }")),
    block("header", "head"),
    block("titles", "title"),
    htmltools::div(class = "rp-page-body", body),
    block("footnotes", "note"),
    htmltools::div(class = "rp-page-foot", block("footer", "foot")))
}

# The program tokens of the page sample (as rtfreporter fills them):
# {PROGRAM_FULL} is the report's program in the study folder, made absolute
# -- what a run from the study folder prints; an official run's copy is
# under runs/<date_time>_all/, which the sample cannot know -- with the
# system's separator; with no study, the program as given
.preview_program <- function(program, root = NULL) {
  program <- program %||% ""
  if (is.na(program) || !nzchar(program)) return(c(full = "", name = "", dir = ""))
  rel <- program
  full <- program
  if (!is.null(root) && length(root) == 1L && !is.na(root) && nzchar(root)) {
    rel <- file.path(study_layout()[["programs_tfl"]], program)
    full <- file.path(normalizePath(root, winslash = "/", mustWork = FALSE), rel)
    if (.Platform$OS.type == "windows") full <- gsub("/", "\\\\", full)
  }
  c(full = full, name = basename(program), dir = dirname(rel))
}

# Is the report's page landscape?  With a spec, its page resolved (its own,
# its template chain's, the study's copy of its series: no study row of the
# page sheet since tflspec#1078, #964); with none, or a page that says no
# orientation there, the page sheet's rows
.preview_landscape <- function(x, output_id) {
  sp <- tryCatch(.code_spec(x), error = function(e) NULL)
  o <- sp$outputs[[output_id]]
  if (!is.null(o)) {
    r <- tryCatch(.resolved_last(o, sp$study), error = function(e) NULL)
    ori <- if (is.list(r$page) && is.list(r$page$rtf_page)) r$page$rtf_page$orientation
    if (is.character(ori) && length(ori) == 1L && !is.na(ori)) {
      return(identical(tolower(ori), "landscape"))
    }
  }
  pg <- rbind(sheet_rows(x, "page", output_id), inherited_rows(x, "page", output_id))
  any(tolower(pg$orientation) %in% "landscape")
}

# The longest line of each column over the pages shown (its cells and its
# plain header cells), in characters; NULL when the pages do not have the
# same columns
.pv_shared_widths <- function(pages) {
  if (!length(pages)) return(NULL)
  nc <- vapply(pages, function(pg) ncol(pg$data) %||% 0L, 1L)
  if (any(nc != nc[[1L]]) || !nc[[1L]]) return(NULL)
  longest <- function(x) {
    x <- as.character(unlist(x))
    x <- x[!is.na(x)]
    if (!length(x)) return(0L)
    max(nchar(unlist(strsplit(x, "\n", fixed = TRUE)), type = "width"), 0L)
  }
  w <- integer(nc[[1L]])
  for (pg in pages) {
    for (k in seq_len(nc[[1L]])) w[k] <- max(w[k], longest(pg$data[[k]]))
    for (line in pg$col_header) {
      spans <- is.list(line) && length(line) &&
        all(vapply(line, function(x) is.list(x) && !is.null(x$from), NA))
      if (spans) next
      line <- as.list(line)
      for (k in seq_len(min(length(line), nc[[1L]]))) w[k] <- max(w[k], longest(line[[k]]))
    }
  }
  w
}

# The preview table's <colgroup> and width: the report's widths
# (`col_rel_width`, as the RTF is laid out) over the card's width, else the
# pages' longest lines; NULL when there is no column.  Never narrower than
# the pages' longest lines: a narrow card (1100 px) scrolls the table, it
# does not wrap a value ("73 (93.6" / ")") or cut a column (#1186)
.pv_colgroup <- function(rel, n, fallback) {
  if (!n) return(NULL)
  col <- function(w) htmltools::tags$col(style = paste0("width: ", w, ";"))
  if (is.numeric(rel) && length(rel) == n && all(is.finite(rel)) && all(rel > 0)) {
    least <- if (!is.null(fallback) && length(fallback) == n) {
      sprintf("max(36em, calc(%dch + %dpx))", sum(as.integer(fallback)), 12L * n)
    } else "36em"
    return(list(group = htmltools::tags$colgroup(lapply(
      sprintf("%.3f%%", rel / sum(rel) * 100), col)),
      style = sprintf("width: 100%%; min-width: %s;", least)))
  }
  if (is.null(fallback) || length(fallback) != n) return(NULL)
  w <- sprintf("calc(%dch + 12px)", as.integer(fallback))
  list(group = htmltools::tags$colgroup(lapply(w, col)),
       style = sprintf("width: calc(%dch + %dpx);", sum(as.integer(fallback)), 12L * n))
}

# Each page's heading where the RTF prints one (plan_paginate_group(heading = ,
# heading_at = ): "Parameter: Hemoglobin (g/L)"): the page's name, without the
# "...2" that keeps the names of a value's further pages apart; NULL: none
.pv_page_headings <- function(pages) {
  lapply(seq_along(pages), function(i) {
    at <- attr(pages[[i]], "rtf_heading_at", exact = TRUE)
    nm <- names(pages)[i]
    if (!length(at) || !length(nm) || is.na(nm)) return(NULL)
    nm <- sub("[.]{3}[0-9]+$", "", nm)
    if (nzchar(nm)) nm
  })
}

#' @rdname preview_pages
#' @noRd
preview_html <- function(pages, max_pages = 3L, align = "center", body_in = NULL) {
  # the columns' widths the pages share, so that page 1 and page 2 line up
  # (a page by itself would size its columns to its own rows)
  fallback <- .pv_shared_widths(pages[seq_len(min(length(pages), max_pages))])
  one <- function(pg, i) {
    d <- pg$data
    blank_after <- attr(d, "rtf_blank_rows") %||% pg$blank_rows %||%
      integer()
    stub <- attr(d, "rtf_stub_src")
    val <- function(v) if (is.na(v)) "" else as.character(v)
    text <- function(x) htmltools::HTML(gsub("\n", "<br>", htmltools::htmlEscape(
      val(x)), fixed = TRUE))
    # a header cell's own look, as the RTF prints it: bold, a rule above or
    # below it (the builder's "underline"), its alignment
    look <- function(x) {
      line <- function(b) !is.null(b) && !identical(b$style, "none")
      css <- c(if (isTRUE(x$bold)) "font-weight: bold;",
               if (line(x$border$top)) "border-top: 1px solid #333;",
               if (line(x$border$bottom)) "border-bottom: 1px solid #333;",
               if (!is.null(x$align) && x$align %in% c("left", "center", "right"))
                 paste0("text-align: ", x$align, ";"))
      if (length(css)) paste(css, collapse = " ")
    }
    head <- lapply(pg$col_header, function(line) {
      # a line of spanning cells (list(from, to, label)): each over its
      # columns, the columns no cell covers left empty
      spans <- is.list(line) && length(line) &&
        all(vapply(line, function(x) is.list(x) && !is.null(x$from), NA))
      if (spans) {
        cells <- list()
        at <- 1L
        for (x in line[order(vapply(line, function(x) as.integer(x$from), 1L))]) {
          from <- as.integer(x$from)
          to <- as.integer(x$to %||% x$from)
          while (at < from) {
            cells <- c(cells, list(htmltools::tags$th(
              class = if (at == 1L) "rp-pv-stub" else "rp-pv-val")))
            at <- at + 1L
          }
          cells <- c(cells, list(htmltools::tags$th(
            colspan = to - from + 1L,
            class = if (from == 1L) "rp-pv-stub" else "rp-pv-val rp-pv-span",
            style = look(x),
            text(x$label %||% ""))))
          at <- to + 1L
        }
        return(htmltools::tags$tr(cells))
      }
      htmltools::tags$tr(lapply(seq_along(line), function(k)
        htmltools::tags$th(
          class = if (k == 1L) "rp-pv-stub" else "rp-pv-val",
          text(line[[k]]))))
    })
    blank <- htmltools::tags$tr(class = "rp-pv-blank",
                                htmltools::tags$td(colspan = ncol(d),
                                                   htmltools::HTML("&nbsp;")))
    body <- list()
    if (0L %in% blank_after) body <- c(body, list(blank))
    for (r in seq_len(nrow(d))) {
      group <- !is.null(stub) && is.na(stub[r])
      body <- c(body, list(htmltools::tags$tr(
        class = if (group) "rp-pv-group",
        lapply(seq_len(ncol(d)), function(k) htmltools::tags$td(
          class = if (k == 1L) {
            if (!is.null(stub) && !group) "rp-pv-stub rp-pv-indent" else
              "rp-pv-stub"
          } else "rp-pv-val",
          val(d[r, k]))))))
      if (r %in% blank_after) body <- c(body, list(blank))
    }
    cols <- .pv_colgroup(pg$col_rel_width, ncol(d), fallback)
    # (the page's body width known, inches: the table as wide as it prints,
    # its lines broken where the RTF breaks them -- shrunk to the pane by
    # .fit_js, #1203 G5)
    if (!is.null(cols) && is.numeric(body_in) && length(body_in) == 1L &&
        is.finite(body_in) && body_in > 0) {
      cols$style <- sprintf("width: %.2fin; min-width: %.2fin;", body_in, body_in)
    }
    htmltools::tagList(
      if (length(pages) > 1L) htmltools::div(
        class = "rp-pv-page", sprintf("%d / %d", i, length(pages))),
      if (!is.null(heads[[i]])) htmltools::div(class = "rp-pv-heading", heads[[i]]),
      # (wider than the card: it scrolls, it is not cut)
      htmltools::div(
        class = "rp-pv-wrap",
        htmltools::tags$table(
          class = paste(c("rp-pv", if (identical(align, "left")) "rp-pv-left",
                          if (!is.null(cols)) "rp-pv-fixed"), collapse = " "),
          style = cols$style,
          cols$group,
          htmltools::tags$thead(head), htmltools::tags$tbody(body))))
  }
  n <- min(length(pages), max_pages)
  heads <- .pv_page_headings(pages[seq_len(n)])
  htmltools::tagList(lapply(seq_len(n), function(i) one(pages[[i]], i)))
}

# A table of records (its content reads records, tflspec::tfl_content_source()), a listing (its records
# the `data:` row it prints, spec 9-3), one with parts
# (plan_append()), or one from a template: its pages are its content run on
# the objects its program makes -- `data` its records, `ard` the report's ARD
# as read -- not the ARD's sheets (a template's items are not in them: the
# sheets hold the study's defaults).  FALSE for the others.
.preview_by_content <- function(x, output_id) {
  sp <- tryCatch(.code_spec(x), error = function(e) NULL)
  o <- sp$outputs[[output_id]]
  if (is.null(o) || inherits(o$content, "tfl_r")) return(FALSE)
  # (a report that names its kind's style is no template report, PR-3b)
  .names_template(o, sp$study$dir) || identical(tflspec::tfl_content_source(o)$kind, "records") ||
    any(vapply(o$content %||% list(), function(it) identical(it$fn, "plan_append"), NA))
}

# The objects a table's content reads but its ARD, for the preview: its
# data code (.table_objects_code()) run in the study's folder -- its
# records as `data`, a part's from a dataset by its name; an empty list
# when its rows are all the ARD's
.preview_records <- function(x, output_id, study_dir) {
  sp <- .code_spec(x)
  o <- sp$outputs[[output_id]]
  dc <- if (!is.null(o)) .table_objects_code(o, sp$study) else list()
  if (!length(dc)) return(list())
  old <- setwd(study_dir)
  on.exit(setwd(old), add = TRUE)
  # as a program runs under the study's setup: the functions it calls
  # (order_levels() ... from the study's own programs/study_helpers.R, else
  # tflspec's) and the packages it attaches, the app's session left as it is
  env <- new.env(parent = .ard_program_env(sp$study))
  .source_study_helpers(env, study_dir)
  eval(parse(text = unlist(dc, use.names = FALSE), keep.source = FALSE), envir = env)
  # (a plain data frame: the plan reads columns it may not have by `$`)
  lapply(mget(names(dc), envir = env), as.data.frame)
}

# The study's own programs/study_helpers.R run in `env` (what its setup
# sources); none there: tflspec's helpers, already in the parents, stand.
# A file that stops is said as such, not as the data code's error
.source_study_helpers <- function(env, study_dir) {
  f <- file.path(study_dir, .study_helpers_path())
  if (!file.exists(f)) return(invisible(env))
  tryCatch(sys.source(f, envir = env, keep.source = FALSE),
           error = function(e) stop(sprintf("%s stopped: %s", .study_helpers_path(),
                                            conditionMessage(e)), call. = FALSE))
  invisible(env)
}

# Its pages: the report resolved, its content run (tflspec::tfl_content_run())
# on `objects` (data, ard), then laid out as preview_pages() does
.preview_content_pages <- function(x, output_id, objects) {
  sp <- .code_spec(x)
  .local_study_rounding(sp$study)
  r <- .resolved_last(sp$outputs[[output_id]], sp$study)
  # (a table with no records of its own and no parts -- a template's -- reads
  # the ARD itself, as its program does: not a list of objects)
  objects_for <- function(r) {
    own <- identical(tflspec::tfl_content_source(r)$kind, "records") ||
      any(vapply(r$content %||% list(), function(it) identical(it$fn, "plan_append"), NA))
    if (!own && !is.null(objects$ard)) objects$ard else objects
  }
  # A part that stops the table (whatever its error: a source with no
  # statistics to read, ...) stops the program as it stops here: the table is
  # shown without it when it then runs, the parts' names said
  # (`dropped_parts`) with why (`part_errors`)
  dropped <- character()
  why_dropped <- character()
  # (the plan and its pages: a part's source with no statistics to read stops
  # at plan_apply(), not when the plan is made)
  run_pages <- function(r) {
    plan <- tflspec::tfl_content_run(r, objects_for(r), study = .content_study(r, sp$study))
    list(plan = plan, res = suppressMessages(rtfreporter::plan_apply(plan)))
  }
  made <- tryCatch(run_pages(r), error = function(e) {
    parts <- which(vapply(r$content %||% list(), function(it) identical(it$fn, "plan_append"), NA))
    if (!length(parts)) stop(e)
    run_with <- function(keep) {
      r2 <- r
      r2$content <- r$content[sort(c(setdiff(seq_along(r$content), parts), keep))]
      tryCatch(run_pages(r2), error = function(e2) e2)
    }
    pname <- function(i) r$content[[i]]$args$name %||% NA_character_
    # (the table without any part must run: else the parts are not the cause)
    base <- run_with(integer())
    if (inherits(base, "error")) stop(e)
    # (each part alone with the table: the ones that stop it)
    alone <- lapply(parts, run_with)
    bad <- parts[vapply(alone, inherits, NA, "error")]
    if (!length(bad)) stop(e)
    made2 <- run_with(setdiff(parts, bad))
    if (inherits(made2, "error")) stop(made2)
    dropped <<- vapply(bad, pname, "")
    why_dropped <<- vapply(alone[match(bad, parts)], conditionMessage, "")
    made2
  })
  plan <- made$plan
  res <- made$res
  if (is.data.frame(res)) {
    res <- list(structure(list(data = res, col_header = list(names(res)),
                               blank_rows = integer()),
                          class = "rtftable"))
  }
  if (inherits(res, "rtftable")) res <- list(res)
  # (no column header of its own: the columns' names, as the RTF prints them)
  res <- lapply(res, function(pg) {
    if (is.null(pg$col_header)) pg$col_header <- list(names(pg$data))
    pg
  })
  attr(res, "header_tokens") <- tryCatch(rtfreporter::plan_header_tokens(plan),
                                         error = function(e) NULL)
  if (length(dropped)) {
    attr(res, "dropped_parts") <- dropped
    attr(res, "part_errors") <- stats::setNames(why_dropped, dropped)
  }
  # where each part's rows start (the cut pages do not say which rows are a
  # part's; the table before it is cut does): .part_start_page().  (Only a
  # table with parts is made a second time for it: it is half the preview's
  # work.  A content written as R code may have some)
  if (inherits(r$content, "tfl_r") ||
      any(vapply(r$content %||% list(), function(it) identical(it$fn, "plan_append"), NA))) {
    attr(res, "part_first") <- .part_first_rows(
      tryCatch(suppressMessages(rtfreporter::plan_apply(plan, "table")), error = function(e) NULL))
  }
  res
}

# The width of a report's page body (inches): the page's paper, its
# orientation and margins (tflspec::tfl_fig_page_size(), a figure fitted
# to the body); NULL when the page cannot say
.page_body_in <- function(p, output_id) {
  w <- tryCatch(.fig_size_of(set_page_cell(p, "report", "figure_width_in", output_id, "fit"),
                             output_id)$width_in, error = function(e) NULL)
  if (is.numeric(w) && length(w) == 1L && is.finite(w) && w > 0) w
}

# A sample wider than its pane -- the printed table (#1203 G5), the page
# step's first page -- shrunk to the pane's width (no column hidden past
# its edge) while its "Fit to width" is on: on by default, remembered in
# this browser for each (.fit_buttons()), its full size in a dialog,
# which is not fitted.  KINDS: each one's box and what in it is fitted;
# its button is #<kind>_fit.
.fit_js <- "
(function() {
  var KINDS = {pv: ['.rp-pv-wrap', 'table.rp-pv'], page: ['.rp-page-wrap', '.rp-page']};
  var ro = window.ResizeObserver ? new ResizeObserver(function(es) {
    // (its width only: the zoom changes its height, which would come back)
    es.forEach(function(e) { if (e.target.clientWidth !== e.target.rpW) fit(e.target); });
  }) : null;
  function on(k) {
    try { return window.localStorage.getItem('rp-' + k + '-fit') !== '0'; } catch (e) { return true; }
  }
  function fit(w) {
    var k = w.rpKind, el = w.querySelector(KINDS[k][1]);
    if (!el || !w.clientWidth) return;
    w.rpW = w.clientWidth;
    el.style.zoom = '';
    if (!on(k) || w.closest('.modal')) return;
    var need = el.scrollWidth, have = w.clientWidth;
    if (need > have + 1) el.style.zoom = have / need;
  }
  function all() {
    Object.keys(KINDS).forEach(function(k) {
      document.querySelectorAll(KINDS[k][0]).forEach(function(w) {
        w.rpKind = k;
        if (ro && !w.rpObserved) { w.rpObserved = true; ro.observe(w); }
        fit(w);
      });
      $('#' + k + '_fit').toggleClass('active', on(k));
    });
  }
  window.rpFitToggle = function(k) {
    try { window.localStorage.setItem('rp-' + k + '-fit', on(k) ? '0' : '1'); } catch (e) {}
    all();
  };
  // (an output's value is said before its HTML is on the page, and how long
  // after depends on what it brings: looked again once it is bound and once
  // the server is idle -- once for the many of one draw)
  var due = null;
  $(document).on('shiny:value shiny:bound shiny:idle shown.bs.tab shown.bs.modal', function() {
    if (due === null) due = setTimeout(function() { due = null; all(); }, 0);
  });
})();
"
