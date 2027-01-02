# A study's table of contents (TOC) in the company's own layout, taken in
# -- the first time and again when the TOC changes.  tflspec reads it
# (tflspec::tfl_read_toc(): the report, titles and footnotes sheets); here
# it is compared with the study's definition and what the last TOC said,
# and put in by Q16's rule: what the TOC holds is updated, what tflplanner
# added is not touched, a line edited here and changed in the TOC as well
# is asked about, and a report no longer in the TOC is marked, not deleted.

.toc_sheets <- c("titles", "footnotes")
.toc_cells <- c("left", "center", "right")

# a row's printed cells as one string ("" = none), to compare rows by
.toc_text <- function(rows) {
  if (is.null(rows) || !nrow(rows)) return(character())
  for (k in .toc_cells) if (!k %in% names(rows)) rows[[k]] <- NA_character_
  v <- vapply(seq_len(nrow(rows)), function(i) {
    cells <- vapply(.toc_cells, function(k) {
      x <- rows[[k]][i]
      if (is.na(x)) "" else as.character(x)
    }, "")
    paste(cells, collapse = "\u001f")
  }, "")
  stats::setNames(v, as.character(rows$line))
}

# Does the study's header say a token ("OUTPUT_TITLE")?  Its lines are its
# copy of its series' standard page (.study_band(): no study rows,
# tflspec#1078)
.study_header_says <- function(x, token) {
  d <- .study_band(x, "header")
  if (is.null(d) || !nrow(d)) return(FALSE)
  d <- d[intersect(.toc_cells, names(d))]
  any(grepl(paste0("{", token, "}"), unlist(d), fixed = TRUE))
}

# A report's own tokens a TOC gives (named by token; none: NA), each the
# study's bands say -- a study that says none is not changed
.toc_token_items <- c(OUTPUT_LABEL = "labels", OUTPUT_TITLE = "first_titles",
                      OUTPUT_POPULATION = "populations",
                      OUTPUT_SECTION = "sections")
# The report's title the TOC gives, its `label:`: the first title TEXT (a
# cell that is the number alone, "Table 14.1.1", is not one; one that starts
# with it gives the rest); the analysis set line a TOC adds last is not one.
# NA for none: no label is made up.
.toc_first_title <- function(spec, id) {
  d <- spec$titles
  in_header <- isTRUE(attr(spec, "titles_in_header"))
  txt <- character()
  if (in_header) {
    # (the first title line already left the lines: it is the token's; the
    # title lines left follow it)
    f <- attr(spec, "first_titles")
    if (!is.null(f) && id %in% names(f)) txt <- unname(f[[id]])
  }
  if (!is.null(d) && nrow(d)) {
    i <- which(!is.na(d$output_id) & d$output_id == id)
    i <- i[order(suppressWarnings(as.integer(d$line[i])))]
    lines <- vapply(i, function(k) {
      v <- unlist(d[k, intersect(c("center", "left", "right"), names(d))])
      v <- v[!is.na(v) & nzchar(trimws(v))]
      if (length(v)) trimws(v[[1L]]) else NA_character_
    }, "")
    txt <- c(txt, lines)
    pop <- attr(spec, "populations")
    # (the analysis set line a TOC adds last: in a header it left the lines too)
    if (!in_header && length(txt) && !is.null(pop) && id %in% names(pop) && !is.na(pop[[id]]) &&
        identical(txt[[length(txt)]], pop[[id]])) txt <- txt[-length(txt)]
  }
  for (x in txt[!is.na(txt)]) {
    p <- .toc_parse_label(x)
    if (length(p)) x <- p$rest
    if (nzchar(trimws(x))) return(trimws(x))
  }
  NA_character_
}
.toc_tokens <- function(spec, id) {
  v <- vapply(.toc_token_items, function(a) {
    v <- attr(spec, a)
    if (is.null(v) || !id %in% names(v)) NA_character_ else unname(v[[id]])
  }, "")
  v[["REPORT_LABEL"]] <- .toc_first_title(spec, id)
  # a list, as the TOC's record keeps it (input/toc/last.json)
  v <- v[!is.na(v)]
  if (length(v)) as.list(v) else list()
}
.study_says <- function(x, token) {
  says <- function(d) {
    !is.null(d) && any(grepl(paste0("{", token, "}"),
                             unlist(d[intersect(.toc_cells, names(d))]),
                             fixed = TRUE))
  }
  # (the reports' rows, and the study's lines: its copy of its series)
  any(vapply(.study_bands, function(sh) {
    says(x$sheets[[sh]]) || says(.study_band(x, sh))
  }, NA))
}

# A study whose header says {OUTPUT_TITLE} prints a report's title (the
# TOC's first title line) and analysis set there, from its tokens: they are
# then not title lines too.  The TOC as read, without them (once: the
# result is marked).
.toc_titles_in_header <- function(x, spec) {
  if (isTRUE(attr(spec, "titles_in_header")) ||
      !.study_header_says(x, "OUTPUT_TITLE")) return(spec)
  d <- spec$titles
  if (!is.null(d) && nrow(d)) {
    first <- attr(spec, "first_titles")
    pop <- attr(spec, "populations")
    keep <- rep(TRUE, nrow(d))
    for (id in unique(stats::na.omit(d$output_id))) {
      i <- which(!is.na(d$output_id) & d$output_id == id)
      i <- i[order(as.integer(d$line[i]))]
      gone <- rep(FALSE, length(i))
      if (length(i) && !is.null(first) && !is.na(first[id])) gone[1L] <- TRUE
      if (length(i) && !is.null(pop) && !is.na(pop[id])) gone[length(i)] <- TRUE
      keep[i[gone]] <- FALSE
      d$line[i[!gone]] <- as.character(seq_len(sum(!gone)))
    }
    spec$titles <- d[keep, , drop = FALSE]
  }
  attr(spec, "titles_in_header") <- TRUE
  spec
}

# The lines a TOC gives a report, numbered as the study numbers them: after
# the study's own title lines (`title_offset`), footnotes from 1
.toc_lines <- function(spec, sheet, output_id, title_offset = 0L) {
  d <- spec[[sheet]]
  if (is.null(d)) return(NULL)
  d <- d[!is.na(d$output_id) & d$output_id == output_id, , drop = FALSE]
  if (!nrow(d)) return(d)
  if (identical(sheet, "titles")) {
    d$line <- as.character(as.integer(d$line) + as.integer(title_offset))
  }
  d
}

# Where a TOC's title lines start: after the study's own title lines (those
# every report prints), so a TOC's first title is the first line left
toc_title_offset <- function(x) {
  # (the study's title lines: its copy of its series, numbered as the sheets
  # number them, .study_band())
  d <- .study_band(x, "titles")
  ln <- suppressWarnings(as.integer(d$line))
  if (!length(ln) || all(is.na(ln))) 0L else max(ln, na.rm = TRUE)
}

#' What taking in a TOC would change
#'
#' Compares the report sheets a TOC gives ([tflspec::tfl_read_toc()]) with
#' the study's definition and with what the last TOC taken in said
#' (`last`, see `toc_snapshot()`).
#'
#' A report's title and footnote lines are of two kinds: those the TOC gave
#' (the lines the last TOC had; the first time, the lines where this TOC
#' has one) and those added here.  The TOC's lines are compared line by
#' line: one not edited here takes the TOC's new text; one edited here keeps
#' its text unless the TOC's is chosen (`use_toc` of [toc_apply()]), when
#' the TOC did not change it as when it did.  The lines added here are not
#' compared: they stay, after the TOC's lines.  The report's information --
#' its label, title and analysis set text (those the study's pages say) and
#' its section -- is compared the same way.
#'
#' What a report prints already is no line of its own: the title and the
#' analysis set where the page header prints them, a footnote its template or
#' its footer has.
#'
#' @param x A `tflplanner`.
#' @param spec What [tflspec::tfl_read_toc()] returned.
#' @param last The snapshot of the TOCs taken in before, or `NULL` the first
#'   time.
#' @param title_offset The study's own title lines (see
#'   `toc_title_offset()`): a TOC's title line 1 is the line after them.
#' @return A list: `reports` (one row a report: `output_id`, `status` --
#'   `"new"`, `"changed"`, `"same"` or `"missing"` (taken in from a TOC
#'   before, not in this one) --, `type_now`, `type_toc`, `guessed`),
#'   `lines` (one row a title or footnote line that changes: `output_id`,
#'   `sheet`, `line` (its place among the TOC's lines), `now`, `toc`,
#'   `action` -- `"add"`, `"update"`, `"remove"` (the TOC dropped a line not
#'   edited here), `"ask"` (edited here and changed in the TOC), `"move"`
#'   (a line added here, now after the TOC's lines: `to`) or `"unset"` (a
#'   footnote line of the report's template the TOC's footnotes do not have:
#'   the report leaves it out) -- and `to`, the
#'   line it will be), `kept` (the lines edited here the TOC did not
#'   change: kept unless chosen), `info` (one row an item of a report's
#'   information that differs: `output_id`, `name` (`"OUTPUT_LABEL"`,
#'   `"OUTPUT_TITLE"`, `"OUTPUT_POPULATION"`, `"OUTPUT_SECTION"`,
#'   `"REPORT_LABEL"`, `"TEMPLATE"` (added to a report with none)), `now`,
#'   `toc`, `action` -- `"add"`, `"update"`, `"keep"` (edited or cleared
#'   here, the TOC unchanged) or `"ask"`); and the `last` and
#'   `title_offset` it was given.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' # what taking in a TOC would change in a planner with one of its reports
#' f <- tempfile(fileext = ".csv")
#' writeLines(c("No.,Title,Population",
#'              "T-14-1-1,Demographics,Safety Population",
#'              "T-14-2-1,Adverse events,Safety Population"), f)
#' spec <- tflspec::tfl_read_toc(f, map = c(output_id = "No.", title = "Title",
#'                                          population = "Population"))
#' x <- add_output(new_planner(series = "tflspec_v1"), "T-14-1-1", type = "table")
#' toc_changes(x, spec)$reports[c("output_id", "status")]
#' options(old)
#' @export
toc_changes <- function(x, spec, last = NULL, title_offset = toc_title_offset(x)) {
  spec <- .toc_as_taken(x, spec)
  ids <- unique(stats::na.omit(spec$report$output_id))
  have <- output_ids(x)
  guessed <- attr(spec, "guessed") %||% character()
  lines <- list()
  kept <- list()
  info <- list()
  printed <- .toc_printed(x)
  templates <- .toc_templates(x, spec)
  status <- character()
  for (id in ids) {
    if (!id %in% have) {
      status[[id]] <- "new"
      next
    }
    changed <- FALSE
    for (sh in .toc_sheets) {
      m <- .toc_merge(x, spec, last, id, sh, title_offset)
      if (nrow(m$lines)) {
        changed <- TRUE
        lines[[length(lines) + 1L]] <- m$lines
      }
      if (nrow(m$kept)) kept[[length(kept) + 1L]] <- m$kept
    }
    # the template's footnote lines the TOC leaves out (spec 2-1-3-1)
    un <- attr(spec, "footnote_unset")
    un <- un[un$output_id == id, , drop = FALSE]
    if (nrow(un)) {
      changed <- TRUE
      lines[[length(lines) + 1L]] <- data.frame(
        output_id = id, sheet = "footnotes", line = un$line, now = un$text, toc = NA_character_,
        action = "unset", to = NA_character_, stringsAsFactors = FALSE)
    }
    tn <- report_info(x, id)$type
    tt <- spec$report$type[match(id, spec$report$output_id)]
    if (.toc_type_differs(tn, tt, id %in% guessed)) changed <- TRUE
    inf <- .toc_info_changes(x, spec, last, id, printed(id), templates)
    if (any(inf$action %in% c("add", "update", "ask"))) changed <- TRUE
    if (nrow(inf)) info[[length(info) + 1L]] <- inf
    status[[id]] <- if (changed) "changed" else "same"
  }
  # every report a TOC gave before that this one has not (still there)
  gone <- intersect(setdiff(names(last %||% list()), ids), have)
  for (id in gone) status[[id]] <- "missing"
  all_ids <- names(status)
  reports <- data.frame(
    output_id = all_ids, status = unname(status),
    type_now = vapply(all_ids, function(id)
      if (id %in% have) report_info(x, id)$type else NA_character_, ""),
    type_toc = spec$report$type[match(all_ids, spec$report$output_id)],
    guessed = all_ids %in% guessed,
    stringsAsFactors = FALSE, row.names = NULL)
  list(reports = reports,
       lines = if (length(lines)) do.call(rbind, lines) else .toc_no_lines(),
       kept = if (length(kept)) do.call(rbind, kept) else .toc_no_lines(),
       info = if (length(info)) do.call(rbind, info) else .toc_no_info(),
       last = last, title_offset = title_offset)
}

.toc_no_info <- function() {
  data.frame(output_id = character(), name = character(), now = character(),
             toc = character(), action = character(), stringsAsFactors = FALSE)
}

# A report's label now (NA: none), and set (the TOC's first title, as the
# title lines follow the TOC): the report list's description, which is
# the report's `label:` and its TOC line's
.report_label_now <- function(x, id) {
  v <- as.character(x$outputs$description[match(id, output_ids(x))])[1L]
  if (is.na(v) || !nzchar(trimws(v))) NA_character_ else v
}
.set_report_label <- function(x, id, value) {
  value <- if (!.is_blank(value)) value
  x <- .report_object_put(x, id, content = FALSE, function(o) {
    o$label <- value %||% NA_character_
    o
  })
  .set_toc_key(x, "label", stats::setNames(list(value), id))
}

# The report's information the TOC gives -- its label, title and analysis
# set text (those the study's pages say) and its section -- against what
# the report has (its rows of the tokens sheet; the section, the report
# list's): a row an item, with `action` "add" (none here, and the TOC gives
# another than the last time), "update" (here as the last TOC said), "keep"
# (edited or cleared here, the TOC unchanged) or "ask" (edited here, and
# changed in the TOC).  "keep" and "ask" stay unless chosen.  With
# `templates` (.toc_templates()), the template a report with none gets.
.toc_info_changes <- function(x, spec, last, id, printed = character(), templates = NULL) {
  vals <- .toc_tokens(spec, id)
  items <- setdiff(names(.toc_token_items), "OUTPUT_SECTION")
  items <- c(items[vapply(items, function(k) .study_says(x, k), NA)], "OUTPUT_SECTION", "REPORT_LABEL")
  tk <- .normalize_sheet(x$sheets$tokens, "tokens")
  was <- last[[id]]$tokens
  out <- list()
  for (k in items) {
    t_ <- vals[[k]]
    if (is.null(t_) || .is_blank(t_)) next
    n_ <- if (identical(k, "OUTPUT_SECTION")) {
      if (is.null(x$outputs$section)) NA_character_ else x$outputs$section[match(id, output_ids(x))]
    } else if (identical(k, "REPORT_LABEL")) {
      .report_label_now(x, id)
    } else {
      v <- tk$value[!is.na(tk$output_id) & tk$output_id == id & trimws(tk$name) == k]
      if (length(v)) v[1L] else NA_character_
    }
    if (.is_blank(n_)) n_ <- NA_character_
    # no value of its own: the report prints one all the same ({OUTPUT_LABEL}
    # "Table 14.1.1" from its id); the TOC's the same is no change to say
    # (`printed`, what would change; toc_apply() writes it all the same)
    if (is.na(n_) && !identical(k, "OUTPUT_SECTION") &&
        identical(unname(printed[k]), t_)) next
    # (a TOC taken in before the label was one of its items: a label the
    # report has stays as it is)
    if (identical(k, "REPORT_LABEL") && !is.na(n_) && is.null(was[[k]])) next
    w_ <- was[[k]]
    w_ <- if (is.null(w_) || .is_blank(w_)) NA_character_ else as.character(w_)
    a <- if (identical(n_, t_)) NA_character_
      else if (is.na(n_)) { if (identical(t_, w_)) "keep" else "add" }
      else if (identical(n_, w_)) "update"
      else if (identical(t_, w_)) "keep"
      else "ask"
    if (is.na(a)) next
    out[[length(out) + 1L]] <- data.frame(output_id = id, name = k, now = n_, toc = t_,
                                          action = a, stringsAsFactors = FALSE)
  }
  tpl <- templates$template[templates$output_id == id]
  if (length(tpl) && !is.na(tpl)) {
    out[[length(out) + 1L]] <- data.frame(output_id = id, name = "TEMPLATE", now = NA_character_,
                                          toc = tpl, action = "add", stringsAsFactors = FALSE)
  }
  if (length(out)) do.call(rbind, out) else .toc_no_info()
}

# The type a new report of a TOC is added with: a table when none is said
.toc_new_type <- function(type) if (is.na(type) || !type %in% report_types()) "table" else type

# Whether a report has no template yet and one can be chosen for it (2-4-8-2)
.toc_no_tpl <- function(x, id) {
  tp <- .tpl_from(x, id)
  !is.null(tp) && is.null(tp$name)
}

# What the template names a TOC gives (`attr(spec, "templates")`) are to the
# reports with no template yet, new ones included: `template` the full name
# "<series>/<template>" of the study's series, or NA and `why`: "series" (no
# template of the series) or "kind" (one for another type of report).  A name
# may be written without its series.
.toc_templates <- function(x, spec) {
  given <- attr(spec, "templates") %||% character()
  ids <- as.character(names(given))
  ids <- ids[vapply(ids, function(id) !id %in% output_ids(x) || .toc_no_tpl(x, id), NA)]
  given <- as.character(given[ids])
  # (the templates the report's template box offers)
  tt <- if (length(ids)) .tpl_list(report_types(), x$spec$study$dir)
  i <- match(given, tt$name)
  i[is.na(i)] <- match(given[is.na(i)], sub("^.*/", "", tt$name))
  type <- vapply(ids, function(id) {
    if (id %in% output_ids(x)) report_info(x, id)$type else
      .toc_new_type(spec$report$type[match(id, spec$report$output_id)])
  }, "")
  why <- rep(NA_character_, length(ids))
  why[which(tt$kind[i] != type)] <- "kind"
  why[is.na(i)] <- "series"
  template <- as.character(tt$name[i])
  template[!is.na(why)] <- NA_character_
  data.frame(output_id = ids, given = given, template = template, why = why,
             stringsAsFactors = FALSE)
}

# The lines that say which names of a TOC were not taken as templates
# (.toc_templates()), one a reason; none when every name was
.toc_no_template_lines <- function(d, t = identity) {
  line <- function(why, msg) {
    i <- which(d$why == why)
    if (length(i)) sprintf(msg, paste(sprintf("%s (%s)", d$output_id[i], d$given[i]), collapse = ", "))
  }
  c(line("series", t("No such template, the report has none: %s.")),
    line("kind", t("The template is for another type of report: %s.")))
}

# The tokens each report prints now, by its id: a value of its own, else the
# default (.toc_info_changes() asks only for those the study's lines say,
# .study_says())
.toc_printed <- function(x) {
  sp <- .pgs_spec(x)
  function(id) .report_info_tokens(x, id, sp = sp)
}

# Whether a report's type and the TOC's differ in a way to say: not when
# the TOC only guessed it.  A TOC does not change a report's type.
.toc_type_differs <- function(now, toc, guessed = FALSE) {
  !is.na(toc) && !identical(now, toc) && !isTRUE(guessed)
}

# A footnote line's cells as one comparable text: each cell without blanks
# at its ends, upper and lower case aside
.toc_fn_norm <- function(cells) {
  paste(tolower(trimws(vapply(cells, function(z) if (is.na(z)) "" else as.character(z), ""))),
        collapse = "\u001f")
}

# The footnote lines of a report's own template (the definitions of its
# chain that are not page styles, whatever their keys: `1`, `first:1`,
# `last:1`): line, text, norm (as .toc_fn_norm()), and `gone` (the report
# leaves it out already).  The page style's lines (page_standard ...) are
# not among them.  None when the planner has no definition to read.
.toc_template_footnotes <- function(x, id) {
  none <- data.frame(line = character(), text = character(), norm = character(),
                     gone = logical(), stringsAsFactors = FALSE)
  sp <- .pgs_spec(x)
  if (is.null(sp)) return(none)
  layers <- tryCatch(.pgs_layers(sp, id), error = function(e) NULL)
  if (is.null(layers)) return(none)
  own <- layers$own$footnotes
  if (.pgs_unset(own)) return(none)
  defs <- layers[startsWith(names(layers), "def:") & !grepl("^def:page_", names(layers))]
  rows <- list()
  seen <- character()
  for (nm in names(defs)) {
    m <- defs[[nm]]$footnotes
    if (!is.list(m) || .pgs_unset(m)) next
    for (ln in names(m)) {
      if (ln %in% seen) next
      seen <- c(seen, ln)
      v <- m[[ln]]
      if (!is.list(v) || .pgs_unset(v)) next
      cells <- vapply(.toc_cells, function(k) {
        z <- v[[k]]
        if (is.null(z) || .pgs_unset(z) || is.na(z)) "" else as.character(z)
      }, "")
      rows[[length(rows) + 1L]] <- data.frame(
        line = ln, text = trimws(gsub("\u001f", " ", paste(cells, collapse = "\u001f"))),
        norm = .toc_fn_norm(cells), gone = is.list(own) && .pgs_unset(own[[ln]]),
        stringsAsFactors = FALSE)
    }
  }
  if (length(rows)) do.call(rbind, rows) else none
}

# The lines of a report's footer (its own and its layers') that hold text, as
# .toc_fn_norm() gives them; none when the planner has no definition to read
.toc_footer_norm <- function(x, id) {
  sp <- .pgs_spec(x)
  d <- if (!is.null(sp)) tryCatch(.pgs_lines(sp, id, "footer"), error = function(e) NULL)
  if (!NROW(d)) return(character())
  norm <- apply(d[!d$omitted, .toc_cells, drop = FALSE], 1L, .toc_fn_norm)
  unname(norm[grepl("[^\u001f]", norm)])
}

# A TOC as the study takes it, the same for the TOC tab and a script: what
# the report prints already is not a line of its own once more -- the title
# and the analysis set a header prints (.toc_titles_in_header()), a
# footnote its template or its footer has (.toc_footnote_split())
.toc_as_taken <- function(x, spec) .toc_footnote_split(x, .toc_titles_in_header(x, spec))

# How many fixed `first:` footnote lines a report's template and page style
# have: the sheets number them 1 to n (tflspec's .cfg_numbers()), and a sheet
# line with one of those numbers changes that fixed line.  The imported
# footnotes are numbered after them, so they are the report's own lines and
# never meet a template's or a page style's line.
.toc_first_count <- function(x, id) length(.toc_fixed_numbers(x, id)$first)

# ... and the sheet numbers of those lines: `first` 1 to n, `last` ending at 99
.toc_fixed_numbers <- function(x, id) {
  none <- list(first = integer(), last = integer())
  sp <- .pgs_spec(x)
  layers <- if (!is.null(sp)) tryCatch(.pgs_layers(sp, id), error = function(e) NULL)
  if (is.null(layers)) return(none)
  defs <- layers[startsWith(names(layers), "def:")]
  keys <- as.character(unique(unlist(lapply(defs, function(l) {
    m <- l$footnotes
    if (is.list(m) && !.pgs_unset(m)) names(m)
  }))))
  nf <- sum(startsWith(keys, "first:") | !grepl("^(first|last):", keys))
  nl <- sum(startsWith(keys, "last:"))
  list(first = seq_len(nf), last = if (nl) seq.int(99L - nl + 1L, 99L) else integer())
}

# What a TOC's footnotes are against the footnote lines of each report's
# own template (spec 2-1-3-1): an imported footnote equal to a template line
# (blanks at the ends and upper / lower case aside) is that line: it is
# taken out of the imported footnotes (the line stays, printed once) and
# the rest numbered after the report's fixed `first:` lines (template and
# page style); the template's other lines get `!unset`: the
# data frame in attribute `footnote_unset` (output_id, line, text).  An
# imported footnote equal to a line of the report's footer is taken out too:
# the footer prints it.  A
# report the TOC gives no footnote keeps its template's lines.  Done once:
# a spec that went through it says so (attribute `footnote_split`).
.toc_footnote_split <- function(x, spec) {
  if (isTRUE(attr(spec, "footnote_split"))) return(spec)
  unset <- data.frame(output_id = character(), line = character(), text = character(),
                      stringsAsFactors = FALSE)
  fn <- spec$footnotes
  if (!is.null(fn) && nrow(fn)) {
    for (id in intersect(unique(stats::na.omit(fn$output_id)), output_ids(x))) {
      tpl <- .toc_template_footnotes(x, id)
      tpl <- tpl[!tpl$gone, , drop = FALSE]
      off <- .toc_first_count(x, id)
      footer <- .toc_footer_norm(x, id)
      if (!nrow(tpl) && !off && !length(footer)) next
      i <- which(!is.na(fn$output_id) & fn$output_id == id)
      cells <- fn[i, intersect(.toc_cells, names(fn)), drop = FALSE]
      norm <- vapply(seq_along(i), function(k)
        .toc_fn_norm(vapply(.toc_cells, function(c) if (c %in% names(cells)) cells[[c]][k] else NA_character_, "")), "")
      same <- norm %in% c(tpl$norm, footer)
      left <- tpl[!tpl$norm %in% norm, , drop = FALSE]
      if (nrow(left)) {
        unset <- rbind(unset, data.frame(output_id = id, line = left$line, text = left$text,
                                         stringsAsFactors = FALSE))
      }
      if (any(same)) fn <- fn[-i[same], , drop = FALSE]
      # (numbered after the fixed lines)
      j <- which(!is.na(fn$output_id) & fn$output_id == id)
      if (length(j)) fn$line[j] <- if (is.character(fn$line)) as.character(off + seq_along(j)) else off + seq_along(j)
    }
    rownames(fn) <- NULL
    spec$footnotes <- fn
  }
  attr(spec, "footnote_unset") <- unset
  attr(spec, "footnote_split") <- TRUE
  spec
}

.toc_no_lines <- function() {
  data.frame(output_id = character(), sheet = character(), line = character(),
             now = character(), toc = character(), action = character(),
             to = character(), stringsAsFactors = FALSE)
}

# The first dataset the TOC names for a report (NULL: none), and a listing
# that has no dataset of its own given it
.toc_dataset <- function(x, id) unlist(.toc_entries(x)[[id]]$datasets)[1L]
.toc_listing_data <- function(x, id) {
  v <- .toc_dataset(x, id)
  if (is.null(v)) return(x)
  r <- lf_rows(x, "listings", id)
  if (!nrow(r)) r <- data.frame(dataset = v)
  if (.is_blank(r$dataset[1L])) r$dataset[1L] <- v
  set_lf_rows(x, "listings", id, r)
}

# One report's lines of one sheet, merged: `rows` (what the sheet will hold
# when nothing asked about is taken from the TOC), `alt` (the TOC's row for
# each line asked about, by its place), `lines` (what changes) and `kept`.
.toc_merge <- function(x, spec, last, id, sh, title_offset) {
  fx <- if (identical(sh, "footnotes")) .toc_fixed_numbers(x, id) else NULL
  base <- if (identical(sh, "titles")) as.integer(title_offset) + 1L else
    if (identical(sh, "footnotes")) length(fx$first) + 1L else 1L
  toc <- .toc_lines(spec, sh, id, title_offset)
  if (is.null(toc)) toc <- data.frame(line = character())
  now <- sheet_rows(x, sh, id)
  now$output_id <- NULL
  now <- now[order(suppressWarnings(as.integer(now$line))), , drop = FALSE]
  # (a footnote row on a fixed line's number is the report's change of that
  # line: never one of the TOC's lines, kept as it is)
  fixed <- if (!is.null(fx)) suppressWarnings(as.integer(now$line)) %in% c(fx$first, fx$last)
  if (!is.null(fx)) now <- now[!fixed, , drop = FALSE]
  was <- last[[id]][[sh]]
  # (the last TOC's footnotes were numbered after the fixed lines the report
  # had then: a template chosen since has others)
  if (!is.null(fx) && NROW(was)) {
    n <- as.integer(was$line)
    was$line <- as.character(n - min(n) + base)
  }
  t_txt <- .toc_text(toc)
  n_txt <- .toc_text(now)
  w_txt <- .toc_text(was)
  # the TOC's lines here: those the last TOC had (the first time, where this
  # TOC has one); the others were added here
  from_toc <- if (is.null(last[[id]])) names(n_txt) %in% names(t_txt) else
    names(n_txt) %in% names(w_txt)
  places <- union(names(t_txt), names(n_txt)[from_toc])
  places <- places[order(as.integer(places))]
  # (`.was`: the report's own line it is; NA: the TOC's text)
  cells <- function(d, k, was = NA_character_) {
    r <- d[as.character(d$line) == k, , drop = FALSE][1L, , drop = FALSE]
    for (cn in .toc_cells) if (!cn %in% names(r)) r[[cn]] <- NA_character_
    r$.was <- was
    r
  }
  out <- list()
  alt <- list()
  ch <- list()
  kp <- list()
  show <- function(s) if (is.na(s)) NA_character_ else trimws(gsub("\u001f", " ", s))
  note <- function(k, n_, t_, action, kind = "lines") {
    row <- data.frame(output_id = id, sheet = sh, line = k, now = show(n_),
                      toc = show(t_), action = action, to = NA_character_,
                      stringsAsFactors = FALSE)
    if (kind == "lines") ch[[length(ch) + 1L]] <<- row else kp[[length(kp) + 1L]] <<- row
  }
  for (k in places) {
    t_ <- unname(t_txt[k])
    n_ <- if (k %in% names(n_txt)[from_toc]) unname(n_txt[k]) else NA_character_
    w_ <- unname(w_txt[k])
    if (!is.na(t_)) {
      if (is.na(n_)) {
        out[[k]] <- cells(toc, k)
        note(k, n_, t_, "add")
      } else if (identical(n_, t_)) {
        out[[k]] <- cells(now, k, k)
      } else if (!is.na(w_) && identical(n_, w_)) {
        out[[k]] <- cells(toc, k)
        note(k, n_, t_, "update")
      } else if (!is.na(w_) && identical(t_, w_)) {
        # edited here, the TOC unchanged: kept unless the TOC's is chosen
        out[[k]] <- cells(now, k, k)
        alt[[k]] <- cells(toc, k)
        note(k, n_, t_, "keep", "kept")
      } else {
        out[[k]] <- cells(now, k, k)
        alt[[k]] <- cells(toc, k)
        note(k, n_, t_, "ask")
      }
    } else if (!is.na(n_)) {
      if (!is.na(w_) && identical(n_, w_)) {
        note(k, n_, t_, "remove")
      } else {
        # edited here, the TOC dropped it: kept
        out[[k]] <- cells(now, k, k)
        note(k, n_, t_, "keep", "kept")
      }
    }
  }
  own <- now[!from_toc, , drop = FALSE]
  own$.was <- as.character(own$line)
  for (i in seq_len(nrow(own))) out[[paste0("own", i)]] <- own[i, , drop = FALSE]
  cols <- unique(c(names(now), "line", .toc_cells, ".was"))
  rows <- if (length(out)) do.call(rbind, lapply(out, function(r) {
    for (cn in setdiff(cols, names(r))) r[[cn]] <- NA_character_
    r[cols]
  })) else now[0L, , drop = FALSE]
  old_line <- as.character(rows$line)
  rows$line <- as.character(base + seq_len(nrow(rows)) - 1L)
  rows$.place <- c(names(out))
  rownames(rows) <- NULL
  # the lines added here that move (after the TOC's lines)
  for (i in which(!rows$.place %in% places & old_line != rows$line)) {
    ch[[length(ch) + 1L]] <- data.frame(
      output_id = id, sheet = sh, line = old_line[i], now = show(.toc_text(rows[i, ])),
      toc = NA_character_, action = "move", to = rows$line[i], stringsAsFactors = FALSE)
  }
  list(rows = rows, alt = alt,
       lines = if (length(ch)) do.call(rbind, ch) else .toc_no_lines(),
       kept = if (length(kp)) do.call(rbind, kp) else .toc_no_lines())
}

# A report's own titles and footnotes, `bands` (their rows: line, left, center, right), in
# its page, in one write.  A row that was the report's own (`.was`, its line then) is that
# line as the page has it, a height or a `!unset` with it; a change of a fixed line of the
# report's page (`first:`, `last:`) stays.
.toc_put_lines <- function(x, id, bands) {
  bands <- Filter(Negate(is.null), bands)
  if (!length(bands)) return(x)
  layers <- .pgs_layers(.pgs_spec(x), id)
  page <- layers$own
  for (sh in names(bands)) {
    own <- if (is.list(page[[sh]]) && !.pgs_unset(page[[sh]])) page[[sh]] else list()
    m <- own[grepl("^(first|last):", names(own))]
    d <- bands[[sh]]
    for (i in seq_len(nrow(d))) {
      line <- as.character(d$line[i])
      was <- d$.was[i] %||% NA_character_
      m[line] <- if (!is.na(was) && was %in% names(own)) own[was] else {
        list(.pgs_line_value(layers, sh, line, lapply(stats::setNames(nm = .toc_cells),
                                                      function(k) d[[k]][i])))
      }
    }
    page[sh] <- list(if (length(m)) m)
  }
  .pgs_write(x, id, page)
}

#' Put a TOC into a study's definition
#'
#' Adds the TOC's new reports (their type, program, file, titles and
#' footnotes) and, for the reports already there, puts in what the TOC
#' holds by the rule [toc_changes()] describes: a line added, updated or
#' removed; one edited here and changed in the TOC only when `use_toc`
#' says so; the lines added here after the TOC's.  A report's type is not
#' changed, nor anything the TOC does not hold; a report no longer in the
#' TOC stays.
#' A report the TOC gives footnotes: the footnote lines of its template (not
#' those of its page style) that the footnotes do not have are left out of
#' the report (`!unset`); a footnote equal to a template line is that line
#' (blanks at the ends and case aside), not printed twice.  A report the TOC
#' gives no footnote keeps its template's lines.
#' A report with no template yet gets the one the TOC names for it (a
#' template of the study's series, of the report's type): its first
#' template.  One that has a template keeps its own.
#'
#' @param x A `tflplanner`.
#' @param spec What [tflspec::tfl_read_toc()] returned.
#' @param changes What [toc_changes()] returned.
#' @param use_toc What was edited here to take from the TOC: the `"ask"`
#'   and `kept` lines, as `"<output_id>|<sheet>|<line>"`, and the `"keep"`
#'   and `"ask"` items of the information, as `"<output_id>|info|<name>"`.
#' @param types The types of new reports, named by output id (a guessed
#'   type corrected); the TOC's otherwise.
#' @param last,title_offset As [toc_changes()] was given them (kept in
#'   `changes`).
#' @param populations The reports' analysis sets, a population_id named by
#'   report (see `toc_populations()`): each one that differs from the
#'   report's is set as [set_report_population()] sets it (its data made,
#'   its analyses moved, the set written where the report's data keeps it,
#'   its TOC line with it); the reports already there whose set moved are
#'   in attribute `set_moved` (`output_id`, `from`, `to`).
#' @param make_data Make the analysis data of each new report's datasets
#'   (the TOC's `datasets`): `<dataset>_<set>`, kept to the subjects of its
#'   analysis set (`adsl_<set>`), found or made.
#' @param again With `make_data`, also for the reports taken in before
#'   (those deleted since are made again).
#' @return The `tflplanner`, with attributes `made` (the analysis data
#'   made), `set_moved` and `of_template` (the reports made from a template,
#'   whose analysis data stay the template's), `left` (`<report>: <data>`,
#'   data of all subjects the report's set was not put on), and `no_template`
#'   (a data frame `output_id`, `given`, `template`, `why`: the reports left
#'   without a template, the TOC's name being none of the study's series
#'   (`"series"`) or for another type (`"kind"`)).
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' # a TOC read with tflspec, put into a planner that has one of its reports
#' f <- tempfile(fileext = ".csv")
#' writeLines(c("No.,Title,Population",
#'              "T-14-1-1,Demographics,Safety Population",
#'              "T-14-2-1,Adverse events,Safety Population"), f)
#' spec <- tflspec::tfl_read_toc(f, map = c(output_id = "No.", title = "Title",
#'                                          population = "Population"))
#' x <- add_output(new_planner(series = "tflspec_v1"), "T-14-1-1", type = "table")
#' x <- toc_apply(x, spec, toc_changes(x, spec))  # adds T-14-2-1
#' output_ids(x)
#' options(old)
#' @export
toc_apply <- function(x, spec, changes, use_toc = character(), types = character(),
                      last = changes$last,
                      title_offset = changes$title_offset %||% toc_title_offset(x),
                      populations = character(), make_data = FALSE, again = FALSE) {
  spec <- .toc_as_taken(x, spec)
  rep <- changes$reports
  # new reports
  for (id in rep$output_id[rep$status == "new"]) {
    type <- .toc_new_type(if (id %in% names(types)) types[[id]] else
      spec$report$type[match(id, spec$report$output_id)])
    # (its label, the TOC's first title text, is written with the report's
    # other information below; none: none, the Check says so)
    x <- add_output(x, id, type = type, at = "end")
    x <- .toc_put_lines(x, id, lapply(stats::setNames(nm = .toc_sheets),
                                      function(sh) .toc_lines(spec, sh, id, title_offset)))
  }
  # the reports' analysis sets, as the TOC says them (one value with the
  # report list's and step 1's: a change moves the report's analyses)
  # (all in one write, .write_report_population(): where each report's data
  # keeps its set, its toc line with it; an existing report's set moved is
  # said, attribute `set_moved`)
  made <- of_tpl <- left <- character()
  ids <- intersect(names(populations), output_ids(x))
  new_pop <- vapply(ids, function(id) as.character(populations[[id]])[1L], "")
  was <- vapply(ids, function(id) report_population(x, id), "")
  go <- !vapply(new_pop, .is_blank, NA) & (is.na(was) | was != new_pop)
  moved <- data.frame(output_id = character(), from = character(), to = character(),
                      stringsAsFactors = FALSE)
  if (any(go)) {
    x <- .write_report_population(x, ids[go], unname(new_pop[go]))
    made <- c(made, attr(x, "made"))
    left <- attr(x, "left_of")
    old <- go & !ids %in% rep$output_id[rep$status == "new"]
    moved <- data.frame(output_id = ids[old], from = unname(was[old]), to = unname(new_pop[old]),
                        stringsAsFactors = FALSE)
  }
  attr(x, "made") <- attr(x, "left") <- attr(x, "left_of") <- NULL
  # the reports' datasets as the TOC says them (the report list shows them
  # until the ARD names its own); a new listing or figure reads them; the
  # analysis data of a table's, kept to its set's subjects
  ds <- attr(spec, "datasets")
  ds <- ds[!is.na(names(ds)) & names(ds) %in% output_ids(x)]
  new_ids <- rep$output_id[rep$status == "new"]
  if (length(ds)) {
    # (a report whose TOC names none: no key)
    x <- .set_toc_key(x, "datasets", lapply(ds, function(v) if (length(v <- .split_bar(v))) as.list(v)))
    for (id in intersect(names(ds), new_ids)) {
      if (identical(report_info(x, id)$type, "listing")) x <- .toc_listing_data(x, id)
    }
  }
  # the template the TOC names, to a report with none: after its set and its
  # dataset, which it keeps, and before the analysis data (a template's
  # report has the template's)
  templates <- .toc_templates(x, spec)
  for (i in which(!is.na(templates$template))) {
    x <- .spec_choose_template(x, templates$output_id[i], templates$template[i])
  }
  if (length(ds) && isTRUE(make_data)) {
    for (id in names(ds)) {
      if (!id %in% new_ids && !isTRUE(again)) next
      if (!identical(report_info(x, id)$type, "table")) next
      # (a report made from a template: its data are the template's)
      if (!is.null(.tpl_of(x, id))) {
        of_tpl <- c(of_tpl, id)
        next
      }
      x <- .ard_edit(x, id, function(x) .toc_make_data(x, id))
      made <- c(made, attr(x, "made"))
      attr(x, "made") <- NULL
    }
  }
  if (length(made)) attr(x, "made") <- unique(made)
  # the names of its program and its file, in its entry of the study's TOC
  for (cn in intersect(c("program", "file"), names(spec$report))) {
    ids <- rep$output_id[rep$status %in% c("new", "changed", "same")]
    v <- stats::setNames(as.character(spec$report[[cn]][match(ids, spec$report$output_id)]), ids)
    x <- .set_toc_key(x, cn, as.list(v[!is.na(v)]))
  }
  # its remark, the report's own `note:`; one written here stays
  if ("note" %in% names(spec$report)) for (id in rep$output_id[rep$status %in% c("new", "changed", "same")]) {
    v <- spec$report$note[match(id, spec$report$output_id)]
    o <- x$spec$outputs[[id]]
    if (.is_blank(v) || !(.is_blank(o$note %||% NA) || identical(o$note, last[[id]]$note))) next
    o$note <- v
    x <- .spec_set_output(x, id, o)
  }
  # the lines of the reports already there
  ln <- rbind(changes$lines, changes$kept)
  for (id in unique(ln$output_id)) {
    bands <- list()
    for (sh in unique(ln$sheet[ln$output_id == id])) {
      m <- .toc_merge(x, spec, last, id, sh, title_offset)
      rows <- m$rows
      for (k in names(m$alt)) {
        if (!paste(id, sh, k, sep = "|") %in% use_toc) next
        i <- which(rows$.place == k)
        for (cn in c(.toc_cells, ".was")) rows[[cn]][i] <- m$alt[[k]][[cn]]
      }
      bands[[sh]] <- rows
    }
    x <- .toc_put_lines(x, id, bands)
  }
  # the report's information (its label, title, analysis set text, section):
  # the TOC's where the report has none or what the last TOC said; edited
  # or cleared here, it stays unless chosen (`use_toc`: "<id>|info|<name>")
  # (written where the report has none, even when it prints the same from
  # its default: the TOC's information is the report's from now on -- but
  # the analysis set's text: the one the data's set gives is not written,
  # or the header would go on saying it after the set is changed)
  prints <- if (any(lengths(attr(spec, "populations")))) .toc_printed(x) else function(id) character()
  # (every report's read first, then written: a write has every report's rows
  # worked out again at the next reading)
  info <- lapply(rep$output_id[rep$status %in% c("new", "changed", "same")], function(id) {
    .toc_info_changes(x, spec, last, id, prints(id)["OUTPUT_POPULATION"])
  })
  for (inf in info) {
    for (j in seq_len(nrow(inf))) {
      id <- inf$output_id[j]
      k <- inf$name[j]
      if (inf$action[j] %in% c("add", "update") ||
          paste(id, "info", k, sep = "|") %in% use_toc) {
        x <- if (identical(k, "REPORT_LABEL")) .set_report_label(x, id, inf$toc[j]) else
          .set_report_info(x, id, k, inf$toc[j])
      }
    }
  }
  # the template's footnote lines the TOC's footnotes do not have are left
  # out of the report (!unset; spec 2-1-3-1)
  un <- attr(spec, "footnote_unset")
  for (k in seq_len(nrow(un))) {
    if (un$output_id[k] %in% output_ids(x)) {
      x <- .pgs_set_line(x, un$output_id[k], "footnotes", un$line[k], omit = TRUE)
    }
  }
  attr(x, "set_moved") <- if (nrow(moved)) moved
  attr(x, "of_template") <- if (length(of_tpl)) of_tpl
  attr(x, "left") <- if (length(left)) left
  none <- templates[!is.na(templates$why), , drop = FALSE]
  attr(x, "no_template") <- if (nrow(none)) none
  x
}

# The import summary's lines of the reports already there whose analysis
# set the TOC moved (toc_apply()'s attribute `set_moved`): "<id>: set <old>
# -> <new>", one a report; none when no set moved
.toc_set_lines <- function(moved, t = identity) {
  if (is.null(moved) || !nrow(moved)) return(character())
  none <- t("(none)")
  sprintf(t("%s: set %s -> %s"), moved$output_id,
          ifelse(is.na(moved$from), none, moved$from), ifelse(is.na(moved$to), none, moved$to))
}

#' What a TOC said, kept for the next time one is taken in
#'
#' @param spec What [tflspec::tfl_read_toc()] returned.
#' @param title_offset As [toc_changes()].
#' @param last The snapshot of the TOCs taken in before: the reports they
#'   gave that this TOC has not are kept (`in_toc = FALSE`), so a report
#'   once taken in from a TOC is said to be missing every time.
#' @return A list by output id: its `titles` and `footnotes` rows (as the
#'   study numbers them), `type` and `in_toc`.
#' @noRd
toc_snapshot <- function(spec, title_offset = 0L, last = NULL) {
  ids <- unique(stats::na.omit(spec$report$output_id))
  # (a report's remark only where the TOC gives one)
  remark <- function(id) {
    v <- spec$report$note[match(id, spec$report$output_id)]
    if (!.is_blank(v)) list(note = v)
  }
  now <- stats::setNames(lapply(ids, function(id) c(list(
    titles = .toc_lines(spec, "titles", id, title_offset),
    footnotes = .toc_lines(spec, "footnotes", id),
    type = spec$report$type[match(id, spec$report$output_id)],
    tokens = .toc_tokens(spec, id),
    in_toc = TRUE), remark(id))), ids)
  old <- (last %||% list())[setdiff(names(last %||% list()), ids)]
  old <- lapply(old, function(r) {
    r$in_toc <- FALSE
    r
  })
  c(now, old)
}

# A table's analysis data from its datasets (the report list's, the TOC's):
# for each dataset of the study that is not its analysis set's own (ADSL),
# <dataset>_<set> kept to the set's subjects (adsl_<set>) -- the one there
# with that definition, else one made.  Its set: the report's, else the
# study's first.  The planner, with attr "made".
.toc_make_data <- function(x, output_id) {
  before <- .adata_rows(x, output_id)$data_id
  po <- .study_rows(x, "populations")
  pop <- report_population(x, output_id)
  if (is.na(pop)) pop <- po$population_id[!is.na(po$population_id)][1L]
  out <- function(x) {
    attr(x, "made") <- setdiff(.adata_rows(x, output_id)$data_id, before)
    x
  }
  if (is.na(pop %||% NA)) return(out(x))
  v <- .split_bar(x$outputs$datasets[match(output_id, output_ids(x))])
  have <- .study_rows(x, "datasets")$dataset
  v <- have[match(toupper(v), toupper(have))]
  pds <- po$dataset[match(pop, po$population_id)]
  v <- setdiff(v[!is.na(v)], c(pds, tflspec::.subject_data()))
  if (!length(v)) return(out(x))
  x <- .ensure_pop_adata(x, output_id, pop)
  subj <- attr(x, "data_id")
  attr(x, "data_id") <- attr(x, "added") <- NULL
  for (d in v) {
    if (!is.na(.adata_same_as(.adata_rows(x, output_id), d, NA, subj, NA))) next
    nm <- .adata_free_name(x, output_id, .adata_default_name(d, pop))
    x <- set_analysis_data(x, output_id, nm, from = d, subjects_in = subj)
  }
  out(x)
}

# The analysis data a report starts with from its datasets (the report
# list's, the TOC's): those .toc_make_data() makes, the set's first
.report_toc_data <- function(x, output_id) {
  pop <- report_population(x, output_id)
  if (is.na(pop)) return(character())
  ad <- .adata_rows(x, output_id)
  po <- .study_rows(x, "populations")
  pds <- po$dataset[match(pop, po$population_id)]
  subj <- .adata_same_as(ad, if (is.na(pds)) tflspec::.subject_data() else pds, pop, NA, NA)
  if (is.na(subj)) return(character())
  v <- .split_bar(x$outputs$datasets[match(output_id, output_ids(x))] %||% NA)
  have <- .study_rows(x, "datasets")$dataset
  v <- setdiff(have[match(toupper(v), toupper(have))], c(NA, pds))
  own <- vapply(v, function(d) .adata_same_as(ad, d, NA, subj, NA), "")
  c(own[!is.na(own)], subj)
}

#' The analysis set each report of a TOC names
#'
#' The TOC's population column, by report: its text (`text`, "Safety
#' Population") and the study's analysis set it is (`population_id`: its id,
#' its label, a usual word for its flag, or its id in the text; `NA` when
#' none).
#'
#' @param x A `tflplanner`.
#' @param path,sheet,skip The TOC, as [tflspec::tfl_read_toc()] reads it;
#'   or, `path`, the TOC's rows as a data frame (the `reports` of
#'   [toc_import_read()]: nothing is read again).
#' @param id_col,pop_col Its columns of the report IDs and the populations.
#' @param data The data of the analysis sets (ADSL), for its flags' labels.
#' @return A data frame: output_id, text, population_id.
#' @noRd
toc_populations <- function(x, path, id_col = "output_id", pop_col = "population",
                            sheet = NULL, skip = 0L, data = NULL) {
  d <- if (is.data.frame(path)) path else .toc_raw(path, sheet, skip)
  if (is.null(d) || !all(c(id_col, pop_col) %in% names(d))) {
    return(data.frame(output_id = character(), text = character(),
                      population_id = character(), stringsAsFactors = FALSE))
  }
  id <- trimws(as.character(d[[id_col]]))
  v <- trimws(as.character(d[[pop_col]]))
  keep <- !is.na(id) & nzchar(id) & !is.na(v) & nzchar(v)
  id <- id[keep]
  v <- v[keep]
  u <- unique(v)
  m <- stats::setNames(vapply(u, function(s) .pop_match(x, s, data), ""), u)
  data.frame(output_id = id, text = v, population_id = unname(m[v]),
             stringsAsFactors = FALSE)
}

.toc_raw <- function(path, sheet = NULL, skip = 0L) {
  tryCatch(
    if (tolower(tools::file_ext(path)) == "csv") {
      suppressWarnings(utils::read.csv(path, skip = skip, check.names = FALSE,
                                       colClasses = "character",
                                       fileEncoding = "UTF-8-BOM"))
    } else {
      as.data.frame(readxl::read_excel(path, sheet = sheet %||% 1L, skip = skip,
                                       col_types = "text"))
    }, error = function(e) NULL)
}

# ---- the mapping: which of a TOC's columns is what -------------------------

# The company's toc_map with a TOC's column names added to its items'
# candidates in one rule set (what "remember this mapping" writes; by
# default the set `standard`, or the sheet's only set)
.toc_map_learn <- function(std, map, rule_set = NULL) {
  if (!"rule_set" %in% names(std)) std$rule_set <- NA_character_
  rs <- ifelse(is.na(std$rule_set) | !nzchar(trimws(std$rule_set)), "standard",
               trimws(std$rule_set))
  set <- rule_set %||% "standard"
  for (it in names(map)) {
    cols <- map[[it]]
    cols <- cols[!is.na(cols) & nzchar(cols)]
    if (!length(cols)) next
    i <- which(std$item == it & rs == set)[1L]
    if (is.na(i)) {
      std[nrow(std) + 1L, ] <- NA
      i <- nrow(std)
      std$item[i] <- it
      std$rule_set[i] <- set
      rs[i] <- set
    }
    have <- if (is.na(std$columns[i])) character() else
      trimws(strsplit(std$columns[i], "|", fixed = TRUE)[[1L]])
    new <- cols[!tolower(cols) %in% tolower(have)]
    std$columns[i] <- paste(c(have, new), collapse = " | ")
  }
  std
}

# A rule set's settings with what an import learnt: a sheet's name a TOC
# sheet's candidate, the Topline sheet's too, a header row beyond the rows
# scanned raises them, the id rule chosen (D13)
.toc_rules_learn <- function(tr, rule_set, sheet = NULL, topline_sheet = NULL,
                             header_row = NULL, id_rule = NULL) {
  i <- match(rule_set, trimws(tr$rule_set))
  if (is.na(i)) {
    tr[nrow(tr) + 1L, ] <- NA
    i <- nrow(tr)
    tr$rule_set[i] <- rule_set
  }
  add <- function(col, v) {
    if (is.null(v) || is.na(v) || !nzchar(v)) return()
    have <- .toc_cands(.or_na(tr[[col]][i], .toc_rule_defaults[[col]]))
    if (!.toc_name_hit(v, have)) tr[[col]][i] <<- paste(c(have, v), collapse = " | ")
  }
  add("sheet_names", sheet)
  add("topline_sheet_names", topline_sheet)
  hr <- suppressWarnings(as.integer(header_row %||% NA))
  now <- suppressWarnings(as.integer(.or_na(tr$header_rows[i], .toc_rule_defaults$header_rows)))
  if (!is.na(hr) && !is.na(now) && hr > now) tr$header_rows[i] <- as.character(hr)
  if (!is.null(id_rule) && !is.na(id_rule) && id_rule %in% .toc_id_rules) tr$id_rule[i] <- id_rule
  tr
}

# Remember a mapping in the company standards in tflplanner's home (the
# workbook is written there, from the standards in use, when there is none):
# the columns into the rule set's toc_map rows, and with `sheet` /
# `topline_sheet` / `header_row` / `id_rule` what the import found or was
# told, into its toc_rules row.  The write is safe: temp file, checked,
# the old file kept as .prev.
remember_toc_map <- function(map, home = tflplanner_home(), rule_set = NULL,
                             sheet = NULL, topline_sheet = NULL, header_row = NULL,
                             id_rule = NULL) {
  s <- company_standards(home)
  s$toc_map <- .toc_map_learn(s$toc_map, map, rule_set)
  if (!is.null(rule_set) || !is.null(sheet) || !is.null(header_row) || !is.null(id_rule)) {
    s$toc_rules <- .toc_rules_learn(s$toc_rules %||% .builtin_standards()$toc_rules,
                                    rule_set %||% "standard", sheet, topline_sheet,
                                    header_row, id_rule)
  }
  f <- .standards_file(home)
  lose <- if (file.exists(f)) .standards_would_lose(f) else character()
  if (length(lose)) {
    stop("The TOC is taken in, but the mapping was not remembered: the company ",
         "standards workbook has content tflplanner would drop when it rewrites it (",
         paste(lose, collapse = "; "), "). Add the mapping to the workbook by hand, ",
         "or remove that content.", call. = FALSE)
  }
  .write_standards_safely(function(p) {
    writexl::write_xlsx(c(list(`_README` = .standards_readme()), s), p)
  }, f)
  invisible(f)
}

# ---- the record: input/toc/ ---------------------------------------------------

.toc_dir <- function(study) file.path(study$path, study_layout()[["toc_import"]])

#' Copy how a study reads its TOC to another study
#'
#' Copies the study's TOC profile (`input/toc/profile.yml`: the rule set,
#' the way the report IDs are made, the sheets and header rows, the
#' phase settings) to another study, as copying a study in the app does.
#' Not the TOCs it took in nor what they said (`last.json`): the other
#' study's TOC is its own, and its first one is compared with its own
#' lines.
#'
#' @param from,to `rtfstudy` objects ([open_study()]).
#' @return `TRUE` when there was a profile to copy, invisibly.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: it makes two studies)
#' from <- create_sample_study(run = FALSE)
#' to <- create_study("OTHER-01", series = "tflspec_v1")
#' toc_copy_profile(from, to)  # FALSE: the sample took in no TOC, no profile
#' }
#' options(old)
#' @export
toc_copy_profile <- function(from, to) {
  f <- file.path(.toc_dir(from), "profile.yml")
  if (!file.exists(f)) return(invisible(FALSE))
  dir.create(.toc_dir(to), recursive = TRUE, showWarnings = FALSE)
  invisible(file.copy(f, file.path(.toc_dir(to), "profile.yml"), overwrite = TRUE))
}

#' TOCs taken into a study
#'
#' `toc_imports()`: the record of every TOC taken in (`input/toc/imports.csv`:
#' `import_id`, `file`, `original`, `imported`, `user`, `md5`, `reports`,
#' `new`, `changed`, `missing`; for one taken in by the company's rules
#' also `rule_set`, `standards_md5` -- the company standards' md5 then,
#' blank for the built-in ones --, `sources`, `unread`, `warnings`; several
#' files ` | ` between them).  `toc_last()`: what the last TOC taken in
#' said, by report (`toc_snapshot()`), or `NULL`.  (Each report's shell
#' sheet is kept in `input/toc/shells.csv`: `output_id`, `file` -- the copy
#' in `input/toc` --, `original`, `sheet`, `phase`, `md5`, `import_id`.)
#' `toc_profile()`: what the study's last import chose
#' (`input/toc/profile.yml`: the rule set, the id rule, the overrides, each
#' source's sheet and header row), or `NULL`.
#'
#' @param study An `rtfstudy`.
#' @return A data frame; a list or `NULL`.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: it makes the sample study)
#' s <- create_sample_study(run = FALSE)
#' toc_imports(s)  # no TOC taken in yet: no rows
#' toc_last(s)     # NULL: nothing said by a last TOC
#' }
#' options(old)
#' @export
toc_imports <- function(study) {
  f <- file.path(.toc_dir(study), "imports.csv")
  cols <- .toc_import_cols
  if (!file.exists(f)) {
    return(as.data.frame(stats::setNames(
      replicate(length(cols), character(), simplify = FALSE), cols)))
  }
  d <- utils::read.csv(f, colClasses = "character", na.strings = "")
  # a record written before a column was added: blank
  for (cn in setdiff(cols, names(d))) d[[cn]] <- rep(NA_character_, nrow(d))
  d[c(cols, setdiff(names(d), cols))]
}

.toc_import_cols <- c("import_id", "file", "original", "imported", "user", "md5",
                      "reports", "new", "changed", "missing", "rule_set",
                      "standards_md5", "sources", "unread", "warnings")

#' @rdname toc_imports
#' @export
toc_last <- function(study) {
  f <- file.path(.toc_dir(study), "last.json")
  if (!file.exists(f)) return(NULL)
  j <- jsonlite::read_json(f, simplifyVector = TRUE)
  lapply(j, function(r) {
    for (sh in .toc_sheets) {
      d <- r[[sh]]
      if (is.null(d) || !length(d)) {
        r[sh] <- list(NULL)
        next
      }
      d <- as.data.frame(d, stringsAsFactors = FALSE)
      d[] <- lapply(d, as.character)
      r[[sh]] <- d
    }
    r
  })
}

#' @rdname toc_imports
#' @noRd
toc_profile <- function(study) {
  f <- file.path(.toc_dir(study), "profile.yml")
  if (!file.exists(f)) return(NULL)
  yaml::read_yaml(f)
}

# Keep a TOC taken in: its copies (read-only), the record's row, and what it
# said (for the next time).  `path` and `original`: one file or several.
# With `result` (a toc_import): its rule set, the shell links, the profile,
# the problems and each report's TOC facts besides the spec
.toc_record <- function(study, path, original, changes, snapshot, result = NULL) {
  dir <- .toc_dir(study)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  log <- toc_imports(study)
  id <- paste0("TOC", formatC(nrow(log) + 1L, width = 3L, flag = "0"))
  nm <- paste0(id, "_", basename(original))
  dest <- file.path(dir, nm)
  for (k in seq_along(path)) {
    if (file.exists(dest[k])) Sys.chmod(dest[k], "0644")
    file.copy(path[k], dest[k], overwrite = TRUE)
    Sys.chmod(dest[k], "0444")
  }
  md5 <- unname(tools::md5sum(dest))
  st <- changes$reports$status
  bar <- function(v) paste(v, collapse = " | ")
  std <- .standards_file()
  row <- data.frame(
    import_id = id, file = bar(nm), original = bar(basename(original)),
    imported = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    user = Sys.info()[["user"]], md5 = bar(md5),
    reports = as.character(sum(st != "missing")), new = as.character(sum(st == "new")),
    changed = as.character(sum(st == "changed")), missing = as.character(sum(st == "missing")),
    rule_set = if (!is.null(result)) result$rule_set$name else NA_character_,
    standards_md5 = if (!is.null(result) && file.exists(std)) unname(tools::md5sum(std)) else
      NA_character_,
    sources = as.character(length(path)),
    unread = if (!is.null(result)) as.character(sum(result$problems$level == "hand")) else
      NA_character_,
    warnings = if (!is.null(result)) as.character(sum(result$problems$level == "check")) else
      NA_character_,
    stringsAsFactors = FALSE)
  log <- log[intersect(names(log), names(row))]
  utils::write.csv(rbind(log, row), file.path(dir, "imports.csv"), row.names = FALSE, na = "")
  jsonlite::write_json(snapshot, file.path(dir, "last.json"), auto_unbox = TRUE,
                       null = "null", na = "null", pretty = TRUE)
  if (!is.null(result)) .toc_record_result(dir, id, result, nm, basename(original), md5)
  invisible(row)
}

# What an import by the rules adds to the record: shells.csv, profile.yml,
# problems.csv and reports.csv (each report's phase, SAP number, standard
# shell, reference, template name as given and where it is in the TOC)
.toc_record_result <- function(dir, id, result, copies, originals, md5) {
  r <- result$reports
  # a report's shell is in the source of that name: its copy, its name as
  # chosen
  k <- match(r$shell_file, vapply(result$sources, function(s) s$name, ""))
  links <- data.frame(output_id = r$output_id, file = copies[k], original = originals[k],
                      sheet = r$shell_sheet, phase = as.character(r$phase), md5 = md5[k],
                      import_id = id, stringsAsFactors = FALSE)
  links <- links[!is.na(links$sheet), , drop = FALSE]
  utils::write.csv(links, file.path(dir, "shells.csv"), row.names = FALSE, na = "")
  yaml::write_yaml(result$profile, file.path(dir, "profile.yml"))
  p <- result$problems
  p$args <- NULL
  utils::write.csv(p, file.path(dir, "problems.csv"), row.names = FALSE, na = "")
  ex <- data.frame(output_id = r$output_id, base_id = r$base_id,
                   phase = as.character(r$phase), sap_no = r$sap_no,
                   std_shell = r$std_shell, reference = r$reference, template = r$template,
                   batches = r$batches, source = r$.source, sheet = r$.sheet,
                   row = as.character(r$.row), import_id = id, stringsAsFactors = FALSE)
  utils::write.csv(ex, file.path(dir, "reports.csv"), row.names = FALSE, na = "")
  invisible(NULL)
}

#' Put what a TOC read by the rules says besides the spec into a study
#'
#' The reports' batches (the Topline flag, `toc_batches()`) go into the
#' report list's `batches` column: a report flagged gets the batch, one the
#' last TOC flagged and this one does not loses it; a batch given here is
#' kept, and nothing changes when the TOC has no flag column.
#'
#' @param x A `tflplanner`, after [toc_apply()].
#' @param result What [toc_import_read()] returned.
#' @param last The snapshot of the TOCs taken in before ([toc_last()]).
#' @return The `tflplanner`.
#' @noRd
toc_apply_extras <- function(x, result, last = NULL) {
  r <- result$reports
  if (!nrow(r) || !.toc_has_item(result, "topline")) return(x)
  name <- result$rule_set$settings$topline_batch
  on <- result$batches$output_id
  sets <- list()
  for (id in intersect(r$output_id, output_ids(x))) {
    i <- match(id, output_ids(x))
    have <- .split_bar(x$outputs$batches[i] %||% NA_character_)
    was <- name %in% unlist(last[[id]]$batches)
    if (id %in% on) {
      have <- union(have, name)
    } else if (was) {
      have <- setdiff(have, name)
    } else next
    sets[[id]] <- have
  }
  if (length(sets)) .set_report_batches(x, sets) else x
}

# The snapshot of a TOC read by the rules: toc_snapshot()'s, with each
# report's batches (so a flag dropped by the next TOC is seen)
.toc_snapshot_rules <- function(spec, title_offset, last, result) {
  snap <- toc_snapshot(spec, title_offset, last)
  b <- result$batches
  for (id in intersect(names(snap), result$reports$output_id)) {
    v <- b$batch[b$output_id == id]
    snap[[id]]$batches <- if (length(v)) as.list(v) else list()
  }
  snap
}
