# The analysis step of a report made from a layout or report template: the
# analyses the report adds to its template's, a card each.  Every field is
# drawn from tflspec's definitions of an analysis item's keys
# (tfl_arg_defs(fn = "analysis")) by its input form and type (arg_field()), as
# a data row's (R/data_card.R); no key has a field of its own here.
#
#   .acard_own(o)                     the analyses the report itself writes
#   .acard_template(o, study)         its template's, as they are resolved
#   .acard_written(e, defs, tpl_ids)  why an item stays in the file (NULL: a card)
#   .acard_ui(cards, ...)             the step's part: the template's analyses
#                                     named, the report's cards, the Add button
#   .acard_problems(e, ...)           what is missing in an item, what is wrong
#   .acard_put(o, k, e)               the report with one analysis put or removed
#   .acard_prints(content, kind)      where the result of an added one goes
#
# An item is written into the report only when it is whole and right: until
# then the card's values are the session's (R/srv_analysis_card.R).

# The definitions of the keys the card shows (NULL: a tflspec without them).
# The keys of tier "other" (R code, condition tables ...) are the file's: an
# item with one of them has no card
.acard_defs <- function() {
  d <- .arg_defs(fn = "analysis")
  if (!is.null(d)) d[!d$tier %in% "other", , drop = FALSE]
}

# The report's own analyses, a list; NULL: they are no list of items (R code)
.acard_own <- function(o) {
  a <- o$ard$analyses %||% list()
  if (is.list(a) && !is.object(a) && is.null(names(a))) a
}
# (... and the report with them: `a`, NULL or none: out)
.acard_own_set <- function(o, a) {
  if (!is.list(o$ard)) o$ard <- list()
  o$ard$analyses <- if (length(a)) a
  if (!length(o$ard)) o$ard <- NULL
  o
}
# ... those of its template (with its arguments, and the report's data rows);
# list(): none, or the report does not resolve yet
.acard_template <- function(o, study) {
  # (with none of its own the report as it is: resolved already for its cards)
  if (length(.acard_own(o))) o <- .acard_own_set(o, NULL)
  Filter(is.list, .tpl_resolve_kept(o, study)$ard$analyses %||% list())
}

# The names an item's results have in the ARD: its id, a variable's own, a
# condition row's, a level's of a nested count
.acard_ids <- function(e) {
  per <- as.character(unlist(e[["analysis_per"]]))
  level <- per[grepl("^level:", per)]
  out <- c(.item_id(e), unlist(e[["analysis_ids"]]),
           unlist(lapply(e[["conditions"]], function(r) if (is.list(r)) r[["analysis_id"]])),
           if (length(level)) strsplit(sub("^level:", "", level), ",", fixed = TRUE)[[1L]])
  out <- trimws(as.character(out))
  unique(out[!is.na(out) & nzchar(out)])
}
# ... of the template's analyses: the results' names, and its definition's own
# (an item made only when an argument asks for it, a name of several)
.acard_template_ids <- function(items, name, study_dir) {
  def <- tryCatch(.tflspec_fn(".tpl_def")(name, study_dir), error = function(e) NULL)
  unique(c(unlist(lapply(items, .acard_ids)), vapply(Filter(is.list, def$analysis %||% list()), .item_id, "")))
}

# A method's form, tflspec's: "subjects" (a count of subjects), "code" (its R),
# "" one that calls a function
.acard_form <- function(method, m = .std_ard_methods()) {
  k <- match(.method_kw(as.character(method %||% "")[1L]), m$method)
  if (is.na(k)) "" else .tflspec_fn(".method_form")(m, k, m$call[k])
}
# The analysis methods a card offers: a method whose analysis is R code or
# other analyses is written in the file
.acard_methods <- function(m = .std_ard_methods()) {
  code <- vapply(m$method, function(x) identical(.acard_form(x, m), "code"), NA)
  m[!code & !m$call %in% .stack_wrappers, , drop = FALSE]
}
# Does a method name its result's row by itself (a count of subjects), so that
# its `variables` is no column?
.acard_names_row <- function(method) identical(.acard_form(method), "subjects")

# Why an item of the report has no card, in words for the screen: a key of the
# file only, a template's analysis written over, a method of R code; NULL: it
# has one
.acard_written <- function(e, defs, tpl_ids = character(), t = identity) {
  if (!is.list(e) || is.object(e) || is.null(names(e)) || is.na(.item_id(e))) return(t("not a single analysis"))
  if (.item_id(e) %in% tpl_ids) return(t("changes the template's analysis"))
  more <- setdiff(names(e), defs$name)
  if (length(more)) return(paste(more, collapse = ", "))
  m <- as.character(unlist(e[["method"]]))[1L]
  all <- .std_ard_methods()
  if (.method_kw(m %||% "") %in% setdiff(all$method, .acard_methods(all)$method)) return(paste("method:", m))
  NULL
}

# ---- the fields ---------------------------------------------------------------

# The definition of a key as the card draws it now: the methods with their
# labels; a method that names its row takes a name typed
.acard_def <- function(defs, k, item, label = function(method, label) label) {
  d <- .arg_def(defs, k)
  if (identical(k, "method")) {
    m <- .acard_methods()
    d$values <- stats::setNames(m$method, sprintf("%s (%s)", label(m$method, m$label), m$method))
  }
  if (identical(k, "variables") && .acard_names_row(item[["method"]])) d$free <- TRUE
  d
}

# What the choices are made from (.choice_values()'s ctx): `data` the report's
# data rows, `cols(id)` the columns of one, the statistics of the item's method
.acard_sources <- function(item, data = character(), cols = function(id) NULL, t = identity) {
  m <- .std_ard_methods()
  k <- match(.method_kw(as.character(item[["method"]] %||% "")[1L]), m$method)
  stats <- .stat_labels(.stat_kinds(if (!is.na(k)) m$kind[k]), t)
  list(objects = list(data = data), vars = function(what) cols(what),
       stats = stats::setNames(stats$statistic, paste0(stats$statistic, " \u2014 ", stats$label)),
       args = item)
}

# One card.  `card`: list(cid, item, new); the messages under the fields and
# the card's own line are outputs (<cid>__say__<key>, <cid>__state), so that a
# field typed in is not drawn again for them
.acard_card <- function(card, defs, sources, lang = "en", label = function(method, label) label) {
  t <- function(x) tr(x, lang)
  item <- card$item
  field <- function(k) {
    d <- .acard_def(defs, k, item, label)
    help <- (if (identical(lang, "ja")) .dcard_one(d$help_ja)) %||%
      t(.dcard_one(d$help_en) %||% .dcard_one(d$description) %||% "")
    if (identical(k, "statistics")) {
      help <- paste(help, t("Blank: the method's default. With fewer, a cell may lack a statistic it uses."))
    }
    f <- arg_field(card$cid, k, d$type, label = .def_label(d), value = item[[k]],
                   default = if (!is.null(b <- .def_blank(d))) tflspec::tfl_r(b),
                   help = help, required = isTRUE(d$required), lang = lang, def = d, ctx = sources)
    f <- htmltools::tagAppendChild(f, shiny::uiOutput(paste0(card$cid, "__say__", k)))
    if (identical(k, "variables") && isTRUE(d$free)) {
      f <- htmltools::tagAppendChild(f, shiny::div(
        class = "rp-field-hint", t("With this method, a name for the result's row (e.g. Any): type it.")))
    }
    f
  }
  up <- defs$name[defs$tier %in% c("required", "key")]
  low <- setdiff(defs$name, up)
  set <- intersect(low, names(item))
  builder_card(card$cid, "analysis", label = .or_na(.item_id(item), "-"), lang = lang, switchable = FALSE,
               from = "own", empty = if (isTRUE(card$new)) "Not in the report yet", tools = "remove", body = shiny::tagList(
                 shiny::uiOutput(paste0(card$cid, "__state")),
                 lapply(up, field),
                 if (length(set)) shiny::div(class = "small text-muted rp-dc-set",
                                             sprintf(t("Set in More settings: %s"), paste(set, collapse = ", "))),
                 if (length(low)) arg_more(card$cid, "analysis", schema = .dcard_schema(defs), lang = lang,
                                           rest = low, fields = lapply(low, field))))
}

# An analysis in a line: what it is, its method, data and variables
.acard_line <- function(e, t = identity) {
  one <- function(k) {
    v <- e[[k]]
    if (!is.null(v) && !.is_unset(v)) .dcard_text(v)
  }
  lab <- e[["label"]]
  if (is.list(lab)) lab <- lab[[1L]]
  shiny::tagList(shiny::code(.item_id(e)), " ",
                 paste(c(if (length(lab)) t(as.character(lab)[1L]), one("method"), one("data"), one("variables")),
                       collapse = " \u00b7 "))
}

# The step's part: the template's analyses (`tpl`) named, the report's in the
# order of its file -- a card each (`cards`: .acard_card()'s; with `written`,
# why it is in the file only) --, the Add button, and where a result goes
# (`prints`).  NULL without the definitions
.acard_ui <- function(cards, tpl, defs, sources_of, prints = NULL, lang = "en",
                      label = function(method, label) label) {
  if (!is.data.frame(defs) || !nrow(defs)) return(NULL)
  t <- function(x) tr(x, lang)
  line <- function(...) shiny::div(class = "small text-muted", ...)
  shiny::div(
    class = "rp-an mb-2",
    shiny::h6(class = "mb-1", t("The report's analyses")),
    if (length(tpl)) shiny::div(
      class = "mb-2 rp-an-tpl", line(t("The template's analyses (changed by its arguments, not here):")),
      lapply(tpl, function(e) line(.acard_line(e, t)))),
    lapply(cards, function(card) {
      if (is.null(card$written)) return(.acard_card(card, defs, sources_of(card$item), lang, label))
      shiny::div(
        class = "rp-card rp-card-open rp-an-file mb-2",
        shiny::div(class = "rp-card-head", shiny::span(class = "rp-card-title", .item_id(card$item)),
                   shiny::span(class = "rp-badge", t("Written in the file")),
                   shiny::span(class = "small text-muted", card$written)),
        shiny::div(class = "rp-card-body", line(t("The form does not show all of it: change it in the report's file. It is kept as it is."))))
    }),
    .btn("tpl_an_add", paste0("+ ", t("Add an analysis")), class = "btn-sm btn-outline-primary"),
    if (length(prints)) shiny::div(class = "small text-muted mt-1 rp-an-prints", prints))
}

# ---- what may be written --------------------------------------------------------

# What keeps an item out of the report: `missing`, the required keys with no
# value; `wrong`, a sentence by key.  `ids` the names the template's and the
# report's other analyses have, `data` the report's data rows, `cols(id)` a
# data row's columns (NULL: not known, nothing said), `needs(method)` a
# sentence when its package is not installed, `own` the study's own functions,
# `dens` the denominators that are no data row
.acard_problems <- function(e, defs, ids = character(), data = character(), cols = function(id) NULL,
                            needs = function(method) NULL, own = character(), dens = character(), t = identity) {
  blank <- function(k) is.null(e[[k]]) || .is_unset(e[[k]]) || !any(nzchar(trimws(as.character(unlist(e[[k]])))))
  one <- function(k) as.character(unlist(e[[k]]))[1L]
  wrong <- list()
  say <- function(k, words, ...) if (is.null(wrong[[k]])) wrong[[k]] <<- sprintf(t(words), ...)
  if (!blank("id")) {
    if (!grepl("^[A-Za-z][A-Za-z0-9_.-]*$", one("id"))) {
      say("id", "An analysis ID starts with a letter, then letters, digits, _ . or - (no space).")
    }
    if (one("id") %in% ids) say("id", "The report has an analysis %s already (its template's or its own): give another ID.", one("id"))
  }
  if (!blank("method")) {
    m <- one("method")
    if (!m %in% c(.std_ard_methods()$method, own) && !grepl("::", m, fixed = TRUE)) {
      say("method", "There is no analysis method %s.", m)
    }
    wrong[["method"]] <- wrong[["method"]] %||% needs(m)
  }
  if (!blank("data") && !one("data") %in% data) say("data", "The report has no data row %s.", one("data"))
  if (!blank("denominator") && !inherits(e[["denominator"]], "tfl_r") && !one("denominator") %in% c(data, dens)) {
    say("denominator", "The report has no data row %s.", one("denominator"))
  }
  known <- if (!blank("data") && is.null(wrong$data)) cols(one("data"))
  for (k in c("by", "variables")) {
    if (is.null(known) || blank(k) || inherits(e[[k]], "tfl_r")) next
    if (k == "variables" && .acard_names_row(one("method"))) next
    gone <- setdiff(as.character(unlist(e[[k]])), known)
    if (length(gone)) say(k, "Not a column of the data row %s: %s", one("data"), paste(gone, collapse = ", "))
  }
  if (inherits(e[["where"]], "tfl_r")) {
    ok <- tryCatch(length(parse(text = as.character(e[["where"]]), keep.source = FALSE)) == 1L, error = function(err) FALSE)
    if (!ok) say("where", "The subset is not an R condition: %s", as.character(e[["where"]]))
  }
  # (a method that summarizes or counts variables needs one; a count of subjects does not)
  m <- .std_ard_methods()
  vars <- !isTRUE(m$kind[match(.method_kw(one("method") %||% ""), m$method)] %in% c("none", NA)) &&
    !.acard_names_row(one("method"))
  need <- defs$name[vapply(defs$name, function(k) {
    blank(k) && (isTRUE(.arg_def(defs, k)$required) || (k == "variables" && !blank("method") && vars))
  }, NA)]
  list(missing = need, wrong = wrong)
}

# A key's value read from the card: is it the one the item has?
.acard_same <- function(a, b, def) {
  if (identical(.def_input(def), "condition") && !.is_unset(a) && !.is_unset(b)) return(.cond_same(a, b))
  .dcard_same(a, b)
}

# The report with its `k`-th analysis `e` (NA: a new one, after the others;
# `e` NULL: out); the others stay as they are
.acard_put <- function(o, k, e) {
  a <- .acard_own(o)
  if (is.null(e)) a <- a[-k] else if (is.na(k)) a <- c(a, list(e)) else a[[k]] <- e
  .acard_own_set(o, a)
}

# A new item: an ID no analysis has, on the first data row and in the groups of
# the template's analyses
.acard_new <- function(ids, data, tpl) {
  by <- Filter(length, lapply(tpl, function(e) if (!.is_unset(e[["by"]])) as.character(unlist(e[["by"]]))))
  c(list(id = .acard_new_id(ids)), if (length(data)) list(data = data[[1L]]), if (length(by)) list(by = by[[1L]]))
}
# a name no analysis has: A1, A2 ...
.acard_new_id <- function(ids) {
  k <- 1L
  while (paste0("A", k) %in% ids) k <- k + 1L
  paste0("A", k)
}

# Where the result of an added analysis goes, in a sentence: by what the
# report's own table plan says -- a table with a row (or a column) a variable
# has one for it, one whose rows are something else has no heading for it
.acard_prints <- function(content, kind = "table", t = identity) {
  if (identical(kind, "figure")) {
    return(t("The result goes into the ARD. The figure does not draw it by itself: to draw it, add a part that reads it in the content step."))
  }
  if (inherits(content, "tfl_r")) {
    return(t("The result goes into the ARD. To print it, read it from ard in the R code of the content step."))
  }
  plan <- Filter(function(it) is.list(it) && identical(as.character(it$fn), "table_plan"), content %||% list())
  if (!length(plan)) return(t("The result goes into the ARD."))
  a <- plan[[length(plan)]]$args
  names_in <- function(x) unique(as.character(unlist(x)))
  if (length(a[["value"]])) {
    return(t("The result goes into the ARD. This table is made of records and does not print it: to print it, write the processing into the report (the button beside the template) and change its content."))
  }
  if ("variable" %in% names_in(a[["rows"]])) return(t("The table prints the result by itself, in rows after the others."))
  if ("variable" %in% names_in(a[["cols"]])) return(t("The table has a column for each variable: the result comes as columns of its own."))
  sprintf(t("The result goes into the ARD. This table's rows are by %s, so a row of it has no heading: to print it with one, write the processing into the report (the button beside the template) and change its content."),
          paste(unique(c(names_in(a[["rows"]]), setdiff(names_in(a[["label"]]), c("FALSE", "TRUE", NA)))), collapse = ", "))
}
