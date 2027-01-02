# Suggested values for a template report's required variable-set arguments,
# from the study's data (inst/extdata/tpl_suggest.yml, a first draft the user
# edits).  The suggestion for a required argument that has no value and no
# tflspec default; nothing is filled in at run time.

# The candidate list used by default (a name in the table's `max:`/`stf:`
# lists): the one place to switch it.
.tpl_suggest_list <- "max"

.tpl_suggest_table <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      f <- system.file("extdata", "tpl_suggest.yml", package = "tflplanner")
      cache <<- if (nzchar(f)) tryCatch(yaml::read_yaml(f), error = function(e) list()) else list()
    }
    cache
  }
})

# The candidates present in `data_cols` (`dataset`: the one they are of, for a `by_data:` list), in candidate order; for a
# single-value argument the first present.  character(): none, or the
# template / argument / list is not in the table.
.tpl_suggest <- function(name, arg, data_cols, list = .tpl_suggest_list, study = NULL, dataset = NULL) {
  # (the group argument -- `by` of any template, a figure's `group` -- has no
  # default (PRINCIPLES 1.14): its suggestion is the study's
  # settings.treatment of the study spec (1.15), shown grey, never written
  # (1.16); none if it has none.  Not in the yml)
  if (arg %in% .tpl_group_args) {
    tr <- as.character(study$study$settings$treatment %||% character())
    return(if (.tpl_blank(tr)) character() else tr[1L])
  }
  tp <- .tpl_suggest_table()[[name]]
  if (!is.list(tp[[arg]])) return(character())
  cand <- tp[[arg]][[list]]
  # (`by_data:` a template used on several datasets: the candidates of the
  # dataset the field reads; none for a dataset it does not list)
  if (is.list(cand) && !is.null(names(cand)) && "by_data" %in% names(cand)) {
    cand <- cand$by_data[[toupper(as.character(dataset %||% "")[1L])]]
  }
  cand <- as.character(unlist(cand))
  if (!length(cand)) return(character())
  out <- cand[cand %in% as.character(data_cols)]
  if (arg %in% as.character(unlist(tp$single))) utils::head(out, 1L) else out
}

# The arguments that name a template's groups: `by` (a table's columns, a KM
# figure's curves) and a figure's `group`
.tpl_group_args <- c("by", "group")

# Empty: NULL, no element, or only blank text
.tpl_blank <- function(x) length(x) == 0L || !any(nzchar(trimws(as.character(unlist(x)))))

# The suggestion for a template's argument: the columns of the dataset the
# report reads (its dataset pick's value or default, .tpl_source_dataset();
# else `dataset`, the dataset the caller knows -- a report's own data steps;
# else the table's `data:`), taken as the add-report dialog takes them
# (.tpl_columns).
.tpl_suggest_for <- function(name, arg, data, args = list(), prm = .tpl_params(name), study = NULL,
                             dataset = NULL) {
  if (!arg %in% .tpl_group_args && is.null(.tpl_suggest_table()[[name]][[arg]])) return(character())
  dataset <- .tpl_source_dataset(args, prm) %||% dataset %||%
    .tpl_suggest_table()[[name]]$data
  .tpl_suggest(name, arg, .tpl_columns(data, dataset), study = study, dataset = dataset)
}

# ---- the add-report dialog's field -----------------------------------------
# A field with no value and no tflspec default shows the suggestion as its grey
# placeholder and at the top of its choices; nothing is filled in.  Only a value
# the person picks counts.  One selectize field for every type that can take a
# suggestion (vars, var, chips, levels): a single pick lists the suggested values
# as a group "Suggested"; a multi-pick has one item "Add all suggested (...)" there,
# which selectize's onItemAdd swaps for the suggested values, in order.

# The value of the "Add all suggested" item
.tpl_suggest_all <- "__tpl_suggest_all__"

# The suggestion as one line: the first few, then "..."
.tpl_suggest_line <- function(sugg, n = 5L) {
  paste0(paste(utils::head(sugg, n), collapse = ", "), if (length(sugg) > n) ", \u2026")
}

# A picked "Add all suggested" item taken for the suggested values, in its place
.tpl_suggest_expand <- function(v, sugg) {
  if (is.null(v) || !.tpl_suggest_all %in% v) return(v)
  at <- match(.tpl_suggest_all, v)
  unique(c(v[seq_len(at - 1L)], sugg, v[-seq_len(at)]))
}

# The selectize field of an argument that has a suggestion.  `choices`: the
# plain ones (an unnamed or named character vector; a blank "" first stays
# first).  `several`: a multi-pick.  `options`: the field's own selectize options.
# The suggested values are the group "Suggested", one item each, and are not in
# the plain list again.  A multi-pick has "Add all suggested (...)" at the top of
# that group while two or more suggested values are not yet in the field
# (selectize's onItemAdd / onItemRemove keep it; it is out of the search, and
# picking it adds the values and drops itself).  Esc in the field only closes its
# list (not the dialog); its list is no wider than the field.
.tpl_suggest_select <- function(input_id, lab, choices, sugg, several, options, t) {
  nm <- names(choices)
  if (is.null(nm)) nm <- choices
  choices <- stats::setNames(as.character(choices), nm)
  group <- t("Suggested")
  fmt <- sprintf(t("Add all suggested (%s)"), "{names}")
  blank <- choices[choices == ""]
  rest <- choices[choices != "" & !choices %in% sugg]
  # (each with the label its plain choice has)
  at <- match(sugg, choices)
  top <- stats::setNames(sugg, ifelse(is.na(at) | !nzchar(nm[at]), sugg, nm[at]))
  if (several && length(sugg) > 1L) {
    top <- c(stats::setNames(.tpl_suggest_all, sub("{names}", .tpl_suggest_line(sugg, 3L), fmt, fixed = TRUE)),
             top)
  }
  all_choices <- c(as.list(blank), stats::setNames(list(as.list(top)), group), as.list(rest))
  options$placeholder <- sprintf(t("Suggested: %s"), .tpl_suggest_line(sugg))
  cfg <- as.character(jsonlite::toJSON(
    list(all = I(as.character(sugg)), fmt = fmt, group = group, sentinel = .tpl_suggest_all),
    auto_unbox = TRUE))
  esc <- paste0("var s = this; this.$control_input.on('keydown', function(e) {",
                " if (e.key === 'Escape' || e.keyCode === 27) { s.close(); e.stopPropagation(); } });")
  width <- paste0("function($dd) { $dd.css({'max-width': this.$wrapper.outerWidth() + 'px', 'white-space': 'normal',",
                  " 'overflow-wrap': 'anywhere'}); }")
  if (several) {
    sync <- paste0(
      "function sync(s) { var C = ", cfg, ";",
      " var rem = C.all.filter(function(v) { return s.items.indexOf(v) < 0; });",
      " var has = s.options.hasOwnProperty(C.sentinel);",
      " if (rem.length >= 2) {",
      "  var d = {value: C.sentinel, optgroup: C.group, $order: -1,",
      "   label: C.fmt.replace('{names}', rem.slice(0, 3).join(', ') + (rem.length > 3 ? ', \u2026' : ''))};",
      "  if (has) s.updateOption(C.sentinel, d); else s.addOption(d);",
      " } else if (has) s.removeOption(C.sentinel);",
      " s.refreshOptions(false); }")
    options$onInitialize <- I(paste0("function() { ", esc, " }"))
    options$onItemAdd <- I(paste0(
      "function(value) { ", sync, " var s = this, C = ", cfg, ";",
      " if (value === C.sentinel) { s.removeItem(value);",
      "  for (var i = 0; i < C.all.length; i++) s.addItem(C.all[i]); }",
      " sync(s); }"))
    # (a value taken away with x: the list closed again -- not the swap of "Add all")
    options$onItemRemove <- I(paste0(
      "function(value) { ", sync, " if (value === '", .tpl_suggest_all, "') return;",
      " sync(this); this.close(); this.blur(); }"))
    options$onClear <- I(paste0("function() { ", sync, " sync(this); }"))
    # (a search never finds "Add all": its label holds the names)
    options$score <- I(paste0(
      "function(q) { var s = this.getScoreFunction(q);",
      " return function(it) { return (q && it.value === '", .tpl_suggest_all, "') ? 0 : s(it); }; }"))
  } else {
    options$onInitialize <- I(paste0("function() { ", esc, " }"))
  }
  options$onDropdownOpen <- I(width)
  shiny::selectizeInput(input_id, lab, all_choices, selected = if (several) character() else "",
                        multiple = several, width = "100%", options = options)
}

# ---- a required argument's proposal: population and param -------------------
# The series templates that made `population` (t_summary, f_km,
# f_km_fn, and f_trend / f_box / t_by_visit) and `param`
# (f_km, f_forest_hr) required have no default.  The planner proposes a value
# per report, shown grey like the other suggestions and never written until
# the person picks it (3-4-3): the analysis set from the report's purpose,
# the parameter from the data's PARAMCD.

# The words that say a report is safety's or efficacy's
.tpl_safety_words <- paste0("safety|adverse|\\bteaes?\\b|\\baes?\\b|exposure|laborator|\\blabs?\\b|vital|",
                            "\\becg\\b|electrocardio|death|concomitant|medical history|discontinu")
.tpl_efficacy_words <- paste0("efficacy|surviv|progression|response|\\b(os|pfs|orr|dfs|eff)\\b|hazard|",
                              "kaplan|\\bkm\\b|forest|tumou?r|endpoint")

# A report's purpose: "safety", "efficacy", or NA when it is not clear.  Its
# words (title, description) first -- when they say one of the two; else the
# template: a Kaplan-Meier or a forest plot is efficacy's.
.tpl_purpose <- function(name, text = "") {
  w <- tolower(paste(as.character(text), collapse = " "))
  s <- grepl(.tpl_safety_words, w, perl = TRUE)
  e <- grepl(.tpl_efficacy_words, w, perl = TRUE)
  if (s && !e) return("safety")
  if (e && !s) return("efficacy")
  if (s && e) return(NA_character_)
  if (grepl("(^|/)(f_)?(km|forest)", as.character(name)[1L])) "efficacy" else NA_character_
}

# The study's analysis set (a population_id of `x$ard$populations`) for a
# purpose: safety's is the one whose flag is SAFFL, efficacy's the first of
# FASFL, ITTFL, EFFFL (its id SAF, FAS, ITT, EFF when the flag is not told);
# NA when the study has none
.tpl_purpose_set <- function(x, purpose) {
  po <- .study_rows(x, "populations")
  if (is.null(po) || !nrow(po) || is.na(purpose)) return(NA_character_)
  ids <- as.character(po$population_id)
  fl <- vapply(as.character(po$where), .pop_flag, "")
  want <- if (identical(purpose, "safety")) "SAFFL" else c("FASFL", "ITTFL", "EFFFL")
  for (f in want) {
    hit <- ids[!is.na(fl) & fl == f]
    if (length(hit)) return(hit[1L])
    id <- sub("FL$", "", f)
    if (id %in% ids) return(id)
  }
  NA_character_
}

# The proposal for a template's `population`: the set of the report's
# purpose; character() when the purpose is not clear or the study has no such
# set -- then attribute `note` says why (shown beside the field)
.tpl_suggest_population <- function(x, name, text = "") {
  purpose <- .tpl_purpose(name, text)
  if (is.na(purpose)) {
    return(structure(character(), note = "The report's purpose does not say its analysis set: choose it."))
  }
  id <- .tpl_purpose_set(x, purpose)
  if (is.na(id)) {
    return(structure(character(), note = "The study has no analysis set registered for the report's purpose: choose one."))
  }
  id
}

# A template's dataset picks: the names of its params whose choices word is
# `study_data` (a pick of the study's datasets -- the records' `from`, the
# subjects' `subject_from` ...), in the template's order; none: character()
.tpl_dataset_args <- function(params) {
  p <- Filter(function(x) .field_tpl_offers(x, "study_data"), params)
  unname(vapply(p, function(x) as.character(x$name), ""))
}

# The dataset a template's records are from: the value of its first dataset
# pick (.tpl_dataset_args()), the report's argument else the param's
# default; NULL when neither says one
.tpl_source_dataset <- function(args, params) {
  a <- .tpl_dataset_args(params)
  if (!length(a)) return(NULL)
  p <- Filter(function(x) identical(x$name, a[[1L]]), params)[[1L]]
  v <- as.character(unlist(args[[a[[1L]]]] %||% p$default))
  if (length(v) == 1L && !is.na(v) && nzchar(v)) v
}
