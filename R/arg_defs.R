# The argument definitions of the cards: tflspec's tfl_arg_defs() (one
# table for every card -- a schema function's arguments, a data: row's and
# an analysis item's keys, a template's params), read once a session, and
# the choices of a "pick" resolved from its source words.
#
#   .arg_defs(fn = , template = )    the table, NULL when tflspec has none
#   .arg_def(defs, name)             one row as a list
#   .choice_values(sources, ctx)     the source words -> the choices offered
#                                    (ctx: vars, levels, objects, ..., args)
#   .tpl_params_from_defs(defs)      a template's defs as its card's params

# ---- the table, cached -------------------------------------------------------

.arg_defs_cache <- new.env()

# tflspec's definitions of a card's arguments: `fn` a schema function, "data"
# or "analysis"; `template` "<series>/<template>", read from the study's
# copy when `study_dir` is given (tfl_arg_defs(study_dir =)), else from the
# series folders.  NULL when tflspec has no tfl_arg_defs() or the call
# stops (a template with no series file yet).  Read once a session
# (.arg_defs_reset() forgets them; a study's copy again when its file
# changes).  A function's are read in the open report's scope
# (.in_cards_scope()): a function of its template's series (tflspec#1096)
# has defs there only, kept by that scope.
.arg_defs <- function(fn = NULL, template = NULL, study_dir = NULL) {
  if (is.null(fn) == is.null(template)) return(NULL)
  key <- if (!is.null(fn)) paste0("fn:", fn) else paste0("template:", template)
  sk <- if (!is.null(fn)) .cards_scope_key(fn)
  if (!is.null(sk)) key <- paste0(key, "@", sk)
  if (!is.null(template) && !is.null(study_dir)) {
    f <- .tpl_copy_file(study_dir, template)
    key <- paste0(key, "@", study_dir, "@", unname(tools::md5sum(f)))
  }
  if (exists(key, envir = .arg_defs_cache, inherits = FALSE)) {
    return(get(key, envir = .arg_defs_cache, inherits = FALSE))
  }
  f <- if (requireNamespace("tflspec", quietly = TRUE)) {
    get0("tfl_arg_defs", envir = asNamespace("tflspec"), inherits = FALSE)
  }
  out <- if (is.function(f)) {
    tryCatch({
      d <- if (!is.null(fn)) .in_cards_scope(f(fn = fn)) else if (!is.null(study_dir)) {
        f(template = template, study_dir = study_dir)
      } else {
        f(template = template)
      }
      if (is.data.frame(d)) d
    }, error = function(e) NULL)
  }
  assign(key, out, envir = .arg_defs_cache)
  out
}

.arg_defs_reset <- function() {
  rm(list = ls(.arg_defs_cache, all.names = TRUE), envir = .arg_defs_cache)
  invisible()
}

# One argument's row as a list (its list columns unwrapped); NULL when the
# table has no such argument
.arg_def <- function(defs, name) {
  if (!is.data.frame(defs) || !nrow(defs) || is.null(name)) return(NULL)
  i <- match(name, defs$name)
  if (is.na(i)) return(NULL)
  row <- lapply(names(defs), function(k) {
    v <- defs[[k]][[i]]
    if (is.factor(v)) v <- as.character(v)
    v
  })
  names(row) <- names(defs)
  row
}

# The fields a def adds to a schema argument (.schema_of())
.arg_def_fields <- c("input", "choices", "values", "free", "ordered", "columns", "new_row", "step",
                     "tier", "required", "unset", "default", "default_kind")

# A schema entry with its arguments' definitions: each argument gains the
# def's fields (.arg_def_fields) -- its label and help stay the schema's,
# the def's description the help when the schema has none; a default the
# schema gives is kept.  No defs: the entry as it was.
.schema_with_defs <- function(ent, defs) {
  if (is.null(ent) || !is.data.frame(defs) || !nrow(defs) || !length(ent$args)) return(ent)
  # (not `...`: tflspec's row of the dots describes them, a card has no
  # field of them)
  for (a in setdiff(intersect(names(ent$args), defs$name), "...")) {
    d <- .arg_def(defs, a)
    x <- ent$args[[a]] %||% list()
    for (k in setdiff(.arg_def_fields, c("default", "default_kind"))) {
      v <- d[[k]]
      if (length(v) && !(length(v) == 1L && is.atomic(v) && is.na(v))) x[[k]] <- v
    }
    dv <- d[["default"]]
    if (is.null(x[["default"]]) && !is.null(dv) && !inherits(dv, "tfl_tagged")) x[["default"]] <- dv
    # (its kind only beside a default: `$default` matches no default_kind)
    if (!is.null(x[["default"]]) && length(d$default_kind) == 1L && !is.na(d$default_kind)) {
      x$default_kind <- d$default_kind
    }
    if (is.null(x$help) && is.null(x$description) && length(d$description) &&
          !is.na(d$description) && nzchar(d$description)) {
      x$help <- d$description
    }
    ent$args[[a]] <- x
  }
  ent
}

# ---- the choices of a pick ---------------------------------------------------

# the closed list of choice sources: tflspec's one list (tfl_choice_sources(),
# canon 2 row 11-28), read here and never copied -- its words, their groups'
# names and the old words with what to write instead
.choice_sources <- function() tflspec::tfl_choice_sources()

# an old word (report_data, ard, study_info) stops, naming the new one
.choice_old_stop <- function(w) {
  old <- attr(.choice_sources(), "old")
  stop(sprintf("The choice source \"%s\" is gone; write %s.", w, old[[w]]), call. = FALSE)
}

.choice_unknown_stop <- function(w) {
  if (w %in% names(attr(.choice_sources(), "old"))) .choice_old_stop(w)
  stop(sprintf("Unknown choice source \"%s\"; the sources are %s.", w,
               paste(.choice_sources()$word, collapse = ", ")), call. = FALSE)
}

# "objects(data), study_data" or c("vars(from)", "from_args(a, b)") -> the
# words, a comma inside brackets kept with its word
.choice_words <- function(sources) {
  if (is.null(sources) || !length(sources)) return(character())
  sources <- as.character(unlist(sources))
  sources <- sources[!is.na(sources)]
  if (!length(sources)) return(character())
  chars <- strsplit(paste(sources, collapse = ", "), "", fixed = TRUE)[[1L]]
  depth <- 0L
  for (i in seq_along(chars)) {
    if (chars[i] == "(") depth <- depth + 1L
    if (chars[i] == ")") depth <- depth - 1L
    if (chars[i] == "," && depth > 0L) chars[i] <- "\001"
  }
  parts <- trimws(strsplit(paste(chars, collapse = ""), ",", fixed = TRUE)[[1L]])
  parts <- gsub("\001", ",", parts, fixed = TRUE)
  parts[nzchar(parts)]
}

# a word's name and what is in its brackets: "vars(adsl)" -> list("vars",
# "adsl"); "vars(from_args(from))" -> list("vars", "from_args(from)") (a
# comma inside inner brackets kept with its part)
.choice_word_parse <- function(w) {
  name <- trimws(sub("[(].*$", "", w))
  inner <- if (grepl("(", w, fixed = TRUE)) sub("^[^(]*[(](.*)[)]\\s*$", "\\1", w) else ""
  args <- .choice_words(inner)
  list(name = name, args = args[nzchar(args)])
}

# what the ctx holds for `key` (a vector, a function of no argument, of
# `what`, or of `what` and `of` -- the data a variable's values are read
# from --, a list by name); NULL when it cannot say
.choice_ctx <- function(ctx, key, what = NULL, of = NULL) {
  x <- ctx[[key]]
  if (is.null(x)) return(NULL)
  if (is.function(x)) {
    return(tryCatch(switch(min(length(formals(x)), 2L) + 1L, x(), x(what), x(what, of)),
                    error = function(e) NULL))
  }
  if (is.list(x) && !is.data.frame(x)) {
    if (is.null(what)) return(NULL)
    return(x[[what]])
  }
  x
}

# What a word's brackets name (tflspec#821's rule): a name is itself (the
# data in vars(adsl), the variable in levels(SEX)); from_args(<arg>) is the
# value of the card's argument <arg>, else its default (ctx$defaults)
# (vars(from_args(from)): the columns of the data `from` names).  NULL when
# that argument has no single value.
.choice_ref <- function(ctx, name) {
  if (!grepl("^from_args\\s*[(].*[)]\\s*$", name)) return(name)
  a <- .choice_word_parse(name)$args
  v <- if (length(a)) ctx$args[[a[[1L]]]] %||% ctx$defaults[[a[[1L]]]]
  if (is.atomic(v) && length(v) == 1L && !is.na(v) && nzchar(v)) as.character(v)
}

# The data the word levels(<variable>, <data>) reads the variable's values
# from (tflspec's 1-22-12); NULL for a word that names none
.choice_levels_data <- function(sources, ctx) {
  for (w in .choice_words(sources)) {
    p <- .choice_word_parse(w)
    if (identical(p$name, "levels") && length(p$args) > 1L) return(.choice_ref(ctx, p$args[[2L]]))
  }
}

# a vector of choices (names its labels), the blanks out
.choice_vec <- function(x) {
  if (is.null(x) || !length(x)) return(character())
  if (is.data.frame(x)) x <- names(x)
  if (is.list(x)) x <- unlist(x)
  nm <- names(x)
  out <- as.character(x)
  names(out) <- if (is.null(nm)) out else ifelse(is.na(nm) | !nzchar(nm), out, nm)
  keep <- !is.na(out) & nzchar(out) & !duplicated(out)
  out[keep]
}

# One source word's choices: a named character vector (value, name its label)
.choice_one <- function(w, ctx, values = NULL) {
  p <- .choice_word_parse(w)
  ref <- function() if (length(p$args)) .choice_ref(ctx, p$args[[1L]])
  kind <- if (length(p$args)) p$args[[1L]]
  x <- switch(
    p$name,
    vars = if (length(p$args)) {
      what <- ref()
      if (!is.null(what)) .choice_ctx(ctx, "vars", what)
    } else .choice_ctx(ctx, "vars"),
    levels = .choice_ctx(ctx, "levels", ref(), .choice_levels_data(w, ctx)),
    codelist = .choice_ctx(ctx, "codelist", kind),
    # (columns(ard): the ARD's key columns; alone: the current content's)
    columns = .choice_ctx(ctx, "columns", ref()),
    # (the objects made above in this report, of one kind -- never the
    # study's datasets; figure_style(palette|marker))
    objects = , figure_style = if (!is.null(kind)) .choice_ctx(ctx, p$name, kind),
    # (format_sets: no provider until format sets are built -- no choices,
    # free input)
    populations = , study_data = , stats = , format_sets = , styles = ,
    tokens = .choice_ctx(ctx, p$name),
    fixed = values,
    # (an argument not written: its default, as .choice_ref() reads it)
    from_args = unique(unlist(lapply(p$args, function(a) {
      v <- ctx$args[[a]] %||% ctx$defaults[[a]]
      if (is.atomic(v)) as.character(v)
    }))),
    .choice_unknown_stop(p$name))
  .choice_vec(x)
}

# The choices of a pick from its source words (`sources`: tfl_arg_defs()'s
# `choices`), for .field_select(): one source a vector, several a list of
# groups in the words' order (each a list, its name the source's label).  A
# source the ctx cannot answer gives nothing; an unknown word stops.
#
# `ctx`, what the card knows (each a vector, or a function; by name a list):
#   vars       the columns, by data (vars(from): the data `from` names)
#   levels     the values, by variable (a function: and by the data named)
#   codelist   the code lists, by name
#   columns    an object's columns, by object (columns(ard): the ARD's key
#              columns); alone, the current content's
#   objects    the objects made above in this report, by kind (data, ard,
#              model, value, plot)
#   figure_style  the study's figure style's palette or markers, by kind
#   populations, study_data, stats, styles, tokens, format_sets
#              the lists themselves
#   args       the card's current arguments (from_args(a), and the data or
#              variable a word names)
#   defaults   the arguments' defaults, for one the card does not give
# `values`: the def's fixed values (`fixed`).
.choice_values <- function(sources, ctx = list(), lang = "en", values = NULL) {
  words <- .choice_words(sources)
  if (!length(words)) return(character())
  names(words) <- vapply(words, function(w) .choice_word_parse(w)$name, "")
  src <- .choice_sources()
  bad <- setdiff(names(words), src$word)
  if (length(bad)) .choice_unknown_stop(bad[[1L]])
  ctx <- ctx %||% list()
  got <- lapply(words, .choice_one, ctx = ctx, values = values)
  got <- got[lengths(got) > 0L]
  if (!length(got)) return(character())
  if (length(got) == 1L) return(got[[1L]])
  labs <- src[[paste0("label_", lang)]] %||% src$label_en
  labs <- labs[match(names(got), src$word)]
  # (two groups of one label -- vars(a), vars(b) -- named apart)
  labs <- make.unique(labs, sep = " ")
  stats::setNames(lapply(got, as.list), labs)
}

# ---- a template's params from its defs ---------------------------------------

# A def's type as a template parameter's (the card's field type)
.tpl_param_type <- function(d) {
  type <- d$type %||% "string"
  # (a table of a map or rows: the table field, R/arg_defs_table.R)
  if (identical(d$input, "table") && !is.null(.tbl_type(type))) return("table")
  if (length(d$values) && identical(d$input, "pick") && !grepl("^list<", type)) return("choice")
  # (a condition, or any R: the R field -- its text kept as R, never read as YAML)
  if (identical(d$input, "condition") || identical(type, "r")) return("r")
  if (grepl("^enum\\[", type)) return("choice")
  if (grepl("^(list<)?column>?$", type)) return("vars")
  if (grepl("^(list<)?level>?$", type)) return("levels")
  # (a pick of names its source words give -- objects(data), study_data,
  # populations, ...: chosen from them, tflspec#821)
  if (identical(d$input, "pick") && grepl("^(list<)?string>?$", type) &&
      length(.choice_words(d$choices))) return("pick")
  if (identical(type, "logical")) return("flag")
  if (type %in% c("number", "integer")) return("number")
  # (a sequence of plain values -- a heading's lines, sort keys, axis breaks:
  # a value a line, never the "name | text" rows, which read a map)
  if (grepl("^list<(string|number|integer)>$", type) && !identical(d$input, "pick")) return("lines")
  if (grepl("^list<", type)) return("list")
  "text"
}

# A default whose entries are R (value_labels: {SEX: !r study$codelists$SEX}):
# tfl_arg_defs() gives each as its text with the tag "r"; here as the R value
# a report's own argument has, so that a table's cell shows its code and an
# edit of another row writes it back as it was
.def_r_values <- function(v) {
  if (inherits(v, "tfl_tagged")) {
    if (!identical(attr(v, "tag"), "r")) return(v)
    return(tflspec::tfl_r(paste(as.character(unlist(v$value)), collapse = "\n")))
  }
  if (is.list(v) && !is.object(v)) v[] <- lapply(v, .def_r_values)
  v
}

# A template's defs as the parameters its card reads (name, type, doc,
# choices, default ..., and the def's own): a default tagged !study is the
# study key it reads, one tagged !fixed a parameter the card does not show
# (`hidden`), a !series or !unset one no default the card can show.
.tpl_params_from_defs <- function(defs) {
  if (!is.data.frame(defs) || !nrow(defs)) return(list())
  out <- lapply(defs$name, function(n) {
    d <- .arg_def(defs, n)
    kind <- d$default_kind
    kind <- if (length(kind) && !is.na(kind)) kind else "none"
    dv <- d[["default"]]
    tagged <- inherits(dv, "tfl_tagged")
    vals <- d$values
    list(name = n,
         default = if (identical(kind, "value")) (if (tagged) dv$value else .def_r_values(dv)),
         # (a typical value to edit, written in a new full report only)
         sample = d[["sample"]],
         required = isTRUE(d$required),
         # (what "(none)" does, tfl_arg_defs()'s `unset`: "stop" offers no
         # "(none)", .tpl_none_ok(); NULL for a tflspec that does not say)
         unset = .def_unset(d),
         # (the definition's own heading, `label: {en, ja}`: .tpl_arg_heading())
         label = .def_label(d),
         doc = if (length(d$description) && !is.na(d$description) && nzchar(d$description)) d$description,
         # (tflspec's Japanese help, `help: {en, ja}`: shown in the Japanese UI)
         doc_ja = if (length(d$help_ja) && !is.na(d$help_ja) && nzchar(d$help_ja)) as.character(d$help_ja),
         study = if (identical(kind, "study") && tagged) as.character(dv$value),
         # (a !series K default: K, the series value it reads, .tpl_series_value())
         series = if (identical(kind, "series") && tagged) as.character(unlist(dv$value))[1L],
         type = .tpl_param_type(d),
         multiple = grepl("^list<", d$type %||% ""),
         choices = if (length(vals)) as.character(unlist(vals)),
         tier = d$tier,
         step = if (identical(d$step, "data")) "data" else "call",
         hidden = identical(kind, "fixed"),
         arg_step = d$step, input = d$input, sources = d$choices,
         # (a level's variable: the one its choices word levels(<param>) names)
         of = .tpl_levels_word(d),
         free = d$free, ordered = d$ordered, default_kind = if (kind != "none") kind,
         # (the def itself: a table's type, columns and choices)
         def = d,
         # (a table's rows the template writes itself -- forest_hr's ALL row
         # before its conditions: tfl_arg_defs()'s fixed_rows, tflspec#824;
         # shown read only, never written)
         fixed_rows = .tpl_fixed_rows(d))
  })
  stats::setNames(out, defs$name)
}

# A def's own heading: list(en, ja), ja NA for none; NULL without a label
.def_label <- function(d) {
  one <- function(v) if (length(v) == 1L && !is.na(v) && nzchar(v)) as.character(v) else NA_character_
  en <- one(d$label_en)
  if (!is.na(en)) list(en = en, ja = one(d$label_ja))
}

# The variable a level def's choices read (its words levels(SEX),
# levels(from_args(by))): a param's name or a column's, as levels' `of`;
# NULL for any other def
.tpl_levels_word <- function(d) {
  if (!grepl("^(list<)?level>?$", d$type %||% "")) return(NULL)
  w <- .choice_words(d$choices)
  w <- w[vapply(w, function(x) identical(.choice_word_parse(x)$name, "levels"), NA)]
  if (!length(w)) return(NULL)
  a <- .choice_word_parse(w[[1L]])$args
  if (!length(a)) return(NULL)
  if (grepl("^from_args\\s*[(]", a[[1L]])) a <- .choice_word_parse(a[[1L]])$args
  if (length(a)) a[[1L]]
}

# A def's fixed rows (a data frame, its attribute "position" "before" or
# "after" the report's rows); NULL for none, or a tflspec that has no such
# column yet
.tpl_fixed_rows <- function(d) {
  x <- d$fixed_rows
  if (is.list(x) && !is.data.frame(x) && length(x) == 1L && is.data.frame(x[[1L]])) x <- x[[1L]]
  if (is.data.frame(x) && nrow(x)) x
}

# the editor section of a def's step
.tpl_step_section <- c(data = "data", analysis = "ard", content = "content", page = "page")
