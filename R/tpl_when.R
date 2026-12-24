# `when:` on a template's cards and rows (impl plan 18.2; tflspec#1067): an
# item placed only when a param says so.  tflspec resolves it and lists every
# item that carried one in the resolved report's "conditions" (placed or
# not); the app says each condition in its own words and never hides an item
# left out.

# The template's items with a `when:`, for one step of the template card
# (`part`: "content" its cards, "data" its data rows, "ard" its analyses), as
# tflspec's "conditions" has them; NULL when none
.tpl_conditions <- function(p, output_id, part) {
  kind <- switch(part, content = "card", data = "data", ard = "analysis", NULL)
  d <- attr(.tpl_resolved(p, output_id), "conditions")
  if (is.null(kind) || !is.data.frame(d) || !nrow(d)) return(NULL)
  keep <- d$kind == kind
  # (the report's own cards are said on their own cards: .when_badge())
  if ("layer" %in% names(d)) keep <- keep & d$layer %in% "template"
  d <- d[keep, , drop = FALSE]
  if (nrow(d)) d
}

# A param's value as a condition says it: a switch (TRUE / FALSE) as "on" /
# "off", the words its switch has; other values as written, ", " between
# them; NA when it has none
.when_value_text <- function(v, t = identity) {
  v <- unlist(v)
  if (!length(v)) return(NA_character_)
  if (is.logical(v)) return(paste(ifelse(v %in% TRUE, t("on"), t("off")), collapse = ", "))
  paste(as.character(v), collapse = ", ")
}

# A param as a condition names it: its heading as its field has it ("Total
# column (total)", .tpl_arg_heading()) when the template is known
# (`template`), else its name
.when_param_text <- function(param, template = NULL, t = identity) {
  if (is.null(template)) return(param)
  prm <- tryCatch(.tpl_params(template)[[param]], error = function(e) NULL)
  .tpl_arg_heading(prm %||% list(name = param), t)
}

# What a condition's name stands for in a template: its own argument ("arg"),
# or a name the template's `derive:` makes ("derived": the arguments it is made
# of, followed through other derived names; "none" when they cannot be
# followed).  A condition may name either (`when: "{use_palette}"`).  NULL when
# the template is not known.
.when_args <- function(param, template = NULL) {
  if (is.null(template)) return(NULL)
  prm <- tryCatch(names(.tpl_params(template)), error = function(e) character())
  if (param %in% prm) return(list(kind = "arg", args = param))
  def <- tryCatch(tflspec:::.tpl_def(template, .tpl_study_dir()), error = function(e) NULL)
  der <- if (is.list(def)) def[["derive"]]
  args <- character()
  seen <- character()
  walk <- function(nm) {
    if (nm %in% seen) return(invisible())
    seen <<- c(seen, nm)
    e <- der[[nm]]
    # (a made value stands on what its `if:` asks, else on all it holds)
    s <- unlist(if (is.list(e) && !is.null(e[["if"]])) e[["if"]] else e, use.names = FALSE)
    s <- if (is.character(s)) s else character()
    tok <- unique(unlist(regmatches(s, gregexpr("(?<=\\{)[A-Za-z_][A-Za-z0-9_.]*(?=\\})", s, perl = TRUE))))
    for (k in tok) {
      if (k %in% prm) args <<- c(args, k) else if (k %in% names(der)) walk(k)
    }
  }
  if (param %in% names(der)) walk(param)
  args <- unique(args)
  if (length(args)) list(kind = "derived", args = args) else list(kind = "none", args = character())
}

# The arguments of a condition as the card says them: headings, ", " between
.when_args_text <- function(args, template, t = identity) {
  paste(vapply(args, .when_param_text, "", template = template, t = t), collapse = ", ")
}

# The step a param is filled in, as the steps are named ("2 analysis"), when
# it is not the step the condition is shown in (`part`); NULL when it is, or
# when it is not known
.when_param_step <- function(param, template = NULL, part = NULL, t = identity) {
  if (is.null(template)) return(NULL)
  sec <- tryCatch(.tpl_arg_section(template, param), error = function(e) NA_character_)
  if (length(sec) != 1L || is.na(sec) || !sec %in% names(.step_labels) || identical(sec, part)) {
    return(NULL)
  }
  t(.step_labels[[sec]])
}

# The condition, `expect` as tflspec gives it (TRUE for `when: "{x}"`, the
# value or values for `when: {x: value}`): "only when Total column (total) is
# on", with the step the param is in when it is another (`part`, the step
# shown): "... is on (2 analysis)"
.when_label <- function(param, expect, t = identity, template = NULL, part = NULL) {
  w <- .when_args(param, template)
  if (!is.null(w) && !identical(w$kind, "arg")) {
    # (a name the template made: never said; the arguments it stands on are)
    if (!length(w$args)) return(t("placed on a condition"))
    return(sprintf(t("only when the condition on %s holds"), .when_args_text(w$args, template, t)))
  }
  nm <- .when_param_text(param, template, t)
  ex <- unlist(expect)
  lab <- if (is.logical(ex) && length(ex) == 1L && !is.na(ex)) {
    sprintf(if (isTRUE(ex)) t("only when %s is on") else t("only when %s is off"), nm)
  } else if (length(ex) == 1L) {
    sprintf(t("only when %s is %s"), nm, .when_value_text(ex, t))
  } else {
    sprintf(t("only when %s is one of %s"), nm, .when_value_text(ex, t))
  }
  step <- .when_param_step(param, template, part, t)
  if (is.null(step)) lab else sprintf(t("%s (%s)"), lab, step)
}

# Why an item is not there, its state first: "not placed: Total column
# (total) is off"
.when_not_placed <- function(param, value, t = identity, template = NULL) {
  w <- .when_args(param, template)
  if (!is.null(w) && !identical(w$kind, "arg")) {
    if (!length(w$args)) return(t("not placed on its condition"))
    # (what it stands on has no value: said so, as for an argument)
    if (is.na(.when_value_text(value, t))) {
      return(sprintf(t("not placed: %s has no value"), .when_args_text(w$args, template, t)))
    }
    return(sprintf(t("not placed: the condition on %s is not met"), .when_args_text(w$args, template, t)))
  }
  nm <- .when_param_text(param, template, t)
  v <- .when_value_text(value, t)
  if (is.na(v)) return(sprintf(t("not placed: %s has no value"), nm))
  sprintf(t("not placed: %s is %s"), nm, v)
}

# What an item of the conditions is: a card as its card's title says it
# ("Total column (plan_total())"), a row its id
.when_item_name <- function(d, i, lang = "en") {
  if (identical(d$kind[i], "card")) {
    if (is.na(d$fn[i])) return(sprintf("#%d", d$position[i]))
    return(builder_label(.verb_meaning(d$fn[i]), d$fn[i], "fn", lang))
  }
  if (is.na(d$id[i])) sprintf("#%d", d$position[i]) else shiny::code(d$id[i])
}

# .tpl_conditions() drawn in the template card (`template`, the report's
# template; `part`, the step the card is in): folded, its count on its one
# line; open, one line an item -- one placed with its condition, one left
# out with why (in the warning's colour: shown, not hidden)
.tpl_conditions_ui <- function(d, t = identity, template = NULL, part = NULL, lang = "en") {
  if (is.null(d)) return(NULL)
  # (folded to one line with its count, opened by a click: a long list
  # does not push the card's fields away)
  shiny::tags$details(
    class = "rp-tpl-when small mt-2",
    shiny::tags$summary(class = "text-muted mb-1", sprintf(t("Parts placed on a condition (%d)"), nrow(d))),
    shiny::tags$ul(
      class = "mb-0 ps-3",
      lapply(seq_len(nrow(d)), function(i) {
        placed <- isTRUE(d$placed[i])
        what <- .when_item_name(d, i, lang)
        if (placed) {
          shiny::tags$li(class = "rp-when-placed", what, " \u2014 ",
                         .when_label(d$param[i], d$expect[[i]], t, template, part))
        } else {
          shiny::tags$li(class = "rp-when-out text-warning-emphasis", what, ": ",
                         shiny::strong(.when_not_placed(d$param[i], d$value[[i]], t, template)))
        }
      })))
}

# A report's own card's `when:` (the form as written: "{x}" or list(x =
# value)) as its card's badge (`template`, the report's template: the param
# by its heading); NULL when it has none
.when_badge <- function(when, t = identity, template = NULL) {
  if (is.null(when)) return(NULL)
  if (is.character(when) && length(when) == 1L) {
    lab <- .when_label(sub("^\\{(.*)\\}$", "\\1", when), TRUE, t, template)
  } else if (is.list(when) && length(when) == 1L && !is.null(names(when))) {
    lab <- .when_label(names(when), when[[1L]], t, template)
  } else {
    return(NULL)
  }
  shiny::tags$span(class = "rp-badge rp-badge-when",
                   title = t("This card is placed only when the condition holds."), lab)
}

# A report's own card's `when:` with the report's template (`template`, its
# name; NULL for none) as its attribute, for .when_badge()
.when_of_report <- function(when, template = NULL) {
  if (!is.null(when) && !is.null(template)) attr(when, "template") <- template
  when
}
