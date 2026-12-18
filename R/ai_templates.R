# ============================================================================
#  The AI flow with templates: `tfl_ai_prepare(templates = TRUE)`
# ----------------------------------------------------------------------------
#  A request then asks the AI to answer a report with `template: {name,
#  args}` when one of the study's templates fits (and the report's own
#  content items for what the template does not cover), else as a code
#  SPEC.  The templates are listed from the registry as it is when the
#  requests are written (tflspec's and a company's), never
#  by hand.  An answer's template is checked (its name, its arguments' names
#  and, cheaply, their types) and then expanded, so the report SPEC's checks
#  run on what it stands for.  `templates = FALSE` writes the requests as
#  before, byte for byte.
# ============================================================================

# A single TRUE / FALSE, or a stop
.ai_templates_flag <- function(templates, fn) {
  if (!is.logical(templates) || length(templates) != 1L || is.na(templates)) {
    tflspec::.ard_stop(sprintf("%s: `templates` is TRUE (answer with templates where they fit) or FALSE (report SPEC only).",
                      fn))
  }
  templates
}

# The line a request starts with, and status.md's
.ai_templates_line <- function(templates) sprintf("templates: %s", if (isTRUE(templates)) "TRUE" else "FALSE")

# A template's description: its tpl_*() help page's title (before the
# colon), else its label, else its layout
.ai_tpl_description <- function(t) {
  title <- .ai_tpl_rd_title(paste0("tpl_", t$name))
  d <- if (!is.null(t$label) && nzchar(t$label)) t$label else title %||% sprintf("on the %s layout", t$layout)
  sub(":.*$", "", d)
}

.ai_tpl_rd_titles <- new.env(parent = emptyenv())
.ai_tpl_rd_title <- function(call) {
  if (is.null(.ai_tpl_rd_titles$db)) {
    db <- tryCatch(tools::Rd_db("tflspec"), error = function(e) list())
    if (!length(db)) {
      # (a source tree, devtools::load_all(): its man/ files)
      man <- system.file("man", package = "tflspec")
      f <- if (nzchar(man)) list.files(man, "[.]Rd$", full.names = TRUE) else character()
      db <- stats::setNames(lapply(f, function(x) tryCatch(tools::parse_Rd(x), error = function(e) NULL)),
                            basename(f))
    }
    titles <- character()
    for (rd in db) {
      if (is.null(rd)) next
      tags <- vapply(rd, function(x) attr(x, "Rd_tag") %||% "", "")
      al <- unlist(lapply(rd[tags == "\\alias"], function(x) paste(unlist(x), collapse = "")))
      tt <- rd[tags == "\\title"]
      if (!length(tt)) next
      ttl <- trimws(gsub("\\s+", " ", paste(unlist(tt[[1L]]), collapse = "")))
      for (a in al) titles[[a]] <- ttl
    }
    .ai_tpl_rd_titles$db <- titles
  }
  t <- .ai_tpl_rd_titles$db[call]
  if (is.na(t)) NULL else unname(t)
}

# A parameter's value as one line of YAML -- whole: the agent copies it, so
# it is never cut (a long one goes on its own line under the parameter)
.ai_tpl_value <- function(v) {
  if (is.null(v)) return("~")
  # (a named vector as the mapping a report writes)
  if (is.atomic(v) && !is.null(names(v))) v <- as.list(v)
  .ai_yaml_flow(v)
}

# A long default goes under its parameter, on a line of its own
.ai_tpl_long <- 70L

# What the km report types read that is not an ordinary parameter, from the
# registry's own objects: the `plot:` keys the template routes (risk_title:
# .tpl_plot_routed), the figure's own `plot:` settings the look shares
# (theme, palette, base_size) and the look the study's figure style sets,
# which `plot:` does not take (.tpl_km_look, .tpl_km_look_what)
.ai_tpl_plot_lines <- function(t) {
  routed <- tflspec::.tpl_plot_routed[[t$layout]]
  look <- tflspec::.tpl_plot_unused(t, stats::setNames(rep(list(1), length(tflspec::.tpl_km_look)), tflspec::.tpl_km_look))
  if (is.null(routed) || !length(look)) return(character())
  own <- intersect(names(Filter(function(p) isTRUE(p$hidden), t$params)),
                   intersect(tflspec::.tpl_km_look, tflspec::.fig_plot_fields()$field))
  what <- tflspec::.tpl_km_look_what[look]
  c(sprintf("  - settings that are not parameters (they have no place among the arguments written under `template:`): %s",
            paste(sprintf("`%s` (a `plot:` key of the report, read by the template)", routed), collapse = ", ")),
    sprintf("    - write `plot: {%s: \"<the shell's text>\"}` in the report, beside the template, not as an argument",
            routed[1L]),
    if (length(own)) sprintf("    - `plot: {%s: <value>}` are the figure's own settings (accepted)",
                             paste(own, collapse = ": <value>, ")),
    sprintf("    - the look is the study's figure style, set once for the study (`%s`), not in a report: %s; a `plot:` key of these names is rejected (tfl_check_spec() and tfl_check_fig_design() give an error), and the arguments under `template:` have no such argument: leave them out",
            paste(sprintf("km.%s", look), collapse = ", "),
            paste(sprintf("`%s` %s", look, sub("^its ", "", what)), collapse = ", ")))
}

# A line a template's block adds: a fact the agent found only by building
.ai_tpl_notes <- list(
  param_change = paste0(
    "`baseline: true` adds a Baseline column (rows, with `layout: rows`) from the same ",
    "records `where` keeps: with `where: ONTRTFL == \"Y\"` the baseline is empty; for a ",
    "baseline, `where: ONTRTFL == \"Y\" | ABLFL == \"Y\"`. The stub's heading goes in the ",
    "template's `heading` argument: a `plan_stub: {heading: ...}` is not printed (the ",
    "template's header wins)."),
  shift = paste0(
    "`levels` are the data's values, in order (`LOW`, `NORMAL`, `HIGH`); to print other ",
    "text (`Low`), give the report's `codelists` for both the post and the baseline ",
    "column (value, label), and `levels` may then be the codes or the labels; ",
    "`Missing` and `Total` are the template's rows: not in `levels`, and they need not ",
    "be in the code list; the rows are `levels`, then `Missing` (only with ",
    "`missing_label: Missing`: by default a subject with no baseline is left out), then ",
    "`Total`; the header N (`header_n`: `set` by default) and the % denominator ",
    "(`percent_of`: `total` by default) are set separately; a group text over the ",
    "categories (`Worst post-baseline [a]: Low`) is `post_header` (`{col}`: the ",
    "category), not the code list's label."),
  lab_shift = paste0(
    "`levels` are the data's values, in order (`LOW`, `NORMAL`, `HIGH`); to print other ",
    "text (`Low`), give the report's `codelists` for both the post and the baseline ",
    "column (value, label), and `levels` may then be the codes or the labels; ",
    "`Missing` and `Total` are the template's rows: not in `levels`, and they need not ",
    "be in the code list; the rows are `levels`, then `Missing` (only with ",
    "`missing_label: Missing`: by default a subject with no baseline is left out), then ",
    "`Total`; the header N (`header_n`: `set` by default) and the % denominator ",
    "(`percent_of`: `total` by default) are set separately; a group text over the ",
    "categories (`Worst post-baseline [a]: Low`) is `post_header` (`{col}`: the ",
    "category), not the code list's label."),
  forest_hr = paste0(
    "the subgroup headings read the common ADaM variables' labels (SEX Sex, AGEGR1 Age ",
    "group, REGION1 Region ...); `subgroup_labels: {ECOGBL: ECOG}` gives the shell's own."))

# The templates the AI sees: the study's series' templates first (the study's
# own copy, `<study_dir>/spec/series/`; with no study, or none copied, the
# package's default series), then the registry's, those whose `ai` flag is
# TRUE, of these kinds -- the one place the flag is read (the list, the
# likely ones and the answer's check).  One row a template: `name`
# (`<series>/<template>` or the registry's), `kind`, `layout` (NA for a
# series template), `package` (`series <series>` or the registry's package),
# `label`, `source` ("series" or "registry") and `ai` (FALSE: a series
# template's `ai: false`, tflspec 1-5-8, no candidate).  The attribute `study_dir`
# is the study whose copy the series templates are read from (NULL: the
# package's series).
.ai_templates_shown <- function(kinds = report_types(), study_dir = NULL) {
  tt <- tflspec::tfl_templates()
  tt <- tt[tt$ai & tt$kind %in% kinds, , drop = FALSE]
  reg <- data.frame(name = tt$name, kind = tt$kind, layout = tt$layout, package = tt$package,
                    label = tt$label, source = rep("registry", nrow(tt)), ai = rep(TRUE, nrow(tt)),
                    stringsAsFactors = FALSE)
  ser <- .ai_series_shown(kinds, study_dir)
  out <- rbind(ser, reg)
  rownames(out) <- NULL
  attr(out, "study_dir") <- attr(ser, "study_dir")
  out
}

# The series templates of these kinds (the rows of .ai_templates_shown())
.ai_series_shown <- function(kinds, study_dir = NULL) {
  tt <- NULL
  from <- NULL
  if (!is.null(study_dir)) {
    tt <- tryCatch(tflspec::.series_templates(study_dir), error = function(e) NULL)
    if (is.null(tt) || !nrow(tt)) tt <- NULL else from <- study_dir
  }
  if (is.null(tt)) {
    d <- tflspec::tfl_series_dir(tflspec::.style_series_default)
    tt <- tflspec::.series_template_rows(dirname(d), basename(d))
  }
  tt <- tt[tt$kind %in% kinds, , drop = FALSE]
  out <- data.frame(name = paste0(tt$series, "/", tt$template), kind = tt$kind,
                    layout = rep(NA_character_, nrow(tt)), package = paste("series", tt$series),
                    label = tt$label, source = rep("series", nrow(tt)),
                    ai = if (is.null(tt$ai)) rep(TRUE, nrow(tt)) else tt$ai %in% TRUE,
                    stringsAsFactors = FALSE)
  attr(out, "study_dir") <- from
  out
}

# A series template's parameters (tfl_arg_defs()) as the list a registry
# template's are: name, type, choices, required, default, doc, group; read
# from the study's copy when the template is the study's
.ai_series_params <- function(name, study_dir = NULL) {
  d <- tryCatch(tflspec::tfl_arg_defs(template = name, study_dir = study_dir), error = function(e) NULL)
  if (is.null(d) || !nrow(d)) return(list())
  lapply(seq_len(nrow(d)), function(i) {
    ty <- d$type[i]
    vals <- unlist(d$values[[i]], use.names = FALSE)
    list(name = d$name[i], type = ty, required = isTRUE(d$required[i]) || identical(d$tier[i], "required"),
         group = if (is.na(d$group[i])) NULL else d$group[i],
         values = if (startsWith(ty, "enum[") && length(vals)) as.character(vals) else NULL,
         default = d$default[[i]], default_kind = d$default_kind[i], doc = d$description[i])
  })
}

# A series template's parameter type as the registry's words: flag, number,
# text, choice (its values), several of them; another type as written
.ai_series_type <- function(x) {
  one <- function(ty) {
    if (identical(ty, "logical")) "flag"
    else if (identical(ty, "number")) "number"
    else if (ty %in% c("string", "column", "level")) "text"
    else if (startsWith(ty, "enum[")) "choice"
    else ty
  }
  ty <- x$type
  what <- if (grepl("^list<.*>$", ty)) paste0(one(sub("^list<(.*)>$", "\\1", ty)), ", several") else one(ty)
  if (length(x$values)) what <- paste0(what, ": ", paste(x$values, collapse = " | "))
  what
}

# A series template parameter's default as one line: a value as the registry's
# are; `!series K` as the series' value of K when it is one (else the tag's
# text); `!study K`, `!unset`, `!r`, `!fixed`
.ai_series_default <- function(x, series, study_dir = NULL) {
  v <- x$default
  if (is.null(v)) return("~")
  if (!inherits(v, "tfl_tagged")) return(.ai_tpl_value(v))
  tag <- attr(v, "tag")
  w <- v$value
  switch(tag,
         series = {
           key <- as.character(unlist(w))[1L]
           val <- tryCatch(tflspec::tfl_series_read(series, dir = if (!is.null(study_dir)) tflspec::.study_series_root(study_dir))$values[[key]],
                           error = function(e) NULL)
           if (is.null(val)) sprintf("!series %s", key) else
             sprintf("%s (the series' `%s`)", .ai_tpl_value(val), key)
         },
         study = tflspec::.tpl_ref_text(as.character(unlist(if (is.list(w) && !is.null(w$key)) w$key else w)),
                               if (is.list(w) && !is.null(w$fallback)) .ai_tpl_value(w$fallback) else NA_character_,
                               x$required),
         unset = "!unset",
         r = paste("!r", .ai_yaml_quote(as.character(unlist(w))[1L])),
         .ai_tpl_value(w))
}

# The lines of a series template: its block (`- name: label (kind, series
# <s>)`), then a line a parameter, as a registry template's
.ai_series_lines <- function(name, label, kind, study_dir = NULL, short = FALSE) {
  target <- c("population", "subset", "where")
  series <- sub("/.*$", "", name)
  out <- sprintf("- `%s`: %s (%s, series %s)", name,
                 if (is.na(label) || !nzchar(label)) sub("^.*/", "", name) else label, kind, series)
  p <- .ai_series_params(name, study_dir)
  tgt <- function(x) if (identical(x$group, "target") || (is.null(x$group) && x$name %in% target)) " [target]" else ""
  if (short) {
    if (length(p)) {
      out <- c(out, paste0("  - ", paste(vapply(p, function(x) {
        sprintf("`%s`%s%s", x$name, tgt(x), if (isTRUE(x$required)) "*" else "")
      }, ""), collapse = ", ")))
    }
    return(out)
  }
  for (x in p) {
    val <- .ai_series_default(x, series, study_dir)
    long <- nchar(val) > .ai_tpl_long
    out <- c(out, sprintf("  - `%s`%s%s (%s) = %s%s", x$name, tgt(x),
                          if (isTRUE(x$required)) "*" else "", .ai_series_type(x),
                          if (long) "(the default, whole, on the next line)" else val,
                          if (!is.na(x$doc) && nzchar(x$doc)) paste0(": ", x$doc) else ""))
    if (long) out <- c(out, paste0("    ", val))
  }
  out
}

# The templates a request may answer with: one block each -- name, what it
# is, its kind and layout, then a line a parameter
# (the target ones marked: population, subset, where).  `kinds`: the kinds
# listed (a table request lists tables, a figure request figures).
# (`short`: each template's arguments on one line, their names only -- a
# chat's request over `max_chars` with the whole list)
.ai_templates_list <- function(kinds = report_types(), short = FALSE,
                               study_dir = NULL) {
  tt <- .ai_templates_shown(kinds, study_dir)
  from <- attr(tt, "study_dir")
  target <- c("population", "subset", "where")
  out <- character()
  for (i in seq_len(nrow(tt))) {
    if (identical(tt$source[i], "series")) {
      out <- c(out, .ai_series_lines(tt$name[i], tt$label[i], tt$kind[i], from, short))
      next
    }
    t <- tflspec::.tpl_get(tt$name[i], "tfl_ai_prepare()")
    p <- tflspec::.tpl_shown(tflspec::tfl_template_params(tt$name[i]))
    pkg <- if (!identical(tt$package[i], "tflspec")) sprintf("; %s's", tt$package[i]) else ""
    # (a template whose data stage is the report's: the rule beside it)
    own <- any(vapply(t$params %||% list(), function(p) isTRUE(p$hidden) && identical(p$step, "data"), NA))
    out <- c(out, sprintf("- `%s`: %s (%s, layout %s%s)%s", tt$name[i], .ai_tpl_description(t),
                          tt$kind[i], tt$layout[i], pkg,
                          if (own) paste0(" -- own data: the report writes `data` steps `read`, the analysis ",
                                          "set, `param`; not the template's own steps (`survfit`, `time_unit`)",
                                          if (startsWith(tt$name[i], "km_")) paste0(
                                            "; the arms' order: a `levels` data step on the arm ",
                                            "variable, not `codelists`")) else ""))
    # (what a trial found only by building: a line under the template)
    if (!short && !is.null(.ai_tpl_notes[[tt$name[i]]])) {
      out <- c(out, paste0("  - note: ", .ai_tpl_notes[[tt$name[i]]]))
    }
    if (short) {
      if (length(p)) {
        out <- c(out, paste0("  - ", paste(vapply(p, function(x) {
          tgt <- if (identical(x$group, "target") || (is.null(x$group) && x$name %in% target)) " [target]" else ""
          sprintf("`%s`%s%s", x$name, tgt, if (isTRUE(x$required)) "*" else "")
        }, ""), collapse = ", ")))
      }
      next
    }
    for (x in p) {
      what <- x$type %||% "text"
      if (isTRUE(x$multiple)) what <- paste0(what, ", several")
      if (!is.null(x$of)) what <- paste0(what, " of ", x$of)
      if (length(x$choices)) what <- paste0(what, ": ", paste(x$choices, collapse = " | "))
      if (tflspec::.tpl_is_name_text(x)) {
        what <- paste("mapping, name:", tflspec::.tpl_map_field(x))
      } else if (length(x$fields)) {
        what <- paste0(what, " {", paste(x$fields, collapse = ", "), "}")
      }
      tgt <- if (identical(x$group, "target") || (is.null(x$group) && x$name %in% target)) " [target]" else ""
      val <- .ai_tpl_value(x$default)
      # (a parameter that refers to the study standard: its key and fallback)
      if (is.character(x$study) && !startsWith(x$study[1L], "output.")) {
        val <- tflspec::.tpl_ref_text(x$study, if (is.null(x$default)) NA_character_ else val, x$required)
      }
      # (what the kit writes in another place: said where the argument is listed)
      if (x$name %in% names(.ai_tpl_written_elsewhere)) {
        x$doc <- paste0(x$doc %||% "", " -- ", .ai_tpl_written_elsewhere[[x$name]])
      }
      long <- nchar(val) > .ai_tpl_long
      out <- c(out, sprintf("  - `%s`%s%s (%s) = %s%s", x$name, tgt,
                            if (isTRUE(x$required)) "*" else "", what,
                            if (long) "(the default, whole, on the next line)" else val,
                            if (!is.null(x$doc) && nzchar(x$doc)) paste0(": ", x$doc) else ""))
      if (long) out <- c(out, paste0("    ", val))
    }
    # (what the template reads that is not a parameter)
    if (!short) out <- c(out, .ai_tpl_plot_lines(t))
  }
  out
}

# Which template, a series' or a registered one (spec 6-3-3-4), and the
# confirm item naming it (6-3-3-2): the same words in every kit text
.ai_tpl_choice_rule <- paste(
  "When a series' template and a registered one both fit, use the series'; use",
  "the registered one only when the series' one cannot show a part of the shell,",
  "and name that part under `ai: confirm`. A default that differs from the shell",
  "is no reason: write the argument. Write the template you took and why as one",
  "`ai: confirm` item, `{where: template, item: <template>, why: <one sentence>}`.")

# What the list's arguments do not say: what every template does
.ai_tpl_list_notes <- c(
  paste("- Every template shows a value the data does not have as a 0 row when the",
        "report's `codelists:` lists it (value and label, in the shell's order)."),
  paste("- A default (`= ...`) is what a report gets when it does not write the",
        "argument: write the argument for the shell's value (`total_label: Total`)."))

# The instructions, the list and the example a request with templates
# holds (its system part, after the schema)
.ai_templates_text <- function(task, short = FALSE, study_dir = NULL) {
  kinds <- if (identical(task, "figure")) "figure" else c("table", "listing")
  ex <- .ai_prompt_file(if (identical(task, "figure")) "templates-figure" else "templates-table")
  ex <- .ai_series_names(ex, study_dir)
  paste(c(ex, "", "### The templates", "",
          if (short) {
            paste("Each: its name, what it is, its kind and layout; then its parameters'",
                  "names -- [target] (the report's analysis set, subjects and records),",
                  "* required. A parameter left out takes its default, or the study standard's",
                  "value where it says `study: <key>`: it is not written again. `!unset`: leave the",
                  "argument out of the call.")
          } else {
            paste("Each: its name, what it is, its kind and layout; then its parameters --",
                  "`name` [target] (the report's analysis set, subjects and records),",
                  "* required, (its type), = its default, and what it is. A parameter left",
                  "out takes its default, or the study standard's value where it says",
                  "`study: <key>, else <fallback>` (`no fallback`: left unset): it is not written again.",
                  "`!unset` (a default, or a value you write): leave the argument out of the call; for a flag (TRUE / FALSE) it is FALSE, the step off.")
          }, "", .ai_tpl_list_notes, "", .ai_tpl_choice_rule, "",
          .ai_templates_list(kinds, short = short, study_dir = study_dir)), collapse = "\n")
}

# ---- an agent's files -------------------------------------------------------
#  tfl_ai_prepare(mode = "agent"): what every request would repeat is a file
#  of the study's ai/ folder, written once -- the instructions and schema of
#  a task (ai/instructions-<task>.md), the templates (ai/templates.md), the
#  ADaM (ai/adam_summary.md), the study's spec/ files -- and a request names
#  them, with the templates likely for its reports.

# The file of a task's instructions
.ai_instructions_file <- function(task) file.path("ai", paste0("instructions-", task, ".md"))

# A template argument the kit writes in another place (AGENTS.md): what
# templates.md says beside it.  The check takes the argument too; the kit
# writes one form.
.ai_tpl_written_elsewhere <- c(
  widths = "the kit writes the column widths as a `plan_columns` item in `content:` (AGENTS.md), not as this argument")

# ai/templates.md: how to answer with a template, for a table and a figure,
# and every template registered, with its arguments
.ai_templates_file_text <- function(study_dir = NULL) {
  # (the example a draft file, as the agent writes it, not a chat's answer)
  how <- function(task) {
    x <- sub("as the schema above says", sprintf("as the schema of `%s` says", .ai_instructions_file(task)),
             .ai_prompt_file(paste0("templates-", task)), fixed = TRUE)
    x <- sub("(?s)\nAn example:.*$", "", x, perl = TRUE)
    x <- sub("- After the header: `template:", "- `template:", x, fixed = TRUE)
    x <- sub("- Then `assumptions`, as always.", "- Then `ai:`, as AGENTS.md says.", x, fixed = TRUE)
    paste(x, .ai_prompt_file(paste0("templates-", task, "-draft")), sep = "\n")
  }
  kinds <- list(table = c("table", "listing"), figure = "figure")
  txt <- paste(c("# The study's templates", "",
          paste("Read when a request has `<!-- templates: TRUE -->` at its head. The",
                "templates are written from the study's copy of its series, then tflspec's",
                "and the company's registered templates, when the requests were; name no",
                "other."), "", .ai_tpl_choice_rule, "",
          unlist(lapply(names(kinds), function(task) {
            c(sub("^## ", sprintf("## %s: ", if (task == "table") "Tables and listings" else "Figures"),
                  how(task)), "",
              "### The templates", "",
              paste("Each: its name, what it is, its kind and layout; then its parameters --",
                    "`name` [target] (the report's analysis set, subjects and records),",
                    "* required, (its type), = its default, and what it is. A parameter left",
                    "out takes its default, or the study standard's value where it says",
                    "`study: <key>, else <fallback>` (`no fallback`: left unset): it is not written again.",
                    "`!unset` (a default, or a value you write): leave the argument out of the call; for a flag (TRUE / FALSE) it is FALSE, the step off."), "",
              .ai_tpl_list_notes, "",
              .ai_templates_list(kinds[[task]], study_dir = study_dir), "")
          }))), collapse = "\n")
  # (its examples follow the study's titles rule: no `titles:` when its
  # header prints them)
  if (length(.ai_prompt_titles_in_header(study_dir))) txt <- .ai_drop_page_titles(txt)
  .ai_series_names(txt, study_dir)
}

# The templates the kit's fixed examples name (inst/ai/prompts/templates-*,
# inst/ai/agent/instructions-spec.md), as tflspec_v1 calls them, with their
# kind and the arguments the examples give them.  In a study on another
# series each is the study's series' template of that kind that takes those
# arguments (the same name first), else `<series>/<template>`: never a name
# the study has not (.ai_series_names()).
.ai_example_templates <- list(
  page_standard = list(kind = NA_character_, args = character()),
  style_table = list(kind = NA_character_, args = character()),
  style_figure = list(kind = NA_character_, args = character()),
  t_summary = list(kind = "table", args = c("population", "by", "continuous", "categorical")),
  t_hierarchy = list(kind = "table", args = c("population", "from", "by", "hierarchy", "any_row",
                                              "any_row_label")),
  t_shift = list(kind = "table", args = c("population", "from", "by", "count_cell")),
  f_km_fn = list(kind = "figure", args = c("population", "param", "by", "time_unit", "legend"))
)

# Each example template's name in the study's series (.ai_example_templates):
# a named character vector, tflspec_v1's name -> "<series>/<name>" (or
# "<series>/<template>" when none fits); NULL when the study's series is
# tflspec_v1 or it has none, or several (the examples stay as written).  A
# style fits by its name (a series keeps them); a template by its name, else
# one of the same kind that takes every argument the tflspec_v1 template
# has (a renamed copy of it), never one that merely shares the example's
.ai_series_example_names <- function(study_dir) {
  s <- .ai_study_series(study_dir)
  if (is.null(s) || identical(s, tflspec::.style_series_default)) return(NULL)
  root <- file.path(tflspec::.study_series_root(study_dir), s)
  have <- tryCatch(tflspec::.series_template_rows(dirname(root), s), error = function(e) NULL)
  if (is.null(have)) have <- data.frame(template = character(), kind = character())
  args_of <- function(name, dir) {
    vapply(.ai_series_params(name, dir), function(x) x$name, "")
  }
  vapply(names(.ai_example_templates), function(nm) {
    want <- .ai_example_templates[[nm]]
    if (is.na(want$kind)) {
      ok <- file.exists(tflspec::.series_template_file(root, nm))
      return(paste0(s, "/", if (ok) nm else "<template>"))
    }
    orig <- unique(c(want$args, args_of(paste0(tflspec::.style_series_default, "/", nm), NULL)))
    of_kind <- have$template[have$kind %in% want$kind]
    if (nm %in% of_kind && all(want$args %in% args_of(paste0(s, "/", nm), study_dir))) {
      return(paste0(s, "/", nm))
    }
    for (t in sort(setdiff(of_kind, nm))) {
      if (all(orig %in% args_of(paste0(s, "/", t), study_dir))) return(paste0(s, "/", t))
    }
    paste0(s, "/<template>")
  }, "")
}

# A kit text with its example templates named as the study's series has
# them (.ai_series_example_names()): `tflspec_v1/<name>`, and an
# assumption's `item: <name>`
.ai_series_names <- function(txt, study_dir) {
  map <- .ai_series_example_names(study_dir)
  if (is.null(map)) return(txt)
  # (a copyable example holds no placeholder: its block is written from a
  # real template of the series, else left out)
  ph <- names(map)[endsWith(map, "/<template>") &
                     !is.na(vapply(.ai_example_templates[names(map)], function(w) w$kind, ""))]
  if (length(ph)) txt <- .ai_example_blocks(txt, ph, study_dir)
  for (nm in names(map)) {
    txt <- gsub(paste0(tflspec::.style_series_default, "/", nm, "\\b"), map[[nm]], txt, perl = TRUE)
    txt <- gsub(paste0("item: ", nm, "\\b"), paste0("item: ", sub("^[^/]+/", "", map[[nm]])), txt, perl = TRUE)
  }
  .ai_placeholder_said(txt)
}

# ---- a copyable example holds no placeholder (spec 6-3-1, 6-3-3) -----------
#  An example template the study's series has nothing to fit
#  (.ai_series_example_names(): "<series>/<template>") is not written as
#  such in a code block, which an AI copies as it stands: the block is
#  written from a real template of the series of the same kind (its name and
#  its arguments, tfl_report_params() minimal), else left out.  Running text
#  keeps the placeholder and says once a file what it is.

.ai_placeholder_note <- paste(
  "(a placeholder, not a template name: name one of the series' templates",
  "from `ai/templates.md`, or write the analysis without a template when none fits)")

# A series template's `template:` lines as a report writes them: the
# template's defaults and samples, the example's values (`args`) where it
# has none, then the minimal form (tfl_report_params()), indented
# by two; NULL when a required argument has no value or it cannot be written
.ai_example_template_lines <- function(name, kind, study_dir, args = list()) {
  tryCatch({
    o <- tflspec::tfl_output("T-0", kind, template = list(name = name))
    o <- tflspec::tfl_report_params(o, study_dir, "full", sample = TRUE)
    # (the template's own defaults and samples first: the example's values
    # only where it has none)
    a <- o$template$args
    for (p in intersect(names(a)[vapply(a, is.null, NA)], names(args))) a[p] <- list(args[[p]])
    o$template$args <- a
    o <- tflspec::tfl_report_params(o, study_dir, "minimal")
    if (any(vapply(o$template$args, is.null, NA))) return(NULL)
    f <- tempfile(fileext = ".yml")
    on.exit(unlink(f))
    tflspec::tfl_write_output(o, f)
    x <- readLines(f, warn = FALSE, encoding = "UTF-8")
    at <- which(x == "template:")
    if (length(at) != 1L) return(NULL)
    j <- at + 1L
    while (j <= length(x) && startsWith(x[j], "  ")) j <- j + 1L
    x[seq.int(at + 1L, length.out = j - at - 1L)]
  }, error = function(e) NULL)
}

# The series template an example (`nm`, tflspec_v1's name, `args` the
# example's arguments) is written from: of the example's kind, a name with
# the example's stem first (`summary`), else in the series' order; the first
# whose report passes the study's check (tfl_check_spec(), on a copy of the
# study's spec): list(name, label, lines, same: of the example's stem);
# NULL when none does
.ai_example_real <- function(nm, study_dir, args = list()) {
  want <- .ai_example_templates[[nm]]
  s <- .ai_study_series(study_dir)
  have <- tryCatch(tflspec::.series_template_rows(tflspec::.study_series_root(study_dir), s, study_dir),
                   error = function(e) NULL)
  if (is.null(have) || !nrow(have)) return(NULL)
  have <- have[have$kind %in% want$kind & !have$ai %in% FALSE, , drop = FALSE]
  stem <- sub("_fn$", "", sub("^[a-z]_", "", nm))
  have <- have[order(!grepl(stem, have$template, fixed = TRUE)), , drop = FALSE]
  tmp <- NULL
  on.exit(if (!is.null(tmp)) unlink(tmp, recursive = TRUE))
  for (k in seq_len(nrow(have))) {
    name <- paste0(s, "/", have$template[[k]])
    l <- .ai_example_template_lines(name, want$kind, study_dir, args)
    if (is.null(l)) next
    label <- if (is.na(have$label[[k]]) || !nzchar(have$label[[k]])) have$template[[k]] else have$label[[k]]
    if (is.null(tmp)) tmp <- .ai_example_check_copy(study_dir)
    if (.ai_example_passes(tmp, want$kind, label, l)) {
      return(list(name = name, label = label, lines = l, same = grepl(stem, have$template[[k]], fixed = TRUE)))
    }
  }
  NULL
}

# A copy of the study's spec (study.yml and spec/, no reports) to check an
# example in
.ai_example_check_copy <- function(study_dir) {
  tmp <- tempfile("ai-example-")
  dir.create(tmp)
  file.copy(file.path(study_dir, "study.yml"), tmp)
  file.copy(file.path(study_dir, "spec"), tmp, recursive = TRUE)
  unlink(file.path(tmp, "spec", "outputs"), recursive = TRUE)
  dir.create(file.path(tmp, "spec", "outputs"))
  tmp
}

# Whether an example report (its `template:` lines) passes the check: no
# error row of it (the data not read: it is the spec's check)
.ai_example_passes <- function(tmp, kind, label, lines) {
  f <- file.path(tmp, "spec", "outputs", "T-0.yml")
  on.exit(unlink(f))
  writeLines(enc2utf8(c("id: T-0", paste0("kind: ", kind), paste0("label: ", .ai_yaml_str(label)),
                        "template:", lines)), f, useBytes = TRUE)
  res <- tryCatch(suppressMessages(suppressWarnings(tflspec::tfl_check_spec(tmp, output_id = "T-0", adam = FALSE))),
                  error = function(e) NULL)
  !is.null(res) && !any(res$level == "error")
}

.ai_yaml_str <- function(x) sub("\n$", "", yaml::as.yaml(x))

.ai_indent <- function(x) nchar(x) - nchar(sub("^ *", "", x))

# A kit text's code blocks that name an example in `ph` (tflspec_v1's
# names the series has nothing to fit): the template's mapping written from
# a real template (.ai_example_real()), and what the block gives for the old
# template (`data`, `content`, `plot` beside it) taken out; a block of a
# kind the series has no template of: left out, the list named instead
.ai_example_blocks <- function(txt, ph, study_dir) {
  x <- strsplit(txt, "\n", fixed = TRUE)[[1L]]
  fence <- grep("^ *```", x)
  if (length(fence) < 2L) return(txt)
  fence <- fence[seq_len(length(fence) %/% 2L * 2L)]
  st <- fence[c(TRUE, FALSE)]
  en <- fence[c(FALSE, TRUE)]
  v1 <- tflspec::.style_series_default
  real <- list()
  for (b in rev(seq_along(st))) {
    gone <- FALSE
    for (nm in ph) {
      if (gone) break
      pat <- paste0("^ *name: ", v1, "/", nm, "\\b")
      repeat {
        i <- st[b] + which(grepl(pat, x[seq.int(st[b] + 1L, en[b] - 1L)]))
        if (!length(i)) break
        i <- i[[1L]]
        ind_n <- .ai_indent(x[i])
        k <- i + 1L
        while (k < en[b] && nzchar(trimws(x[k])) && .ai_indent(x[k]) >= ind_n) k <- k + 1L
        if (is.null(real[[nm]])) {
          given <- tryCatch(yaml::yaml.load(paste(substring(x[(i + 1L):(k - 1L)], ind_n + 1L), collapse = "\n")),
                            error = function(e) NULL)
          if (i + 1L > k - 1L || !is.list(given)) given <- list()
          real[nm] <- list(.ai_example_real(nm, study_dir, given) %||% FALSE)
        }
        r <- real[[nm]]
        if (isFALSE(r) || !grepl("^ *template: *$", x[i - 1L]) || .ai_indent(x[i - 1L]) >= ind_n) {
          kind <- .ai_example_templates[[nm]]$kind
          x <- c(x[seq_len(st[b] - 1L)],
                 sprintf("(No example here: the study's series has no %s template that fits it; its templates are listed in `ai/templates.md`.)", kind),
                 x[-seq_len(en[b])])
          gone <- TRUE
          break
        }
        ind_t <- .ai_indent(x[i - 1L])
        new <- paste0(strrep(" ", ind_n), substring(r$lines, 3L))
        x <- c(x[seq_len(i - 1L)], new, x[k:length(x)])
        en[b] <- en[b] + length(new) - (k - i)
        # (the old template's items, data and plot beside it)
        k <- i + length(new)
        while (k < en[b] && .ai_indent(x[k]) >= ind_t) {
          if (.ai_indent(x[k]) == ind_t && grepl("^ *(data|content|plot):", x[k])) {
            e <- k + 1L
            while (e < en[b] && (.ai_indent(x[e]) > ind_t ||
                                 (.ai_indent(x[e]) == ind_t && startsWith(trimws(x[e]), "- ")))) e <- e + 1L
            x <- x[-seq.int(k, e - 1L)]
            en[b] <- en[b] - (e - k)
          } else k <- k + 1L
        }
        # (its label the template's when it is of another stem: the old
        # title says nothing of it)
        blk <- seq.int(st[b] + 1L, en[b] - 1L)
        lab <- if (!r$same) blk[grepl(paste0("^", strrep(" ", ind_t), "label: "), x[blk]) & blk < i]
        if (length(lab)) {
          lab <- lab[length(lab)]
          old <- yaml::yaml.load(sub("^ *label: ", "", x[lab]))
          x[lab] <- paste0(strrep(" ", ind_t), "label: ", .ai_yaml_str(r$label))
          if (is.character(old) && nzchar(old)) x[blk] <- gsub(old, r$label, x[blk], fixed = TRUE)
        }
        # (an assumption on it names the real one)
        x[blk] <- gsub(paste0(v1, "/", nm, "\\b"), r$name, x[blk], perl = TRUE)
        x[blk] <- gsub(paste0("item: ", nm, "\\b"), paste0("item: ", sub("^[^/]+/", "", r$name)), x[blk], perl = TRUE)
      }
    }
  }
  paste0(paste(x, collapse = "\n"), if (endsWith(txt, "\n")) "\n" else "")
}

# A kit text's placeholders said once: the first `<series>/<template>` of
# its running text with what it is (.ai_placeholder_note); in a code block
# (a style the series has not, in a list of styles) taken out
.ai_placeholder_said <- function(txt) {
  if (!grepl("/<template>", txt, fixed = TRUE)) return(txt)
  x <- strsplit(txt, "\n", fixed = TRUE)[[1L]]
  inb <- cumsum(grepl("^ *```", x)) %% 2L == 1L
  pat <- "[A-Za-z0-9_.-]+/<template>"
  for (i in which(inb & grepl(pat, x))) {
    x[i] <- gsub(paste0(", ", pat, "|", pat, ", "), "", x[i], perl = TRUE)
  }
  i <- which(!inb & grepl(pat, x))
  if (length(i)) {
    i <- i[[1L]]
    m <- regexpr(pat, x[i], perl = TRUE)
    at <- m + attr(m, "match.length") - 1L
    # (after the code span it is in)
    if (lengths(regmatches(substr(x[i], 1L, m - 1L), gregexpr("`", substr(x[i], 1L, m - 1L)))) %% 2L == 1L) {
      at <- at + regexpr("`", substring(x[i], at + 1L), fixed = TRUE)
    }
    x[i] <- paste0(substr(x[i], 1L, at), " ", .ai_placeholder_note, substring(x[i], at + 1L))
  }
  paste0(paste(x, collapse = "\n"), if (endsWith(txt, "\n")) "\n" else "")
}

# The words a title and a template are matched by: lower case, the usual
# names of a report kind as one word
.ai_tpl_words <- function(x) {
  x <- tolower(paste(x, collapse = " "))
  same <- c("adverse events?" = "ae", "system organ class(es)?" = "soc", "preferred terms?" = "pt",
            "kaplan[- ]meier" = "km", "demograph[a-z]*" = "demog", "laborator[a-z]*" = "lab",
            "vital signs?" = "vs", "hazard ratios?" = "hr", "\\bexposure[- ]adjusted\\b" = "eair",
            "incidence rates?" = "eair", "(objective )?response( rate)?" = "orr",
            "severity|toxicity|grades?" = "grade", "listings?" = "listing", "subgroups?" = "forest",
            "number at risk" = "risk", "confidence interval|\\bci\\b" = "ci",
            "standard error|\\bse\\b" = "se", "change from baseline|changes?" = "change",
            "abnormal[a-z]*" = "abnormal", "shifts?" = "shift", "overview|summary of ae" = "overview")
  for (p in names(same)) x <- gsub(p, paste0(" ", same[[p]], " "), x, perl = TRUE)
  w <- unique(strsplit(x, "[^a-z0-9]+")[[1L]])
  setdiff(w[nzchar(w)], c("a", "an", "and", "the", "of", "by", "at", "to", "in", "for", "on",
                          "first", "each", "most", "its", "table", "tables", "figure",
                          "plot", "time", "subjects", "patients", "number", "summary"))
}

# The templates likely for reports of these titles (at most `n`, the best
# first), by each template's own metadata: its kind and the words of its
# label (a series template's) or description (a registry template's).  Its
# name's words only break a tie, after the series' template, which goes
# first when the two match equally; an `ai: false` template (a sample,
# tflspec 1-5-8) is none (spec: tflplanner 6-3-3-3)
.ai_templates_likely <- function(titles, task, n = 3L, study_dir = NULL) {
  w <- .ai_tpl_words(titles)
  kinds <- if (identical(task, "figure")) "figure" else if ("listing" %in% w) "listing" else "table"
  tt <- .ai_templates_shown(kinds, study_dir)
  tt <- tt[tt$ai %in% TRUE, , drop = FALSE]
  if (!nrow(tt) || !length(w)) return(character())
  own <- lapply(seq_len(nrow(tt)), function(i) {
    if (identical(tt$source[i], "series")) {
      list(name = strsplit(sub("^.*/", "", tt$name[i]), "_", fixed = TRUE)[[1L]],
           words = .ai_tpl_words(if (is.na(tt$label[i])) "" else tt$label[i]))
    } else {
      list(name = strsplit(tt$name[i], "_", fixed = TRUE)[[1L]],
           words = .ai_tpl_words(.ai_tpl_description(tflspec::.tpl_get(tt$name[i], "tfl_ai_prepare()"))))
    }
  })
  score <- vapply(seq_len(nrow(tt)), function(i) sum(unique(c(tt$kind[i], own[[i]]$words)) %in% w), 0)
  by_name <- vapply(own, function(x) sum(x$name %in% w), 0)
  o <- order(-score, tt$source != "series", -by_name, tt$name)
  o <- o[score[o] > 0]
  tt$name[utils::head(o, n)]
}

# The lines an agent's request starts its message with: its instructions'
# file, its header, the templates' file and the likely ones
.ai_files_lines <- function(task, header, ctx) {
  # each report's title (a figure: its own; a request of shell sheets: its
  # reports' TOC titles)
  t <- if (is.data.frame(ctx$likely) && nrow(ctx$likely)) ctx$likely else
    if (is.data.frame(ctx$titles)) ctx$titles else
    data.frame(output_id = ctx$output_id %||% ctx$outputs %||% NA_character_,
               title = paste(ctx$titles, collapse = " "), stringsAsFactors = FALSE)
  likely <- if (isTRUE(ctx$ai_templates)) vapply(seq_len(nrow(t)), function(i) {
    x <- .ai_templates_likely(if (is.na(t$title[i])) "" else t$title[i], task,
                              study_dir = ctx$study_dir)
    if (length(x)) paste(sprintf("`%s`", x), collapse = ", ") else "none from its title"
  }, "")
  c(sprintf(paste("Follow `%s`: the instructions and the schema, the same for every %s",
                  "request (read it once)."), .ai_instructions_file(task), task),
    if (isTRUE(ctx$ai_templates)) {
      c("", paste("Templates: `ai/templates.md` (how to answer with one, and every template",
                  "with its arguments). Likely, from the titles (another may fit better):"),
        "", sprintf("- %s: %s", t$output_id, likely))
    }, "")
}

# ---- an answer's template ---------------------------------------------------

# A report's template as an answer gives it: list(name, args), or NULL when
# the report has none (a figure design's `template:` is its preset's name,
# a string, not this)
.ai_answer_template <- function(o, study_dir = NULL) {
  tp <- o$template
  if (is.null(tp) || !is.list(tp) || is.null(tp$name)) return(NULL)
  # (a report written as its own items names its kind's style: no template
  # of the catalog's, its own content checked as it is)
  if (tflspec::.tpl_is_style_name(tp$name, study_dir)) return(NULL)
  tp
}

# The problems of a report's template: an unknown template, an unknown
# argument, a required one missing, a value of the wrong type
.ai_check_template <- function(tp, at, kinds = NULL, study_dir = NULL) {
  p <- .ai_problems()
  add <- function(where, what, severity = "error") {
    p <<- .ai_problem(p, paste(at, where), what, severity)
  }
  nm <- .ai_scalar_text(tp$name)
  # (the arguments as one list: under `args`, or beside `name`, a draft's
  # flat `template: {name:, from:}` read as a report file is)
  args <- tflspec::.tpl_args_placed(tp)$args
  shown <- .ai_templates_shown(kinds %||% report_types(), study_dir)
  # (a series template, `<series>/<template>`: one the series has)
  if (tflspec::.tpl_is_file_name(nm)) {
    return(.ai_check_series_template(nm, args, at, shown, attr(shown, "study_dir")))
  }
  have <- tflspec::tfl_templates()
  if (!is.null(kinds)) have <- have[have$kind %in% kinds, , drop = FALSE]
  real <- nm
  if (is.null(nm) || is.null(real) || !real %in% have$name) {
    add("template name", sprintf("%s is not a template; the templates are %s",
                                 sQuote(nm %||% "", FALSE),
                                 paste(c(shown$name[shown$source == "series"], have$name), collapse = ", ")))
    return(p)
  }
  params <- tflspec::tfl_template_params(nm)
  if (!is.list(args) || (length(args) && is.null(names(args)))) {
    add("template args", "is a mapping of the template's parameters by name")
    return(p)
  }
  for (a in setdiff(names(args), names(params))) {
    add(paste("template args", a), sprintf("%s is not an argument of template %s; its parameters are %s",
                                           a, nm, paste(names(params), collapse = ", ")))
  }
  for (x in params) {
    v <- args[[x$name]]
    if (is.null(v)) next
    # (a map written as a list of {name, text} is read as the mapping; one
    # that cannot be read says so here, not at the expanded item)
    if (tflspec::.tpl_is_name_text(x)) {
      chk <- tryCatch(tflspec::.tpl_name_text_map(v, nm, x$name, "tfl_ai_check()", tflspec::.tpl_map_field(x)),
                      error = function(e) e)
      if (inherits(chk, "error")) {
        add(paste("template args", x$name), sub("^[^:]*: ", "", conditionMessage(chk)))
        next
      }
    }
    ok <- switch(x$type %||% "text",
                 flag = is.logical(v) && length(v) == 1L,
                 # (YAML reads [0.25, 1, 2] -- decimals and whole numbers -- as a list)
                 number = is.numeric(v) || (is.list(v) && length(v) &&
                                              all(vapply(v, function(e) is.numeric(e) && length(e) == 1L, NA))),
                 vars = , levels = , text = , choice = is.character(v) || inherits(v, "tfl_r") ||
                   (is.list(v) && all(vapply(v, is.character, NA))),
                 TRUE)
    if (!isTRUE(ok)) {
      add(paste("template args", x$name), sprintf("of template %s is %s%s", nm, x$type,
                                                  if (isTRUE(x$multiple)) " (several)" else ""))
    } else if (identical(x$type, "choice") && length(x$choices) && !all(as.character(unlist(v)) %in% x$choices)) {
      add(paste("template args", x$name), sprintf("of template %s is one of %s", nm,
                                                  paste(x$choices, collapse = ", ")))
    }
  }
  p
}

# The problems of a series template's name and arguments: a name the shown
# series has (the study's copy), the arguments names in its definition
# (tfl_arg_defs()), a required one present, a value of the type (flag,
# number, text, choice; another type is not checked)
.ai_check_series_template <- function(nm, args, at, shown, study_dir = NULL) {
  p <- .ai_problems()
  add <- function(where, what) p <<- .ai_problem(p, paste(at, where), what)
  if (!nm %in% shown$name) {
    add("template name", sprintf("%s is not a template; the templates are %s", sQuote(nm, FALSE),
                                 paste(shown$name, collapse = ", ")))
    return(p)
  }
  if (!is.list(args) || (length(args) && is.null(names(args)))) {
    add("template args", "is a mapping of the template's parameters by name")
    return(p)
  }
  defs <- tryCatch(tflspec::tfl_arg_defs(template = nm, study_dir = study_dir), error = function(e) e)
  if (inherits(defs, "error")) {
    add("template", paste("could not be read:", tflspec::.ai_one_line(conditionMessage(defs))))
    return(p)
  }
  for (a in setdiff(names(args), defs$name)) {
    add(paste("template args", a), sprintf("%s is not an argument of template %s; its parameters are %s",
                                           a, nm, paste(defs$name, collapse = ", ")))
  }
  for (i in seq_len(nrow(defs))) {
    n <- defs$name[i]
    v <- args[[n]]
    if (is.null(v)) {
      if (isTRUE(defs$required[i]) || identical(defs$tier[i], "required")) {
        add(paste("template args", n), sprintf("is required by template %s: write it beside `name:`", nm))
      }
      next
    }
    ty <- defs$type[i]
    vals <- unlist(defs$values[[i]], use.names = FALSE)
    ok <- if (identical(ty, "logical")) is.logical(v) && length(v) == 1L else
      if (identical(ty, "number")) is.numeric(v) && length(v) == 1L else
      if (ty %in% c("string", "column", "level")) is.character(v) || inherits(v, "tfl_r") else
      if (startsWith(ty, "enum[")) is.character(v) && length(v) == 1L else TRUE
    if (!isTRUE(ok)) {
      add(paste("template args", n), sprintf("of template %s is %s", nm,
                                             .ai_series_type(list(type = ty, values = NULL))))
    } else if (startsWith(ty, "enum[") && length(vals) && !all(as.character(unlist(v)) %in% vals)) {
      add(paste("template args", n), sprintf("of template %s is one of %s", nm,
                                             paste(vals, collapse = ", ")))
    }
  }
  p
}

# A shift template's `levels` and `worst` against the data's values (the
# kit's `vars`: a variable's `levels`, ` | ` between the values, NA when the
# data was not read, the variable has too many values or is not coded).
# `levels` are the data's values; the report's `codelists` (value, label) for
# the post and the baseline column give other printed text, so a code list's
# values and labels pass too.  `worst` is matched against the raw data before
# any code list (.tpl_shift_code()): the data's values only.  No entry
# matches: an error; some do not: a warning (a category the data lacks has
# no row or column).  Nothing is said when the values are not known.
.ai_check_shift_levels <- function(tp, codelists, vars, at) {
  p <- .ai_problems()
  nm <- .ai_scalar_text(tp$name)
  if (is.null(nm) || is.null(vars) || !all(c("dataset", "variable", "levels") %in% names(vars))) {
    return(p)
  }
  real <- if (nm %in% tflspec::tfl_templates()$name) nm
  if (is.null(real) || !real %in% c("shift", "lab_shift")) return(p)
  args <- tp$args %||% list()
  pp <- tflspec::tfl_template_params(real)
  # (lab_shift has no data / baseline / post parameter: the shift defaults)
  arg <- function(k) args[[k]] %||% (pp[[k]] %||% tflspec::.tpl_shift_params[[k]])$default
  texts <- function(v) {
    if (is.null(v) || inherits(v, "tfl_r")) return(NULL)
    v <- unlist(v, use.names = FALSE)
    if (is.character(v) && length(v) && !anyNA(v)) v else NULL
  }
  ds <- texts(arg("data"))
  post <- texts(arg("post"))
  base <- texts(arg("baseline"))
  if (length(ds) != 1L || length(post) != 1L || length(base) != 1L) return(p)
  r <- which(vars$dataset == toupper(ds) & vars$variable == post)
  have <- if (length(r)) vars$levels[r[1L]] else NA_character_
  if (is.na(have) || !nzchar(have)) return(p)
  vals <- strsplit(have, " | ", fixed = TRUE)[[1L]]
  # (a report's code list for a column: its values and its labels)
  cl_text <- function(v) {
    tryCatch(unlist(lapply(tflspec::.tpl_cl_rows(codelists[[v]]), function(r) {
      c(as.character(r$value), as.character(r$label))
    })), error = function(e) character())
  }
  where <- sprintf("%s (%s)", sprintf("%s.%s", toupper(ds), post), paste(vals, collapse = ", "))
  one <- function(k, ok, allowed_in, fix, wont = "they will not print",
                  entries = texts(args[[k]])) {
    if (is.null(entries)) return()
    good <- entries %in% ok
    if (all(good)) return()
    bad <- paste(entries[!good], collapse = ", ")
    p <<- if (any(good)) {
      .ai_problem(p, paste(at, "template args", k), sprintf(
        "%s of template %s: %s match no value of %s%s; %s",
        k, real, bad, where, allowed_in, wont), "warning")
    } else {
      .ai_problem(p, paste(at, "template args", k), sprintf(
        "%s of template %s: %s match no value of %s%s; %s",
        k, real, bad, where, allowed_in, fix))
    }
  }
  # (the Missing and Total rows are the template's: an entry of them in
  # `levels` would be a second one -- the build stops on the duplicate)
  lv <- texts(args$levels)
  own <- c(texts(arg("missing_label")), texts(arg("total_label")))
  for (e in unique(lv[lv %in% own])) {
    p <- .ai_problem(p, paste(at, "template args levels"), sprintf(
      "levels of template %s: `%s` is a row the template adds: leave it out of `levels`", real, e))
  }
  # (a code list's text counts when both columns have it: one column's alone
  # leaves the other unmatched)
  one("levels", c(vals, intersect(cl_text(post), cl_text(base))),
      sprintf(" or a value or label the report's `codelists` give for both %s and %s", post, base),
      sprintf(paste0("`levels` are the data's values; for other printed text give ",
                     "`codelists` with value and label for %s and %s"), post, base),
      entries = lv[!lv %in% own])
  one("worst", vals, " (a code list's label does not count)",
      "`worst` is matched against the data's values, before any code list: write the values",
      wont = "they rank nothing, so check the order")
  p
}

# A draft report's code lists as its build has them: its own (no layer
# gives a report a list)
.ai_draft_codelists <- function(o, study) {
  tflspec::.codelists_norm(o$codelists %||% list())
}

# A template report as the items it stands for (its own after them): as
# tfl_template_to_spec() writes it with the study, else from the template
# alone (the study's defaults of its parameters then not taken)
.ai_template_items <- function(o, study = NULL) {
  if (!is.null(study)) return(tflspec::tfl_template_to_spec(o, study))
  tp <- o$template
  # (its set parameter: the report's set when it does not give it, A2-T)
  args <- tflspec::.tpl_set_fill(tp$args %||% list(), tflspec::.tpl_set_param(tp$name), o, o$id %||% "the report")
  x <- tflspec::tfl_template_expand(tp$name, args)
  o$ard <- x$ard
  if (!is.null(x$data)) o$data <- x$data
  o$content <- c(x$content, o$content %||% list())
  o$template <- NULL
  o
}

# ---- a figure answered with a template --------------------------------------

# The answer's template, its data stage (`data`: a design's data steps,
# before the template's call: read, the analysis set, param, filter) and
# its own layers (each a mapping, a design's layer) and its settings
# (`plot`, over the template's, as a report written by hand); a design's
# other parts beside it are not read
.ai_read_tpl_figure <- function(x, p) {
  layers <- x$layers %||% list()
  if (!is.list(layers) || !is.null(names(layers)) ||
      !all(vapply(layers, function(z) is.list(z) && !is.null(z$layer), NA))) {
    p <- .ai_problem(p, "layers", "is a list of layers, each a mapping that starts with its `layer`")
    layers <- list()
  }
  data <- x$data
  if (!is.null(data) && (!is.list(data) || !is.null(names(data)) ||
                         !all(vapply(data, function(z) is.list(z) && !is.null(z$step), NA)))) {
    p <- .ai_problem(p, "data", "is a list of data steps, each a mapping that starts with its `step`")
    data <- NULL
  }
  plot <- x$plot
  if (!is.null(plot) && (!is.list(plot) || (length(plot) && is.null(names(plot))))) {
    p <- .ai_problem(p, "plot", "is a mapping of the figure's settings (x_label, y_by, legend ...)")
    plot <- NULL
  }
  for (k in intersect(names(x), c("stats", "plots", "compose"))) {
    p <- .ai_problem(p, k, "is a design's part: with a template it is not read (the template makes it)",
                     "warning")
  }
  # (its template as a report holds it, {name, args}: the answer writes the
  # arguments beside `name:`, as a report file does, .tpl_spec_in())
  list(design = structure(list(template = tflspec::.tpl_spec_in(x$template, "tfl_ai_parse()"), data = data,
                                layers = layers, plot = plot),
                         class = "tfl_ai_tpl_figure"),
       problems = p)
}

# The figure's report file: its template, its own layers as content items
.ai_tpl_fig_output <- function(design, id, ctx) {
  ttl <- ctx$titles %||% character()
  pop <- ctx$population$id
  tp <- design$template
  content <- lapply(design$layers %||% list(), function(l) {
    tflspec::tfl_item(l$layer, l[setdiff(names(l), "layer")])
  })
  o <- tflspec::tfl_output(id, kind = "figure", label = if (length(ttl)) ttl[1L] else NA_character_,
                  template = list(name = tp$name, args = tp$args %||% list()), content = content,
                  data = if (length(design$data)) list(steps = design$data) else NULL,
                  page = if (length(ttl)) list(titles = as.list(ttl)) else list(),
                  study = ctx$study_dir)
  if (length(design$plot)) o$plot <- design$plot
  # (the request's set where the template reads it, A2-T: its set argument
  # unless the answer gives one)
  # (a template the kit does not know: on its data, where the checks find it)
  if (length(pop) && is.na(tflspec::.tpl_set_arg(o))) {
    o <- tryCatch(tflspec::tfl_set_report_set(o, pop), error = function(e) {
      o$data[["population"]] <- pop
      o
    })
  }
  o
}

# Its checks: the request's figure, the template's name and arguments, and
# the report resolved in the study and its program written
.ai_check_tpl_figure <- function(answer, context) {
  p <- .ai_problems()
  want <- context$output_id
  if (!is.null(want) && !is.null(answer$output_id) && !identical(answer$output_id, want)) {
    p <- .ai_problem(p, "tflspec_ai", sprintf("the answer is for %s; the prompt asked for %s",
                                              answer$output_id, want))
  }
  tp <- answer$design$template
  # (a figure written as its own layers names its kind's style, as a table
  # does: no template of the catalog's, its layers checked as they are --
  # .ai_answer_template())
  nm <- .ai_scalar_text(tp$name)
  own <- !is.null(nm) && tflspec::.tpl_is_style_name(nm, context$study_dir)
  tpp <- if (own) .ai_problems() else
    .ai_check_template(tp, "", kinds = "figure", study_dir = context$study_dir)
  tpp$where <- trimws(tpp$where)
  p <- rbind(p, tpp)
  # a `plot:` key that does nothing in the template: a warning (the figure
  # still builds); the template alone says it, no study needed
  t <- if (!own) tryCatch(tflspec::.tpl_get(tp$name, "tfl_ai_check()"), error = function(e) NULL)
  for (k in if (!is.null(t)) tflspec::.tpl_plot_unused(t, answer$design$plot)) {
    p <- .ai_problem(p, paste("plot", k), tflspec::.tpl_plot_unused_text(t, k), "warning")
  }
  if (any(tpp$severity == "error") || is.null(context$study_dir)) return(p)
  st <- tryCatch(tflspec::tfl_read_study_spec(context$study_dir), error = function(e) e)
  if (inherits(st, "error")) return(p)
  o <- .ai_tpl_fig_output(answer$design, want %||% answer$output_id %||% "F-1", context)
  # (said above, not again by the resolve)
  r <- tryCatch(withCallingHandlers({
    ro <- tflspec::tfl_resolve_output(o, st)
    suppressMessages(tflspec::tfl_content_code(ro, template = "items"))
    NULL
  }, tfl_plot_key_unused = function(w) invokeRestart("muffleWarning")),
  error = function(e) tflspec::.ai_one_line(conditionMessage(e)))
  if (!is.null(r)) p <- .ai_problem(p, "template", paste("could not be written:", r))
  # (its data steps, when the report says them: no step keeping the
  # analysis set, the report's -- the parameter the template's own check says)
  if (length(answer$design$data)) {
    fr <- .ai_fig_required(answer$design$data, answer$design["layers"], context)
    p <- rbind(p, fr[!grepl("keeps no parameter", fr$problem), , drop = FALSE])
  }
  p
}

# A figure report with a template, drawn in the study folder: the datasets
# its steps read (and its ARD when it has analyses), the template's design
# run, the PNG under the study's output path
.ai_tpl_fig_draw <- function(st, o, out_dir) {
  ds <- st$data$datasets %||% list()
  have <- toupper(vapply(ds, function(z) z$dataset %||% NA_character_, ""))
  steps <- o$data$steps %||% list()
  reads <- unique(toupper(unlist(lapply(steps, function(s) if (is.list(s)) s$dataset))))
  data <- list()
  for (r in reads) {
    i <- match(r, have)
    if (is.na(i)) tflspec::.ard_stop(sprintf("%s reads %s, which spec/data.yml does not list.", o$id, r))
    tflspec::.data_file_must_exist(r, ds[[i]]$path, ".")
    data[[tolower(r)]] <- tflspec::.ai_read_adam(ds[[i]]$path, r, st)
  }
  if (length(o$ard$analyses %||% list())) {
    data$ard <- suppressMessages(tflspec::tfl_build_ard(st, dir = ".", output_id = o$id, save = FALSE))
  }
  # (its subjects: the report's analysis set, made from the study, A2)
  fig <- suppressMessages(suppressWarnings(tflspec::tfl_content_run(o, data, study = st)))
  .ai_fig_nothing_drawn(fig, o$id)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  png <- file.path(out_dir, paste0(o$id, ".png"))
  ggplot2::ggsave(png, fig, width = 9, height = 5, dpi = 72)
  list(plot = fig, png = png)
}

# status.md's line of the setting: `templates: TRUE`; the requests of each
# when they differ (some added with the other)
.ai_templates_status <- function(tpl) {
  if (!length(tpl)) return(.ai_templates_line(FALSE))
  v <- unique(tpl)
  if (length(v) == 1L) return(.ai_templates_line(v))
  paste(vapply(c(TRUE, FALSE), function(x) sprintf("%s (%s)", .ai_templates_line(x),
                                                   paste(names(tpl)[tpl == x], collapse = ", ")), ""),
        collapse = "; ")
}

# ---- the comparison: with templates or the report SPEC only -------------------

# An answer that needed a repair, logged once by its content: request, md5
.ai_repair_log <- function(dir, request, file) {
  f <- file.path(dir, "_log.csv")
  md5 <- unname(tools::md5sum(file))
  old <- if (file.exists(f)) tflspec::.csv_read(f, stringsAsFactors = FALSE) else
    data.frame(request = character(), md5 = character(), stringsAsFactors = FALSE)
  if (any(old$request == request & old$md5 == md5)) return(invisible())
  tflspec::.csv_write(rbind(old, data.frame(request = request, md5 = md5, stringsAsFactors = FALSE)), f)
  invisible()
}

# The values a report file holds: its YAML's leaves
.ai_leaves <- function(x) {
  if (is.list(x)) return(sum(vapply(x, .ai_leaves, 0L)))
  length(x)
}

#' Compare a study's AI answers: with templates or the report SPEC only
#'
#' One row a report of the study's requests, for setting the two forms
#' side by side ([tfl_ai_prepare()]'s `templates`): the setting its request
#' was written with, what the answer used (a template, or a report SPEC), how
#' many values its report file holds (the leaves of its YAML: what a person
#' reviews), its checks' result and how many answers needed a repair.  Run
#' after [tfl_ai_run()] (or [tfl_ai_collect_answers()]): the answers are
#' read and checked again, and the table written to `ai/compare.csv`.
#'
#' @param study_dir The study folder.
#' @param file Where the table goes, under `study_dir`; `NULL` writes none.
#' @return A data frame, one row a report: `output_id`, `request`,
#'   `templates` (`TRUE`, `FALSE`), `answered_with` (`template:<name>` or
#'   `code`; `NA` with no report file), `values`, `check` (`ok`, `warning`,
#'   `error`, `no answer`) and `repairs`.
#' @seealso [tfl_ai_prepare()], [tfl_ai_run()].
#' @export
tfl_ai_compare <- function(study_dir, file = file.path("ai", "compare.csv")) {
  res <- suppressMessages(tfl_ai_collect_answers(study_dir))
  r <- res$reports
  log <- file.path(study_dir, "ai", "repairs", "_log.csv")
  log <- if (file.exists(log)) tflspec::.csv_read(log, stringsAsFactors = FALSE) else
    data.frame(request = character(), md5 = character())
  # (the drafts' folder in a study with the AI's drafts apart)
  yml <- file.path(study_dir, .ai_area(study_dir) %||% tflspec::.study_path("outputs"),
                   paste0(r$output_id, ".yml"))
  read <- lapply(yml, function(f) if (file.exists(f)) {
    tryCatch(tflspec::.yaml_read(f, handlers = list(r = function(x) x)), error = function(e) NULL)
  })
  with <- vapply(read, function(y) {
    if (is.null(y)) return(NA_character_)
    # (a report on its kind's style, `<series>/standard_<kind>`, is report SPEC)
    tp <- if (is.list(y$template)) tryCatch(.tflspec_fn(".tpl_name_in")(y$template$name), error = function(e) NULL)
    if (is.character(tp) && length(tp) == 1L && !tflspec::.tpl_is_style_name(tp, study_dir)) paste0("template:", tp) else "code"
  }, "")
  out <- data.frame(
    output_id = r$output_id, request = r$request,
    templates = unname(res$templates[r$request]) %in% TRUE,
    answered_with = with,
    values = vapply(read, function(y) if (is.null(y)) NA_integer_ else .ai_leaves(y), 0L),
    check = r$status,
    repairs = vapply(r$request, function(q) sum(log$request == q), 0L, USE.NAMES = FALSE),
    stringsAsFactors = FALSE)
  if (!is.null(file)) {
    dir.create(dirname(file.path(study_dir, file)), recursive = TRUE, showWarnings = FALSE)
    tflspec::.csv_write(out, file.path(study_dir, file))
  }
  out
}
