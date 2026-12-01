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

# A param's value as a condition says it: TRUE as "true", values with ", "
# between them; NA when it has none
.when_value_text <- function(v) {
  v <- unlist(v)
  if (!length(v)) return(NA_character_)
  if (is.logical(v)) return(tolower(paste(as.character(v), collapse = ", ")))
  paste(as.character(v), collapse = ", ")
}

# The condition, `expect` as tflspec gives it (TRUE for `when: "{x}"`, the
# value or values for `when: {x: value}`): "only when risk_table is true"
.when_label <- function(param, expect, t = identity) {
  ex <- unlist(expect)
  if (is.logical(ex) && length(ex) == 1L && isTRUE(ex)) {
    return(sprintf(t("only when %s is true"), param))
  }
  if (length(ex) == 1L) return(sprintf(t("only when %s is %s"), param, .when_value_text(ex)))
  sprintf(t("only when %s is one of %s"), param, .when_value_text(ex))
}

# Why an item is not there: "not placed because risk_table is false"
.when_not_placed <- function(param, value, t = identity) {
  v <- .when_value_text(value)
  if (is.na(v)) return(sprintf(t("not placed because %s has no value"), param))
  sprintf(t("not placed because %s is %s"), param, v)
}

# What an item of the conditions is: a card its function, a row its id
.when_item_name <- function(d, i) {
  if (identical(d$kind[i], "card")) {
    return(if (is.na(d$fn[i])) sprintf("#%d", d$position[i]) else paste0(d$fn[i], "()"))
  }
  if (is.na(d$id[i])) sprintf("#%d", d$position[i]) else d$id[i]
}

# .tpl_conditions() drawn in the template card: one line an item, its
# condition, and for one left out why (in the warning's colour: shown, not
# hidden)
.tpl_conditions_ui <- function(d, t = identity) {
  if (is.null(d)) return(NULL)
  shiny::div(
    class = "rp-tpl-when small mt-2",
    shiny::div(class = "text-muted mb-1", t("Placed only when a condition holds:")),
    shiny::tags$ul(
      class = "mb-0 ps-3",
      lapply(seq_len(nrow(d)), function(i) {
        placed <- isTRUE(d$placed[i])
        shiny::tags$li(
          class = if (placed) "rp-when-placed" else "rp-when-out text-warning-emphasis",
          shiny::code(.when_item_name(d, i)), " ",
          .when_label(d$param[i], d$expect[[i]], t),
          if (!placed) shiny::tagList(
            " \u2014 ", shiny::strong(.when_not_placed(d$param[i], d$value[[i]], t))))
      })))
}

# A report's own card's `when:` (the form as written: "{x}" or list(x =
# value)) as its card's badge; NULL when it has none
.when_badge <- function(when, t = identity) {
  if (is.null(when)) return(NULL)
  if (is.character(when) && length(when) == 1L) {
    lab <- .when_label(sub("^\\{(.*)\\}$", "\\1", when), TRUE, t)
  } else if (is.list(when) && length(when) == 1L && !is.null(names(when))) {
    lab <- .when_label(names(when), when[[1L]], t)
  } else {
    return(NULL)
  }
  shiny::tags$span(class = "rp-badge rp-badge-when", lab)
}
