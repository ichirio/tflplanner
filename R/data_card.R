# The data step's card: one form for every report (tflplanner 3-6-6 to
# 3-6-6-3, canon 12-20).  A row per data row, a template's and the report's
# own drawn alike; each field of a row is one of tflspec's map
# (tflspec::tfl_template_data_fields(), tflspec#1383):
#
#   edit "param"  the field is one param: its value edited here, the
#                 param named (a param of another step: shown, edited
#                 there -- a param is drawn once, in its step's card)
#   edit "part"   fixed text with params in it: the text shown, each param
#                 an input in its place
#   edit "fixed"  the template's own text: shown, read only
#   (a row of the report's own: each field its own input)
#
# The fields in the order the rows run them (3-6-6-3); the first ones shown,
# the rest in the row's fold.
.dcard_fields <- c("id", "from", "population", "subjects_in", "subjects_by", "where",
                   "add", "join", "derive", "keep", "levels", "distinct", "arrange",
                   "then", "code")
.dcard_shown <- c("id", "from", "population", "subjects_in", "subjects_by", "where", "add")
.dcard_labels <- c(
  id = "Analysis data (id)", from = "Source dataset (from)",
  population = "Analysis set (population)", subjects_in = "Subjects from (subjects_in)",
  subjects_by = "Subject key (subjects_by)", where = "Additional filter (where)",
  add = "Variables from the subjects' data (add)", join = "Join (join)",
  derive = "Columns made (derive)", keep = "Columns kept (keep)", levels = "Levels (levels)",
  distinct = "Duplicates removed (distinct)", arrange = "Order (arrange)",
  then = "Additional R code (then)", code = "R code (code)")

# A row's fields, the map's rows of it in the fields' order (the fields a
# kind of row has: a subject row its set, another its subjects' row)
.dcard_row_fields <- function(map, row_id) {
  # (keys the card has no field for, when:, left out)
  m <- map[map$row_id == row_id & map$field %in% .dcard_fields, , drop = FALSE]
  m[order(match(m$field, .dcard_fields), m$order %||% seq_len(nrow(m))), , drop = FALSE]
}

# One field's lines (a field the map has twice -- a where list, tflspec#1383
# C -- is one label, its lines under it).  `value(name)` the report's value
# of a param; `step_of(name)` its step ("data" when the data step's);
# `input_id(name)` the input of a param, `own_id(field)` of a field the
# report writes itself (its own row's fields, any row's id: 3-6-6-2)
.dcard_field_ui <- function(fs, t, value, step_of, input_id, own_id = NULL) {
  field <- fs$field[[1L]]
  note <- function(...) shiny::div(class = "text-muted rp-dc-note", ...)
  inp <- function(id, v, ph = NULL, title = NULL, cls = "", size = NULL) shiny::tags$input(
    type = "text", id = id, value = v %||% "", placeholder = ph, title = title, size = size,
    class = paste("form-control form-control-sm", cls))
  line <- function(f) {
    prm <- unlist(f$params)
    edit <- if (identical(field, "id")) "own" else f$edit %||% "own"
    switch(edit,
      param = {
        nm <- prm[[1L]]
        st <- step_of(nm)
        if (!identical(st, "data")) shiny::tagList(
          shiny::div(class = "form-control form-control-sm bg-light rp-dc-ro", value(nm) %||% ""),
          note(sprintf(t("Template argument %s, set in step %s"), nm, t(.step_labels[[st]])))) else
          shiny::tagList(inp(input_id(nm), value(nm), ph = nm),
                         note(sprintf(t("Template argument %s"), nm)))
      },
      part = shiny::div(class = "rp-dc-part font-monospace small d-flex flex-wrap align-items-center gap-1",
        lapply(.dcard_split(f$text), function(b) if (is.null(b$param)) shiny::span(b$text) else
          # (a value the template computes, {rec_where}: its params, each
          # an input, named -- what it is made from said below)
          if (!b$param %in% prm) shiny::tagList(lapply(prm, function(nm) inp(
            input_id(nm), value(nm), ph = nm, title = sprintf(t("Template argument %s"), nm),
            cls = "w-auto rp-dc-in", size = max(6L, nchar(value(nm) %||% "") + 2L)))) else
          inp(input_id(b$param), value(b$param), ph = b$param,
              title = sprintf(t("Template argument %s"), b$param), cls = "w-auto rp-dc-in",
              size = max(6L, nchar(value(b$param) %||% "") + 2L))),
        if (!is.null(f$via) && !all(is.na(unlist(f$via))) && length(unlist(f$via)))
          note(sprintf(t("Made from the template's arguments: %s"), paste(unlist(f$via), collapse = "; ")))),
      fixed = shiny::tagList(
        shiny::div(class = "font-monospace small rp-dc-ro", f$text),
        if (!is.null(f$via) && !all(is.na(unlist(f$via))) && length(unlist(f$via)))
          note(sprintf(t("Made from the template's arguments: %s"), paste(unlist(f$via), collapse = "; ")))),
      own = inp(own_id(field), f$text))
  }
  shiny::div(class = "d-flex gap-2 mb-1 rp-dc-field", `data-field` = field,
    shiny::tags$label(class = "small pt-1 rp-dc-lab", t(.dcard_labels[[field]])),
    shiny::div(class = "flex-grow-1 d-grid gap-1",
      lapply(seq_len(nrow(fs)), function(i) shiny::div(line(as.list(fs[i, ]))))))
}

# "PARAMCD == \"{param}\"" -> its fixed bits and its params, in order
.dcard_split <- function(text) {
  m <- gregexpr("\\{[A-Za-z_][A-Za-z0-9_.]*\\}", text)[[1L]]
  if (m[1L] < 0) return(list(list(text = text)))
  out <- list()
  at <- 1L
  for (k in seq_along(m)) {
    s <- m[k]
    len <- attr(m, "match.length")[k]
    if (s > at) out[[length(out) + 1L]] <- list(text = substr(text, at, s - 1L))
    out[[length(out) + 1L]] <- list(param = substr(text, s + 1L, s + len - 2L))
    at <- s + len
  }
  if (at <= nchar(text)) out[[length(out) + 1L]] <- list(text = substr(text, at, nchar(text)))
  out
}

# The card: a box per data row, in the map's order; `own` the rows the
# report added (a data frame of the fields, one row each), drawn the same
.dcard_ui <- function(map, t, value, step_of, input_id, own = NULL, own_id = NULL) {
  rows <- unique(map$row_id[order(map$order %||% seq_len(nrow(map)))])
  one <- function(fields, kind, from_tpl, rid) {
    shown <- fields[fields$field %in% .dcard_shown, , drop = FALSE]
    more <- fields[!fields$field %in% .dcard_shown, , drop = FALSE]
    draw <- function(d) lapply(unique(d$field), function(k) .dcard_field_ui(
      d[d$field == k, , drop = FALSE], t, value, step_of, input_id,
      own_id = function(fld) own_id(rid, fld)))
    shiny::div(
      class = "rp-b-card mb-2 rp-dc-row", `data-row` = rid, `data-kind` = kind,
      shiny::div(class = "d-flex justify-content-between align-items-baseline mb-1",
        shiny::span(class = "small text-muted",
                    if (identical(kind, "subject")) t("Subjects' data") else t("Records' data")),
        if (from_tpl) shiny::span(class = "badge text-bg-light border", t("The template's row"))),
      draw(shown),
      if (nrow(more)) shiny::tags$details(
        shiny::tags$summary(class = "small", sprintf(t("The row's settings (%d)"), nrow(more))),
        draw(more)))
  }
  shiny::div(class = "rp-dc",
    shiny::tags$style(shiny::HTML(paste(
      ".rp-dc .rp-dc-lab { width: 10rem; flex: none; }",
      ".rp-dc .rp-dc-note { font-size: .75rem; }",
      ".rp-dc .rp-dc-ro { white-space: pre-wrap; padding: .15rem .4rem; background: var(--bs-light); border-radius: .25rem; }",
      ".rp-dc .rp-dc-in { flex: 0 1 auto; }"))),
    lapply(rows, function(r) {
      f <- .dcard_row_fields(map, r)
      one(f, f$kind[[1L]], TRUE, r)
    }),
    if (!is.null(own)) lapply(seq_len(nrow(own)), function(i) {
      rid <- own$id[[i]]
      d <- data.frame(row_id = rid, field = intersect(.dcard_fields, names(own)),
                      stringsAsFactors = FALSE)
      d$text <- vapply(d$field, function(k) as.character(own[[k]][[i]] %||% ""), "")
      d$edit <- "own"
      d$params <- I(rep(list(character()), nrow(d)))
      d$via <- NA_character_
      d <- d[nzchar(d$text) | d$field %in% .dcard_shown, , drop = FALSE]
      one(d, if (.is_blank(own$subjects_in[[i]] %||% NA)) "subject" else "records", FALSE, rid)
    }))
}
