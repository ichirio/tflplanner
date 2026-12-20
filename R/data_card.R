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
# report writes itself.  A template row's field the template fixes is an
# input like a row of the report's own (canon 12-20: the same form for both):
# `over(field)` the report's value written over it (NULL: none), a changed
# one shown so with the template's value under it.  A value the template
# computes ({rec_then}) is shown as `computed(name)` gives it, read only,
# with what it is made from.  `param_ui(name)` the input of a data step's
# param, as its step's card draws it (NULL: a text input); a param drawn
# once (`seen`), again read only.  `fixed_ro`: a template row's fixed
# fields shown, not written (until the report can write over one key of a
# template row: tflspec#1383 G).
.dcard_field_ui <- function(fs, t, value, step_of, input_id, own_id = NULL,
                            over = function(field) NULL, computed = function(name) NULL,
                            param_ui = function(name) NULL, seen = new.env(), fixed_ro = FALSE) {
  field <- fs$field[[1L]]
  note <- function(...) shiny::div(class = "text-muted rp-dc-note", ...)
  inp <- function(id, v, ph = NULL, title = NULL, cls = "", size = NULL, ro = FALSE) shiny::tags$input(
    type = "text", id = id, value = v %||% "", placeholder = ph, title = title, size = size,
    readonly = if (ro) NA, class = paste("form-control form-control-sm", cls, if (ro) "bg-light"))
  # (a param's input once: drawn again, its value read only)
  ro_val <- function(nm) shiny::div(class = "form-control form-control-sm bg-light rp-dc-ro", value(nm) %||% "")
  first <- function(nm) {
    if (!is.null(seen[[nm]])) return(FALSE)
    seen[[nm]] <- TRUE
    TRUE
  }
  made_from <- function(f) if (!is.null(f$via) && !all(is.na(unlist(f$via))) && length(unlist(f$via)))
    note(sprintf(t("Made from the template's arguments: %s"), paste(unlist(f$via), collapse = "; ")))
  # (a param in a part: in place; one of another step, or drawn already,
  # read only)
  part_in <- function(nm) {
    ro <- !identical(step_of(nm), "data") || !first(nm)
    inp(if (!ro) input_id(nm), value(nm), ph = nm, ro = ro,
        title = if (ro) sprintf(t("Template argument %s, set in step %s"), nm, t(.step_labels[[step_of(nm)]])) else
          sprintf(t("Template argument %s"), nm),
        cls = "w-auto rp-dc-in", size = max(6L, nchar(value(nm) %||% "") + 2L))
  }
  line <- function(f) {
    prm <- unlist(f$params)
    edit <- f$edit %||% "own"
    if (identical(edit, "fixed") && !length(.dcard_params_in(f$text))) edit <- "tpl"
    if (identical(field, "id")) edit <- if (identical(f$edit, "own")) "own" else "tpl"
    switch(edit,
      param = {
        nm <- prm[[1L]]
        st <- step_of(nm)
        if (!identical(st, "data")) shiny::tagList(
          ro_val(nm),
          note(sprintf(t("Template argument %s, set in step %s"), nm, t(.step_labels[[st]])))) else
          if (!first(nm)) shiny::tagList(ro_val(nm), note(sprintf(t("Template argument %s"), nm))) else
          shiny::tagList(param_ui(nm) %||% inp(input_id(nm), value(nm), ph = nm),
                         note(sprintf(t("Template argument %s"), nm)))
      },
      part = {
        bits <- .dcard_split(f$text)
        # (a value the template computes, {rec_where}: its code when known,
        # else its name; the params it is made from, those the text does
        # not name itself, each an input on a line of their own)
        made <- setdiff(prm, .dcard_params_in(f$text))
        shiny::tagList(
          shiny::div(class = "rp-dc-part font-monospace small d-flex flex-wrap align-items-center gap-1",
            lapply(bits, function(b) if (is.null(b$param)) shiny::span(b$text) else
              if (!b$param %in% prm) shiny::span(class = "badge text-bg-light border rp-dc-comp",
                computed(b$param) %||% b$param) else part_in(b$param))),
          if (length(made)) shiny::div(
            class = "rp-dc-part font-monospace small d-flex flex-wrap align-items-center gap-1",
            lapply(made, function(nm) shiny::span(
              class = "d-inline-flex align-items-center gap-1 me-2",
              shiny::span(class = "text-muted", paste0(nm, ":")), part_in(nm)))),
          made_from(f))
      },
      # (the code a computed value makes, as the report's params make it)
      fixed = shiny::tagList(
        shiny::div(class = "font-monospace small rp-dc-ro", .dcard_fill(f$text, computed)),
        made_from(f)),
      tpl = {
        o <- over(field)
        ch <- !is.null(o) && !identical(o, f$text)
        shiny::tagList(
          inp(own_id(field), if (ch) o else f$text, cls = if (ch) "border-warning rp-dc-changed", ro = fixed_ro),
          if (ch) note(sprintf(t("The template's value: %s"), f$text)))
      },
      own = inp(own_id(field), f$text))
  }
  shiny::div(class = "d-flex gap-2 mb-1 rp-dc-field", `data-field` = field,
    shiny::tags$label(class = "small pt-1 rp-dc-lab", t(.dcard_labels[[field]])),
    shiny::div(class = "flex-grow-1 d-grid gap-1",
      lapply(seq_len(nrow(fs)), function(i) shiny::div(line(as.list(fs[i, ]))))))
}

# The params a text names ({name})
.dcard_params_in <- function(text) {
  m <- regmatches(text, gregexpr("\\{[A-Za-z_][A-Za-z0-9_.]*\\}", text))[[1L]]
  substr(m, 2L, nchar(m) - 1L)
}

# A text with each computed value put in ({rec_then} -> its code); one
# not known left as written
.dcard_fill <- function(text, computed) {
  for (nm in .dcard_params_in(text)) {
    v <- computed(nm)
    if (!is.null(v) && length(v) && !is.na(v[1L]))
      text <- gsub(paste0("{", nm, "}"), paste(v, collapse = "\n"), text, fixed = TRUE)
  }
  text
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
.dcard_ui <- function(map, t, value, step_of, input_id, own = NULL, own_id = NULL,
                      over = function(row, field) NULL, computed = function(name) NULL,
                      param_ui = function(name) NULL, fixed_ro = FALSE) {
  seen <- new.env()
  rows <- unique(map$row_id[order(map$order %||% seq_len(nrow(map)))])
  one <- function(fields, kind, from_tpl, rid) {
    shown <- fields[fields$field %in% .dcard_shown, , drop = FALSE]
    more <- fields[!fields$field %in% .dcard_shown, , drop = FALSE]
    draw <- function(d) lapply(unique(d$field), function(k) .dcard_field_ui(
      d[d$field == k, , drop = FALSE], t, value, step_of, input_id,
      own_id = function(fld) own_id(rid, fld), over = function(fld) over(rid, fld),
      computed = computed, param_ui = param_ui, seen = seen, fixed_ro = fixed_ro && from_tpl))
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
