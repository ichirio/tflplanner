# The column header as a form: a small table with the table's columns -- the
# row-label columns, then the value columns, all alike -- one row a header
# line (rtfreporter's plan_col_header(lines = ): one element a line).  A line
# holds its cells as the `col_header` sheet writes them: `at`, the columns a
# cell is over (the parts of `cols`: a column's name, `.values`, `KEY =
# value`), `span` (a cell over `.values` made for each column, for each value
# of a key, or one), its text and its style.  Nothing is put another way, so a
# header only opened is written back as it was; where a cell stands in the
# table is worked out for the screen alone (header_layout()).

# A text cell's spaces (tflspec's rule for its text columns): leading or
# trailing spaces count only inside quotes ("  Total"), so that the stray
# spaces of a pasted cell do not print.  A form shows the text without the
# quotes and writes it back quoted when it starts or ends with a space:
# spaces typed in a form are not dropped (a cell of a space alone: nothing
# printed there, over a line that prints elsewhere).
.text_to_cell <- function(x) {
  if (is.null(x) || !length(x) || is.na(x[1L]) || !nzchar(x[1L])) return(x)
  if (grepl("^[\"'].*[\"']$", x) || !grepl("^\\s|\\s$", x)) return(x)
  paste0("\"", x, "\"")
}
.text_from_cell <- function(x) {
  if (is.null(x) || !length(x)) return(x)
  q <- !is.na(x) & grepl("^([\"']).*\\1$", x) & nchar(x) >= 2L
  x[q] <- substring(x[q], 2L, nchar(x[q]) - 1L)
  x
}

# plan_col_header(header = ) -- a list of rows, each a map of its cells --
# as the col_header sheet's rows (a cell with a leading or trailing space
# quoted, as the sheet holds it), and back
.header_cols <- c("line", "cols", "span", "text", "align", "bold", "border_top", "border_bottom")
.header_df <- function(header) {
  rows <- Filter(is.list, header %||% list())
  if (!length(rows)) {
    return(as.data.frame(stats::setNames(rep(list(character()), length(.header_cols)), .header_cols),
                         stringsAsFactors = FALSE))
  }
  cols <- unique(c(.header_cols, unlist(lapply(rows, names))))
  d <- as.data.frame(lapply(stats::setNames(cols, cols), function(k)
    vapply(rows, function(r) {
      v <- r[[k]]
      if (is.null(v) || !length(v)) return(NA_character_)
      v <- if (is.logical(v)) (if (isTRUE(v)) "TRUE" else "FALSE") else as.character(v)[1L]
      if (!is.na(v) && grepl("^[[:space:]]|[[:space:]]$", v)) paste0("\"", v, "\"") else v
    }, "")), stringsAsFactors = FALSE)
  d
}
.header_list <- function(rows) {
  rows <- as.data.frame(rows, stringsAsFactors = FALSE)
  rows$output_id <- NULL
  keep <- names(rows)[vapply(rows, function(v) any(!is.na(v) & nzchar(as.character(v))), NA)]
  lapply(seq_len(nrow(rows)), function(i) {
    r <- lapply(rows[i, keep, drop = FALSE], function(v) .text_from_cell(as.character(v)))
    r[!vapply(r, function(v) is.na(v) || !nzchar(v), NA)]
  })
}

.header_style <- c("align", "bold", "border_top", "border_bottom")
.no_text <- function(x) is.null(x) || !length(x) || is.na(x[1L]) || !nzchar(x[1L])
.header_cell <- function(at, text = NA_character_, span = NA_character_, like = NULL) {
  cell <- list(at = at, span = span, text = text)
  for (k in .header_style) cell[[k]] <- like[[k]] %||% NA_character_
  cell
}

# The table's columns, one row each, as they stand on the page: `name`,
# `value` (a value column: one for each value of the column variables; else a
# row-label column, or one after the values, a risk difference), and a value
# column's value of each key.  `levels`: the values of each key in their order,
# outermost first; `page`: the columns of the page, when it is known; `used`:
# the names the header's own cells use (a row key the stub folded is no column
# of the page: the columns are then the header's own)
.header_glue <- "____"
header_columns <- function(levels, page = NULL, used = character()) {
  levels <- Filter(length, levels)
  if (length(levels)) {
    d <- rev(expand.grid(rev(levels), stringsAsFactors = FALSE, KEEP.OUT.ATTRS = FALSE))
    d <- cbind(name = do.call(paste, c(unname(as.list(d)), sep = .header_glue)), value = TRUE, d,
               stringsAsFactors = FALSE)
  } else d <- data.frame(name = ".values", value = TRUE, stringsAsFactors = FALSE)
  own <- setdiff(used, c(".values", d$name))
  at <- which(page %in% d$name)
  if (length(at) && all(own %in% page)) {
    d <- d[match(page[page %in% d$name], d$name), , drop = FALSE]
    before <- page[seq_len(at[1L] - 1L)]
    after <- setdiff(page, c(before, d$name))
  } else {
    before <- if (length(own)) own else "row_label"
    after <- character()
  }
  other <- function(n) {
    x <- d[rep(NA_integer_, length(n)), , drop = FALSE]
    x$name <- n
    x$value <- rep(FALSE, length(n))
    x
  }
  d <- rbind(other(before), d, other(after))
  rownames(d) <- NULL
  d
}
.header_keys <- function(tab) setdiff(names(tab), c("name", "value"))
.header_other <- function(tab) tab$name[!tab$value]

# "KEY = value" as c(KEY, value), or NULL
.header_kv <- function(sel, keys) {
  for (k in keys) {
    pat <- paste0("^", gsub("([.])", "\\\\\\1", k), "\\s*=\\s*")
    if (grepl(pat, sel)) return(c(k, trimws(sub(pat, "", sel))))
  }
  NULL
}

# The rows of a report's col_header as the form's lines (`line`, `cells`), or
# NULL when the form cannot show them (columns by their position, a value of
# a variable that is no column variable, two cells over `.values`)
header_read <- function(rows, keys = character()) {
  if (is.null(rows) || !nrow(rows)) return(list())
  r <- as.data.frame(rows, stringsAsFactors = FALSE)
  for (k in .header_cols) if (!k %in% names(r)) r[[k]] <- NA_character_
  ln <- suppressWarnings(as.integer(r$line))
  if (anyNA(ln) || anyNA(r$cols)) return(NULL)
  known <- function(x) !is.null(.header_kv(x, keys)) || !grepl("=|^[0-9]+(\\s*:.*)?$", x)
  out <- list()
  for (l in sort(unique(ln))) {
    d <- r[ln == l, , drop = FALSE]
    cells <- lapply(seq_len(nrow(d)), function(i) {
      cell <- list(at = trimws(strsplit(as.character(d$cols[i]), "|", fixed = TRUE)[[1L]]),
                   span = as.character(d$span[i]), text = .text_from_cell(as.character(d$text[i])))
      for (k in .header_style) cell[[k]] <- as.character(d[[k]][i])
      # ("false" is no style: as the fields say it, so that a header only
      # opened is written back as it was read)
      if (!.no_text(cell$bold)) cell$bold <- if (tolower(cell$bold) %in% "true") "TRUE" else NA_character_
      for (k in intersect(c("border_top", "border_bottom"), names(cell))) {
        if (tolower(cell[[k]]) %in% "false") cell[[k]] <- NA_character_
      }
      cell
    })
    ok <- vapply(cells, function(x) {
      all(vapply(x$at, known, NA)) &&
        # (over a value of one variable, `KEY = value`: the same text on each)
        (is.na(x$span) || (identical(x$at, ".values") && x$span %in% c("each", keys)) ||
           (identical(x$span, "each") && length(x$at) == 1L && !is.null(.header_kv(x$at, keys))))
    }, NA)
    if (!all(ok) || sum(vapply(cells, function(x) ".values" %in% x$at, NA)) > 1L) return(NULL)
    out[[length(out) + 1L]] <- list(line = l, cells = cells)
  }
  out
}

# The form's lines back into col_header rows (lines renumbered 1, 2, ...)
header_write <- function(lines) {
  or_na <- function(x) if (.no_text(x)) NA_character_ else x
  rows <- list()
  for (i in seq_along(lines)) for (cell in lines[[i]]$cells) {
    d <- data.frame(line = as.character(i), cols = paste(cell$at, collapse = " | "),
                    span = or_na(cell$span),
                    text = if (.no_text(cell$text)) NA_character_ else .text_to_cell(cell$text),
                    stringsAsFactors = FALSE)
    for (k in .header_style) d[[k]] <- or_na(cell[[k]])
    rows[[length(rows) + 1L]] <- d
  }
  if (!length(rows)) return(.header_df(NULL)[.header_cols])
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

# The columns (their numbers in `tab`) a part of `at` names
.header_at <- function(sel, tab) {
  if (sel == ".values") return(which(tab$value))
  if (sel %in% tab$name) return(match(sel, tab$name))
  kv <- .header_kv(sel, .header_keys(tab))
  if (is.null(kv)) integer() else which(tab$value & tab[[kv[1L]]] %in% kv[2L])
}

# What a value cell of its own is over on this line: a value of the first key
# (`KEY = value`), or one column when the line is that fine (`depth` 2: a line
# of a key further in; one of its cells names a column)
.header_units <- function(line, tab) {
  keys <- .header_keys(tab)
  val <- tab[tab$value, , drop = FALSE]
  if (!length(keys)) return(val$name)
  fine <- identical(line$depth, 2L) || any(unlist(lapply(line$cells, `[[`, "at")) %in% val$name)
  if (length(keys) > 1L && fine) val$name else
    paste(keys[1L], "=", unique(val[[keys[1L]]]))
}

# Where a line's cells stand: a list in the columns' order, each `k` (the
# cell's number in the line; NA: no cell there yet), `at`, `from` and `to`.
# NULL when they do not stand side by side (a cell over columns apart, two
# over one column).  A cell over `.values` leaves the columns that have a cell
# of their own on the line (SEX = Total: another text there); what it is over
# further on, past such a cell, has `more` TRUE: the same cell once more; so
# has one over a value of an inner variable (`variable = CHG`, `each`).  A cell
# over columns the table has not (any more) has no place: attribute `gone`
header_layout <- function(line, tab) {
  n <- nrow(tab)
  taken <- rep(NA_integer_, n)
  gone <- integer()
  all_values <- vapply(line$cells, function(x) identical(x$at, ".values"), NA)
  for (k in c(which(!all_values), which(all_values))) {
    at <- sort(unique(unlist(lapply(line$cells[[k]]$at, .header_at, tab))))
    if (!length(at)) {
      gone <- c(gone, k)
      next
    }
    if (all_values[k]) {
      at <- at[is.na(taken[at])]
      taken[at] <- k
      next
    }
    # (the same text on each of its columns: they may stand apart)
    apart <- any(diff(at) != 1L) && is.na(line$cells[[k]]$span)
    if (apart || any(!is.na(taken[at]))) return(NULL)
    taken[at] <- k
  }
  # the columns no cell is over: a place of its own each, in the line's units
  units <- c(.header_other(tab), .header_units(line, tab))
  out <- list()
  i <- 1L
  while (i <= n) {
    k <- taken[i]
    if (is.na(k)) {
      hit <- Filter(function(u) i %in% .header_at(u, tab), units)
      at <- .header_at(hit[[1L]], tab)
      if (min(at) < i || any(!is.na(taken[at])) || any(diff(at) != 1L)) {
        # (a part of a unit is taken: the column alone)
        hit <- tab$name[i]
        at <- i
      }
      out[[length(out) + 1L]] <- list(k = NA_integer_, at = hit[[1L]], from = i, to = max(at))
    } else {
      run <- which(is.na(taken[i:n]) | taken[i:n] != k)
      x <- list(k = k, at = line$cells[[k]]$at, from = i, to = if (length(run)) i + run[1L] - 2L else n)
      if (any(taken[seq_len(i - 1L)] %in% k)) x$more <- TRUE
      out[[length(out) + 1L]] <- x
    }
    i <- out[[length(out)]]$to + 1L
  }
  structure(out, gone = gone)
}

# How a line's value columns are written: "each", "key" (a cell per value of
# a key), "all" (one over them all, row-label columns with them or not),
# "none" (no cell), "cells" (cell by cell)
header_mode <- function(line, tab) {
  val <- Filter(function(x) !all(x$at %in% .header_other(tab)), line$cells)
  if (!length(val)) return("none")
  whole <- Filter(function(x) ".values" %in% x$at, val)
  if (!length(whole)) return("cells")
  sp <- whole[[1L]]$span
  if (is.na(sp)) "all" else if (sp == "each") "each" else "key"
}

# How many column variables deep a value cell is: 1 for a value of the first
# (its own cell or `span`), all of them for one column; 0 over them all
.header_depth <- function(cell, keys, tab) {
  sp <- cell$span
  if (!is.na(sp)) return(if (sp == "each") length(keys) else match(sp, keys, nomatch = 0L))
  if (length(cell$at) != 1L || cell$at == ".values") return(0L)
  kv <- .header_kv(cell$at, keys)
  if (!is.null(kv)) match(kv[1L], keys) else if (cell$at %in% tab$name[tab$value]) length(keys) else 0L
}

# `{n}` is the N at the cell's own depth.  A text put on deeper columns keeps
# the N it had, by its depth: an arm's `{n}` on the arm's single columns is
# `{n1}` (a column "arm, Change" has no N of its own)
.header_keep_n <- function(cells, from, keys, tab) {
  if (!from) return(cells)
  lapply(cells, function(x) {
    if (!.no_text(x$text) && .header_depth(x, keys, tab) > from) {
      x$text <- gsub("{n}", sprintf("{n%d}", from), x$text, fixed = TRUE)
    }
    x
  })
}

# A line's value columns written another way, from what it said
header_set_mode <- function(line, to, key, tab) {
  now <- header_mode(line, tab)
  other <- .header_other(tab)
  if (identical(now, to) && !identical(to, "key")) return(line)
  is_val <- vapply(line$cells, function(x) !all(x$at %in% other), NA)
  val <- line$cells[is_val]
  keep <- line$cells[!is_val]
  said <- Filter(function(x) !.no_text(x$text), val)
  like <- if (length(said)) said[[1L]] else if (length(val)) val[[1L]]
  text <- like$text %||% NA_character_
  # (a cell over a row-label column too: that column gets a cell of its own)
  own <- intersect(unlist(lapply(val, `[[`, "at")), other)
  keep <- c(keep, lapply(own, .header_cell, like = like))
  keys <- .header_keys(tab)
  line$depth <- NULL
  if (identical(to, "cells")) {
    sp <- if (length(val)) val[[1L]]$span else NA_character_
    if (length(keys) > 1L && (identical(now, "each") || sp %in% keys[-1L])) line$depth <- 2L
    units <- .header_units(line, tab)
    new <- if (identical(now, "all")) list(.header_cell(units, text, like = like)) else
      lapply(units, .header_cell, text = text, like = like)
  } else {
    new <- switch(to, none = list(),
                  list(.header_cell(".values", text, switch(to, each = "each", key = key, NA_character_),
                                    like = like)))
  }
  if (length(like)) new <- .header_keep_n(new, .header_depth(like, keys, tab), keys, tab)
  cells <- c(keep, new)
  line$cells <- cells[order(vapply(cells, function(x)
    min(c(unlist(lapply(x$at, .header_at, tab)), nrow(tab))), 1))]
  line
}

# The cell at place `p` of the line's layout made one with the next: any two
# that stand side by side, row-label columns and value columns alike.  The
# first text said is kept, and the first cell's style; the cells it was made of
# go with it (`was`, not written), for header_split()
header_join <- function(line, p, tab) {
  lay <- header_layout(line, tab)
  if (is.null(lay) || p < 1L || p >= length(lay)) return(line)
  two <- lay[c(p, p + 1L)]
  ks <- vapply(two, `[[`, 1L, "k")
  old <- line$cells[ks[!is.na(ks)]]
  text <- Filter(Negate(.no_text), lapply(old, `[[`, "text"))
  cell <- .header_cell(unlist(lapply(two, `[[`, "at")),
                       if (length(text)) text[[1L]] else NA_character_,
                       like = if (length(old)) old[[1L]])
  cell$was <- unlist(lapply(two, function(x) {
    .header_parts(if (is.na(x$k)) .header_cell(x$at) else line$cells[[x$k]])
  }), recursive = FALSE)
  attr(cell$was, "kept") <- cell$text
  .header_put(line, ks, list(cell))
}

# The cells a joined cell was made of, as they were; a text typed into it since
# is the first one's.  A cell not joined here: itself
.header_parts <- function(cell) {
  was <- cell$was
  cell[c("uid", "was")] <- NULL
  if (is.null(was)) return(list(cell))
  said <- function(x) if (.no_text(x)) "" else x
  if (!identical(said(cell$text), said(attr(was, "kept")))) was[[1L]]$text <- cell$text
  attr(was, "kept") <- NULL
  was
}

# The texts a join leaves out
.header_left <- function(line, p, tab) {
  two <- header_layout(line, tab)[c(p, p + 1L)]
  text <- unlist(lapply(two, function(x) if (!is.na(x$k)) line$cells[[x$k]]$text))
  setdiff(unique(text[!is.na(text) & nzchar(text)]), Filter(Negate(.no_text), text)[1L])
}

# The cell at place `p` as the cells it was joined from.  One that the header
# came with (saved, or the template's): one cell a part, the text in the first,
# the others with the automatic header's text for that column, when it has a
# cell for it alone (`auto`, the automatic header's lines)
header_split <- function(line, p, tab, auto = NULL) {
  lay <- header_layout(line, tab)
  if (is.null(lay) || p < 1L || p > length(lay) || is.na(lay[[p]]$k)) return(line)
  cell <- line$cells[[lay[[p]]$k]]
  if (length(cell$at) < 2L) return(line)
  if (!is.null(cell$was)) return(.header_put(line, lay[[p]]$k, .header_parts(cell)))
  own <- unlist(lapply(auto, `[[`, "cells"), recursive = FALSE)
  one <- function(i) {
    a <- Filter(function(x) identical(x$at, cell$at[i]) && !.no_text(x$text), own)
    # (alone, a value of an inner variable is over columns apart: its cell is
    # one on each of them)
    apart <- any(diff(.header_at(cell$at[i], tab)) > 1L)
    span <- if (length(a)) a[[1L]]$span else if (apart) "each" else NA_character_
    .header_cell(cell$at[i], if (i == 1L) cell$text else if (length(a)) a[[1L]]$text else NA_character_,
                 span, like = cell)
  }
  .header_put(line, lay[[p]]$k, lapply(seq_along(cell$at), one))
}

# cells in the place of those numbered `ks` (NA: none there yet, at the end)
.header_put <- function(line, ks, new) {
  ks <- ks[!is.na(ks)]
  at <- if (length(ks)) min(ks) - 1L else length(line$cells)
  rest <- setdiff(seq_along(line$cells), ks)
  line$cells <- c(line$cells[rest[rest <= at]], new, line$cells[rest[rest > at]])
  line
}

# A cell's fields are named by its own number; a place with no cell yet, by
# its line's and the column it starts at
.header_field <- function(l, x) {
  if (is.na(x$k)) sprintf("%d_%d", l$uid, x$from) else as.character(l$cells[[x$k]]$uid)
}
.header_ul <- function(cell) !.no_text(cell$border_bottom) && cell$border_bottom != "none"

# Every line and every cell gets a number of its own once (`num()`), kept when
# they move.  A cell over a value no column has (KEY = value) stays: it prints
# nothing, and the columns known may not be all (a Total before the preview is
# made).  One over a column by its whole name (X____F) goes: the table stops on
# it
header_number <- function(lines, tab, num) {
  if (is.null(lines)) return(NULL)
  for (i in seq_along(lines)) {
    if (is.null(lines[[i]]$uid)) lines[[i]]$uid <- num()
    gone <- attr(header_layout(lines[[i]], tab), "gone")
    gone <- Filter(function(k) any(grepl(.header_glue, lines[[i]]$cells[[k]]$at, fixed = TRUE)), gone)
    if (length(gone)) lines[[i]]$cells <- lines[[i]]$cells[-gone]
    for (k in seq_along(lines[[i]]$cells)) {
      if (is.null(lines[[i]]$cells[[k]]$uid)) lines[[i]]$cells[[k]]$uid <- num()
    }
  }
  lines
}

# The lines as the fields have them now: `get(name)` the value of a field,
# NULL when the page has not said it
header_inputs <- function(lines, tab, get) {
  for (i in seq_along(lines)) {
    l <- lines[[i]]
    for (x in Filter(function(x) !isTRUE(x$more), header_layout(l, tab))) {
      fd <- .header_field(l, x)
      cell <- if (is.na(x$k)) .header_cell(x$at) else l$cells[[x$k]]
      of <- function(part) get(sprintf("h%s_%s", fd, part))
      for (part in c("text", "align")) cell[[part]] <- of(part) %||% cell[[part]]
      if (!is.null(b <- of("bold"))) cell$bold <- if (isTRUE(b)) "TRUE" else NA_character_
      # (a rule of another kind the header has stays that kind)
      if (!is.null(u <- of("ul")) && isTRUE(u) != .header_ul(cell)) {
        cell$border_bottom <- if (isTRUE(u)) "single" else NA_character_
      }
      if (!is.na(x$k)) l$cells[[x$k]] <- cell else
        if (!all(vapply(cell[c("text", .header_style)], .no_text, NA))) l$cells <- c(l$cells, list(cell))
    }
    lines[[i]] <- l
  }
  lines
}

# A click on the grid (`a`: act, the line i, the place j, the value v): the
# lines after it, the number of the cell whose style is shown (`sel`), the texts
# a join left out (`left`).  `auto`: the automatic header's lines
header_act <- function(lines, a, tab, num, auto = NULL) {
  i <- as.integer(a$i)
  if (!length(lines) || i < 1L || i > length(lines)) return(NULL)
  p <- as.integer(a$j)
  j <- switch(a$act, up = i - 1L, down = i + 1L, NA_integer_)
  l <- lines[[i]]
  if (identical(a$act, "del")) {
    lines <- lines[-i]
  } else if (identical(a$act, "mode")) {
    to <- strsplit(a$v, ":", fixed = TRUE)[[1L]]
    lines[[i]] <- header_set_mode(l, to[1L], paste(to[-1L], collapse = ":"), tab)
  } else if (identical(a$act, "join")) {
    lines[[i]] <- header_join(l, p, tab)
  } else if (identical(a$act, "split")) {
    lines[[i]] <- header_split(l, p, tab, auto)
  } else if (!is.na(j) && j >= 1L && j <= length(lines)) {
    lines[c(i, j)] <- lines[c(j, i)]
  }
  # (a line whose cells were made anew gets a new number: its places' fields
  # are named by it, and an old field would say its old text back)
  if (a$act %in% c("mode", "join", "split")) lines[[i]]$uid <- NULL
  # (two cells made one over columns apart: no such cell)
  if (any(vapply(lapply(lines, header_layout, tab), is.null, NA))) return(NULL)
  lines <- header_number(lines, tab, num)
  sel <- NULL
  if (a$act %in% c("join", "split")) {
    x <- header_layout(lines[[i]], tab)[[p]]
    if (!is.na(x$k)) sel <- lines[[i]]$cells[[x$k]]$uid
  }
  list(lines = lines, sel = sel, left = if (identical(a$act, "join")) .header_left(l, p, tab))
}

# What a join left out, said
header_left_say <- function(left, t) {
  if (length(left)) {
    sprintf(t("Left out of the joined cell: %s"), paste(gsub("\n", " ", left, fixed = TRUE), collapse = " / "))
  }
}

# A new line on top: the first line's row-label cells, and a cell per value of
# `key`, underlined
header_new_line <- function(lines, tab, key) {
  other <- .header_other(tab)
  first <- if (length(lines)) lapply(lines[[1L]]$cells, `[[`, "at")
  first <- Filter(function(at) all(at %in% other), first)
  list(line = 0L, cells = c(
    lapply(if (length(first)) first else other, .header_cell),
    list(.header_cell(".values", span = key, like = list(border_bottom = "single")))))
}

# The header as a table of fields: the columns on top, a row of fields a line.
# `id(name)`: a field's input id; a click says `hdr_act` (header_act()), and
# `h<line>_say` holds what the page prints of the line (header_printed());
# `sel`: the number of the cell whose style is shown; `blur`: a text is said
# when its field is left; `needs`: the variable a line is there for, NA for
# one that may be taken out
header_grid_ui <- function(lines, tab, id, sel = NULL, t = function(x) x, blur = FALSE, needs = NULL) {
  keys <- .header_keys(tab)
  lays <- lapply(lines, header_layout, tab)
  .hid <- function(field, part) id(sprintf("h%s_%s", field, part))
  act <- function(i, what, label, j = 0L, title = NULL) shiny::tags$button(
    type = "button", class = "btn btn-sm btn-link py-0 px-1", label, title = title,
    onclick = sprintf("Shiny.setInputValue('%s', {i: %d, act: '%s', j: %d, t: Date.now()}, {priority: 'event'})",
                      id("hdr_act"), i, what, j))
  span <- function(k) sprintf("grid-column: span %d;", k)
  modes <- c(stats::setNames("each", t("the same on each column")),
             if (length(keys)) stats::setNames(paste0("key:", keys), sprintf(t("one cell per value of %s"), keys)),
             stats::setNames(c("all", "cells", "none"),
                             c(t("one cell over them all"), t("cell by cell (merge with \u21e5)"),
                               t("nothing"))))
  # a cell: its field, what it is over, joined with the next and split
  cell_ui <- function(i, p) {
    l <- lines[[i]]
    x <- lays[[i]][[p]]
    cell <- if (is.na(x$k)) .header_cell(x$at) else l$cells[[x$k]]
    fd <- .header_field(l, x)
    on <- if (isTRUE(cell$uid == sel)) " rp-on" else ""
    # (a text area: a cell's text may have line breaks, which a one-line
    # field drops, and the header read back would differ from the sheet's)
    shiny::div(
      style = span(x$to - x$from + 1L), class = paste0("rp-hdr-cell", on), `data-cell` = fd,
      shiny::textAreaInput(.hid(fd, "text"), NULL, if (.no_text(cell$text)) "" else cell$text,
                           width = "100%", updateOn = if (blur) "blur" else "change",
                           rows = if (.no_text(cell$text)) 1 else length(strsplit(cell$text, "\n", fixed = TRUE)[[1L]]),
                           placeholder = if (i == length(lines) && all(x$at %in% .header_other(tab))) t("e.g. Characteristic")),
      shiny::div(
        class = "rp-hdr-cell-tools",
        shiny::span(class = "rp-hdr-cap me-auto", if (identical(cell$at, ".values"))
          names(modes)[match(if (is.na(cell$span)) "all" else if (cell$span == "each") "each" else
            paste0("key:", cell$span), modes)]),
        if (length(cell$at) > 1L) act(i, "split", "\u00d7", p, t("One cell a column again")),
        if (p < length(lays[[i]]) && !isTRUE(lays[[i]][[p + 1L]]$more)) act(i, "join", "\u21e5", p, t("One cell with the next column"))))
  }
  # the style of a cell, under its line while it is the one clicked
  style_ui <- function(i, p) {
    l <- lines[[i]]
    x <- lays[[i]][[p]]
    cell <- if (is.na(x$k)) .header_cell(x$at) else l$cells[[x$k]]
    fd <- .header_field(l, x)
    over <- vapply(x$at, function(a) if (a == ".values") t("the value columns") else gsub(.header_glue, " / ", sub("^.* = ", "", a), fixed = TRUE), "")
    shiny::div(
      class = paste0("rp-hdr-style", if (isTRUE(cell$uid == sel)) " rp-on"), `data-cell` = fd,
      shiny::strong(t("This cell")), shiny::span(class = "text-muted", paste(over, collapse = " + ")),
      shiny::span(t("Align")),
      shiny::selectInput(.hid(fd, "align"), NULL, width = "auto", selectize = FALSE,
                         stats::setNames(c("", "left", "center", "right"),
                                         c(if (any(tab$value[x$from:x$to])) t("default (center)") else t("(default)"), t("left"), t("center"), t("right"))),
                         selected = if (.no_text(cell$align)) "" else cell$align),
      shiny::checkboxInput(.hid(fd, "bold"), t("bold"), isTRUE(as.logical(cell$bold))),
      shiny::checkboxInput(.hid(fd, "ul"), t("underline"), .header_ul(cell)))
  }
  header_line <- function(i) {
    l <- lines[[i]]
    mode <- header_mode(l, tab)
    val <- Filter(function(x) ".values" %in% x$at, l$cells)
    if (mode == "key") mode <- paste0("key:", val[[1L]]$span)
    tools <- shiny::div(
      class = "rp-hdr-tools",
      shiny::strong(sprintf(t("Line %d"), i)),
      shiny::span(t("the value columns")),
      shiny::tags$select(
        class = "form-select form-select-sm", style = "width: auto;",
        onchange = sprintf("Shiny.setInputValue('%s', {i: %d, act: 'mode', v: this.value, t: Date.now()}, {priority: 'event'})",
                           id("hdr_act"), i),
        lapply(seq_along(modes), function(k) shiny::tags$option(
          value = modes[[k]], selected = if (identical(modes[[k]], mode)) NA,
          names(modes)[k]))),
      shiny::span(class = "ms-auto",
                  act(i, "up", "\u2191"), act(i, "down", "\u2193"),
                  if (is.na(needs[i] %||% NA)) act(i, "del", "\u00d7") else
                    shiny::span(class = "badge text-bg-light", title = t("The table is split by it: its line stays."), needs[i])))
    ps <- seq_along(lays[[i]])
    # (no cell over the value columns: one mark, not a field each)
    bare <- if (mode == "none") vapply(ps, function(p)
      is.na(lays[[i]][[p]]$k) && all(tab$value[lays[[i]][[p]]$from:lays[[i]][[p]]$to]), NA) else
      rep(FALSE, length(ps))
    more <- vapply(ps, function(p) isTRUE(lays[[i]][[p]]$more), NA)
    cells <- lapply(ps, function(p) {
      if (more[p]) {
        return(shiny::div(style = span(lays[[i]][[p]]$to - lays[[i]][[p]]$from + 1L), class = "rp-hdr-none", "\u3003"))
      }
      if (!bare[p]) return(cell_ui(i, p))
      if (p == which(bare)[1L]) shiny::div(style = span(sum(tab$value)), class = "rp-hdr-none", "\u2014")
    })
    c(list(tools), cells, list(shiny::uiOutput(id(sprintf("h%d_say", l$uid)), class = "rp-hdr-say")),
      lapply(ps[!bare & !more], function(p) style_ui(i, p)))
  }
  # the columns' names, as the table on the right has them: a row for each
  # column variable, the values of an outer one over the inner one's
  heads <- lapply(if (length(.header_keys(tab))) .header_keys(tab) else "name", function(k) {
    deep <- .header_keys(tab)[seq_len(match(k, .header_keys(tab), 1L))]
    v <- ifelse(tab$value, if (k == "name") t("the value columns") else tab[[k]],
                if (k %in% c(utils::tail(.header_keys(tab), 1L), "name")) tab$name else "")
    path <- if (length(.header_keys(tab))) do.call(paste, c(unname(as.list(tab[deep])), sep = "\r")) else v
    run <- rle(ifelse(tab$value & k != utils::tail(c("", .header_keys(tab)), 1L), path, seq_along(v)))$lengths
    at <- cumsum(c(1L, run))[seq_along(run)]
    lapply(seq_along(run), function(j) shiny::div(
      class = paste0("rp-hcol", if (run[j] > 1L) " rp-hcol-over"), style = span(run[j]), v[at[j]]))
  })
  grid <- shiny::div(
    class = "rp-b-hdr rp-hgrid",
    style = paste0("grid-template-columns: ", paste(ifelse(
      tab$value, "minmax(3.5rem, 1fr)", "minmax(6.5rem, 1.3fr)"), collapse = " "), ";"),
    heads,
    unlist(lapply(seq_along(lines), header_line), recursive = FALSE))
  grid
}

# A header line as the page prints it (`hd`: a text a column, or cells with
# `from` and `to`), its value columns as small texts under the line's fields
header_printed <- function(hd, tab) {
  if (!is.list(hd)) hd <- lapply(seq_along(hd), function(i) list(from = i, to = i, label = hd[[i]]))
  lapply(hd, function(x) {
    if (x$to > nrow(tab)) return(NULL)
    own <- any(tab$value[x$from:x$to])
    shiny::div(class = if (own) "rp-hdr-printed",
               style = sprintf("grid-column: %d / span %d;", as.integer(x$from), as.integer(x$to - x$from + 1L)),
               if (own) gsub("\n", " ", x$label %||% "", fixed = TRUE))
  })
}

# The tokens a header cell of this table may carry: the column's keys
# ({col}, and {col1} {col2} ... for several), the population at each depth
# ({n}, {n1} ...), the total over the cell's columns ({n:sum}), and {N} when
# the table's col_header_values (`values`) names one
header_token_choices <- function(keys, values = NA) {
  k <- length(keys)
  depth <- if (k > 1L) seq_len(k) else integer()
  c("{col}", if (length(depth)) paste0("{col", depth, "}"),
    "{n}", if (length(depth)) paste0("{n", depth, "}"), "{n:sum}",
    if (length(values) == 1L && !is.na(values) && grepl("\\bN\\s*=", values)) "{N}")
}

# What the header's {n} counts, as choices: the populations the ARD states
# (`cand`: rtfreporter::plan_n_candidates()), each with its values; the
# value of each is what tables$col_header_values holds.  `now`: col_header_values as it is.
# One population (or two with the same numbers): it alone, chosen, and
# col_header_values as it is; two that differ: each, both, nothing chosen unless
# col_header_values says, and a warning then; no preview (the builder needs an
# ARD, so only when it could not be made): the three in words.
col_header_values_choices <- function(cand, keys, now = NA_character_, tr = function(x) x) {
  keep <- if (is.na(now %||% NA_character_)) "" else now
  by <- paste(keys, collapse = " \u00d7 ")
  both <- "n = page | N = table"
  vals <- function(d) {
    d <- d[!is.na(d$value), , drop = FALSE]
    col <- d[!is.na(d$column), , drop = FALSE]
    # the columns of the first key (a key's own values, not joined ones)
    top <- col[!grepl("____", col$column, fixed = TRUE), , drop = FALSE]
    if (nrow(top)) col <- top
    v <- if (nrow(col)) col$value else d$value[is.na(d$column)]
    if (!length(v)) return("\u2014")
    v <- format(v, trim = TRUE)
    if (length(v) > 4L) v <- c(utils::head(v, 4L), "\u2026")
    paste(v, collapse = " / ")
  }
  # col_header_values as it is, when it is none of the choices (n = table, N =
  # table alone): a choice of its own, kept -- not lost by the form
  other <- function(ch) {
    if (!nzchar(keep) || keep %in% ch) return(ch)
    c(ch, stats::setNames(keep, sprintf(tr("As the sheets say: %s"), keep)))
  }
  if (is.null(cand) || !nrow(cand)) {
    ch <- stats::setNames(c(if (identical(keep, "page")) "page" else "", "table", both),
                          c(tr("Subjects of each page (the default)"),
                            tr("The analysis set, the same on every page"),
                            tr("Both: {n} each page's, {N} the analysis set's")))
    return(list(choices = other(ch), selected = keep,
                note = tr("The numbers are not known yet: the preview has not been made."), warn = NULL))
  }
  if (all(cand$scope == "all")) {
    ch <- stats::setNames(keep, sprintf(tr("Subjects, by %s: %s"), by, vals(cand)))
    return(list(choices = ch, selected = keep, note = NULL, warn = NULL))
  }
  pages <- unique(cand$page[cand$scope == "page"])
  first <- cand[cand$scope == "page" & cand$page %in% pages[1L], , drop = FALSE]
  pcol <- attr(cand, "page_col") %||% tr("the page")
  page_lab <- paste0(sprintf(tr("Subjects on each page (per %s, by %s): %s"), pcol, by, vals(first)),
                     " ", sprintf(tr("(the first page, %s)"), pages[1L]))
  tbl_lab <- sprintf(tr("Analysis set (by %s, the same on every page): %s"), by,
                     vals(cand[cand$scope == "table", , drop = FALSE]))
  if (!isTRUE(attr(cand, "differ"))) {
    ch <- stats::setNames(keep, paste(page_lab,
                                      tr("(the pages and the analysis set have the same numbers)")))
    return(list(choices = ch, selected = keep, note = NULL, warn = NULL))
  }
  ch <- other(stats::setNames(c("page", "table", both),
                              c(page_lab, tbl_lab, tr("Both: {n} each page's, {N} the analysis set's"))))
  sel <- if (keep %in% ch) keep else NULL
  list(choices = ch, selected = sel, note = NULL,
       warn = if (is.null(sel)) tr("The pages and the analysis set have different numbers: choose which one {n} says (until then, making the report warns)."))
}

# A preset's lines in short, for the list it is chosen from:
# "{col} / (N={n})" (each line's value text, the lines joined)
header_preset_sample <- function(d) {
  if (is.null(d) || !nrow(d)) return("")
  d <- d[order(suppressWarnings(as.numeric(d$line))), , drop = FALSE]
  one <- vapply(split(d$text, factor(d$line, unique(d$line))), function(x) {
    x <- x[!is.na(x) & nzchar(x)]
    if (length(x)) gsub("\n", " ", x[length(x)], fixed = TRUE) else ""
  }, "")
  paste(one[nzchar(one)], collapse = "  /  ")
}

# Does any line's text use {n} (then the form asks whose n it is)?
header_uses_n <- function(lines) {
  txt <- unlist(lapply(lines, function(l) lapply(l$cells, `[[`, "text")))
  any(grepl("\\{[nN][0-9]*(:[a-z]+)?\\}", txt[!is.na(txt)]))
}

# The field last clicked: the chips insert into it, and its cell's style shows
.header_js <- paste0(
  "if (!window.tflHdrInsert) {",
  " document.addEventListener('focusin', function(e) {",
  "  if (e.target.closest && e.target.closest('.rp-b-hdr') &&",
  "      /^(TEXTAREA|INPUT)$/.test(e.target.tagName) && e.target.type !== 'radio' &&",
  "      e.target.type !== 'checkbox') {",
  "   if (window.tflHdrField) window.tflHdrField.classList.remove('border-primary');",
  "   window.tflHdrField = e.target; e.target.classList.add('border-primary');",
  "   var c = e.target.closest('[data-cell]'); if (!c) return;",
  "   $(e.target).closest('.rp-b-hdr').find('[data-cell]').each(function() {",
  "    $(this).toggleClass('rp-on', this.getAttribute('data-cell') === c.getAttribute('data-cell')); }); } });",
  " window.tflHdrInsert = function(tk) {",
  "  var f = window.tflHdrField; if (!f) return;",
  "  var a = f.selectionStart || 0, b = f.selectionEnd || 0;",
  "  f.value = f.value.slice(0, a) + tk + f.value.slice(b);",
  "  f.focus(); f.selectionStart = f.selectionEnd = a + tk.length;",
  "  $(f).trigger('change'); f.dispatchEvent(new Event('input', {bubbles: true})); };",
  "}")

# The insert chips: a token each, with what it holds (header_token_labels())
header_chips_ui <- function(toks, t = function(x) x) {
  chip <- function(k) shiny::tags$button(
    type = "button", class = "btn btn-sm btn-outline-secondary py-0 me-1 mb-1",
    names(toks)[k], onclick = sprintf("tflHdrInsert('%s')", toks[[k]]))
  shiny::div(class = "rp-hdr-box",
             shiny::div(class = "rp-hdr-box-title", t("Insert (into the field last clicked)")),
             shiny::div(class = "small", lapply(seq_along(toks), chip)))
}

# Whether a line has a cell with a {token}
header_uses_tokens <- function(line) {
  any(grepl("{", unlist(lapply(line$cells, `[[`, "text")), fixed = TRUE))
}

# ---- a template report's header argument (R/srv_header_arg.R) -------------------

# An argument that holds a column header: by its type, rows of cells with
# their line, columns and text
.tpl_is_header <- function(prm) {
  ty <- if (is.list(prm$def)) .tbl_type(prm$def$type)
  all(c("line", "cols", "text") %in% ty$fields)
}

# The values of each column variable, as the preview's header tokens have
# them ({col}; {col1}, {col2} ... of several); NULL: the table is not split by
# these variables (yet)
header_levels <- function(tokens, keys) {
  if (is.null(tokens)) return(NULL)
  # (a table no variable splits: its one block of value columns)
  if (!length(keys)) return(list())
  tk <- if (length(keys) > 1L) sprintf("{col%d}", seq_along(keys)) else "{col}"
  at <- match(tk, tokens$token)
  if (anyNA(at) || (length(keys) == 1L && "{col1}" %in% tokens$token)) return(NULL)
  stats::setNames(lapply(tokens$values[at], as.character), keys)
}

# The variable or column a line is there for, NA for a line that may go: what
# it names (`names`: a data frame line, variable, tflspec's "lines") and no
# other line does
header_line_needs <- function(n, names) {
  has <- lapply(seq_len(n), function(i) {
    v <- names$variable[names$line %in% i]
    v[!is.na(v)]
  })
  vapply(seq_len(n), function(i) setdiff(has[[i]], unlist(has[-i]))[1L], "")
}

# What each line of the form names (tflspec's one rule, the one its check of a
# template report's header has): a data frame line, variable
header_names <- function(lines, keys) {
  tflspec::.ch_lines(tflspec::.ch_frame(.header_list(header_write(lines))), keys)
}

# The column variables that `old` has a line for and `new` has not
header_lost <- function(old, new, keys) {
  named <- function(l) stats::na.omit(header_names(l, keys)$variable)
  setdiff(named(old), named(new))
}

# The lines as typed, a line put back as it was (`old`, the same lines) when
# without it a column variable would have no line
header_guard <- function(old, new, keys) {
  if (!length(new) || length(old) != length(new) || !length(header_lost(old, new, keys))) return(new)
  was <- header_names(old, keys)
  now <- header_names(new, keys)
  for (i in seq_along(new)) {
    v <- function(d) d$variable[d$line %in% i]
    if (length(setdiff(v(was), v(now)))) new[[i]] <- old[[i]]
  }
  new
}

# A template report's header as it is now: its cells, the automatic ones, its
# column variables, whether it was edited
.header_arg_read <- function(p, output_id, given) {
  o <- p$spec$outputs[[output_id]]
  auto <- tflspec::tfl_col_header_auto(o, study = p$spec$study)
  var <- attr(auto, "lines")$variable
  own <- unlist(strsplit(auto$cols, "|", fixed = TRUE))
  keys <- attr(auto, "keys") %||% setdiff(var[!is.na(var)], trimws(own))
  read <- function(d) .header_list(header_write(header_read(d, keys)))
  edited <- !is.null(given) && !.is_unset(given)
  now <- if (edited) tflspec::tfl_col_header_fit(o, study = p$spec$study)$header else auto
  list(cells = if (edited) .header_df(given) else as.data.frame(auto), auto = read(auto), keys = keys,
       edited = edited, names = attr(now, "lines"))
}

# The cells fitted to the report with these arguments (tfl_col_header_fit()):
# header, added, removed.  `was`: the report before its arguments changed (a
# line of a column variable that has gone is known by it)
.header_arg_fit <- function(p, output_id, args, a, cells, was = NULL) {
  args[[a]] <- cells
  o <- p$spec$outputs[[output_id]]
  o$template <- .tpl_write_args(o$template, args)
  if (is.null(was)) return(tflspec::tfl_col_header_fit(o, study = p$spec$study))
  tflspec::tfl_col_header_fit(o, study = p$spec$study, was = was)
}

# The arguments of a report being written: an edited header made to fit the
# others (a line for a variable it has none for, no line of one that is gone).
# list(args, added, removed)
.header_args_fitted <- function(p, output_id, args, name) {
  keep <- list(args = args)
  prm <- .tpl_params(name)
  a <- names(prm)[vapply(prm, .tpl_is_header, NA)][1L]
  was <- .tpl_of(p, output_id)$args
  if (is.na(a) || is.null(args[[a]]) || .is_unset(args[[a]]) || identical(args[names(args) != a], was[names(was) != a])) {
    return(keep)
  }
  fit <- tryCatch(.header_arg_fit(p, output_id, args, a, args[[a]], p$spec$outputs[[output_id]]), error = function(e) NULL)
  if (!length(c(fit$added, fit$removed))) return(keep)
  args[[a]] <- .header_list(as.data.frame(fit$header)[.header_cols])
  list(args = args, added = fit$added, removed = fit$removed)
}
