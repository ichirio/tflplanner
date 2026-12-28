# plan_cells() by variable (#454): a variable's own template -- "variable x
# format" -- read from and written into plan_cells()' named `...`
# (plan_cells(prob = list(cond ~ "tpl", ..., "tpl"), time = "tpl")).  A
# variable not named there takes the common template (`continuous` rows or
# the `categorical` / `default` one); one named there is its own and does
# not follow the common one afterwards.

# plan_cells()' arguments that are not a variable
.cells_fixed_args <- c("default", "continuous", "categorical", "value", "stats", "na", "notes")

# the comparisons a condition's three fields say
.cells_ops <- c("==", "!=", "<", "<=", ">", ">=")

# the variables plan_cells() names (its own templates)
.cells_var_names <- function(pc) setdiff(names(pc %||% list()), .cells_fixed_args)

# a variable's statistics in the ARD (meta: ard_meta()); none known: none
.cells_var_stats <- function(meta, v) {
  mv <- meta$variables
  if (is.null(mv) || !nrow(mv)) return(character())
  i <- match(v, mv$variable)
  if (is.na(i)) return(character())
  .split_list(mv$stats[i])
}

# continuous or categorical, from the ARD's statistics (p: categorical);
# NA: the ARD has no such variable
.cells_var_kind <- function(meta, v) {
  mv <- meta$variables
  if (is.null(mv) || !v %in% mv$variable) return(NA_character_)
  s <- .cells_var_stats(meta, v)
  if (length(s)) return(if ("p" %in% s) "categorical" else "continuous")
  k <- mv$kind[match(v, mv$variable)]
  if (identical(k, "categorical")) "categorical" else "continuous"
}

# ---- a condition: `<column> <op> <value> ~ "<template>"` ----------------------

# a condition (a tfl_r) as its three fields and template; `ok` FALSE: the
# fields cannot say it (it stays as R, read only)
.cells_cond_parse <- function(x) {
  txt <- as.character(unclass(x))
  out <- list(col = NA_character_, op = NA_character_, value = NA_character_,
              tpl = NA_character_, raw = x, ok = FALSE)
  e <- tryCatch(str2lang(txt), error = function(e) NULL)
  if (!is.call(e) || !identical(e[[1L]], as.name("~")) || length(e) != 3L) return(out)
  rhs <- e[[3L]]
  if (is.character(rhs) && length(rhs) == 1L) out$tpl <- rhs
  lhs <- e[[2L]]
  if (is.na(out$tpl) || !is.call(lhs) || length(lhs) != 3L ||
      !as.character(lhs[[1L]]) %in% .cells_ops || !is.name(lhs[[2L]])) return(out)
  val <- lhs[[3L]]
  num <- NULL
  if (is.numeric(val) && length(val) == 1L) num <- val
  if (is.call(val) && identical(val[[1L]], as.name("-")) && length(val) == 2L &&
      is.numeric(val[[2L]])) num <- -val[[2L]]
  if (!is.null(num)) {
    out$value <- format(num, scientific = FALSE, trim = TRUE)
  } else if (is.character(val) && length(val) == 1L) {
    out$value <- val
  } else {
    return(out)
  }
  out$col <- as.character(lhs[[2L]])
  out$op <- as.character(lhs[[1L]])
  out$ok <- TRUE
  out
}

# a value as R: a number as it is, a text quoted
.cells_value_r <- function(v) {
  v <- trimws(as.character(v %||% ""))
  if (grepl("^-?[0-9]+([.][0-9]+)?([eE][-+]?[0-9]+)?$", v)) return(v)
  encodeString(v, quote = "\"")
}

# the condition's fields as the R a tfl_r holds ("estimate < 0.5 ~ \"<0.5\"")
.cells_cond_r <- function(col, op, value, tpl) {
  if (!op %in% .cells_ops) stop("Not an operator: ", op, call. = FALSE)
  if (!grepl("^[.A-Za-z][.A-Za-z0-9_]*$", col)) {
    col <- paste0("`", gsub("`", "", col, fixed = TRUE), "`")
  }
  tflspec::tfl_r(sprintf("%s %s %s ~ %s", col, op, .cells_value_r(value),
                         encodeString(tpl %||% "", quote = "\"")))
}

# ---- a variable's entry --------------------------------------------------------

# A variable's entry as the table edits it: `type` "single" (a template, and
# the conditions above it: `conds`, `fallback`), "rows" (a continuous
# variable's rows: `rows`, a "single" a row label; with conditions they are
# cell_rows(), `call`) or "r" (anything else: R, read only; `raw`)
.cells_entry_parse <- function(x) {
  r <- list(type = "r", raw = x)
  if (is.null(x) || inherits(x, "tfl_r")) return(r)
  if (inherits(x, "tfl_call")) {
    rows <- if (identical(x$fn, "cell_rows")) .cells_rows_parse(x$args)
    return(if (is.null(rows)) r else list(type = "rows", rows = rows, call = x))
  }
  s <- .cells_single_parse(x)
  if (!is.null(s)) return(s)
  rows <- .cells_rows_parse(x)
  if (is.null(rows)) r else list(type = "rows", rows = rows)
}

# a template, or conditions (tfl_r) then a template; NULL: not one
.cells_single_parse <- function(x) {
  one <- function(z) is.character(z) && length(z) == 1L && !inherits(z, "tfl_r")
  if (one(x)) return(list(type = "single", conds = list(), fallback = x))
  if (!is.list(x) || !length(x) || inherits(x, "tfl_call")) return(NULL)
  nm <- names(x)
  if (!is.null(nm) && any(nzchar(nm))) return(NULL)
  n <- length(x)
  last <- x[[n]]
  conds <- if (one(last)) x[-n] else x
  if (!all(vapply(conds, function(z) inherits(z, "tfl_r"), NA))) return(NULL)
  list(type = "single", conds = lapply(conds, .cells_cond_parse),
       fallback = if (one(last)) last else NA_character_)
}

# named rows, each a template or conditions; NULL: not such rows
.cells_rows_parse <- function(x) {
  if (!is.list(x) || !length(x) || inherits(x, "tfl_call")) return(NULL)
  nm <- names(x)
  if (is.null(nm) || !all(nzchar(nm))) return(NULL)
  rows <- lapply(x, .cells_single_parse)
  if (any(vapply(rows, is.null, NA))) return(NULL)
  rows
}

# a condition the fields have not said yet (a column and a value): not
# written until they are
.cells_cond_done <- function(c) {
  !is.null(c$raw) || (nzchar(c$col %||% "") && !is.na(c$col) &&
                        nzchar(trimws(c$value %||% "")) && !is.na(c$value))
}

# an entry with a condition not said yet
.cells_entry_pending <- function(e) {
  one <- function(u) any(!vapply(u$conds %||% list(), .cells_cond_done, NA))
  switch(e$type %||% "r", single = one(e), rows = any(vapply(e$rows, one, NA)), FALSE)
}

# ... and back into what plan_cells() takes (a condition not edited: as
# written; one not said yet left out)
.cells_entry_build <- function(e) {
  switch(
    e$type,
    single = {
      cs <- Filter(.cells_cond_done, e$conds)
      if (!length(cs)) return(e$fallback)
      cs <- lapply(cs, function(c) {
        if (!is.null(c$raw)) return(c$raw)
        .cells_cond_r(c$col, c$op, c$value, c$tpl)
      })
      if (is.na(e$fallback %||% NA_character_)) cs else c(cs, list(e$fallback))
    },
    rows = {
      rows <- lapply(e$rows, .cells_entry_build)
      guarded <- any(vapply(rows, is.list, NA))
      if (!is.null(e$call)) {
        e$call$args <- rows
        return(e$call)
      }
      if (guarded) tflspec::tfl_call("cell_rows", rows) else rows
    },
    e$raw)
}

# a part of an entry by its key ("0" the entry, "r:<row>" a row) and back
.cells_entry_part <- function(e, k) {
  if (identical(e$type, "rows") && startsWith(k %||% "", "r:")) e$rows[[substring(k, 3L)]] else
    if (identical(e$type, "single")) e
}
.cells_entry_part_set <- function(e, k, part) {
  if (identical(e$type, "rows") && startsWith(k %||% "", "r:")) {
    e$rows[[substring(k, 3L)]] <- part
    return(e)
  }
  part
}

# ---- decimals ---------------------------------------------------------------

# A template, its rows, its conditions (their templates after the ~) with
# the statistics' decimals `dg` (those changed): nothing taken away
.cells_redigit <- function(x, dg) {
  if (!length(dg) || is.null(x)) return(x)
  if (inherits(x, "tfl_r")) {
    txt <- as.character(unclass(x))
    at <- regexpr("~", txt, fixed = TRUE)
    if (at < 0L) return(x)
    head <- substr(txt, 1L, at)
    tail <- substring(txt, at + 1L)
    m <- gregexpr("\"([^\"\\\\]|\\\\.)*\"", tail)
    lit <- regmatches(tail, m)[[1L]]
    if (!length(lit)) return(x)
    regmatches(tail, m) <- list(vapply(lit, function(s) {
      inner <- substr(s, 2L, nchar(s) - 1L)
      paste0("\"", .with_digits(inner, dg), "\"")
    }, "", USE.NAMES = FALSE))
    new <- paste0(head, tail)
    if (identical(new, txt)) return(x)
    return(tflspec::tfl_r(new))
  }
  if (inherits(x, "tfl_call")) {
    if (!is.null(x$args)) x$args <- .cells_redigit(x$args, dg)
    return(x)
  }
  if (is.character(x) && length(x) == 1L) return(.with_digits(x, dg))
  if (is.list(x)) {
    y <- lapply(x, .cells_redigit, dg)
    attributes(y) <- attributes(x)
    return(y)
  }
  x
}

# the statistics whose decimals the form changed (`now` against `was`)
.cells_digits_changed <- function(now, was) {
  now <- now %||% integer()
  was <- was %||% integer()
  k <- names(now)[vapply(names(now), function(s)
    !identical(unname(as.integer(now[[s]])), unname(as.integer(was[s]))), NA)]
  now[k]
}

# ---- the common template, the table's rows -----------------------------------

# What a variable of `kind` takes when it is not its own: the categorical
# template, or the continuous rows (with their decimals)
.cells_common_entry <- function(pc, st, kind) {
  if (identical(kind, "categorical")) {
    tp <- pc$categorical %||% pc$default
    if (!is.null(tp)) return(tp)
    return(.cat_template(st$cat_format %||% "npct", st$pct_decimals %||% 1,
                         st$value %||% "stat", own = st$cat_own %||% NA_character_))
  }
  ct <- pc$continuous
  if (!is.null(ct)) return(ct)
  rows <- st$rows %||% character()
  tpl <- st$templates %||% list()
  bs <- builder_stats()
  out <- lapply(rows, function(lb) {
    tp <- tpl[[lb]] %||% bs$template[match(lb, bs$row)]
    .with_digits(tp, st$digits %||% integer(), identical(st$value, "stat_fmt"))
  })
  stats::setNames(out, rows)
}

# the common template as a line ("Mean (SD) = {mean:.1f} ({sd:.2f}); ...")
.cells_entry_text <- function(x) {
  if (is.null(x)) return("")
  if (inherits(x, "tfl_call")) return(paste(deparse(x), collapse = " "))
  if (inherits(x, "tfl_r")) return(as.character(unclass(x)))
  if (is.character(x)) return(paste(x, collapse = " "))
  nm <- names(x)
  parts <- vapply(seq_along(x), function(i) {
    v <- .cells_entry_text(x[[i]])
    if (!is.null(nm) && nzchar(nm[i])) paste(nm[i], "=", v) else v
  }, "")
  paste(parts, collapse = "; ")
}

# The table's rows: the ARD's analysis variables, then the variables the
# plan names that the ARD lacks (kept: their settings would go).  A data
# frame: variable, in_ard, own (named in plan_cells()), kind (the common
# template it takes: from the ARD's statistics; one the ARD lacks
# continuous).
.cells_vars_rows <- function(pc, meta) {
  ard <- if (!is.null(meta$variables)) meta$variables$variable else character()
  own <- .cells_var_names(pc)
  vars <- unique(c(ard, own))
  kind <- vapply(vars, function(v) .cells_var_kind(meta, v), "", USE.NAMES = FALSE)
  kind[is.na(kind)] <- "continuous"
  data.frame(variable = vars, in_ard = vars %in% ard, own = vars %in% own,
             kind = kind, stringsAsFactors = FALSE)
}

# the one-line summary: the variables of their own ("prob (3), time"), or none
.cells_vars_summary <- function(pc, lang = "en") {
  v <- .cells_own_vars(pc)
  sprintf(tr("Per variable: %s", lang),
          if (is.null(v)) tr("none", lang) else paste(v, collapse = ", "))
}

# A chip's text: the statistic with its decimals (the report's rule; a
# percent's from the categorical format), e.g. {mean:.1f}
.cells_chip_text <- function(stat, dg = integer(), pct = NA) {
  if (identical(stat, "p") && length(pct) == 1L && !is.na(pct)) {
    return(sprintf("{p:.%df%%}", as.integer(pct)))
  }
  d <- if (stat %in% names(dg)) dg[[stat]] else NA
  if (length(d) == 1L && !is.na(d)) sprintf("{%s:.%df}", stat, as.integer(d)) else
    sprintf("{%s}", stat)
}

# ---- writing ----------------------------------------------------------------

# plan_cells() of a report with variable `v`'s entry set (NULL: it takes the
# common template again): its whole arguments, as .builder_item_write()
# takes them.  The same as now: the planner as it is (nothing written).
.cells_var_put <- function(x, output_id, v, value) {
  its <- builder_items(x, output_id)
  pc <- .builder_args(its, "plan_cells") %||% list()
  if (identical(pc[[v]], value)) return(x)
  if (is.null(value)) pc[[v]] <- NULL else pc[v] <- list(value)
  .builder_item_write(x, output_id, "plan_cells", pc)
}

# ---- the company standard and the study standard -----------------------------

# plan_cells() as the company standards give it: the categorical (default)
# template of default_cells, and the continuous rows -- default_cells' own,
# else the builder's first rows of the statistics -- with default_digits'
# decimals
.cells_company <- function() {
  cs <- company_standards()
  dc <- cs$default_cells
  out <- list()
  if (!is.null(dc) && nrow(dc)) {
    g <- dc[is.na(dc$row) & (is.na(dc$variable) | dc$variable == "categorical") &
              !is.na(dc$template), , drop = FALSE]
    for (i in seq_len(nrow(g))) {
      k <- if (is.na(g$variable[i])) "default" else "categorical"
      if (is.null(out[[k]])) out[[k]] <- g$template[i]
    }
  }
  cr <- if (!is.null(dc) && nrow(dc)) {
    dc[!is.na(dc$variable) & dc$variable == "continuous" & !is.na(dc$row), , drop = FALSE]
  }
  if (!is.null(cr) && nrow(cr)) {
    rows <- stats::setNames(as.list(cr$template), cr$row)
  } else {
    bs <- builder_stats()
    r <- intersect(.builder_default_rows, bs$row)
    rows <- stats::setNames(as.list(bs$template[match(r, bs$row)]), r)
  }
  dg <- .std_digits()
  out$continuous <- lapply(rows, .with_digits, dg)
  out
}

# The study's copy of its series' style_table.yml, the study standard
# (the sheets hold reports only: no study rows, tflspec#1078): `series` (a
# report's own, .report_series(); the study's one),
# its copy's folder (`from`), the file's path in the study (`rel`) and its
# text now -- the spec's unsaved edit (.spec_set_study_cells()), else the
# copy's file; NULL text: the copy has none
.study_table_style <- function(p, series = .report_series(p)) {
  s <- .planner_series(p)
  from <- s$from[match(series, s$series)]
  if (is.na(from)) stop("The study has no copy of the series ", series, ".", call. = FALSE)
  rel <- tflspec::.series_template_file(file.path(tflspec::.study_path("series"), series), "style_table")
  f <- tflspec::.series_template_file(from, "style_table")
  text <- p$spec$text[[rel]]
  if (is.null(text) && file.exists(f)) text <- readLines(f, encoding = "UTF-8", warn = FALSE)
  list(series = series, from = from, rel = rel, text = text)
}

# The study standard's items: the cards of the study's copy of
# style_table.yml (`content:`), as tflspec reads them
# (.series_style_below()), read from a copy of the series with the text
# now (`st`: .study_table_style()); none for a study with no copy, a stop
# for one of several when none is named
.cells_study_items <- function(p, st = NULL, series = .report_series(p)) {
  if (is.null(st)) st <- tryCatch(.study_table_style(p, series), error = function(e) {
    if (inherits(e, "tflplanner_several_series")) stop(e)
  })
  if (is.null(st$text)) return(list())
  tmp <- tempfile("tflplanner-cells")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  root <- .series_copy_root(tmp)
  dir.create(root, recursive = TRUE)
  if (!isTRUE(all(file.copy(st$from, root, recursive = TRUE)))) return(list())
  writeLines(enc2utf8(st$text), tflspec::.series_template_file(file.path(root, st$series), "style_table"),
             useBytes = TRUE)
  study <- list(dir = tmp, study = p$spec$study$study %||% list())
  tryCatch(.tflspec_fn(".series_style_below")(study, paste0(st$series, "/style_table"), "table")$content %||%
             list(), error = function(e) list())
}

# the study standard's plan_cells()
.cells_study <- function(p, series = .report_series(p)) {
  cont <- .cells_study_items(p, series = series)
  if (inherits(cont, "tfl_r")) return(list())
  at <- which(.content_fns(cont) == "plan_cells")
  if (!length(at)) return(list())
  cont[[at[1L]]]$args %||% list()
}

# A reader of the study standard's plan_cells() a report takes, its series'
# (`series_of`, a function of its id), each series read once
.cells_by_report <- function(p, series_of) {
  seen <- list()
  function(id) {
    s <- series_of(id)
    if (is.null(seen[[s]])) seen[[s]] <<- list(.cells_study(p, s))
    seen[[s]][[1L]]
  }
}

# Where the study standard differs from the company standard, an item a
# row: key ("default", "categorical", "continuous:<row>"), label, company,
# study (NA: the study has none), differs (both have one, not the same)
.cells_company_diff <- function(p, company = .cells_company(), series = .report_series(p)) {
  sc <- .cells_study(p, series)
  out <- data.frame(key = character(), label = character(), company = character(),
                    study = character(), differs = logical(), stringsAsFactors = FALSE)
  add <- function(key, label, a, b) {
    b <- if (is.character(b) && length(b) == 1L) b else
      if (is.null(b)) NA_character_ else .cells_entry_text(b)
    if (identical(a, b)) return()
    out[nrow(out) + 1L, ] <<- list(key, label, a, b, !is.na(b))
  }
  for (k in intersect(c("default", "categorical"), names(company))) {
    add(k, k, company[[k]], sc[[k]])
  }
  sct <- sc$continuous
  if (inherits(sct, "tfl_call")) sct <- sct$args
  # (a study with no rows of its own: the company's rows as one item -- a
  # row alone would be every continuous variable's only row)
  if (is.null(sct)) {
    if (length(company$continuous)) {
      add("continuous", "continuous", .cells_entry_text(company$continuous), NULL)
    }
    return(out)
  }
  for (r in names(company$continuous)) {
    add(paste0("continuous:", r), paste0("continuous: ", r), company$continuous[[r]], sct[[r]])
  }
  out
}

# The study standard's plan_cells() with the chosen items (`keys`, of
# .cells_company_diff()) the company's; the others as they are
.cells_company_apply <- function(sc, keys, company = .cells_company()) {
  for (k in keys) {
    if (k %in% c("default", "categorical", "continuous")) {
      sc[[k]] <- company[[k]]
    } else if (startsWith(k, "continuous:")) {
      r <- substring(k, nchar("continuous:") + 1L)
      ct <- sc$continuous
      call <- if (inherits(ct, "tfl_call")) ct
      rows <- if (!is.null(call)) call$args %||% list() else ct %||% list()
      # (a row the study did not have goes after its own; `keys` in the
      # company's order)
      rows[[r]] <- company$continuous[[r]]
      if (!is.null(call)) {
        call$args <- rows
        sc$continuous <- call
      } else {
        sc$continuous <- rows
      }
    }
  }
  sc
}

# The study standard's plan_cells() set to `args`: the `plan_cells` card of
# the study's copy of its series' style_table.yml, written in the spec's text
# of that file (the save writes it; the sheets hold reports only, so no
# study row takes it, tflspec#1078).  Only that card's lines change: every
# other line stays as it is (its cards, comments, flow or block form), and
# so does a value of the card that `args` leaves as it is now (a `!series K`
# is written as `!series K`, not as the text it reads).  The card keeps its
# `id:` (a report's card of the same id replaces it); a new one is `cells`;
# no `args`: no card.  `args` back to what the card held before this writer
# first changed it: the card's old lines (the stash on the spec,
# `cells_card0`).  The text made is read back before it is taken: its
# plan_cells arguments are `args` and its other items read as before; if not
# (a form of the file this does not know), the whole `content:` block is
# written anew from the items, .cells_block_whole().
.spec_set_study_cells <- function(p, args) {
  p <- .spec_ensure(p)
  p <- .spec_sync(p, p$spec$meta)
  attr(p, "changed") <- NULL
  st <- .study_table_style(p)
  if (is.null(st$text)) {
    stop("The study's copy of the series ", st$series, " has no style_table (", st$rel,
         "): copy it into the study first (tfl_copy_templates()).", call. = FALSE)
  }
  now <- .cells_study(p)
  if (identical(args, now)) return(p)
  stash <- attr(p$spec, "cells_card0")[[st$rel]]
  edit <- tryCatch(.cells_edit(st$text, args, now, stash), error = function(e) NULL)
  if (!is.null(edit) && isTRUE(tryCatch(.cells_edit_ok(p, st, edit$text, args), error = function(e) FALSE))) {
    text <- edit$text
    attr(p$spec, "cells_card0")[[st$rel]] <- edit$stash
  } else {
    text <- .cells_block_whole(p, st, args)
    attr(p$spec, "cells_card0")[[st$rel]] <- NULL
  }
  if (identical(text, st$text)) return(p)
  p$spec$text[[st$rel]] <- text
  p$spec$text <- p$spec$text[sort(names(p$spec$text), method = "radix")]
  p
}

# The old way: the whole `content:` block written from the items as they read
# (a `!series K` becomes its text), `args` in the plan_cells item
.cells_block_whole <- function(p, st, args) {
  items <- .cells_study_items(p, st)
  at <- which(.content_fns(items) == "plan_cells")
  item <- if (length(args)) tflspec::tfl_item("plan_cells", args)
  if (!is.null(item)) item$id <- (if (length(at)) items[[at[1L]]][["id"]]) %||% "cells"
  content <- .content_put(items, "plan_cells", 1L, item)
  block <- character()
  if (length(content)) {
    y <- yaml::as.yaml(list(content = .tflspec_fn(".items_to_list")(content)),
                       indent.mapping.sequence = TRUE, handlers = .tflspec_fn(".yaml_out_handlers")())
    block <- strsplit(sub("\n$", "", y), "\n", fixed = TRUE)[[1L]]
  }
  .style_page_block_set(st$text, block, key = "content")
}

# The file's lines with the plan_cells card set to `args`, and the stash to
# keep: list(text, stash); NULL when the file is of a form this does not edit
# by lines (`content:` with its list on the same line, more than one YAML
# document)
.cells_edit <- function(lines, args, now, stash) {
  at <- grep("^content:([[:space:]]|$)", lines)
  if (!length(at) || nzchar(sub("[[:space:]]*#.*$", "", sub("^content:[[:space:]]*", "", lines[[at[1L]]])))) return(NULL)
  if (sum(grepl("^(---|[.][.][.])", lines)) > 1L) return(NULL)
  card <- .cells_card_lines(lines)
  indent <- .cells_block_indent(lines)
  if (!is.null(stash) && identical(args, stash$resolved)) {
    text <- if (is.null(card)) .cells_lines_add(lines, stash$lines, stash$at) else
      append(lines[-(card$from:card$to)], stash$lines, after = card$from - 1L)
    return(list(text = text, stash = NULL))
  }
  if (is.null(card)) {
    if (!length(args)) return(list(text = lines, stash = stash))
    return(list(text = .cells_lines_add(lines, .cells_card_new(args, indent)), stash = stash))
  }
  if (is.null(stash)) stash <- list(lines = lines[card$from:card$to], resolved = now, at = card$from)
  new <- if (length(args)) .cells_card_write(lines, card, args, now) else character()
  list(text = append(lines[-(card$from:card$to)], new, after = card$from - 1L), stash = stash)
}

# The text read back: its plan_cells arguments are `args` (none: no
# plan_cells item) and its other items are the ones of the old text
.cells_edit_ok <- function(p, st, text, args) {
  st2 <- st
  st2$text <- text
  was <- .cells_study_items(p, st)
  now <- .cells_study_items(p, st2)
  plan <- function(x) which(.content_fns(x) == "plan_cells")
  same_args <- if (length(args)) length(plan(now)) >= 1L && identical(now[[plan(now)[1L]]]$args, args) else !length(plan(now))
  same_args && identical(was[setdiff(seq_along(was), plan(was))], now[setdiff(seq_along(now), plan(now))])
}

# The indent of the cards of the `content:` block (the file's own; 2 when it
# has none)
.cells_block_indent <- function(lines) {
  at <- grep("^content:([[:space:]]|$)", lines)[[1L]]
  top <- which(grepl("^[^[:space:]-]", lines) & seq_along(lines) > at)
  end <- if (length(top)) top[[1L]] - 1L else length(lines)
  idx <- if (end > at) (at + 1L):end else integer()
  dash <- idx[grepl("^[[:space:]]*-[[:space:]]", lines[idx])]
  if (length(dash)) min(nchar(sub("^([[:space:]]*).*$", "\\1", lines[dash]))) else 2L
}

# The lines of the `plan_cells` card in the `content:` block of a style file's
# lines, as list(from, to, indent) (the card's `- ` and its indent); NULL
# when the file has no such card.  A card runs to the line before the next
# `- ` at its indent, without the blank and comment lines at its end; its own
# `plan_cells:` key is on its first line or at the indent of its keys.
.cells_card_lines <- function(lines) {
  at <- grep("^content:([[:space:]]|$)", lines)
  if (!length(at)) return(NULL)
  at <- at[[1L]]
  top <- which(grepl("^[^[:space:]-]", lines) & seq_along(lines) > at)
  end <- if (length(top)) top[[1L]] - 1L else length(lines)
  if (end <= at) return(NULL)
  idx <- (at + 1L):end
  dash <- idx[grepl("^[[:space:]]*-[[:space:]]", lines[idx])]
  if (!length(dash)) return(NULL)
  ind <- nchar(sub("^([[:space:]]*).*$", "\\1", lines[dash]))
  dash <- dash[ind == min(ind)]
  indent_of <- function(x) nchar(sub("^([[:space:]]*).*$", "\\1", x))
  hit <- NULL
  for (i in seq_along(dash)) {
    to <- (if (i < length(dash)) dash[[i + 1L]] else end + 1L) - 1L
    keys <- indent_of(lines[dash[[i]]]) + nchar(sub("^[[:space:]]*(-[[:space:]]+).*$", "\\1", lines[dash[[i]]]))
    own <- grepl("^[[:space:]]*-[[:space:]]+plan_cells:", lines[dash[[i]]]) ||
      any(indent_of(lines[dash[[i]]:to]) == keys & grepl("^[[:space:]]*plan_cells:", lines[dash[[i]]:to]))
    if (own) {
      hit <- list(from = dash[[i]], to = to, indent = min(ind))
      break
    }
  }
  if (is.null(hit)) return(NULL)
  while (hit$to > hit$from && grepl("^[[:space:]]*(#.*)?$", lines[[hit$to]])) hit$to <- hit$to - 1L
  hit
}

# The card's new lines: the card read with its tags kept (`!r`, `!series K`
# ...), its plan_cells arguments `args` where they differ from `now` (the
# arguments as they read, tags resolved) and as the card has them where they
# do not, written at the card's indent
.cells_card_write <- function(lines, card, args, now) {
  # (a sequence stays a list: as a vector its items would lose their tags)
  old <- yaml::yaml.load(paste(lines[card$from:card$to], collapse = "\n"),
                         handlers = c(.style_page_handlers(), list(seq = function(x) x)))[[1L]]
  raw <- old[["plan_cells"]] %||% list()
  keep <- names(args)[vapply(names(args), function(k) k %in% names(raw) && identical(args[[k]], now[[k]]), NA)]
  put <- c(intersect(names(raw), names(args)), setdiff(names(args), names(raw)))
  old[["plan_cells"]] <- stats::setNames(lapply(put, function(k) if (k %in% keep) raw[[k]] else args[[k]]), put)
  .cells_card_yaml(list(old), card$indent)
}

# A new `plan_cells` card (id `cells`) as lines at `indent`
.cells_card_new <- function(args, indent) {
  item <- tflspec::tfl_item("plan_cells", args)
  item$id <- "cells"
  .cells_card_yaml(.tflspec_fn(".items_to_list")(list(item)), indent)
}

# `new` lines in the `content:` block of the file's lines, at line `where` when
# that is inside the block, else at its end (a file with no `content:` gets
# the block)
.cells_lines_add <- function(lines, new, where = NULL) {
  at <- grep("^content:([[:space:]]|$)", lines)
  if (!length(at)) return(c(lines, "content:", new))
  at <- at[[1L]]
  top <- which(grepl("^[^[:space:]-]", lines) & seq_along(lines) > at)
  end <- if (length(top)) top[[1L]] - 1L else length(lines)
  while (end > at && grepl("^[[:space:]]*(#.*)?$", lines[[end]])) end <- end - 1L
  append(lines, new, after = if (!is.null(where) && where > at && where - 1L <= end) where - 1L else end)
}

# A card (a list of one list) as YAML lines at `indent` spaces, its sequences
# indented under their keys as the series' files have them
.cells_card_yaml <- function(card, indent) {
  y <- yaml::as.yaml(card, indent.mapping.sequence = TRUE, handlers = .tflspec_fn(".yaml_out_handlers")())
  paste0(strrep(" ", indent), strsplit(sub("\n$", "", y), "\n", fixed = TRUE)[[1L]])
}
