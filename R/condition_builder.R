# A condition built from rows -- a variable, an operator, its values --
# instead of written as R: for the analysis data's and the analysis sets'
# `where`.  Rows are ANDed; groups of rows ("or") are ORed.  It writes the
# R the definition keeps (SAFFL == "Y" & PARAMCD %in% c("ALT", "AST")) and
# reads it back; what it cannot read stays as R, in a field of its own.
# The values offered are the data's, with their counts, searched as the
# function search searches (case, full / half width, kana).  The variables
# are offered in groups, as ADaM names them: the population flags first
# (SAFFL, ITTFL ...), then the analysis flags, the treatment, the
# parameter, the timing, and the others.  A flag's blank is a value too:
# "(blank)", written as NA and "" (a blank is either, as the data was read).
#
# The rows: a data frame, one row a condition: `group` (1, 2, ... the
# "or" groups), `var`, `op` (one of .cond_ops), `values` (a list column of
# character vectors), `type` ("chr", "num", "date"), `read` (a list column:
# the form a row was read from, NULL for a row made here; .cond_read()).

.cond_ops <- c("==", "!=", "<", "<=", ">", ">=", "is.na", "!is.na")
.cond_op_labels <- c("==" = "= (any of)", "!=" = "\u2260 (none of)", "<" = "<", "<=" = "\u2264",
                     ">" = ">", ">=" = "\u2265", "is.na" = "is blank",
                     "!is.na" = "is not blank")

.cond_empty <- function() {
  d <- data.frame(group = integer(), var = character(), op = character(),
                  type = character(), stringsAsFactors = FALSE)
  d$values <- list()
  d$read <- list()
  d$id <- integer()
  d
}

# `form`: how the R said it ("==", "%in%", "!=", "!%in%"); `blank`: the blanks
# it named (`NA`, `""`: one of them keeps other records than both)
.cond_row <- function(group, var, op, values = character(), type = "chr", form = NULL, blank = character()) {
  d <- data.frame(group = as.integer(group), var = var, op = op, type = type,
                  stringsAsFactors = FALSE)
  d$values <- list(as.character(values))
  d$read <- list(if (!is.null(form)) list(var = var, op = op, values = as.character(values),
                                           form = form, blank = blank))
  d$id <- NA_integer_
  d
}

# a variable as R writes it (`a b` when it is not a plain name)
.cond_name <- function(x) if (identical(make.names(x), x)) x else paste0("`", x, "`")

# a flag's blank, as a value of the rows (written NA, "")
.cond_blank <- "(blank)"

# The variables of the data as ADaM names them, in groups (a named list of
# named vectors: label = name), the population flags first; each group
# only when the data has one of its columns.  A flag that is not a
# population's is an analysis flag in data of several rows a subject, one
# of the others in a subject-level data (ADSL).  The flags a form lists
# first, in that order (tflspec::.population_flags()'s `order`)
.cond_pop_flags <- function() {
  pf <- tflspec::.population_flags()
  pf$flag[!is.na(pf$order)][order(pf$order[!is.na(pf$order)])]
}

# Which of `vars` are population flags (ADaM: SAFFL, ITTFL, FASFL, PPROTFL,
# RANDFL, ENRLFL, COMPLFL first in that order, then PPSFL, MITTFL, PKFL ...
# as they come): the names, in that order.  For a form that offers the
# analysis sets of a data (1-1).
.cond_population_flags <- function(vars) {
  vars <- unique(as.character(vars))
  first <- .cond_pop_flags()
  pop <- vars %in% tflspec::.population_flags()$flag |
    grepl("^(PP|PPS|MITT|EFF|EVAL|PK|PKAS|PKPD|SCRN|COMP[0-9]+|RAND[0-9]*)FL$", vars)
  v <- vars[pop]
  v[order(match(v, first), seq_along(v))]
}

# Each variable's kind, as ADaM names it: "population", "analysis" (an
# analysis flag), "treatment", "parameter", "timing" or "other" -- a named
# character vector.  `subject_level`: one row a subject (ADSL), where a
# flag that is not a population's is one of the others; given `data`, it
# is read from it (USUBJID once a row).
.cond_var_kind <- function(vars, data = NULL, subject_level = NULL) {
  vars <- as.character(vars)
  if (is.null(subject_level)) {
    key <- .adata_subject_key()
    subject_level <- !is.null(data) && key %in% names(data) &&
      !anyDuplicated(data[[key]])
  }
  pop <- vars %in% .cond_population_flags(vars)
  flag <- grepl("FL$", vars) & !pop
  anl <- grepl("^ANL[0-9]{2}FL$", vars) | (flag & !subject_level)
  trt <- grepl("^(TRT[0-9]{2}[PA]N?|TRT[PA]N?|TRTSEQ[PA]N?|ARM|ARMCD|ACTARM|ACTARMCD)$", vars)
  par <- grepl("^(PARAMCD|PARAM|PARAMN|PARCAT[0-9]+N?)$", vars)
  tim <- grepl("^(AVISITN?|ATPTN?|APHASEN?|APERIOD|APERIODC|VISIT|VISITNUM)$", vars)
  stats::setNames(ifelse(pop, "population", ifelse(anl, "analysis", ifelse(trt, "treatment",
                  ifelse(par, "parameter", ifelse(tim, "timing", "other"))))), vars)
}

.cond_var_groups <- function(vars, labels = NULL, subject_level = FALSE) {
  lab <- vapply(vars, function(v) {
    x <- if (!is.null(labels) && v %in% names(labels)) labels[[v]] else NA
    if (is.na(x) || !nzchar(x)) v else paste0(v, " \u2014 ", x)
  }, "")
  kind <- unname(.cond_var_kind(vars, subject_level = subject_level))
  ord <- order(match(vars, .cond_pop_flags()), seq_along(vars))
  groups <- c(population = "Population flags", analysis = "Analysis flags",
              treatment = "Treatment", parameter = "Parameter", timing = "Timing",
              other = "Other")
  out <- list()
  for (k in names(groups)) {
    i <- ord[kind[ord] == k]
    if (length(i)) out[[groups[[k]]]] <- stats::setNames(vars[i], lab[i])
  }
  out
}

.cond_value <- function(v, type) {
  switch(type,
         num = v,
         date = sprintf("as.Date(%s)", .r_string(v)),
         .r_string(v))
}

# Is a row as it was read?  (Its values as its field gives them back: in
# any order, and a list typed with commas split at each)
.cond_untouched <- function(row) {
  was <- row$read[[1L]]
  if (is.null(was) || !identical(row$var, was$var) || !identical(row$op, was$op)) return(FALSE)
  if (row$op %in% c("is.na", "!is.na")) return(TRUE)
  now <- unique(row$values[[1L]])
  setequal(now, was$values) ||
    setequal(now, trimws(strsplit(paste(was$values, collapse = ","), ",", fixed = TRUE)[[1L]]))
}

# The R of a row, NA for one with no value yet.  A row as it was read is its
# own text, whatever its neighbours are.  With another value it keeps its
# form: what it does with a missing value and with "" stays as it was.  A row
# made here, or with another operator or variable, has the standard form: not
# equal is !(x %in% ...), so a blank counts as "not Y" (x != "Y" drops it),
# and a blank among the values is NA and "" (the form tflspec writes a blank in)
.cond_write_row <- function(row) {
  if (.cond_untouched(row)) return(row$read[[1L]]$text)
  nm <- .cond_name(row$var)
  op <- row$op
  if (op == "is.na") return(sprintf("is.na(%s)", nm))
  if (op == "!is.na") return(sprintf("!is.na(%s)", nm))
  vals <- unique(row$values[[1L]])
  vals <- vals[!is.na(vals) & nzchar(vals)]
  if (!length(vals)) return(NA_character_)
  was <- row$read[[1L]]
  if (!is.null(was) && !(identical(row$var, was$var) && identical(op, was$op))) was <- NULL
  has_blank <- .cond_blank %in% vals
  q <- vapply(setdiff(vals, .cond_blank), .cond_value, "", type = row$type, USE.NAMES = FALSE)
  # (the blanks the condition named; it named none: both)
  blank <- if (!has_blank) character() else if (length(was$blank)) intersect(c("NA", '""'), was$blank) else c("NA", '""')
  is_in <- function(x) sprintf("%s %%in%% %s", nm, if (length(x) == 1L) x else sprintf("c(%s)", paste(x, collapse = ", ")))
  if (op == "==") {
    one <- length(q) == 1L && !has_blank && !identical(was$form, "%in%")
    return(if (one) sprintf("%s == %s", nm, q) else is_in(c(q, blank)))
  }
  if (op == "!=") {
    if (identical(was$form, "!=") && !has_blank) {
      # (`!=` drops a missing value: so does a list of several with NA in it)
      return(if (length(q) == 1L) sprintf("%s != %s", nm, q) else sprintf("!(%s)", is_in(c(q, "NA"))))
    }
    if (identical(was$form, "!=")) blank <- c("NA", '""')
    return(sprintf("!(%s)", is_in(c(q, blank))))
  }
  if (!length(q)) return(NA_character_)
  sprintf("%s %s %s", nm, op, q[[1L]])
}

# The R of the rows: NA for none.  Rows that are all as they were read, none
# taken out and none added: the condition's own text
.cond_write <- function(rows) {
  if (is.null(rows) || !nrow(rows)) return(NA_character_)
  each <- lapply(seq_len(nrow(rows)), function(i) rows[i, , drop = FALSE])
  parts <- vapply(each, .cond_write_row, "")
  # (a row with no value yet says nothing)
  ok <- !is.na(parts)
  if (!any(ok)) return(NA_character_)
  own <- vapply(each[ok], .cond_untouched, NA)
  read <- rows$read[ok]
  if (all(own) && identical(vapply(read, `[[`, 0L, "at"), seq_len(read[[1L]]$of)) &&
        all(vapply(read, function(r) identical(r$whole, read[[1L]]$whole), NA))) {
    return(read[[1L]]$whole)
  }
  g <- rows$group[ok]
  or <- own & vapply(read, function(r) identical(r$form, "or"), NA)
  parts <- parts[ok]
  # (a part that is an "or" of its own is bracketed beside others of its group)
  group <- function(k) {
    p <- parts[g == k]
    if (length(p) == 1L) return(p)
    paste(ifelse(or[g == k], paste0("(", p, ")"), p), collapse = " & ")
  }
  ks <- unique(g)
  if (length(ks) == 1L) return(group(ks))
  paste(vapply(ks, function(k) if (sum(g == k) > 1L) paste0("(", group(k), ")") else group(k), ""),
        collapse = " | ")
}

# The rows of an R condition, or NULL when it is not one they can hold
# (any other call, a negation of several, "and" over "or" ...)
.cond_parse <- function(expr) {
  if (is.null(expr) || length(expr) != 1L || is.na(expr) || !nzchar(trimws(expr))) {
    return(.cond_empty())
  }
  # (what does not read as R is no rows: the field shows it as R)
  e <- tryCatch(parse(text = expr, keep.source = FALSE), error = function(e) NULL)
  if (length(e) != 1L) return(NULL)
  e <- e[[1L]]
  text_of <- .cond_text_of(expr)
  unparen <- function(x) {
    while (is.call(x) && identical(x[[1L]], as.name("("))) x <- x[[2L]]
    x
  }
  flatten <- function(x, op) {
    x <- unparen(x)
    if (is.call(x) && (identical(x[[1L]], as.name(op)) ||
                         identical(x[[1L]], as.name(paste0(op, op))))) {
      c(flatten(x[[2L]], op), flatten(x[[3L]], op))
    } else list(x)
  }
  # a constant: its text and type; NULL if not one
  const <- function(x) {
    x <- unparen(x)
    # a blank: NA, or "" (a flag's third value)
    if (identical(x, NA) || identical(x, NA_character_) || identical(x, "")) {
      return(list(v = .cond_blank, type = NA_character_, blank = if (is.character(x) && !is.na(x)) '""' else "NA"))
    }
    if (is.character(x) && length(x) == 1L) return(list(v = x, type = "chr"))
    if (is.numeric(x) && length(x) == 1L) return(list(v = format(x, digits = 15), type = "num"))
    if (is.call(x) && identical(x[[1L]], as.name("-")) && length(x) == 2L &&
        is.numeric(x[[2L]])) return(list(v = format(-x[[2L]], digits = 15), type = "num"))
    if (is.call(x) && identical(x[[1L]], as.name("as.Date")) && length(x) == 2L &&
        is.character(x[[2L]])) return(list(v = x[[2L]], type = "date"))
    NULL
  }
  consts <- function(x) {
    x <- unparen(x)
    if (is.call(x) && identical(x[[1L]], as.name("c"))) {
      vs <- lapply(as.list(x)[-1L], const)
    } else vs <- list(const(x))
    if (!length(vs) || any(vapply(vs, is.null, NA))) return(NULL)
    types <- unique(stats::na.omit(vapply(vs, `[[`, "", "type")))
    if (length(types) > 1L) return(NULL)
    if (!length(types)) types <- "chr"
    if (types != "chr" && any(is.na(vapply(vs, `[[`, "", "type")))) return(NULL)
    list(v = unique(vapply(vs, `[[`, "", "v")), type = types, blank = unique(unlist(lapply(vs, `[[`, "blank"))))
  }
  var_of <- function(x) {
    x <- unparen(x)
    if (is.name(x)) as.character(x) else NULL
  }
  # one condition as a row, with its own text
  atom <- function(x, group) {
    x <- unparen(x)
    r <- if (is.call(x)) read_atom(x, group)
    if (!is.null(r)) r$read[[1L]]$text <- text_of(x)
    r
  }
  blanks_of <- function(r) unique(unlist(lapply(r$read, function(a) if (a$op == "is.na") "NA" else a$blank)))
  read_atom <- function(x, group) {
    f <- as.character(x[[1L]])[1L]
    # a blank among the values of "is": is.na(v) | v == "" with the others
    # (v == "Y" | is.na(v) | v == ""), one row of "is" with the blank
    if (f %in% c("|", "||")) {
      rs <- lapply(flatten(x, "|"), atom, group = group)
      if (any(vapply(rs, is.null, NA))) return(NULL)
      r <- do.call(rbind, rs)
      is_eq <- r$op == "=="
      if (length(unique(r$var)) != 1L || !all(r$op %in% c("==", "is.na")) ||
            !any(r$op == "is.na") || !any(vapply(r$values[is_eq], function(v) .cond_blank %in% v, NA))) {
        return(NULL)
      }
      ty <- unique(r$type[is_eq & !is.na(r$type)])
      if (length(ty) > 1L) return(NULL)
      vals <- unique(c(unlist(r$values[is_eq]), .cond_blank))
      return(.cond_row(group, r$var[1L], "==", vals, if (length(ty)) ty else "chr", "or", blanks_of(r)))
    }
    if (f == "!" && length(x) == 2L) {
      y <- unparen(x[[2L]])
      if (is.call(y) && identical(y[[1L]], as.name("%in%"))) {
        r <- atom(y, group)
        if (is.null(r)) return(NULL)
        return(.cond_row(group, r$var, "!=", r$values[[1L]], r$type, "!%in%", r$read[[1L]]$blank))
      }
      if (is.call(y) && identical(y[[1L]], as.name("is.na")) && length(y) == 2L) {
        v <- var_of(y[[2L]])
        return(if (is.null(v)) NULL else .cond_row(group, v, "!is.na", form = "is.na"))
      }
      return(NULL)
    }
    if (f == "is.na" && length(x) == 2L) {
      v <- var_of(x[[2L]])
      return(if (is.null(v)) NULL else .cond_row(group, v, "is.na", form = "is.na"))
    }
    if (f == "%in%" && length(x) == 3L) {
      v <- var_of(x[[2L]])
      k <- consts(x[[3L]])
      if (is.null(v) || is.null(k)) return(NULL)
      return(.cond_row(group, v, "==", k$v, k$type, "%in%", k$blank))
    }
    if (f %in% c("==", "!=", "<", "<=", ">", ">=") && length(x) == 3L) {
      v <- var_of(x[[2L]])
      k <- const(x[[3L]])
      if (is.null(v) || is.null(k)) return(NULL)
      if (is.na(k$type)) {
        if (!f %in% c("==", "!=")) return(NULL)
        k$type <- "chr"
      }
      return(.cond_row(group, v, f, k$v, k$type, f, k$blank))
    }
    NULL
  }
  # (the rows know their place in the condition: whole again, it is its own text)
  as_read <- function(r) {
    for (i in seq_len(nrow(r))) r$read[[i]][c("whole", "at", "of")] <- list(expr, i, nrow(r))
    r
  }
  # (one variable's "is one of" with a blank: one row, not groups of "or")
  if (is.call(unparen(e)) && as.character(unparen(e)[[1L]])[1L] %in% c("|", "||")) {
    r <- atom(e, 1L)
    if (!is.null(r)) return(as_read(r))
  }
  groups <- flatten(e, "|")
  rows <- list()
  for (g in seq_along(groups)) {
    for (a in flatten(groups[[g]], "&")) {
      r <- atom(a, g)
      if (is.null(r)) return(NULL)
      rows[[length(rows) + 1L]] <- r
    }
  }
  out <- do.call(rbind, rows)
  # (a blank written beside "is one of" in a group of its own -- the or of
  # `(is.na(v) | v == "")` split into groups -- is that row's blank)
  n <- table(out$group)
  single <- out$group %in% as.integer(names(n)[n == 1L])
  drop <- logical(nrow(out))
  for (i in which(single & out$op == "==" & vapply(out$values, function(v) .cond_blank %in% v, NA))) {
    j <- which(single & out$op == "is.na" & out$var == out$var[i] & !drop)
    if (length(j)) {
      drop[j[1L]] <- TRUE
      both <- out[c(i, j[1L]), , drop = FALSE]
      out$read[[i]][c("text", "form", "blank")] <-
        list(paste(both$read[[1L]]$text, both$read[[2L]]$text, sep = " | "), "or", blanks_of(both))
    }
  }
  out <- out[!drop, , drop = FALSE]
  out$group <- match(out$group, unique(out$group))
  rownames(out) <- NULL
  as_read(out)
}

# A function that gives a part of the condition `expr` as it is written there
# (quotes and spaces of its own); one on several lines: as R writes it
.cond_text_of <- function(expr) {
  texts <- NULL
  function(x) {
    std <- paste(deparse(x, width.cutoff = 500L), collapse = " ")
    if (grepl(std, expr, fixed = TRUE)) return(std)
    if (is.null(texts)) {
      pd <- utils::getParseData(parse(text = expr, keep.source = TRUE))
      texts <<- utils::getParseText(pd, pd$id[pd$token == "expr"])
      texts <<- texts[!grepl("\n", texts, fixed = TRUE)]
    }
    for (one in texts) if (identical(parse(text = one, keep.source = FALSE)[[1L]], x)) return(one)
    std
  }
}

# The rows as a condition written as a map (`{AESER: Y, AESEV: [A, B]}`), or
# NULL when they do not fit one: every row "is / is one of / is blank" (an
# operator, "is not", a range or a date is R), all of ONE group (no "or"),
# one row to a variable.  The map as the YAML reader gives it (tflspec's
# .where_to_map() reads R into the same): a text or a number as the row's type
# says, a vector for several, a blank NULL (`~`) after the values, a blank
# alone NULL
.cond_map <- function(rows) {
  if (is.null(rows) || !nrow(rows)) return(NULL)
  if (length(unique(rows$group)) != 1L || anyDuplicated(rows$var) ||
        !all(rows$op %in% c("==", "is.na")) || !all(rows$type %in% c("chr", "num"))) {
    return(NULL)
  }
  out <- list()
  for (i in seq_len(nrow(rows))) {
    if (rows$op[i] == "is.na") {
      out[rows$var[i]] <- list(NULL)
      next
    }
    v <- unique(rows$values[[i]])
    v <- v[!is.na(v) & nzchar(v)]
    blank <- .cond_blank %in% v
    v <- setdiff(v, .cond_blank)
    if (!length(v) && !blank) return(NULL)
    v <- if (identical(rows$type[i], "num")) {
      n <- as.numeric(v)
      if (all(n == round(n) & abs(n) < 2^31)) as.integer(n) else n
    } else as.character(v)
    out[rows$var[i]] <- list(if (blank && !length(v)) NULL else if (blank) c(as.list(v), list(NULL)) else v)
  }
  out
}

# A column's values to choose from: the most frequent first, at most `max`;
# NULL for a number or a date (typed in)
.cond_choices <- function(x, max = 200L) {
  if (is.numeric(x) || inherits(x, c("Date", "POSIXt"))) return(NULL)
  x <- as.character(x)
  blank <- sum(is.na(x) | !nzchar(x))
  x <- x[!is.na(x) & nzchar(x)]
  if (!length(x)) return(character())
  tab <- sort(table(x), decreasing = TRUE)
  tab <- utils::head(tab, max)
  out <- stats::setNames(names(tab), sprintf("%s (%d)", names(tab), as.integer(tab)))
  # a flag (Y / N): its blank is a value to choose too
  if (blank && all(names(tab) %in% c("Y", "N"))) {
    out <- c(out, stats::setNames(.cond_blank, sprintf("%s (%d)", .cond_blank, blank)))
  }
  out
}

.cond_type <- function(x) {
  if (is.numeric(x)) "num" else if (inherits(x, c("Date", "POSIXt"))) "date" else "chr"
}

# the value search of a row: normalized as the function search's (a copy
# in JavaScript), the words ANDed
.cond_js <- "
window.tflCondNorm = window.tflCondNorm || function(s) {
  s = String(s == null ? '' : s).normalize('NFKC').toLowerCase();
  var out = '';
  for (var i = 0; i < s.length; i++) {
    var c = s.charCodeAt(i);
    if (c >= 0x3041 && c <= 0x3096) c += 0x60;
    var small = [0x30A1, 0x30A3, 0x30A5, 0x30A7, 0x30A9, 0x30C3, 0x30E3, 0x30E5, 0x30E7, 0x30EE, 0x30F5, 0x30F6];
    var big = [0x30A2, 0x30A4, 0x30A6, 0x30A8, 0x30AA, 0x30C4, 0x30E4, 0x30E6, 0x30E8, 0x30EF, 0x30AB, 0x30B1];
    var k = small.indexOf(c);
    if (k >= 0) c = big[k];
    if (c === 0x30FC || c === 0x30FB || c === 0x3D) continue;
    var ch = String.fromCharCode(c);
    out += /[!-/:-@[-`{-~]/.test(ch) || c === 0x3001 || c === 0x3002 ? ' ' : ch;
  }
  return out.replace(/ +/g, ' ').trim();
};
window.tflCondRender = {
  option: function(item, escape) {
    return '<div class=\"option tfl-cond-one\" title=\"' + escape(item.label) + '\">' + escape(item.label) + '</div>';
  },
  item: function(item, escape) {
    return '<div class=\"item tfl-cond-one\" title=\"' + escape(item.label) + '\">' + escape(item.label) + '</div>';
  }
};
window.tflCondScore = function(search) {
  var words = tflCondNorm(search).split(' ').filter(function(w) { return w.length; });
  return function(item) {
    var t = tflCondNorm(item.label);
    var tq = t.replace(/ /g, '');
    for (var i = 0; i < words.length; i++) {
      if (t.indexOf(words[i]) < 0 && tq.indexOf(words[i]) < 0) return 0;
    }
    return 1;
  };
};
"

#' @noRd
condition_builder_ui <- function(id, lang = "en") {
  ns <- shiny::NS(id)
  shiny::div(
    class = "tfl-cond",
    shiny::tags$script(shiny::HTML(.cond_js)),
    # a variable's choice on one line (the name and its label), cut with
    # ... when the box is narrow; the whole of it on hover (title)
    shiny::tags$style(shiny::HTML(paste0(
      ".tfl-cond .selectize-input .item.tfl-cond-one, ",
      ".tfl-cond .selectize-dropdown .option.tfl-cond-one { white-space: nowrap; ",
      "overflow: hidden; text-overflow: ellipsis; max-width: 100%; }",
      ".tfl-cond .selectize-dropdown .option.tfl-cond-one { display: block; }",
      # the chosen one beside selectize's input, not above it
      ".tfl-cond .selectize-input .item.tfl-cond-one { display: inline-block; ",
      "vertical-align: top; max-width: calc(100% - 12px); }"))),
    shiny::uiOutput(ns("body")))
}

# Is an output not on the page, or not in view (a reactive read)
.out_hidden <- function(session, id) isTRUE(session$clientData[[paste0("output_", id, "_hidden")]])
# ... is it in view for certain: one the page has not said yet is not
.out_seen <- function(session, id) isFALSE(session$clientData[[paste0("output_", id, "_hidden")]])

# `data` a reactive of the data the values come from (NULL: no data, the
# variables and values typed in); `value` a reactive of the condition now
# (R, NA for none; the variables' labels are the data's own); `key` a
# reactive whose change reads `value` again (the row chosen); `keep()`, asked
# at each such change: TRUE where the form on the page is only drawn again,
# not opened.  Returns a reactive:
# list(expr = the R (NA for none), ok = it reads as R, n_rows = the rows),
# changed only when the condition changes; its attribute `loads` is a reactive
# that changes each time a condition is read into the fields (not when they
# are only drawn again).
condition_builder_server <- function(id, data, value, lang = "en",
                                     key = NULL, keep = function() FALSE) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    t <- function(x) tr(x, lang)
    st <- shiny::reactiveValues(rows = .cond_empty(), raw = NULL, ver = 0L)
    out <- shiny::reactiveVal(list(expr = NA_character_, ok = TRUE, n_rows = 0L))
    # the condition last read or sent: the definition's value coming back
    # is not read again
    seen <- new.env()
    seen$v <- list("unset")
    set_out <- function(v) {
      seen$v <- v$expr
      if (!identical(shiny::isolate(out()), v)) out(v)
    }
    loads <- shiny::reactiveVal(0L)
    redraw <- function() st$ver <- shiny::isolate(st$ver) + 1L
    # each row's fields are named by an id never used again (a field of a
    # row taken out keeps its value in the browser for a while)
    ids <- new.env()
    ids$n <- 0L
    with_ids <- function(r) {
      r$id <- ids$n + seq_len(nrow(r))
      ids$n <- ids$n + nrow(r)
      r
    }
    # read the condition again: from the definition, for another row
    load <- function(expr) {
      seen$v <- expr
      loads(shiny::isolate(loads()) + 1L)
      r <- .cond_parse(expr)
      if (is.null(r)) {
        st$raw <- expr
        st$rows <- with_ids(.cond_empty())
      } else {
        st$raw <- NULL
        st$rows <- with_ids(r)
      }
      out(list(expr = if (is.null(r)) expr else .cond_write(r),
               ok = TRUE, n_rows = if (is.null(r)) 0L else nrow(r)))
      redraw()
    }
    same <- function(a, b) identical(a, b) ||
      (length(a) == 1L && length(b) == 1L && is.atomic(a) && is.atomic(b) &&
         is.na(a) && is.na(b))
    shiny::observeEvent(value(), {
      v <- value()
      # its own change coming back: nothing to read
      if (same(v, seen$v)) return()
      load(v)
    }, ignoreNULL = FALSE)
    # (the form drawn again after its own change was written: the rows are
    # those on the screen, their fields with the same ids, so what is typed
    # in one meanwhile stays.  Opened: fields of new ids, always)
    # (the first time: the form as value() above has read it, and keep() told of it)
    if (!is.null(key)) shiny::observeEvent(key(), {
      if (is.null(seen$key)) {
        seen$key <- TRUE
        keep()
        return()
      }
      v <- value()
      if (!keep()) return(load(v))
      # (written as R: the text as it is on the page)
      if (!is.null(st$raw) && !is.null(input$raw) && same(v, seen$v) && same(trimws(input$raw), v)) {
        st$raw <- input$raw
        return(redraw())
      }
      r <- if (is.null(st$raw)) rows_now()
      own <- !is.null(r) && nrow(r) > 0L && same(v, seen$v) && all(vapply(seq_len(nrow(r)), function(i)
        !is.na(.cond_write(r[i, , drop = FALSE])), NA)) && same(.cond_write(r), v)
      if (!own) return(load(v))
      st$rows <- r
      redraw()
    })

    # The fields taken off the page (the form closed, another way to make the
    # column): the next drawing has fields of new ids, with the rows as they
    # are now.  Shown again, the page first puts back what it last drew here
    # and says those values: they are no edit, and with the ids in use they
    # would be taken for one (>= 65 became == and nothing)
    shiny::observeEvent(.out_hidden(session, ns("body")), {
      if (!.out_hidden(session, ns("body"))) return()
      if (is.null(st$raw)) st$rows <- with_ids(rows_now()) else st$raw <- input$raw %||% st$raw
      redraw()
    }, ignoreInit = TRUE, priority = 100)

    # the data, changed only when it is another: read again and the same (each
    # edit of the study asks for it again), it draws nothing -- the fields
    # would come back with the values they were drawn with
    d <- shiny::reactiveVal(NULL)
    shiny::observe({
      dd <- tryCatch(data(), error = function(e) NULL)
      shiny::isolate({
        if (identical(dd, d())) return()
        d(dd)
        rm(list = ls(cache), envir = cache)
        # (another: the choices are others, the rows as typed)
        if (is.null(st$raw)) st$rows <- rows_now()
        redraw()
      })
    }, priority = 100)
    # (the columns' labels are the data's own)
    labs <- function() if (!is.null(d())) vapply(d(), function(x) attr(x, "label") %||% NA_character_, "")
    var_choices <- function() {
      dd <- d()
      if (is.null(dd)) return(NULL)
      # one row a subject: ADSL (its flags other than the populations' are
      # not analysis flags)
      key <- .adata_subject_key()
      subj <- key %in% names(dd) && !anyDuplicated(dd[[key]])
      g <- .cond_var_groups(names(dd), labs(), subject_level = subj)
      stats::setNames(g, t(names(g)))
    }
    # the values of a column, kept per data and column
    cache <- new.env()
    choices_of <- function(v) {
      dd <- d()
      if (is.null(dd) || !v %in% names(dd)) return(NULL)
      if (is.null(cache[[v]])) cache[[v]] <- list(ch = .cond_choices(dd[[v]]),
                                                  type = .cond_type(dd[[v]]))
      cache[[v]]
    }
    js <- function(name, value) sprintf("Shiny.setInputValue(%s, %s, {priority: 'event'});",
                                       .r_string(ns(name)), value)

    # (drawn when st$ver says so, and at nothing else it reads)
    output$body <- shiny::renderUI({
      st$ver
      shiny::isolate(draw_body())
    })
    draw_body <- function() {
      raw <- st$raw
      rows <- st$rows
      if (!is.null(raw)) {
        return(shiny::tagList(
          shiny::p(class = "small text-muted mb-1",
                   t("The condition written as R (the rows cannot hold it): edit it here.")),
          shiny::textAreaInput(ns("raw"), NULL, raw, width = "100%", rows = 2),
          shiny::div(class = "d-flex gap-2",
                     shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary",
                                        onclick = js("to_rows", "Math.random()"),
                                        t("As rows")))))
      }
      vc <- var_choices()
      groups <- if (nrow(rows)) unique(rows$group) else 1L
      row_ui <- function(i) {
        id <- rows$id[i]
        v <- rows$var[i]
        op <- rows$op[i]
        ch <- if (nzchar(v)) choices_of(v)
        type <- ch$type %||% rows$type[i]
        vals <- rows$values[[i]]
        var_in <- if (is.null(vc)) {
          shiny::textInput(ns(paste0("var_", id)), NULL, v, width = "100%",
                           placeholder = t("Variable"))
        } else {
          shiny::selectizeInput(ns(paste0("var_", id)), NULL, width = "100%",
                                choices = c(stats::setNames("", t("Variable")), vc,
                                            if (nzchar(v) && !v %in% unlist(vc)) stats::setNames(v, v)),
                                selected = v,
                                options = list(score = I("tflCondScore"),
                                               render = I("tflCondRender")))
        }
        ops <- stats::setNames(.cond_ops, t(unname(.cond_op_labels[.cond_ops])))
        if (identical(type, "chr")) ops <- ops[!.cond_ops %in% c("<", "<=", ">", ">=")]
        op_in <- shiny::selectInput(ns(paste0("op_", id)), NULL, ops, selected = op,
                                    width = "100%", selectize = FALSE)
        val_in <- if (op %in% c("is.na", "!is.na")) NULL else
          if (identical(type, "chr") && !is.null(ch$ch)) {
            shiny::selectizeInput(
              ns(paste0("val_", id)), NULL, width = "100%", multiple = op %in% c("==", "!="),
              choices = c(ch$ch, stats::setNames(setdiff(vals, ch$ch), setdiff(vals, ch$ch))),
              selected = vals,
              options = list(placeholder = t("Values (search)"), create = TRUE,
                             score = I("tflCondScore")))
          } else {
            shiny::textInput(ns(paste0("val_", id)), NULL, paste(vals, collapse = ", "),
                             width = "100%",
                             placeholder = switch(type, date = "2024-01-31", num = "65",
                                                  t("Values, comma between")))
          }
        shiny::div(
          class = "d-flex gap-1 align-items-start",
          shiny::div(style = "flex: 3 1 0", var_in),
          shiny::div(style = "flex: 0 0 11rem", op_in),
          shiny::div(style = "flex: 4 1 0", val_in),
          shiny::tags$button(type = "button", class = "btn btn-sm btn-link text-muted px-1",
                             title = t("Remove"), onclick = js("del", id), "\u00d7"))
      }
      body <- lapply(seq_along(groups), function(k) {
        idx <- which(rows$group == groups[k])
        shiny::tagList(
          if (k > 1L) shiny::div(class = "small fw-semibold text-muted my-1", t("or")),
          shiny::div(class = "border rounded p-1 mb-1",
                     lapply(idx, row_ui),
                     shiny::tags$button(type = "button", class = "btn btn-sm btn-link py-0",
                                        onclick = js("add", groups[k]), t("+ and"))))
      })
      shiny::tagList(
        if (!nrow(rows)) shiny::p(class = "small text-muted mb-1", t("No condition: every row.")),
        body,
        shiny::div(
          class = "d-flex flex-wrap gap-2 small",
          shiny::tags$button(type = "button", class = "btn btn-sm btn-link py-0",
                             onclick = js("add_or", "Math.random()"), t("+ or (another group)")),
          shiny::tags$button(type = "button", class = "btn btn-sm btn-link py-0 text-muted",
                             onclick = js("to_raw", "Math.random()"), t("Write the condition as R (inside filter())"))))
    }

    # the rows as the fields have them now
    rows_now <- function() {
      r <- shiny::isolate(st$rows)
      if (!nrow(r)) return(r)
      for (i in seq_len(nrow(r))) {
        id <- r$id[i]
        v <- shiny::isolate(input[[paste0("var_", id)]])
        if (!is.null(v)) r$var[i] <- v
        op <- shiny::isolate(input[[paste0("op_", id)]])
        if (!is.null(op)) r$op[i] <- op
        ch <- if (nzchar(r$var[i])) choices_of(r$var[i])
        if (!is.null(ch$type)) r$type[i] <- ch$type
        val <- shiny::isolate(input[[paste0("val_", id)]])
        if (!is.null(val)) {
          r$values[[i]] <- if (identical(r$type[i], "chr") && !is.null(ch$ch)) as.character(val) else
            trimws(strsplit(paste(val, collapse = ","), ",", fixed = TRUE)[[1L]])
        }
      }
      r
    }
    # a field changed: the condition again; a variable changed, or an
    # operator that takes a value or takes none: the row's fields again too
    # (any other operator leaves them: a value typed right after it stays)
    shiny::observe({
      rows <- st$rows
      n <- nrow(rows)
      if (!is.null(st$raw)) return()
      vals <- lapply(rows$id, function(id) list(
        input[[paste0("var_", id)]], input[[paste0("op_", id)]], input[[paste0("val_", id)]]))
      r <- rows_now()
      shape <- function(x) paste(x$var, x$op, x$type)
      if (!identical(shape(r), shape(rows))) {
        # the values of another column are not this one's; a flag (*FL)
        # starts as = Y, to change from there
        changed <- r$var != rows$var
        r$values[changed] <- list(character())
        fl <- changed & grepl("FL$", r$var)
        r$op[fl] <- "=="
        r$values[fl] <- list("Y")
        st$rows <- r
        fields <- function(x) paste(x$var, x$type, x$op %in% c("is.na", "!is.na"),
                                    x$type == "chr" & x$op %in% c("==", "!="))
        if (!identical(fields(r), fields(rows))) redraw()
      }
      expr <- .cond_write(r)
      set_out(list(expr = expr, ok = TRUE, n_rows = nrow(r)))
    })
    shiny::observeEvent(input$raw, {
      txt <- input$raw
      ok <- !nzchar(trimws(txt)) || !is.null(tryCatch(parse(text = txt), error = function(e) NULL))
      set_out(list(expr = if (nzchar(trimws(txt))) txt else NA_character_, ok = ok,
                    n_rows = 0L))
    })
    add_row <- function(group) {
      r <- rows_now()
      st$rows <- rbind(r, with_ids(.cond_row(group, "", "==")))
      redraw()
    }
    shiny::observeEvent(input$add, add_row(as.integer(input$add)))
    shiny::observeEvent(input$add_or, {
      r <- rows_now()
      add_row(if (nrow(r)) max(r$group) + 1L else 1L)
    })
    shiny::observeEvent(input$del, {
      r <- rows_now()
      r <- r[r$id != as.integer(input$del), , drop = FALSE]
      rownames(r) <- NULL
      st$rows <- r
      redraw()
    })
    shiny::observeEvent(input$to_raw, {
      e <- .cond_write(rows_now())
      st$raw <- if (is.na(e)) "" else e
      redraw()
    })
    shiny::observeEvent(input$to_rows, {
      r <- .cond_parse(input$raw %||% "")
      if (is.null(r)) {
        shiny::showNotification(t("The rows cannot hold this condition: it stays as R."),
                                type = "warning")
        return()
      }
      st$raw <- NULL
      st$rows <- with_ids(r)
      redraw()
    })
    attr(out, "loads") <- loads
    out
  })
}
