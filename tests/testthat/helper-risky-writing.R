# Counting risky ways of writing in R code, by the parsed code (not a text
# search).  This file stands alone: copy it as it is to another package's
# tests/testthat/ (it needs only base R and testthat).
#
# Each KIND is a function of a call: `function(expr, scope)` gives TRUE when
# that call is a risky place.  `expr` is the call as an R expression; `scope`
# is the function (an R expression) the call sits in, NULL at the top of a
# file.  A kind may take only `expr`.  `attr(kind, "calls")` names the
# functions it looks at (a kind without it is asked about every call; a
# short list keeps the scan fast).  The kinds are a named list: add one with
#     rw_kinds$tables <- structure(function(expr) ..., calls = "...")
#     rw_words$tables <- "what the rule says"
# and give rw_check() / rw_scan() those lists; the csv names the kind.
#
# Three kinds are here:
#  * swallowed: an error thrown away.  tryCatch() / withCallingHandlers()
#    whose `error =` (or `condition =`) handler gives NULL, NA, FALSE, "", an
#    empty vector or list (invisible() of one counts; so does an empty body);
#    try(..., silent = TRUE) whose value is not kept (the call stands as a
#    statement, not on the right of an assignment).
#  * suppressed: every suppressWarnings() / suppressMessages() call.
#  * pasted_code: R code or YAML made by pasting text.  parse(text = ),
#    str2lang(), str2expression(), yaml.load(), read_yaml(text = ), and
#    writeLines() / cat() / write() to a literal path ending .yml / .yaml /
#    .R, where the text is a paste() / paste0() / sprintf() / glue() /
#    gsub() / sub() / format() / gettextf() call, or a name assigned from
#    one in the same function.
#  What it cannot see: text made in one function and handed to another (the
#  sink sees a name it cannot trace), text built by Reduce(), vapply(),
#  do.call() or a helper, a path held in a variable, a handler that gives
#  its value through a named constant, a call written as a string.  A file
#  that does not parse is skipped, not counted.
#
# A kind may instead be asked once a file, of its parse data:
#     structure(function(pd) <row numbers of pd>, whole = TRUE)
# where pd is the file's getParseData(); each row it gives is a place (counted
# at its line, and `# safe:`d like the others).  The quick text filter is
# passed over when such a kind is there.
#
# A place that is right carries a comment on its own line, or the line above
# (or on the call's last line):
#     # safe: <the reason>
# and is not counted.  An empty reason counts.
#
# rw_scan(dir) gives a row a place: file, kind, line, rule, counted.
# rw_counts(scan) gives file, kind, n (the counted ones).
# rw_check(dir, kept_csv) compares with the kept numbers (file, kind, n):
# more than kept is a message with file, line and the rule's words; fewer is
# a message too (lower the number, it only goes down).
# rw_lower(dir, kept_csv) writes the csv anew, downwards only.

.rw_empty_values <- c("NULL", "NA", "NA_character_", "NA_integer_", "NA_real_", "NA_complex_",
                      "FALSE", "\"\"", "character(0)", "integer(0)", "numeric(0)", "logical(0)",
                      "double(0)", "character()", "integer()", "numeric()", "logical()",
                      "double()", "list()", "c()", "data.frame()", "invisible()")
.rw_paste_fns <- c("paste", "paste0", "sprintf", "glue", "gsub", "sub", "format", "gettextf")

.rw_fn_name <- function(e) {
  f <- e[[1L]]
  if (is.name(f)) return(as.character(f))
  if (is.call(f) && length(f) == 3L && as.character(f[[1L]]) %in% c("::", ":::")) return(as.character(f[[3L]]))
  ""
}
.rw_has_call <- function(e, fns) {
  if (!is.call(e)) return(FALSE)
  if (.rw_fn_name(e) %in% fns) return(TRUE)
  any(vapply(as.list(e), function(a) !missing(a) && .rw_has_call(a, fns), NA))
}
.rw_syms <- function(e) {
  if (is.name(e)) return(as.character(e))
  if (!is.call(e)) return(character())
  unlist(lapply(as.list(e)[-1L], function(a) if (missing(a)) character() else .rw_syms(a)))
}
# names assigned from a pasting call in `scope`
.rw_made <- function(scope) {
  out <- character()
  walk <- function(e) {
    if (!is.call(e)) return(invisible())
    if (as.character(e[[1L]])[1L] %in% c("<-", "=", "<<-") && length(e) == 3L && is.name(e[[2L]]) &&
        .rw_has_call(e[[3L]], .rw_paste_fns)) out <<- c(out, as.character(e[[2L]]))
    for (a in as.list(e)) if (!missing(a)) walk(a)
  }
  if (!is.null(scope)) walk(scope)
  unique(out)
}
.rw_pasted <- function(arg, scope) {
  if (missing(arg)) return(FALSE)
  .rw_has_call(arg, .rw_paste_fns) || any(.rw_syms(arg) %in% .rw_made(scope))
}
.rw_arg <- function(e, name, pos) {
  a <- as.list(e)[-1L]; nm <- names(a); if (is.null(nm)) nm <- rep("", length(a))
  if (name %in% nm) return(a[[match(name, nm)]])
  un <- a[nm == ""]
  if (length(un) >= pos) un[[pos]] else NULL
}
.rw_body_value <- function(h) {
  if (!is.call(h) || !identical(h[[1L]], as.name("function"))) return(NA_character_)
  b <- h[[3L]]
  while (is.call(b) && identical(b[[1L]], as.name("{"))) {
    if (length(b) == 1L) return("NULL")            # an empty body is NULL
    if (length(b) > 2L) return(NA_character_)
    b <- b[[2L]]
  }
  if (is.call(b) && identical(b[[1L]], as.name("invisible"))) b <- if (length(b) == 1L) quote(invisible()) else b[[2L]]
  paste(deparse(b, width.cutoff = 500L), collapse = "")
}

rw_kinds <- list(
  swallowed = structure(function(expr) {
    fn <- .rw_fn_name(expr)
    if (fn %in% c("tryCatch", "withCallingHandlers")) {
      a <- as.list(expr)[-1L]
      for (i in seq_along(a)) if (names(a)[i] %in% c("error", "condition") && !is.na(names(a)[i]) &&
                                  isTRUE(.rw_body_value(a[[i]]) %in% .rw_empty_values)) return(TRUE)
      return(FALSE)
    }
    if (identical(fn, "try")) {
      s <- .rw_arg(expr, "silent", 2L)
      return(isTRUE(s) && !isTRUE(attr(expr, "rw_kept")))
    }
    FALSE
  }, calls = c("tryCatch", "withCallingHandlers", "try")),
  suppressed = structure(function(expr) TRUE, calls = c("suppressWarnings", "suppressMessages")),
  pasted_code = structure(function(expr, scope) {
    fn <- .rw_fn_name(expr)
    if (fn %in% c("parse", "read_yaml")) return(.rw_pasted(.rw_arg(expr, "text", 99L), scope))
    if (fn %in% c("str2lang", "str2expression")) return(.rw_pasted(.rw_arg(expr, "s", 1L), scope))
    if (identical(fn, "yaml.load")) return(.rw_pasted(.rw_arg(expr, "string", 1L), scope))
    if (fn %in% c("writeLines", "cat", "write")) {
      to <- .rw_arg(expr, if (fn == "writeLines") "con" else "file", if (fn == "cat") 99L else 2L)
      if (!is.character(to) || length(to) != 1L || !grepl("[.](yml|yaml|R)$", to)) return(FALSE)
      first <- .rw_arg(expr, if (fn == "writeLines") "text" else "x", 1L)
      return(.rw_pasted(first, scope))
    }
    FALSE
  }, calls = c("parse", "read_yaml", "str2lang", "str2expression", "yaml.load", "writeLines", "cat", "write"))
)
rw_words <- c(
  swallowed = "an error is thrown away (a handler that gives NULL, NA, FALSE, \"\" or an empty value, or try(silent = TRUE) whose value is not kept)",
  suppressed = "a warning or message is hidden (suppressWarnings / suppressMessages)",
  pasted_code = "R code or YAML is made by pasting text (parse / str2lang / yaml.load / a written .yml or .R file)")

# ---- one file ------------------------------------------------------------------------
.rw_scan_file <- function(path, label, kinds) {
  txt <- readLines(path, warn = FALSE, encoding = "UTF-8")
  want <- unique(unlist(lapply(kinds, function(k) attr(k, "calls"))))
  whole <- vapply(kinds, function(k) isTRUE(attr(k, "whole")), NA)
  any_kind <- any(vapply(kinds[!whole], function(k) is.null(attr(k, "calls")), NA))
  # (the quick text filter is passed over when a kind is asked of the whole file)
  if (!any(whole) && !any_kind && !any(vapply(want, function(w) any(grepl(w, txt, fixed = TRUE)), NA))) return(NULL)
  ex <- tryCatch(parse(text = txt, keep.source = TRUE), error = function(e) NULL)    # safe: an unparsable file is skipped, as documented
  if (is.null(ex)) return(NULL)
  pd <- utils::getParseData(ex, includeText = NA)
  if (is.null(pd) || !nrow(pd)) return(NULL)
  cm <- pd[pd$token == "COMMENT", c("line1", "text")]
  safe <- function(lines) {
    for (t in cm$text[cm$line1 %in% c(lines, lines[1L] - 1L)]) {
      m <- regmatches(t, regexec("#\\s*safe:\\s*(.*)$", t))[[1L]]
      if (length(m) == 2L && nzchar(trimws(m[2L]))) return(TRUE)
    }
    FALSE
  }
  # the call nodes: an expr whose children are expr, '(' ... ')' ; its name is the SYMBOL_FUNCTION_CALL
  fnrows <- which(pd$token == "SYMBOL_FUNCTION_CALL" & (any_kind | pd$text %in% want))
  byid <- stats::setNames(seq_len(nrow(pd)), pd$id)
  ktok <- split(pd$token, factor(pd$parent, levels = unique(pd$parent)))     # the tokens under a node, by its id
  tok_of <- function(id) { v <- ktok[[as.character(id)]]; if (is.null(v)) character() else v }
  srcof <- function(r) {
    l <- txt[pd$line1[r]:pd$line2[r]]
    l[length(l)] <- substr(l[length(l)], 1L, pd$col2[r]); l[1L] <- substr(l[1L], pd$col1[r], nchar(l[1L]))
    if (length(l) == 1L) l <- substr(txt[pd$line1[r]], pd$col1[r], pd$col2[r])
    paste(l, collapse = "\n")
  }
  scope_cache <- new.env()
  out <- list()
  # the kinds asked once a file: function(pd) -> the rows of pd that are places
  for (k in names(kinds)[whole]) {
    rr <- kinds[[k]](pd)
    for (r in rr) out[[length(out) + 1L]] <- data.frame(file = label, kind = k, line = pd$line1[r],
                                                        counted = !safe(pd$line1[r]), stringsAsFactors = FALSE)
  }
  for (f in fnrows) {
    e1 <- byid[[as.character(pd$parent[f])]]                 # the expr of the name
    call <- if (identical(pd$token[e1 - 0L], "expr") && pd$parent[e1] != 0L) {
      pr <- byid[[as.character(pd$parent[e1])]]
      kk <- tok_of(pd$id[pr])
      if ("NS_GET" %in% kk || "NS_GET_INT" %in% kk) byid[[as.character(pd$parent[pr])]] else pr
    } else NA_integer_
    if (is.na(call)) next
    code <- tryCatch(str2lang(srcof(call)), error = function(e) NULL)   # safe: a node that does not read alone is skipped
    if (is.null(code) || !is.call(code)) next
    # the value kept: the call's parent expr is an assignment
    par <- pd$parent[call]
    kept <- par != 0L && any(tok_of(par) %in% c("LEFT_ASSIGN", "EQ_ASSIGN", "RIGHT_ASSIGN")) &&
      !any(tok_of(par) == "'{'")
    if (kept) attr(code, "rw_kept") <- TRUE
    # the scope (the nearest enclosing function expression) is worked out only when a kind asks for it
    delayedAssign("sc", {
      res <- NULL; j <- call
      while (pd$parent[j] != 0L) {
        j <- byid[[as.character(pd$parent[j])]]
        if (identical(tok_of(pd$id[j])[1L], "FUNCTION")) {
          key <- as.character(j)
          if (is.null(scope_cache[[key]])) scope_cache[[key]] <- tryCatch(str2lang(srcof(j)), error = function(e) NULL)   # safe: a scope that does not read alone is none
          res <- scope_cache[[key]]; break
        }
      }
      res
    })
    nm <- .rw_fn_name(code)
    for (k in names(kinds)[!whole]) {
      cl <- attr(kinds[[k]], "calls")
      if (!is.null(cl) && !nm %in% cl) next
      hit <- if (length(formals(kinds[[k]])) >= 2L) kinds[[k]](code, sc) else kinds[[k]](code)
      if (isTRUE(hit)) out[[length(out) + 1L]] <- data.frame(
        file = label, kind = k, line = pd$line1[f], counted = !safe(c(pd$line1[f], pd$line2[call])),
        stringsAsFactors = FALSE)
    }
  }
  if (length(out)) do.call(rbind, out) else NULL
}

rw_scan <- function(dir, kinds = rw_kinds, words = rw_words) {
  files <- sort(list.files(dir, "[.][Rr]$", full.names = TRUE))
  x <- Filter(Negate(is.null), lapply(files, function(f) .rw_scan_file(f, basename(f), kinds)))
  x <- if (length(x)) do.call(rbind, x) else data.frame(file = character(), kind = character(), line = integer(), counted = logical())
  x$rule <- unname(words[x$kind])
  x
}
rw_counts <- function(scan) {
  s <- scan[scan$counted, , drop = FALSE]
  if (!nrow(s)) return(data.frame(file = character(), kind = character(), n = integer()))
  a <- stats::aggregate(line ~ file + kind, s, length)
  names(a)[3L] <- "n"
  a[order(a$file, a$kind), ]
}
# the messages: $more (a place beyond the kept number) and $fewer (a number to lower)
rw_check <- function(dir, kept_csv, kinds = rw_kinds, words = rw_words) {
  kept <- utils::read.csv(kept_csv, stringsAsFactors = FALSE)
  scan <- rw_scan(dir, kinds, words); now <- rw_counts(scan)
  key <- function(d) paste(d$file, d$kind, sep = " :: ")
  got <- stats::setNames(now$n, key(now)); want <- stats::setNames(kept$n, key(kept))
  keys <- union(names(got), names(want))
  g <- ifelse(is.na(got[keys]), 0L, got[keys]); w <- ifelse(is.na(want[keys]), 0L, want[keys])
  names(g) <- names(w) <- keys
  more <- keys[g > w]; fewer <- keys[g < w]
  say_more <- vapply(more, function(k) {
    s <- scan[scan$counted & paste(scan$file, scan$kind, sep = " :: ") == k, , drop = FALSE]
    paste0(k, ": kept ", w[[k]], ", now ", g[[k]], "; at line ", paste(s$line, collapse = ", "), " -- ", s$rule[1L],
           ". Write it so it does not need this, or mark the place `# safe: <reason>`.")
  }, "")
  say_fewer <- if (!length(fewer)) character() else paste0(fewer, ": kept ", w[fewer], ", now ", g[fewer], "; lower the number in the csv to ", g[fewer], " (it only goes down)")
  list(more = unname(say_more), fewer = unname(say_fewer), unknown_kind = setdiff(kept$kind, names(kinds)), scan = scan)
}

# Writes the csv anew, downwards only: each kept number becomes the smaller of
# itself and the count now; a place that is now more than kept is not added (it
# is red until it is mended or marked `# safe:`); a row that falls to 0 goes.
# Nobody edits a number by hand: run rw_lower("R", "tests/testthat/risky-writing.csv").
rw_lower <- function(dir, kept_csv, kinds = rw_kinds, words = rw_words) {
  kept <- utils::read.csv(kept_csv, stringsAsFactors = FALSE)
  now <- rw_counts(rw_scan(dir, kinds, words))
  m <- match(paste(kept$file, kept$kind), paste(now$file, now$kind))
  kept$n <- pmin(kept$n, ifelse(is.na(m), 0L, now$n[m]))
  kept <- kept[kept$n > 0L, c("file", "kind", "n"), drop = FALSE]
  kept <- kept[order(kept$file, kept$kind), , drop = FALSE]
  utils::write.csv(kept, kept_csv, row.names = FALSE, quote = FALSE)
  invisible(kept)
}
