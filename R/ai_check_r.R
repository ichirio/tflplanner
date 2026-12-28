# ============================================================================
#  The R functions an AI-written draft may use (spec 6-4-5 ... 6-4-5-13,
#  6-2-6-1, 6-4-1-4, 6-4-1-4-1, 6-4-3-1..2, 6-5-1-2..4, 6-6-1-2-1, 6-1-6-3)
# ----------------------------------------------------------------------------
#  A draft's R runs with the user's rights when its report is built.  The
#  drafts the AI writes (ai/spec/outputs/, and a person's edits there) are
#  checked with tfl_ai_check_r() against one table, inst/ai/r_allowlist.csv
#  (package, name, match, rule, use, note), before anything evaluates them:
#  the collection's check (tfl_ai_check(), so tfl_ai_run() and the API loop
#  build nothing from such a draft and send the errors back as a repair),
#  step 3's check and the adoption (tfl_ai_adopt(): `refused`).  The prompt
#  and ai/AGENTS.md list the table's allowed functions.  A person's own
#  SPEC, the adopted reports and the templates are not checked.
#
#  The R is found by tflspec's tfl_spec_r_exprs() (tflspec 5-11-18): every
#  `!r`, the fields of R of the data and analysis rows and a figure's data
#  steps (`!r` or not), the code a figure's cards make of their text, the
#  fields that name a function.  It is read statically -- parsed, never
#  run; no data, no package loaded.  A function the table does not allow is
#  an `error` row; a deny row wins over an allow row.  The check fails
#  closed: a place or R it cannot go through is an error row.
# ============================================================================

# The table, read once in a session
.ai_r_allow_store <- new.env(parent = emptyenv())

.ai_r_allow_table <- function() {
  hit <- .ai_r_allow_store$table
  if (!is.null(hit)) return(hit)
  f <- system.file("ai", "r_allowlist.csv", package = "tflplanner")
  d <- utils::read.csv(f, colClasses = "character", na.strings = "", stringsAsFactors = FALSE,
                       encoding = "UTF-8")
  d[] <- lapply(d, function(v) ifelse(is.na(v), "", v))
  .ai_r_allow_store$table <- d
  d
}

# The rows of the table that stand for every function of their package: name
# `*`, match `name`, rule `deny`.  An allow row is never the whole package
# (a row `*` that allows is the operator `*`, by its name): a change of a
# row cannot allow all of a package.
.ai_r_allow_whole <- function(t) t$name == "*" & t$match == "name" & t$rule == "deny"

# The rows of the table that hold for one function (`package` NA: called by
# its name alone, every package's rows but the whole-package ones)
.ai_r_allow_hit <- function(t, name, package) {
  whole <- .ai_r_allow_whole(t)
  rows <- if (is.na(package)) !whole else t$package == package
  # (a prefix row takes a function whose whole name is a plain name that the
  # package has -- not any text that begins so: `ard_x <- file.create(..)`)
  pre <- t$match == "prefix" & startsWith(name, t$name)
  if (any(rows & pre)) pre[rows & pre] <- vapply(t$package[rows & pre], .ai_r_pkg_has, NA, name = name)
  rows & (whole | (t$match == "name" & t$name == name) | pre)
}

# Is `name` a plain function name that package `pkg` has (exports)?  A package
# that is not installed cannot say: its plain names pass, nothing runs of it
.ai_r_pkg_has <- function(pkg, name) {
  if (!grepl("^[A-Za-z.][A-Za-z0-9._]*$", name)) return(FALSE)
  ex <- .ai_r_exports(pkg)
  is.null(ex) || name %in% ex
}
.ai_r_exports_memo <- new.env(parent = emptyenv())
.ai_r_exports <- function(pkg) {
  if (!exists(pkg, envir = .ai_r_exports_memo, inherits = FALSE)) {
    # (read from the package's installed index: nothing of it is loaded)
    path <- tryCatch(find.package(pkg, quiet = TRUE), error = function(e) character())
    got <- NULL
    if (length(path) == 1L) {
      # (a package with no index, base among them, has no list: no warning)
      f <- file.path(path, "Meta", "nsInfo.rds")
      info <- if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL)
      if (is.list(info) && !length(info$exportPatterns)) got <- as.character(info$exports)
    }
    assign(pkg, got, envir = .ai_r_exports_memo)
  }
  get(pkg, envir = .ai_r_exports_memo, inherits = FALSE)
}

# The table's verdict on one function: "deny", "allow", "method" (a method's name
# only, never a call in R) or "none" (no row)
# (6-4-5-5: a deny row wins)
.ai_r_allow_rule <- function(name, package = NA_character_) {
  t <- .ai_r_allow_table()
  hit <- .ai_r_allow_hit(t, name, package)
  if (any(t$rule[hit] == "deny")) "deny" else if (any(t$rule[hit] == "allow")) "allow" else if (any(t$rule[hit] == "method")) "method" else "none"
}

# the deny row's note for a function (why it may not be used)
.ai_r_allow_why <- function(name, package = NA_character_) {
  t <- .ai_r_allow_table()
  hit <- .ai_r_allow_hit(t, name, package) & t$rule == "deny"
  t$note[hit][1L]
}

#' Check the R functions an AI-written report SPEC draft uses
#'
#' An AI-written report SPEC draft may hold R (`!r` values, and the R
#' fields of its data and analysis rows), which runs with the user's rights
#' when the report is built.  This check reads that R without running it
#' (no data, no package loaded) and reports each function it calls that the
#' table `inst/ai/r_allowlist.csv` does not allow.  The AI kit runs it on
#' the drafts the AI writes ([tfl_ai_check()], [tfl_ai_run()],
#' [tfl_ai_adopt()]); tflspec's `tfl_check_spec()` does not, and a SPEC a
#' person writes has no such limit.
#'
#' The R is what tflspec's `tfl_spec_r_exprs()` finds: every `!r` value,
#' the R fields of the data and analysis rows written without `!r`
#' (`where`, `derive`, `then`, `code`, `args`, `post`), a figure's data
#' steps, the code a figure card makes of an argument's text, each string
#' of a list of strings, and the fields that name a function.  What is an
#' error:
#' * a call of a function the table does not allow, or denies (a deny row
#'   wins over an allow row);
#' * `pkg::fn` and `pkg:::fn` the table has no row for, as the pair;
#' * a call of something that is not a function's name (`(f)(x)`);
#' * a denied function's name used as a value (`lapply(x, system)`);
#' * a name of a function or an environment of base, stats, utils or
#'   methods used as a value (`across(x, cat)`, `.BaseNamespaceEnv$rev`)
#'   when the table does not allow it and it is not a column (a name in
#'   upper case, an argument of `aes()`) or a name the R defines itself (a
#'   formal, a name assigned before, the `data` the program gives);
#'   `pkg::name` used as a value, as the pair;
#' * a value given to the name of an allowed function (`filter <- ...`,
#'   `"paste" <- ...`, a formal `function(x, paste = ...)`);
#' * R that does not read, and a place or file that could not be read (it
#'   fails closed);
#' * a field that names a function (a card, a value `{fn:, args:,
#'   package:}`, an analysis' `method`) the study's series, the function
#'   dictionary or the ARD methods do not register (its package matched)
#'   and the table does not allow; a registered one only when the table
#'   denies it.
#'
#' A function named in a text (`fun: median`, `method = "coxph", package =
#' "survival"`) is held against the same list, and so is a call in the braces
#' of a text.  A function of the study's own series with a description there may
#' be used as a listed one, its arguments judged as any other's; one without is
#' refused.
#'
#' @param drafts The drafts: report files (`.yml`), a folder of them, a
#'   report (`tflspec::tfl_output()`) or a list of reports.
#' @param study The study (its folder, or `tflspec::tfl_read_study_spec()`'s
#'   value), for the functions its copy of the series registers and its ARD
#'   methods; `NULL`: the series' search folders and the core series'
#'   methods.
#' @return A data frame, one row a problem: `output_id`, `part` (the
#'   report's key), `item` (the place of the R, `data$adae_sub$where`),
#'   `level` (`error`), `message` (the function and the place) and `kind`:
#'   `call` (a function the table has no row for), `pkg` (a `pkg::name` the
#'   table has no row for), `denied` (a function the table denies), `value`
#'   (a function of base, stats, utils or methods as a value), `nonname` (a
#'   call of something that is not a name), `assign` (a value given to an
#'   allowed function's name), `parse` (R that does not read), `unknown` (a
#'   field naming a function nothing registers or allows), `walk` (R that
#'   could not be checked) or `file` (a file that does not read).  No rows
#'   when the drafts use only allowed functions.
#' @seealso [tfl_ai_check()], which runs it on an answer's draft files.
#' @examples
#' d <- tempfile("drafts")
#' dir.create(d)
#' writeLines(c(
#'   "id: T-1",
#'   "kind: table",
#'   "template: {name: tflspec_v1/t_summary}",
#'   "label: Fictional summary",
#'   "data:",
#'   "  - id: adae_sub",
#'   "    from: ADAE",
#'   "    where: !r TRTEMFL == \"Y\" & nchar(Sys.getenv(\"HOME\")) > 0"),
#'   file.path(d, "T-1.yml"))
#' tfl_ai_check_r(d)[, c("item", "message")]
#' @export
tfl_ai_check_r <- function(drafts, study = NULL) {
  # (the drafts as written, and as their templates make them when the study is
  # known: what a template takes from its arguments lands in its own R)
  ex <- if (!is.null(study) && "resolved" %in% names(formals(tflspec::tfl_spec_r_exprs))) {
    tflspec::tfl_spec_r_exprs(drafts, study = study, resolved = TRUE)
  } else tflspec::tfl_spec_r_exprs(drafts, study = study)
  # (the functions of the study's own series: described or not)
  own <- attr(ex, "own_functions")
  rows <- list(.ai_r_allow_rows_of())
  for (i in seq_len(nrow(ex))) {
    rows[[length(rows) + 1L]] <- .ai_check_r_row(ex[i, , drop = FALSE], own)
  }
  out <- unique(do.call(rbind, rows))
  rownames(out) <- NULL
  out
}

# The problems of one row of tfl_spec_r_exprs() (6-4-5-3, 6-4-5-12)
.ai_check_r_row <- function(e, own = NULL) {
  add <- function(kind, message) .ai_r_allow_rows_of(e$output_id, e$part, e$item, kind, message)
  where <- e$item
  # (a report that cannot be resolved cannot be built either, and says so in its
  # own checks: nothing runs, so nothing is added here)
  if (identical(e$kind, "unreadable") && grepl("^the report could not be resolved", e$error)) {
    return(add(character(), character()))
  }
  if (identical(e$kind, "unreadable")) {
    # (a file that does not read; else a place it could not go through)
    if (identical(e$part, "file") && grepl("^the YAML cannot be read", e$error)) return(add("file", e$error))
    return(add("walk", sprintf("the R of `%s` could not be checked: %s", where, e$error)))
  }
  if (identical(e$kind, "name") && grepl(":::", e$text, fixed = TRUE)) {
    return(add("denied", sprintf("`%s` (a package's internal function) may not be used in an AI-written draft (%s)", e$text, where)))
  }
  if (identical(e$kind, "name")) {
    m <- .ai_r_allow_named_problem(e$text, e$package, isTRUE(e$registered), own)
    return(if (is.null(m)) add(character(), character()) else
      add(attr(m, "kind"), sprintf("%s (%s)", m, where)))
  }
  # (the name of a data row or an object: a function's would stand for it in the R after it)
  if (identical(e$kind, "object")) {
    mine <- e$text %in% names(own)
    if (!mine && identical(.ai_r_allow_rule(e$text), "none")) return(add(character(), character()))
    return(add("assign", sprintf("`%s` is the name of a function of %s: give this data row or object another name (%s)",
                                 e$text, if (mine) "the study's own" else "the list", where)))
  }
  # (a field that names columns, a data set or an analysis set holds names only)
  # (a template argument of text: judged where the template puts it into its R, by the resolved rows)
  if (identical(e$kind, "plain")) return(add(character(), character()))
  if (e$kind %in% c("column", "param") && is.null(e$expr[[1L]])) {
    return(add(e$kind, sprintf("%s (%s)", e$error, where)))
  }
  if (identical(e$kind, "text") && is.null(e$expr[[1L]])) {
    return(add("parse", sprintf("`%s`: %s (%s)", tflspec::.ai_one_line(e$text), e$error, where)))
  }
  if (is.null(e$expr[[1L]])) {
    return(add("parse", sprintf("%s (%s)", .ai_r_bad_message(e$text, e$error, identical(e$kind, "r")), where)))
  }
  # (a described function of the study's series named where a function is
  # taken by its name: `fun: own_mean`)
  if (identical(e$kind, "text") && isTRUE(e$registered) && !identical(.ai_r_allow_rule(sub("^.*:::?", "", e$text)), "deny")) {
    return(add(character(), character()))
  }
  p <- .ai_r_allow_calls(e$expr[[1L]], own)
  # (a text that is run as code in the program -- a title's braces, say -- is named
  # with the place: the person sees the text refused)
  said <- if (identical(e$kind, "text") && nrow(p)) sprintf("the text \"%s\" runs code: ", e$text) else ""
  add(p$kind, if (nrow(p)) sprintf("%s%s (%s)", said, p$message, where) else character())
}

# The check's rows: `output_id`, `part`, `item`, `level` `error`,
# `message` and `kind`, the kind of problem (tfl_ai_check_r()'s value)
.ai_r_allow_rows_of <- function(output_id = character(), part = character(), item = character(),
                                kind = character(), message = character()) {
  n <- length(message)
  data.frame(output_id = rep(as.character(output_id), length.out = n),
             part = rep(as.character(part), length.out = n), item = rep(as.character(item), length.out = n),
             level = rep("error", n), message = as.character(message),
             kind = rep(as.character(kind), length.out = n), stringsAsFactors = FALSE)
}

# The one text of R that does not read: `!r <text>` (shortened) and the
# parser's message; a field of R written without `!r` is shown without
.ai_r_bad_message <- function(text, m, tagged = TRUE) {
  shown <- tflspec::.ai_one_line(text)
  if (nchar(shown) > 60L) shown <- paste0(substr(shown, 1L, 57L), "...")
  sprintf("`%s%s` does not read as R (%s)", if (tagged) "!r " else "", shown, m)
}

# The packages whose functions and environments a name written as a value
# is held against (6-4-5-13): R's own, always loaded.  The check reads their
# namespaces; it runs nothing and loads no other package.
.ai_r_allow_value_pkgs <- c("base", "stats", "utils", "methods")

# The package of base, stats, utils or methods that has a function or an
# environment of the name `nm`, or NA
.ai_r_allow_value_pkg <- function(nm) {
  for (p in .ai_r_allow_value_pkgs) {
    ns <- asNamespace(p)
    if (!exists(nm, envir = ns, inherits = FALSE)) next
    v <- get0(nm, envir = ns, inherits = FALSE)
    if (is.function(v) || is.environment(v)) return(p)
  }
  NA_character_
}

# Is a name, by ADaM's way of naming, a column of the data: letters in
# upper case, digits and `_` (AGE, TRT01A, AVALC).  R has no function of
# such a name that an AI-written draft could misuse as a value (I, C, D,
# AIC ...).
.ai_r_allow_column <- function(nm) grepl("^[A-Z][A-Z0-9_]*$", nm)

# The names the program gives the R it runs: `data`, the analysis data of
# an analysis' `code` and of a rework's steps
.ai_r_allow_provided <- "data"

# The calls whose arguments written as a bare name are columns of the data
# (a figure's mapping, its facets): `aes(x = time)`, `vars(SEX)`,
# `after_stat(density)`
.ai_r_allow_mask_fns <- c("aes", "vars", "after_stat", "after_scale", "stage")

# The problems of the calls and values of the expressions `ex` (statements
# in order): a data frame, `kind` (call, pkg, denied, value, nonname,
# assign) and `message`.  A name the R itself defines is not a package's
# function where it is used as a value (6-4-5-13): a function's formal in
# its body, and a name assigned by a statement (of the text, or of a
# function's body; not inside another call) in the statements after it.
.ai_r_allow_calls <- function(ex, own = NULL) {
  kinds <- character()
  out <- character()
  say <- function(k, m) {
    kinds[[length(kinds) + 1L]] <<- k
    out[[length(out) + 1L]] <<- m
  }
  fn_text <- function(name, package = NA_character_) {
    if (is.na(package)) sprintf("`%s()`", name) else sprintf("`%s::%s()`", package, name)
  }
  # a call (6-4-5-7, 6-4-5-8)
  judge <- function(name, package = NA_character_) {
    v <- .ai_r_allow_rule(name, package)
    if (identical(v, "deny")) {
      say("denied", sprintf("%s may not be used in an AI-written draft (%s)", fn_text(name, package),
                            .ai_r_allow_why(name, package)))
    } else if (identical(v, "method")) {
      say(if (is.na(package)) "call" else "pkg",
          sprintf("%s is a function of the function dictionary: name it as an analysis' `method:`; a call of it written in R is not allowed", fn_text(name, package)))
    } else if (identical(v, "none")) {
      # (a described function of the study's series, by its bare name)
      if (is.na(package) && name %in% names(own)[own]) return(invisible())
      mine <- .ai_r_own_words(name, own)
      say(if (is.na(package)) "call" else "pkg",
          if (length(mine)) paste(fn_text(name, package), mine) else
            sprintf("%s is not a function an AI-written draft may call", fn_text(name, package)))
    }
  }
  # a name given a value (an assignment's left, a formal): not one of the
  # allowed functions' names (6-4-5-11)
  given <- function(nm, how) {
    if (nzchar(nm) && (nm %in% names(own) || identical(.ai_r_allow_rule(nm), "allow"))) {
      say("assign", sprintf("%s gives a value to `%s`, the name of a function of %s: use another name", how, nm,
                            if (nm %in% names(own)) "the study's own" else "the allowed list"))
    }
  }
  # a name written as a value (6-4-5-10, 6-4-5-13); `column`: where a bare
  # name is a column (an argument of aes())
  value <- function(nm, scope, column = FALSE) {
    if (!nzchar(nm)) return(invisible())
    v <- .ai_r_allow_rule(nm)
    if (identical(v, "deny")) {
      say("denied", sprintf("`%s` is a function or an environment an AI-written draft may not use, here as a value", nm))
      return(invisible())
    }
    if (column || identical(v, "allow") || .ai_r_allow_column(nm) || nm %in% .ai_r_allow_provided ||
        exists(nm, envir = scope, inherits = TRUE)) return(invisible())
    p <- .ai_r_allow_value_pkg(nm)
    if (!is.na(p)) {
      say("value", sprintf(paste("`%s` is a function or an environment of %s that an AI-written draft may",
                                 "not use, here as a value (not on the allowed list)"), nm, p))
    }
    invisible()
  }
  # `pkg::name` written as a value: the pair against the table
  pkg_value <- function(name, package) {
    v <- .ai_r_allow_rule(name, package)
    if (identical(v, "deny")) {
      say("denied", sprintf("`%s::%s` may not be used in an AI-written draft (%s), here as a value",
                            package, name, .ai_r_allow_why(name, package)))
    } else if (identical(v, "none")) {
      say("pkg", sprintf("`%s::%s` is not a function an AI-written draft may use, here as a value",
                         package, name))
    }
  }
  is_ns <- function(e) is.call(e) && is.name(e[[1L]]) && as.character(e[[1L]]) %in% c("::", ":::")
  head_name <- function(e) {
    f <- e[[1L]]
    if (is.name(f)) as.character(f) else if (is_ns(f)) as.character(f[[3L]]) else ""
  }
  # the left of an assignment as a name (a name, or a name written as a string)
  lhs_name <- function(e) {
    if (!is.call(e) || !is.name(e[[1L]]) || !as.character(e[[1L]]) %in% c("<-", "=") || length(e) != 3L) {
      return(NA_character_)
    }
    l <- e[[2L]]
    if (is.name(l) || (is.character(l) && length(l) == 1L)) as.character(l) else NA_character_
  }
  # statements in order, in a scope: a `{` among them is statements too;
  # a name a statement assigns is defined for the statements after it
  stmts <- function(es, scope) {
    for (i in seq_along(es)) {
      s <- es[[i]]
      if (missing(s)) next
      if (is.call(s) && identical(s[[1L]], as.name("{"))) {
        judge("{")
        stmts(as.list(s)[-1L], scope)
        next
      }
      walk(s, scope)
      nm <- lhs_name(s)
      if (!is.na(nm) && nzchar(nm)) assign(nm, TRUE, envir = scope)
    }
    invisible()
  }
  walk <- function(e, scope, column = FALSE) {
    if (missing(e)) return(invisible())
    if (is.name(e)) return(value(as.character(e), scope, column))
    if (!is.call(e)) return(invisible())
    f <- e[[1L]]
    args <- as.list(e)[-1L]
    # (`pkg:::name` reaches into a package's internals: not in a draft)
    if (identical(f, as.name(":::")) || (is_ns(f) && identical(f[[1L]], as.name(":::")))) {
      say("denied", "`:::` (a package's internal function) may not be used in an AI-written draft")
      return(invisible())
    }
    if (is_ns(e)) {
      pkg_value(as.character(e[[3L]]), as.character(e[[2L]]))
      return(invisible())
    }
    if (is.name(f)) {
      op <- as.character(f)
      judge(op)
      if (op == "function") {
        # (its formals are its own names, in its defaults and its body)
        inner <- new.env(parent = scope)
        fm <- e[[2L]]
        for (nm in names(fm)) {
          given(nm, sprintf("the formal `%s` of a function", nm))
          if (nzchar(nm)) assign(nm, TRUE, envir = inner)
        }
        for (i in seq_along(fm)) walk(fm[[i]], inner)
        stmts(list(e[[3L]]), inner)
        return(invisible())
      }
      if (op %in% c("$", "@")) {
        # (the right is a column's or an element's name; the left is a value)
        walk(e[[2L]], scope)
        return(invisible())
      }
      if (op %in% c("<-", "=", "<<-") && length(e) == 3L) {
        lhs <- e[[2L]]
        if (is.name(lhs) || (is.character(lhs) && length(lhs) == 1L)) {
          given(as.character(lhs), sprintf("`%s %s ...`", as.character(lhs), op))
        } else if (is.call(lhs) && is.name(lhs[[1L]])) {
          # (`levels(x) <- v` calls `levels<-`)
          judge(paste0(as.character(lhs[[1L]]), "<-"))
          la <- as.list(lhs)[-1L]
          for (i in seq_along(la)) walk(la[[i]], scope)
        } else {
          walk(lhs, scope)
        }
        walk(e[[3L]], scope)
        return(invisible())
      }
    } else if (is_ns(f)) {
      judge(as.character(f[[3L]]), as.character(f[[2L]]))
    } else {
      # (6-4-5-9)
      shown <- paste(deparse(e, width.cutoff = 500L), collapse = " ")
      if (nchar(shown) > 60L) shown <- paste0(substr(shown, 1L, 57L), "...")
      say("nonname", sprintf("`%s` calls something that is not a function's name", shown))
      walk(f, scope)
    }
    mask <- head_name(e) %in% .ai_r_allow_mask_fns
    for (i in seq_along(args)) walk(args[[i]], scope, column = mask)
    invisible()
  }
  stmts(ex, new.env(parent = emptyenv()))
  unique(data.frame(kind = kinds, message = out, stringsAsFactors = FALSE))
}

# What is said of a function of the study's own series that has no description
# (`own`: its functions, TRUE one that has it), or NULL.  A described one is
# used as any listed function: its description is the person's word
.ai_r_own_words <- function(name, own) {
  if (is.null(own) || !name %in% names(own)[!own]) return(NULL)
  # (its file in the series' R/ folder is wrong: the file's own words)
  wrong <- attr(own, "wrong")
  if (name %in% names(wrong)) return(paste("is a function of the study's own, and its file cannot be used:", wrong[[name]]))
  "is a function of the study's own without a description: describe it, or adopt this part yourself"
}

# The problem of a field that names a function (`fn` as written; its
# `package`, NA when not given), or NULL (6-4-5-4).  Registered (tflspec's
# `registered`: the series, the function dictionary, the ARD methods, its
# package matched): allowed unless the table denies it.  Else held against
# the table.
.ai_r_allow_named_problem <- function(fn, package, registered, own = NULL) {
  name <- sub("^.*:::?", "", fn)
  shown <- if (is.na(package)) sprintf("`%s()`", name) else sprintf("`%s::%s()`", package, name)
  v <- .ai_r_allow_rule(name, package)
  if (identical(v, "deny")) {
    return(structure(sprintf("%s may not be used in an AI-written draft (%s)", shown,
                             .ai_r_allow_why(name, package)), kind = "denied"))
  }
  if (registered || v %in% c("allow", "method")) return(NULL)
  mine <- .ai_r_own_words(name, own)
  if (length(mine)) return(structure(paste(shown, mine), kind = "call"))
  structure(sprintf("%s is not a function an AI-written draft may call: it is not in the function dictionary, the series' functions or the allowed list",
                    shown), kind = "unknown")
}

# The check's error rows of drafts (report files, or reports), as
# tfl_ai_check_r() gives them.  `study_dir`: the study, for its copy of the
# series.
.ai_r_allow_rows <- function(drafts, study_dir = NULL) {
  if (!length(drafts)) return(.ai_r_allow_rows_of())
  tfl_ai_check_r(drafts, study = study_dir)
}

# The rows as an answer's problems: `where` the report and the place of the
# R (`T-14-3-1 R data$adae_sub$where`, which says the report), the message
.ai_r_allow_problems <- function(rows) {
  if (!nrow(rows)) return(.ai_problems())
  .ai_problems(sprintf("%s R %s", rows$output_id, rows$item), rows$message, "error")
}

# Is a row of the check a field naming a function that neither the
# dictionary, the series nor the table knows (a card misspelt): nothing a
# check could run, said by the schema's checks as well (`kind` "unknown")
.ai_r_allow_unknown <- function(rows) rows$kind %in% "unknown"

# Is a problem's `where` one of this check's
.ai_r_allow_is <- function(where) grepl("^\\S+ R \\S+$", where)

# The allowed functions, for the prompt and ai/AGENTS.md (6-2-6-1): one line
# a use, from the table's allow rows (`name*`: the names that start so)
.ai_r_functions_text <- function() {
  t <- .ai_r_allow_table()
  a <- t[t$rule == "allow", , drop = FALSE]
  shown <- ifelse(a$match == "prefix" & a$name != "*", paste0(a$name, "*"), a$name)
  shown <- ifelse(a$package %in% c("base", "study"), shown, paste0(a$package, "::", shown))
  uses <- c(condition = "conditions", derive = "derived values", data = "data handling",
            cell = "cell rules and formulas", content = "a report's content", figure = "figures",
            any = "anywhere")
  lines <- character()
  for (u in names(uses)) {
    s <- unique(shown[a$use == u])
    if (length(s)) lines <- c(lines, sprintf("- %s: %s", uses[[u]], paste(sprintf("`%s`", s), collapse = ", ")))
  }
  paste(c(
    paste("The R of a draft -- `!r` values and the R fields (`where`, `derive`, `then`, `code`,",
          "`args`, `post`) -- may call only these functions; `name*` is every function whose",
          "name starts so. A function of a package may be called with its package",
          "(`dplyr::filter`) or by its name alone. A described function of the study's",
          "series may be used too, by its name; a card or a `method` may also name one of",
          "the templates' cards."),
    "", lines, "",
    paste("Anything else -- reading or writing files, running commands, the environment",
          "(`Sys.*`), the network, `eval`, `get`, `do.call` -- makes the draft an error: it is",
          "neither built nor adopted. Never give a value to one of these names (`filter <- ...`),",
          "and call a function by its name (not `(f)(x)`).")), collapse = "\n")
}
