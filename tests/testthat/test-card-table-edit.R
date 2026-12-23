# Every table field of every template's card, edited as the browser sends it.
#
# A table field (a map<..> or rows<..> argument, input "table") is one Shiny
# input, `tpl_<template>__<argument>`: ONE character string of JSON,
# {"shape", "cols", "kinds", "rows"}, every cell a text (a blank cell "").
# R/builder_cards_assets.R tblValue() makes it.  The test walks the series'
# templates and, in each, every argument whose definition draws a table (found
# by .tpl_type(), not by name), opens the card as the server does and sends
# that string: a cell edited, only a name changed (a rename), a row added, a
# cell emptied, a row removed -- each after the one before.  It expects: no
# error in the session, the report's argument says what the table says (the
# default where it is the default), the other arguments are as they were.
# A failure names the template and the argument.
#
# Three parts.  Every setInputs() on a table field takes 5-15 s (the card is
# worked out again), so:
#   * every argument, every step, straight through what the observer calls
#     (.tpl_field_arg(), .tpl_set_arg(), .tpl_table_key()): about a second;
#   * through the server, as the page sends it, in the PR check: the first
#     table of the shape "rows" -- found from the definition -- edited once
#     (the sessions of #1326 and #1342 ended on such an edit);
#   * through the server in the slow set (no TFLPLANNER_QUICK): the value labels
#     of t_dm_baseline and t_by_visit, and in the night's run alone
#     (TFLPLANNER_HEAVY) the first table of each shape of every template; the
#     labels as #1346 writes them (a typed map, a code list's row with
#     an empty second key, replace(...) beside it).
# The testServer turns an error in an observer into a warning ("Error in
# ..."), and the edit is written before it: the check is on that warning.

# shiny::testServer() turns an error in an observer into a WARNING ("Error in
# ...") and goes on, after what the observer did before the error -- the real
# app ends its session there.  A test of the report's definition alone passes
# on such a fault.  These two stop on such a warning, naming the input.

# the text of a warning that is an observer's error, else NULL
observer_error <- function(w) {
  m <- conditionMessage(w)
  if (grepl("^Error in|^Error:", m)) m
}

# session$setInputs() that fails when an observer errors (other warnings pass)
set_inputs_strict <- function(session, ...) {
  nm <- names(list(...))
  withCallingHandlers(
    session$setInputs(...),
    warning = function(w) {
      m <- observer_error(w)
      if (!is.null(m)) stop(sprintf("the session errors after input %s: %s", paste(nm, collapse = ", "), m), call. = FALSE)
      invokeRestart("muffleWarning")
    })
}

.ctt_tables <- function() {
  out <- list()
  for (n in unlist(lapply(report_types(), function(k) .tpl_list(k)$name))) {
    prm <- .tpl_params(n)
    for (x in .tpl_shown(prm)) {
      if (identical(.tpl_type(x), "table")) out[[length(out) + 1L]] <- list(tpl = n, arg = x$name, type = x$def$type)
    }
  }
  out
}

# the arguments a report of template `n` is made with: the required ones and those with sample values, by
# their sample values
.ctt_base_args <- function(n, study = NULL) {
  args <- list()
  prm <- .tpl_params(n)
  sets <- tryCatch(get(".study_set_ids", envir = asNamespace("tflspec"))(study$data), error = function(e) NULL)
  for (x in .tpl_shown(prm)) {
    # (the argument of role population: one of the study's analysis sets)
    if (identical(x$name, .tpl_role_arg(prm)) && length(sets) && (isTRUE(x$required) || length(x$sample))) {
      args <- .tpl_set_arg(args, x, sets[[1L]])
      next
    }
    # (the others the template gives sample values for, but its tables: a
    # template that needs one of several arguments -- a variable of one kind
    # or of the other -- cannot be made without them)
    if (!isTRUE(x$required) && (length(x$sample) == 0L || identical(.tpl_type(x), "table"))) next
    v <- .tpl_dialog_start(x, study) %||% x$sample %||% x$default %||% tryCatch(
      field_samples(x, n, x$name, kind = paste0("tpl:", .tpl_type(x)))[[1L]], error = function(e) NULL)
    if (!is.null(v)) args <- .tpl_set_arg(args, x, v)
  }
  args
}

# the key the report must show for what the page sent: the table's; an
# emptied table is "not given", so the default is back
.ctt_want <- function(sent, prm) {
  v <- .tbl_read(sent)
  .tpl_table_key(if (is.null(v)) prm$default else v, prm)
}

# whether every argument of `before` but `a` is as it was in `after` (the
# app may add one: the report's analysis set)
.ctt_kept <- function(after, before, a) {
  k <- setdiff(names(before), a)
  identical(after[k], before[k]) || (!length(k))
}

# the report `id` opened, as a user leaves the one before with its changes
# unsaved: "Discard changes"
.ctt_open <- function(session, id) {
  session$setInputs(target = id)
  if (!identical(shiny::isolate(session$userData$current()), id)) {
    n <- (session$userData$ctt_discards %||% 0) + 1
    session$userData$ctt_discards <- n
    session$setInputs(switch_discard = n)
  }
  session$setInputs(nav = "make", step = "data", content_nav = "content")
}

# the state as the browser's JSON string (arrays stay arrays)
.ctt_json <- function(st) {
  as.character(jsonlite::toJSON(list(
    shape = st$shape, cols = I(st$cols), kinds = I(st$kinds),
    rows = lapply(st$rows, function(r) I(as.character(r)))), auto_unbox = TRUE))
}

# the steps: each a function of the state before, giving the state sent
.ctt_steps <- function() {
  txt <- function(st, j) if (identical(st$kinds[[j]], "pick")) "" else "ct-x"
  # (the last cell that is no pick: the value; the first: the key or name)
  list(
    # (the name alone changed, the value as it was: a map shown with its
    # default is then no edit of the value -- it must still be one)
    rename_only = function(st) {
      if (!length(st$rows)) return(st)
      st$rows[[1L]][[1L]] <- paste0(st$rows[[1L]][[1L]], " ct")
      st
    },
    reorder = function(st) {
      if (length(st$rows) > 1L) st$rows <- st$rows[c(2:length(st$rows), 1L)]
      st
    },
    edit_cell = function(st) {
      if (!length(st$rows)) return(.ctt_add(st))
      r <- st$rows[[1L]]; j <- length(r)
      while (j > 1L && identical(st$kinds[[j]], "pick")) j <- j - 1L
      if (identical(st$shape, "map") && !nzchar(r[[1L]])) r[[1L]] <- "ct-key"
      r[[j]] <- paste0(r[[j]], "-ct"); st$rows[[1L]] <- r; st
    },
    add_row = function(st) .ctt_add(st),
    # (#1346: value labels typed beside a code list's row -- the row with its
    # second key empty -- are R: replace(<the code list>, <code>, <label>))
    label_beside = function(st) {
      if (!identical(st$shape, "map2")) return(st)
      k <- vapply(st$rows, function(r) if (!nzchar(r[[2L]])) r[[1L]] else NA_character_, "")
      k <- k[!is.na(k)]
      if (length(k)) st$rows[[length(st$rows) + 1L]] <- c(k[[1L]], "ct-code", "ct-label")
      st
    },
    # (#1346: a map typed in the R cell, {F: Woman, M: Man}; a map2's whole
    # row, second key empty, takes it for the code list)
    typed_map = function(st) {
      if (!length(st$rows) || !identical(st$kinds[[length(st$kinds)]], "r")) return(st)
      i <- if (identical(st$shape, "map2")) which(vapply(st$rows, function(r) !nzchar(r[[2L]]), NA))[1L] else 1L
      if (is.na(i)) i <- 1L
      r <- st$rows[[i]]
      if (!nzchar(r[[1L]])) r[[1L]] <- "ct-key"
      r[[length(r)]] <- "{ct-a: Label A, ct-b: Label B}"
      st$rows[[i]] <- r
      st
    },
    empty_cell = function(st) {
      if (!length(st$rows)) return(st)
      r <- st$rows[[1L]]; j <- length(r)
      r[[j]] <- ""; st$rows[[1L]] <- r; st
    },
    remove_row = function(st) {
      if (length(st$rows)) st$rows <- st$rows[-length(st$rows)]
      st
    })
}
.ctt_add <- function(st) {
  r <- vapply(seq_along(st$cols), function(j) if (identical(st$kinds[[j]], "pick")) "" else
    if (j == 1L) paste0("ct-new", length(st$rows)) else "ct-x", "")
  st$rows[[length(st$rows) + 1L]] <- r
  st
}


# one step through the observer's own functions: the value the report keeps
.ctt_pure <- function(n, prm, args, sent, shown) {
  val <- .tpl_field_arg(sent, "table", prm, shown, echo = FALSE)
  new <- if (.same_unset(val, shown) %in% TRUE) args else .tpl_set_arg(args, prm, val)
  new
}

test_that("every table field of every template takes every edit: the report keeps what the table says", {
  tabs <- .ctt_tables()
  expect_gt(length(tabs), 0L)
  fails <- character()
  for (tb in tabs) {
    n <- tb$tpl; a <- tb$arg
    prm <- .tpl_params(n)[[a]]
    args <- .ctt_base_args(n)
    st <- .tpl_table_state(prm$default, prm)
    if (is.null(st)) { fails <- c(fails, sprintf("%s / %s: no table state", n, a)); next }
    for (step in names(.ctt_steps())) {
      st <- .ctt_steps()[[step]](st)
      sent <- .ctt_json(st)
      shown <- args[[a]] %||% prm$default
      r <- tryCatch({
        new <- .ctt_pure(n, prm, args, sent, shown)
        want <- .ctt_want(sent, prm)
        got <- .tpl_table_key(new[[a]] %||% prm$default, prm)
        if (!identical(got, want)) sprintf("the report says %s, the table %s", got, want)
        else if (!.ctt_kept(new, args, a)) "another argument changed"
        else { args <- new; NULL }
      }, error = function(e) paste("error:", conditionMessage(e)))
      if (!is.null(r)) { fails <- c(fails, sprintf("%s / %s / %s: %s", n, a, step, r)); break }
    }
  }
  expect_identical(fails, character())
})

# The tables the server walk takes: the first of each shape in each template
# (each opening of a report works out every card); `only_shape`: the first
# table of that shape alone, in the first template that has one
.ctt_server_tabs <- function(tabs, only_shape = NULL) {
  shape <- vapply(tabs, function(z) .tbl_type(z$type)$shape %||% "?", "")
  tpl <- vapply(tabs, `[[`, "", "tpl")
  if (!is.null(only_shape)) return(tabs[which(shape == only_shape)[1L]])
  tabs[!duplicated(paste(tpl, shape))]
}

# `tabs` edited through the server, each by `steps`; the failures, named
.ctt_server_walk <- function(tabs, steps) {
  expect_gt(length(tabs), 0L)
  tpls <- unique(vapply(tabs, `[[`, "", "tpl"))
  home <- local_home()
  s <- suppressMessages(sample_study_copy(home))
  ids <- stats::setNames(sprintf("T-CT-%02d", seq_along(tpls)), tpls)
  for (n in tpls) {
    k <- unlist(lapply(report_types(), function(k) if (n %in% .tpl_list(k)$name) k))[1L]
    o <- tflspec::tfl_output(ids[[n]], k, template = .tpl_write_args(list(name = n), .ctt_base_args(n, s$planner$spec$study)))
    s$planner <- suppressWarnings(.spec_add_output(s$planner, o, label = n))
  }
  withr::local_options(tflplanner.tpl_stale_window = 3600)
  fails <- character()
  # (a report that cannot be made is a failure, named: no table of it is tried)
  for (n in tpls) {
    made <- tryCatch({ .tpl_output(s$planner, ids[[n]], .tpl_of(s$planner, ids[[n]])$args); NULL },
                     error = function(e) conditionMessage(e))
    if (!is.null(made)) {
      fails <- c(fails, sprintf("%s: the report cannot be made from its sample arguments: %s", n, made))
      tabs <- Filter(function(z) !identical(z$tpl, n), tabs)
      tpls <- setdiff(tpls, n)
    }
  }
  suppressWarnings(suppressMessages(shiny::testServer(
    function(input, output, session) app_server(input, output, session, s), {
      rv <- session$userData$rv
      for (n in tpls) {
        id <- ids[[n]]
        .ctt_open(session, id)
        stopifnot(identical(session$userData$current(), id))
        for (o in c("tpl_card_head", "tpl_card_data", "tpl_card_ard", "tpl_card", "tpl_card_lf",
                    "tpl_card_fig", "tpl_card_page")) try(output[[o]], silent = TRUE)
        for (tb in Filter(function(z) identical(z$tpl, n), tabs)) {
          a <- tb$arg
          prm <- .tpl_params(n)[[a]]
          iid <- paste0("tpl_", .tpl_id_part(n), "__", .tpl_id_part(a))
          fail <- function(step, why) fails <<- c(fails, sprintf("%s / %s / %s: %s", n, a, step, why))
          args_now <- function() .tpl_of(rv$p, id)$args
          st <- .tpl_table_state(.tpl_drawn_value(rv$p, id, args_now(), prm), prm)
          if (is.null(st)) { fail("start", "no table state"); next }
          for (step in steps) {
            st <- .ctt_steps()[[step]](st)
            before <- args_now()
            sent <- .ctt_json(st)
            res <- tryCatch({ do.call(set_inputs_strict, c(list(session), stats::setNames(list(sent), iid))); NULL },
                            error = function(e) conditionMessage(e))
            if (!is.null(res)) { fail(step, paste("session error:", res)); break }
            want <- .ctt_want(sent, prm)
            got <- tryCatch(.tpl_table_key(args_now()[[a]] %||% prm$default, prm),
                            error = function(e) paste("unreadable:", conditionMessage(e)))
            if (!identical(got, want)) fail(step, sprintf("the report says %s, the table %s", got, want))
            if (!.ctt_kept(args_now(), before, a)) {
              ch <- union(names(args_now()), names(before))
              ch <- ch[!vapply(ch, function(k) identical(args_now()[[k]], before[[k]]), NA)]
              fail(step, paste("another argument changed:", paste(setdiff(ch, a), collapse = ", ")))
            }
          }
        }
      }
    })))
  fails
}

test_that("a table field edited as the page sends it: the session lives and the report keeps the edit", {
  skip_on_cran()
  # (a table of rows, one edit: the sessions of #1326 and #1342 ended on it)
  tabs <- .ctt_server_tabs(.ctt_tables(), only_shape = "rows")
  expect_length(tabs, 1L)
  expect_identical(.ctt_server_walk(tabs, "edit_cell"), character())
})

# (about 20 minutes, so not on every pull request, whose shards run the slow
# files too: the night's run, or TFLPLANNER_HEAVY=true by hand, after a change
# of the cards' tables or a new template)
test_that("every template's table fields, one of each shape, edited as the page sends them", {
  skip_if_not(identical(tolower(Sys.getenv("TFLPLANNER_HEAVY")), "true"),
              "heavy test: set TFLPLANNER_HEAVY=true")
  skip_on_cran()
  tabs <- .ctt_server_tabs(.ctt_tables())
  expect_identical(.ctt_server_walk(tabs, c("rename_only", "edit_cell", "add_row")), character())
})

test_that("the value labels of t_dm_baseline and t_by_visit as the page sends them: a code list, a typed map, replace(...)", {
  skip_if_quick()
  skip_on_cran()
  tabs <- Filter(function(z) identical(z$arg, "value_labels") &&
                   z$tpl %in% c("tflspec_v1/t_dm_baseline", "tflspec_v1/t_by_visit"), .ctt_tables())
  expect_length(tabs, 2L)
  expect_identical(.ctt_server_walk(tabs, c("label_beside", "typed_map", "empty_cell")), character())
})
