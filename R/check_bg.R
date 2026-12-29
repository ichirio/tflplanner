# ============================================================================
#  What tflspec's check would stop on, in the study review (4-2-1-2)
# ----------------------------------------------------------------------------
#  tfl_check_spec() stops a report's code on a SPEC it cannot read: an
#  argument no function has, a column the data does not have.  The review
#  lists these errors with its own.  They take 0.3-0.8 s a report, so the
#  review's worker (R/review_bg.R) makes them after its review, a report at
#  a time -- the one shown first -- and gives the rows as they come; each
#  report's rows are kept with their key (tflspec::tfl_check_key()) and made
#  again only when the report, or what it reads of the study, has changed.
#
#  A fault written into the files stops their reading: the study is open as
#  last saved, and what the opening said stands in the review till the files
#  are mended and read again.
#
#    .check_files()      what the opening found in the files, as rows
#    .check_bg_run()     the reports checked (in the worker)
#    .check_bg_put()     the rows so far, given to the app
#    .check_bg_take()    ... and taken by it: NULL while none are new
# ============================================================================

# The files' errors as the review's rows: `sp` is what the opening keeps
# (`rv$spec`: status, problems), `ids` the reports.  A report's file is that
# report's row; no file is read here.
.check_files <- function(sp, ids, lang = "en") {
  pr <- sp$problems
  if (!identical(sp$status, "invalid") || !NROW(pr)) return(NULL)
  pr <- pr[!pr$severity %in% "warning", , drop = FALSE]
  id <- sub("[.]ya?ml$", "", basename(pr$file))
  id[!(basename(dirname(pr$file)) %in% "outputs" & id %in% ids)] <- NA_character_
  rows <- lapply(seq_len(nrow(pr)), function(i) {
    msg <- pr$message[i]
    say <- paste0(id[i], ": ")
    if (!is.na(id[i]) && startsWith(msg, say)) msg <- substring(msg, nchar(say) + 1L)
    .rv_row("S01", output_id = id[i], sheet = "file", row = pr$file[i], args = msg,
            level = "error", template = "%s")
  })
  if (length(rows)) .review_language(.review_bind(rows), lang)
}

# The reports of the study sent, checked.  `kept`: the rows made so far
# (an environment, from one study sent to the next); `made`: when the data
# the review read were read, NA for a review without them -- the errors that
# need the data come with the review that has them (4-2-1-2-2).  Ends when
# `stop_now()`: a newer study is there, and goes on from what is kept.  What it
# gives has the rows of the reports checked (`done`), those of a report checked
# later after them.
.check_bg_run <- function(job, kept, made = NA, give, stop_now = function() FALSE,
                          every = 1) {
  .review_bg_in(job, {
    p <- job$study$planner
    ids <- p$outputs$output_id
    sp <- tryCatch(.spec_now(p, job$study$meta), error = function(e) NULL)
    # (its files do not read: the review's rows are all there is)
    if (is.null(sp)) {
      give(list(n = job$n, path = job$study$path, total = 0L, left = 0L, done = c(ids, ".study")))
      return(invisible(FALSE))
    }
    if (!identical(kept$path, job$study$path)) {
      kept$path <- job$study$path
      kept$rows <- list()
      kept$key <- list()
    }
    data <- length(made) == 1L && !is.na(made)
    ids <- intersect(ids, names(sp$outputs))
    outs <- sp$outputs[ids]
    keys <- tryCatch(tflspec::tfl_check_key(sp$study, output_id = ids, reports = outs),
                     error = function(e) NULL)
    # (no key: nothing kept is used)
    key <- lapply(stats::setNames(ids, ids), function(id) list(keys[[id]], made))
    if (is.null(keys)) kept$key <- list()
    # the study's own rows (its code lists, its data rows), under ".study"
    key$.study <- list(sp$study, made)
    kept$rows <- kept$rows[intersect(names(kept$rows), names(key))]
    kept$key <- kept$key[names(kept$rows)]
    todo <- names(key)[!vapply(names(key), function(id) identical(kept$key[[id]], key[[id]]), NA)]
    # the report shown, those checked before and changed since, the others
    # in the list's order
    todo <- unique(c(intersect(job$check$first, todo), intersect(todo, names(kept$rows)), todo))
    say <- function(i) {
      done <- c(setdiff(names(key), todo), todo[seq_len(i)])
      r <- .review_bind(unname(kept$rows[done]))
      give(list(n = job$n, path = job$study$path, total = length(key), left = length(todo) - i, done = done,
                places = .review_place(r), rows = .review_language(.review_off(r), job$lang)))
    }
    if (length(todo)) say(0L)
    last <- Sys.time()
    # (the data read once: held from one report to the next, let go of at
    # the last)
    for (i in seq_along(todo)) {
      if (stop_now()) return(invisible(FALSE))
      id <- todo[i]
      own <- identical(id, ".study")
      r <- tryCatch(suppressMessages(suppressWarnings(
        tflspec::tfl_check_findings(sp$study, output_id = if (own) character() else id,
                                    data = data, study_wide = own, reports = outs,
                                    keep_data = data && i < length(todo)))),
        error = function(e) .rv_row("S01", output_id = if (own) NA_character_ else id,
                                    args = conditionMessage(e), level = "error", template = "%s"))
      # (what stops the code, and what the check warns of: .check_shown())
      kept$rows[[id]] <- .check_shown(r)
      kept$key[[id]] <- key[[id]]
      if (difftime(Sys.time(), last, units = "secs") >= every) {
        say(i)
        last <- Sys.time()
      }
    }
    say(length(todo))
    invisible(TRUE)
  })
}

# (written whole, then put in place, as the review's)
.check_bg_put <- function(dir, x) {
  f <- file.path(dir, "check.rds")
  tmp <- file.path(dir, "check.tmp")
  saveRDS(x, tmp, compress = FALSE)
  # (one that cannot be put there is left out: the next has its rows too)
  tryCatch(.rename_retry(tmp, f), error = function(e) message(conditionMessage(e)))
  invisible(f)
}

# list(n, path, total, left, done, rows, places): the study's number, how many
# reports there are to check and still to come, those checked, their errors, and
# the places they are at (those of a rule the standards leave out too)
.check_bg_take <- function(w) {
  f <- file.path(w$dir, "check.rds")
  if (!file.exists(f)) return(NULL)
  mine <- file.path(w$dir, "check-taken.rds")
  if (!isTRUE(suppressWarnings(file.rename(f, mine)))) return(NULL)
  on.exit(unlink(mine))
  .read_rds_retry(mine)
}

# Where a row is: the report, the sheet, its row and field, as one text
.review_place <- function(r) {
  if (!NROW(r)) return(character())
  paste(r$output_id, r$sheet, r$row, r$field, sep = "\r")
}

# Which of tflspec's rows the Check screen lists (4-2-1-2-4, 4-2-1-2-5).  A row
# of tfl_check_findings() is "error" (stops the report's code), or "check": a
# warning or a note of the check, told apart by its rule -- the check's own
# K-number or "CHECKW" for a warning, "CHECK" for a note.  One named list, the
# reason beside each kind; a kind that is not in it is not shown.
.check_kinds <- list(
  error = list(shown = TRUE, why = "it stops the report's code"),
  warning = list(shown = TRUE, why = "a warning of the check (a K-number, or CHECKW): the person decides"),
  not_checked = list(shown = TRUE, why = "K42 (a condition the check could not run) and K44 (a break in the check's own code): without them silence reads as sound"),
  note = list(shown = FALSE, why = "K38 (a blank asked for that the data do not have) and the other notes say what is so, nothing to decide: the review's own rules say what is to be done"))

# The kind of each row of tfl_check_findings()
.check_kind <- function(r) {
  ifelse(r$level %in% "error", "error",
         ifelse(r$rule %in% c("K42", "K44"), "not_checked",
                ifelse(r$level %in% "check" & !r$rule %in% "K38" &
                         (r$rule %in% "CHECKW" | grepl("^K[0-9]+$", r$rule)),
                       "warning", "note")))
}

# The values of a not-checked row (K42, K44) in the screen's language: the names
# of the checks (the first, joined by ", ") and, of the reasons (the last, joined
# by "; "), the one tflspec words itself.  R's own words of an error stay.
.not_checked_words <- function(a, lang) {
  n <- length(a)
  if (!n) return(a)
  names <- strsplit(a[[1L]], ", ", fixed = TRUE)[[1L]]
  a[[1L]] <- paste(vapply(names, tr, "", lang = lang), collapse = if (identical(lang, "ja")) "\u3001" else ", ")
  if (n < 2L) return(a)
  why <- strsplit(a[[n]], "; ", fixed = TRUE)[[1L]]
  rx <- "^it uses (.*), which the check does not know$"
  own <- grepl(rx, why)
  why[own] <- sprintf(tr("it uses %s, which the check does not know", lang), sub(rx, "\\1", why[own]))
  a[[n]] <- paste(why, collapse = "; ")
  a
}

# The rows of `r` (tfl_check_findings()) the screen lists
.check_shown <- function(r) {
  if (!NROW(r)) return(r)
  shown <- vapply(.check_kinds, function(k) isTRUE(k$shown), NA)
  r[shown[.check_kind(r)], , drop = FALSE]
}

# The pairs of a check's row and the review's own rule for the same matter:
# one matter is one row.  `keep` says which stands: "review" (the check's row
# of that report is dropped when the review has the rule's row for it),
# "check" (the review's row is dropped where the check's is at the same
# place: .check_drop_same()), "both" (they say different things of the
# same place: both stand).  `why` is the reason.
.check_pairs <- data.frame(
  check = c("K42", "A01", "R01", "CHECKW", "CHECK", "CHECK", "CHECK"),
  review = c("A02", "A01", "R01", "A13", "R05", "C02", "C03"),
  keep = c("review", "check", "check", "both", "both", "both", "both"),
  why = c(
    "A02 says the report's condition cannot be evaluated, in the review's words; the check's note says the same of its own run",
    "the check's row names the column meant (the place is the same)",
    "the check's row says the report has no label, which is its title",
    "A13 reads the spec (the subjects counted twice); the check reads the data (n counts records, not subjects): different things of one place",
    "R05 reads the populations sheet; the check's row says what its program does with the set: different things",
    "C02 is the study's code list against the data; the check's rows are the report's own list and its groups: different lists",
    "C03 is the study's code list against the data; the check's rows are the report's own list and its groups: different lists"),
  stringsAsFactors = FALSE)

# The check's rows that the review's rule has said already, dropped
# (`keep` "review" of .check_pairs)
.check_drop_said <- function(r) {
  if (!NROW(r)) return(r)
  p <- .check_pairs[.check_pairs$keep %in% "review", , drop = FALSE]
  drop <- rep(FALSE, nrow(r))
  for (i in seq_len(nrow(p))) {
    said <- unique(r$output_id[r$rule %in% p$review[i] & !is.na(r$output_id)])
    drop <- drop | (r$rule %in% p$check[i] & r$output_id %in% said)
  }
  if (any(drop)) r[!drop, , drop = FALSE] else r
}

# The review's rows `r` and `more` (a list of rows), as one review; `places`:
# those of the check, `wait`: .check_drop_same()
.review_with <- function(r, more, places = NULL, wait = NULL) {
  if (is.null(r) || !(length(places) || length(wait) || sum(vapply(more, NROW, 1L)))) return(r)
  keep <- attributes(r)
  keep <- keep[intersect(names(keep), c("facts_made", "facts_of", "off"))]
  r <- .check_drop_said(.review_bind(c(list(.check_drop_same(r, places, wait)), more)))
  # (a report whose file does not read, .check_files(): that row alone -- no rule
  # judges a report from a file that was not read)
  file <- r$rule %in% "S01" & r$sheet %in% "file"
  unread <- unique(r$output_id[file & !is.na(r$output_id)])
  if (length(unread)) r <- r[!(r$output_id %in% unread) | file, , drop = FALSE]
  for (k in names(keep)) attr(r, k) <- keep[[k]]
  r
}

# The review's rows without those the check says too: one finding is one
# row, the check's.  A01 ("... reads the column X, which the data does not
# have"): the check's, at the same place, names the column meant.  R01 (no
# title): the check's says the report has no `label:`, which is its title.  A
# report not checked yet keeps them; one whose check row the standards leave
# out has neither.  `wait`: the reports still to be checked by a check that
# runs: their rows of these rules come with the check's, so none on the screen
# goes
.check_drop_same <- function(r, places, wait = NULL) {
  if (!NROW(r) || !(length(places) || length(wait))) return(r)
  label <- .review_place(data.frame(output_id = r$output_id, sheet = "report", row = "", field = "label"))
  same <- (r$rule %in% "A01" & .review_place(r) %in% places) | (r$rule %in% "R01" & label %in% places)
  same <- same | (r$rule %in% c("A01", "R01") & r$output_id %in% wait)
  if (!any(same)) r else r[!same, , drop = FALSE]
}

# What the check of a study is made from: what every report reads -- the
# study's fields, its spec but the report list's entries, its copy of the series
# -- and each report's own, its spec and its entry.  A study whose files do not
# read has its view alone, the same for all
.check_reads <- function(study) {
  sp <- .spec_now(study$planner)
  if (is.null(sp)) return(list(all = list(study$meta, .planner_body(study$planner))))
  st <- sp$study
  entries <- st$toc$outputs %||% list()
  names(entries) <- .toc_ids(entries)
  st$toc$outputs <- NULL
  ids <- names(sp$outputs)
  list(all = list(study$meta, st, .series_copy_state(st$dir)),
       reports = lapply(stats::setNames(nm = ids), function(id) list(sp$outputs[[id]], entries[[id]])))
}

# Of the reports `ids`, those both are the same for (".study": the study's own)
.check_unchanged <- function(was, now, ids) {
  if (!identical(was$all, now$all)) return(character())
  Filter(function(id) identical(was$reports[[id]], now$reports[[id]]), as.character(ids))
}

# Were the data's facts read for a review's rows?
.review_read_data <- function(r) {
  made <- attr(r, "facts_made")
  !is.null(made) && !all(is.na(made))
}

# The study's data files, their sizes and times (nothing is read)
.data_stamps <- function(study) {
  # safe: the data's catalog, read alone
  f <- study$planner$ard$datasets$path
  i <- file.info(.data_file(study$path, f[!is.na(f) & nzchar(f)]), extra_cols = FALSE)
  list(i$size, as.numeric(i$mtime))
}
