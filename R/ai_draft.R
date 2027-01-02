# ============================================================================
#  AI drafts (#431): tflspec's AI requests and the agent's SPEC drafts
# ----------------------------------------------------------------------------
#  tflspec writes a study's requests (ai/requests/<request>.md) and the
#  agent's first message; the agent asks in its chat what it cannot decide
#  and writes each report's draft (ai/spec/outputs/<id>.yml), which
#  tfl_ai_collect_answers() checks.  These functions know no Shiny: the AI
#  tab (R/ai_draft_ui.R) draws what they give.
#
#  Thin: tflspec's functions do the work (tfl_ai_requests(),
#  tfl_ai_collect_answers(), tfl_ai_confirm()); here are what the screen
#  adds -- a request's drafts and their time, its status, the counts, the
#  study read again after a check.
# ============================================================================

# the folders, under the study's
.ai_requests_dir <- file.path("ai", "requests")
.ai_drafts_dir <- file.path("ai", "spec", "outputs")
.ai_repairs_dir <- file.path("ai", "repairs")
# a request's status, worst last (as tflspec's print ranks them; "not
# known": its check stopped)
.ai_status_rank <- c(ok = 1L, warning = 2L, `not known` = 3L, `no answer` = 4L, error = 5L)

.ai_rel <- function(...) gsub("\\\\", "/", file.path(...))

# A text file as one string: UTF-8 (a byte-order mark dropped), "\n" line
# ends.  Text in another encoding (Shift-JIS / CP932, Notepad's "ANSI") is
# an error of class tflplanner_ai_encoding that says how to save it again.
.aitab_read_text <- function(f) {
  n <- file.info(f)$size
  raw <- readBin(f, "raw", n = max(n, 0, na.rm = TRUE))
  if (length(raw) >= 3L && identical(raw[1:3], as.raw(c(0xef, 0xbb, 0xbf)))) {
    raw <- raw[-(1:3)]
  }
  bad <- function() {
    structure(class = c("tflplanner_ai_encoding", "error", "condition"),
              list(message = sprintf(paste0(
                "%s is not UTF-8 (it looks like Shift-JIS / CP932, Notepad's \"ANSI\"): ",
                "paste the answer into the box and save it, or save the file again as UTF-8."),
                basename(f)), call = NULL, file = f))
  }
  if (any(raw == as.raw(0L))) stop(bad())
  x <- rawToChar(raw)
  Encoding(x) <- "UTF-8"
  if (!validUTF8(x)) stop(bad())
  gsub("\r\n?", "\n", x)
}

# a request's family from its name (ae-1, ae-1a -> ae)
.ai_family_of <- function(request) sub("-[0-9]+[ab]*$", "", request)

# A study's requests, one row a request: request, family, outputs (the
# report ids, comma-separated), n, chars, file (from the study's folder),
# drafts (how many of its reports have a draft), draft_time (the newest).
# No requests: a data frame of no rows.
.ai_requests <- function(path) {
  d <- as.data.frame(tfl_ai_requests(path), stringsAsFactors = FALSE)
  if (is.null(d$family)) d$family <- rep(NA_character_, nrow(d))
  d$family <- ifelse(is.na(d$family), .ai_family_of(d$request), d$family)
  dr <- lapply(d$outputs, function(o) .ai_request_drafts(path, o))
  d$drafts <- vapply(dr, function(x) x$n, 0L)
  # (the reports that have one, for counts over requests: a report two
  # requests list -- a conventions request and its own -- is one report)
  d$drafted <- vapply(dr, function(x) paste(x$ids, collapse = ", "), "")
  d$draft_time <- do.call(c, c(list(as.POSIXct(character())), lapply(dr, function(x) x$time)))
  # (the workbook a request's reports come from)
  if (is.null(d$book)) d$book <- rep(NA_character_, nrow(d))
  d <- d[c("request", "family", "outputs", "n", "chars", "file", "drafts", "drafted", "draft_time", "book")]
  rownames(d) <- NULL
  d
}

# A request's drafts: how many of its reports (`outputs`, comma-separated)
# have one (ai/spec/outputs/<id>.yml), and when the newest was written
.ai_request_drafts <- function(path, outputs) {
  ids <- trimws(strsplit(outputs %||% "", ",", fixed = TRUE)[[1L]])
  ids <- ids[nzchar(ids)]
  f <- file.path(path, .ai_drafts_dir, paste0(ids, ".yml"))
  have <- file.exists(f)
  list(n = sum(have), of = length(ids), ids = ids[have],
       time = if (any(have)) max(file.mtime(f[have])) else as.POSIXct(NA))
}

# The text of a request's file (or of 00-instructions.md, or of its fix
# request): one string, UTF-8
.ai_request_text <- function(path, request, what = c("request", "repair")) {
  what <- match.arg(what)
  .ai_check_request_name(request)
  dir <- if (identical(what, "repair")) .ai_repairs_dir else .ai_requests_dir
  f <- file.path(path, dir, paste0(request, ".md"))
  if (!file.exists(f)) stop("No file ", .ai_rel(dir, paste0(request, ".md")), call. = FALSE)
  .aitab_read_text(f)
}

# The reports that passed their checks but could not be built, from what
# tfl_ai_run() writes: ai/repairs/<request>-build.md
# (run.R removes it once the request's reports are built; a check leaves it),
# else the "## Could not be built" section of ai/repairs/<request>.md
# (an older run.R's), one "- <output_id>: <reason>" a line.
# A data frame (request, output_id, reason, from: "build" or "repair") with
# attr "texts" (each old-format request's whole fix request, named by
# request: a later check removes that file of an answer that passes, so the
# app keeps them) and attr "build" (the requests with a -build.md).  A study
# with neither file: no rows.
.ai_unbuilt <- function(path) {
  none <- data.frame(request = character(), output_id = character(), reason = character(),
                     from = character(), stringsAsFactors = FALSE)
  fs <- list.files(file.path(path, .ai_repairs_dir), "[.]md$", full.names = TRUE)
  is_build <- grepl("-build[.]md$", basename(fs))
  build <- sub("-build[.]md$", "", basename(fs[is_build]))
  rows <- list()
  texts <- character()
  for (f in fs) {
    from <- if (grepl("-build[.]md$", basename(f))) "build" else "repair"
    q <- sub(if (from == "build") "-build[.]md$" else "[.]md$", "", basename(f))
    # the separate file first
    if (from == "repair" && q %in% build) next
    txt <- tryCatch(.aitab_read_text(f), error = function(e) NA_character_)
    if (is.na(txt)) next
    lines <- strsplit(txt, "\n", fixed = TRUE)[[1L]]
    at <- which(trimws(lines) == "## Could not be built")
    if (!length(at)) next
    if (from == "repair") texts[[q]] <- txt
    body <- lines[-seq_len(at[1L])]
    nxt <- grep("^#{1,2} ", body)
    if (length(nxt)) body <- body[seq_len(nxt[1L] - 1L)]
    body <- grep("^- [^:]+: ", body, value = TRUE)
    if (!length(body)) next
    rows[[q]] <- data.frame(request = q, output_id = sub("^- ([^:]+): .*$", "\\1", body),
                            reason = sub("^- [^:]+: ", "", body), from = from,
                            stringsAsFactors = FALSE)
  }
  out <- if (length(rows)) do.call(rbind, unname(rows)) else none
  rownames(out) <- NULL
  attr(out, "texts") <- texts
  attr(out, "build") <- intersect(build, out$request)
  out
}

.ai_check_request_name <- function(request) {
  if (!is.character(request) || length(request) != 1L || is.na(request) ||
      !grepl("^[A-Za-z0-9][A-Za-z0-9._-]*$", request)) {
    stop("A request's name is letters, digits, '.', '_' and '-' (ae-1, t.15.1.5.1).", call. = FALSE)
  }
  invisible(request)
}

# The answers checked: tfl_ai_collect_answers()'s list (reports,
# next_steps, assumptions, stray, requests), with the time of the check
.ai_collect <- function(path, build = FALSE) {
  .ai_ensure_area(path)
  x <- tfl_ai_collect_answers(path)
  x$time <- Sys.time()
  # what is to confirm (the agent could not decide), the drafts' and the
  # study's: output_id, where, item, why, file
  x$confirm <- .ai_confirm(path)
  # each draft's check, ERROR / WARNING / OK, and the fix text of those
  # that are not OK (tflspec::tfl_check_spec() on ai/spec/outputs)
  x$checks <- .ai_check_drafts(path, build = build)
  # one level a report, for the status line, the table and step 4 alike: the
  # collect's, raised where the check (the build too) finds worse
  x$reports <- .ai_merge_levels(x$reports, x$checks)
  # the draft's state (6-5-1-8): what the screens say and the copy obeys; the
  # findings' own level stays in `status`, which the repairs and the builds read
  x$reports <- .ai_add_state(path, x$reports, x$checks)
  x
}

# `reports` with `state` (ok, warning, error, no answer; not known: nothing
# was found, but the check has no row of it: it stopped, or the draft is none of
# `checked`, those it was to check): the one function
# of the copy (.ai_draft_state()) says which drafts do not read or are not
# allowed (ERROR); the others with a finding are WARNING, the rest as
# their level.  A report with no title says where its title comes from.
.ai_add_state <- function(path, reports, checks = NULL, checked = reports$output_id) {
  if (is.null(reports) || !nrow(reports)) return(reports)
  a <- .ai_area(path) %||% tflspec::.study_path("outputs")
  st <- .ai_draft_state(path, a, reports$output_id)
  k <- match(reports$output_id, st$output_id)
  reports$state <- .ai_shown_level(reports$status, st$state[k])
  reports$state[st$state[k] %in% "error"] <- "error"
  lost <- reports$state %in% "ok" & !reports$output_id %in% checks$reports$output_id
  reports$state[lost] <- "not known"
  reports$first[lost] <- ifelse(reports$output_id[lost] %in% checked, .ai_check_stopped_text, .ai_not_checked_text)
  # (`noprog`: the finding that makes it WARNING still stops a program -- an
  # error finding other than the missing title, which no program waits for)
  reports$noprog <- reports$status %in% "error" & reports$state %in% "warning"
  pr <- checks$problems
  if (is.data.frame(pr) && nrow(pr)) {
    isl <- pr$level %in% "error" & grepl("no `?label:?`?\\b|has no label|no label", pr$message)
    other <- unique(pr$output_id[pr$level %in% "error" & !isl])
    # (only the title's finding: a program can be made)
    reports$noprog <- reports$noprog & !(reports$output_id %in% unique(pr$output_id[isl]) &
                                           !reports$output_id %in% other)
    lab <- pr[pr$level %in% "error" & grepl("no `?label:?`?\\b|has no label|no label", pr$message), , drop = FALSE]
    for (id in unique(lab$output_id)) {
      i <- match(id, reports$output_id)
      if (is.na(i) || !reports$state[i] %in% "warning") next
      t <- .ai_toc_title(path, id)
      note <- if (is.na(t)) "the list of reports has no title for it either: write the report's Description"
              else sprintf("the list of reports' title \"%s\" is filled in when it is copied", t)
      reports$first[i] <- paste0(if (!is.na(reports$first[i])) paste0(reports$first[i], " -- ") else "", note)
    }
  }
  reports
}

# (said of a draft whose check stopped; in the app's words: .ai_reason_words())
.ai_check_stopped_text <- "the check stopped before it was done with this draft: check again"
.ai_not_checked_text <- "Not checked yet."

# The level a report is shown at: its state (6-5-1-8) where the check has
# made one, else its status
.ai_state_of <- function(reports) {
  if (is.null(reports)) return(character())
  as.character(if ("state" %in% names(reports)) reports$state else reports$status)
}

# ---- the last check kept (#1185) -------------------------------------------
# Step 3's check, kept on disk so that it is still there after the app is
# closed and opened again (a long API send): ai/check-last.rds, the
# .ai_collect() list with a signature of the files it read.  It is shown
# only while those files are the same (the drafts, the answers and the
# requests: their md5); a draft changed since, and no check is shown.
.ai_check_keep_file <- function(path) file.path(path, "ai", "check-last.rds")

.ai_check_sig <- function(path) {
  dirs <- file.path(path, "ai", c("spec", "requests", "answers"))
  fs <- unlist(lapply(dirs[dir.exists(dirs)], list.files, recursive = TRUE, full.names = TRUE))
  fs <- sort(fs[!dir.exists(fs)])
  if (!length(fs)) return("")
  paste(substring(fs, nchar(path) + 2L), unname(tools::md5sum(fs)), collapse = "\n")
}

# (written after each check; a failure to write only loses the keeping.  A
# check that stopped is no answer to keep, and the one before it is none now)
.ai_check_keep <- function(path, co) {
  if (is.null(path) || is.null(co) || !dir.exists(file.path(path, "ai"))) return(invisible(FALSE))
  if (.ai_check_stopped_text %in% co$reports$first) {
    unlink(.ai_check_keep_file(path))
    return(invisible(FALSE))
  }
  ok <- tryCatch({
    saveRDS(list(sig = .ai_check_sig(path), collected = co), .ai_check_keep_file(path))
    TRUE
  }, error = function(e) FALSE)
  invisible(ok)
}

# The kept check, `kept = TRUE` in it; NULL when there is none or the files
# changed since
.ai_check_kept <- function(path) {
  if (is.null(path)) return(NULL)
  f <- .ai_check_keep_file(path)
  if (!file.exists(f)) return(NULL)
  x <- tryCatch(readRDS(f), error = function(e) NULL)
  if (!is.list(x) || !is.list(x$collected) || !identical(x$sig, .ai_check_sig(path))) return(NULL)
  co <- x$collected
  co$kept <- TRUE
  co
}

# A problem text with nothing in it (NA, "", or only a colon: a message built
# from empty fields)
.ai_blank <- function(x) is.na(x) | !nzchar(gsub("^[[:space:]:]+$", "", x))

# The level of each report as every screen says it (step 3's table and
# status line, the requests' status, step 4): the collect's status, raised to
# the check's where that finds worse (ERROR over WARNING over OK; the build
# is part of the check, so a draft that reads but cannot be built is an
# ERROR here as in the table's fix text).  A report raised, or at ERROR /
# WARNING with no message, gets its first problem from the check (`part,
# item: message`); with none there, the file it failed in.  `reports` is
# tfl_ai_collect_answers()'s data frame, `checks` .ai_check_drafts()'s.
.ai_merge_levels <- function(reports, checks) {
  if (is.null(reports) || !nrow(reports) || is.null(checks$reports)) return(reports)
  ck <- checks$reports
  pr <- checks$problems
  for (i in seq_len(nrow(reports))) {
    id <- reports$output_id[i]
    k <- match(id, ck$output_id)
    st <- reports$status[i]
    if (!is.na(k)) {
      s2 <- c(OK = "ok", WARNING = "warning", ERROR = "error")[ck$level[k]]
      if (!is.na(s2) && st %in% names(.ai_status_rank) && !identical(st, "no answer") &&
          .ai_status_rank[[s2]] > .ai_status_rank[[st]]) {
        reports$status[i] <- st <- unname(s2)
        reports$first[i] <- NA_character_
        reports$problems_text[i] <- NA_character_
      }
    }
    if (!st %in% c("error", "warning") || !.ai_blank(reports$first[i])) next
    txt <- character()
    if (is.data.frame(pr) && nrow(pr)) {
      p <- pr[pr$level == st & (is.na(pr$output_id) | pr$output_id == id), , drop = FALSE]
      p <- p[!is.na(p$message) & nzchar(p$message), , drop = FALSE]
      txt <- trimws(paste0(ifelse(nzchar(p$item), paste0(p$part, ", ", p$item), p$part), ": ", p$message))
    }
    # (a request's error that names no report: its other reports' first problem)
    if (!length(txt) && "request" %in% names(reports)) {
      sib <- reports$first[reports$request == reports$request[i] & reports$status == st &
                             !.ai_blank(reports$first)]
      if (length(sib)) txt <- sib[1L]
    }
    if (!length(txt)) {
      f <- if (is.na(reports$file[i]) || !nzchar(reports$file[i])) paste0("ai/spec/outputs/", id, ".yml")
           else reports$file[i]
      txt <- sprintf("%s: the %s has no message (see the fix text)", f, toupper(st))
    }
    reports$first[i] <- txt[1L]
    reports$problems_text[i] <- paste(txt, collapse = "\n")
    if (is.na(reports$problems[i]) || reports$problems[i] < length(txt)) reports$problems[i] <- length(txt)
  }
  reports
}

# Step 4's list with the levels of the check laid over it: a report the check
# (the build too) puts at ERROR or WARNING is that in the list, with its first
# problem, as in step 3 (a draft in error is not adopted).  `reports`:
# .ai_collect()'s (merged), NULL before a check.
.ai_list_levels <- function(d, reports) {
  if (is.null(d) || is.null(reports) || !nrow(reports)) return(d)
  rk <- c(.ai_status_rank, draft = 1L, `not answered` = .ai_status_rank[["no answer"]])
  shown <- .ai_state_of(reports)
  if (is.null(d$noprog)) d$noprog <- rep(FALSE, nrow(d))
  for (i in seq_len(nrow(reports))) {
    j <- match(reports$output_id[i], d$output_id)
    s <- shown[i]
    if (!is.na(j)) d$noprog[j] <- isTRUE(reports$noprog[i])
    if (is.na(j) || !s %in% c("warning", "not known", "error")) next
    cur <- as.character(d$status[j])
    if (is.na(cur) || !cur %in% names(rk) || rk[[cur]] < rk[[s]]) {
      d$status[j] <- s
      d$problem[j] <- reports$first[i]
    } else if (identical(cur, s) && .ai_blank(d$problem[j])) {
      d$problem[j] <- reports$first[i]
    }
  }
  d
}

# The drafts checked as the user's three levels say it: ERROR (the SPEC
# does not read: it cannot be copied), WARNING (it reads, no program can be
# made from it yet), OK; what is to confirm apart.  A list: `reports`
# (tflspec::tfl_check_reports(): output_id, level, errors, warnings, notes,
# confirms, confirm) and `fix` (the text for the agent's chat of each ERROR /
# WARNING report, named by output_id, in the study's language); NULL when
# tflspec's check stopped: the drafts are not known then, .ai_add_state()
# (`build`: each draft the checks pass is also built -- its data, ARD and
# table / figure / listing -- and a build that stops is an ERROR like the
# others; a tflspec without tfl_check_spec(build =) checks only)
# (`output_id`: only these drafts, tfl_ai_run()'s reports to build; NULL
# every draft.  `area`: the drafts' folder; NULL the study's report folder,
# as tfl_ai_run() reads a study with no drafts' folder)
.ai_check_drafts <- function(path, build = FALSE, output_id = NULL,
                             area = file.path("ai", "spec", "outputs")) {
  if (!is.null(area)) {
    old <- options(tflspec.outputs_dir = area)
    on.exit(options(old), add = TRUE)
  } else area <- tflspec::.study_path("outputs")
  # the drafts' R first (tfl_ai_check_r(), 6-4-3-1, 6-4-1-4-1): a draft it
  # refuses is not built -- its R is never run -- and its error is its
  # first problem
  refused <- .ai_r_allow_rows(if (dir.exists(file.path(path, area))) file.path(path, area), path)
  refused <- refused[, intersect(c("output_id", "part", "item", "level", "message"), names(refused)),
                     drop = FALSE]
  if (!is.null(output_id)) refused <- refused[refused$output_id %in% output_id, , drop = FALSE]
  can_build <- isTRUE(build) && "build" %in% names(formals(tflspec::tfl_check_spec))
  check <- function(..., ids = output_id) {
    # (whatever stops it -- a file, a package, a fault of the check -- the
    # drafts are not known, and the app goes on; the reason is in the log)
    tryCatch(suppressMessages(suppressWarnings(tflspec::tfl_check_spec(path, output_id = ids, ...))),
             error = function(e) {
               message("tflplanner: the drafts' check: ", conditionMessage(e))
               NULL
             })
  }
  # (what the allowlist accepted is all that goes on: a refused draft is read as text, its
  # refusal and its place are what is said of it, and no check, no build gets it)
  accepted <- NULL
  if (nrow(refused)) {
    ids <- tryCatch(names(tflspec::tfl_read_outputs(path, skip_bad = TRUE)), error = function(e) character())
    if (!is.null(output_id)) ids <- intersect(ids, output_id)
    accepted <- setdiff(ids, refused$output_id)
  }
  probs <- if (!is.null(accepted) && !length(accepted)) {
    structure(refused[0L, , drop = FALSE], ids = character())
  } else if (can_build) check(build = TRUE, ids = accepted %||% output_id) else check(ids = accepted %||% output_id)
  if (is.null(probs)) return(NULL)
  if (nrow(refused)) {
    # (the columns a newer tflspec adds, `settled_by`: blank for these rows)
    for (m in setdiff(names(probs), names(refused))) refused[[m]] <- ""
    probs <- .ai_check_about(rbind(refused[names(probs)], probs), probs)
    rownames(probs) <- NULL
    attr(probs, "ids") <- unique(c(refused$output_id, attr(probs, "ids")))
  }
  # (the fix text, the repairs and each report's first problem are made of
  # these: all go to the agent, so they name no subject, 6-6-4-3-2)
  if ("message" %in% names(probs)) {
    gate <- .ai_gate(path)
    # (a build's message is R's on the data: its quoted values go too; a
    # check of the SPEC quotes the correction, which stays)
    built <- probs$part %in% "build"
    probs$message[built] <- gate(probs$message[built])
    probs$message[!built] <- gate(probs$message[!built], quoted = FALSE, values = FALSE)
  }
  # the rows only the user can settle (tflspec's `settled_by` = "user": the
  # company's own words in the pages' headers, say) are no reason to send a
  # draft back: the levels, the fix texts and the problems are those of the
  # other rows; the marked ones are kept apart, for the person (`settled`)
  sp <- .ai_split_settled(probs)
  probs <- sp$rest
  reports <- tryCatch(tflspec::tfl_check_reports(probs), error = function(e) NULL)
  # (the fix text is what the copy button gives and the mend button sends: the
  # check's "The values there are ..." as the AI may have it, .ai_values_said();
  # the rows and the reports keep the check's own text, for the person's screen)
  sent <- probs
  if (is.data.frame(sent) && "message" %in% names(sent)) sent$message <- .ai_values_said(sent$message, path)
  fix <- tryCatch(tflspec::tfl_check_fix_text(sent, language = .ai_fix_language(path)),
                  error = function(e) character())
  # (the error and warning rows: where each report's first problem is read)
  keep <- c("output_id", "level", "part", "item", "message")
  pb <- if (is.data.frame(probs) && all(keep %in% names(probs)))
    probs[probs$level %in% c("error", "warning"), keep, drop = FALSE]
  list(reports = reports, fix = fix, problems = pb, settled = sp$settled)
}

# `rows` with what the check `of` says beside its rows: the drafts checked,
# their kinds and folder (rbind() and `[` keep it or not, by the rows)
.ai_check_about <- function(rows, of) {
  for (k in c("ids", "kinds", "outputs_dir")) attr(rows, k) <- attr(of, k)
  rows
}

# The check's rows (`probs`, tflspec::tfl_check_spec()'s) in two: `rest`, the
# rows a draft can settle (all of them for a tflspec without the column
# `settled_by`), and `settled`, the error and warning rows marked
# `settled_by` "user" (output_id, part, item, message): what is for the
# person to set
.ai_split_settled <- function(probs) {
  none <- data.frame(output_id = character(), part = character(), item = character(),
                     message = character(), stringsAsFactors = FALSE)
  if (!is.data.frame(probs) || !"settled_by" %in% names(probs)) return(list(rest = probs, settled = none))
  user <- probs$settled_by %in% "user" & probs$level %in% c("error", "warning")
  list(rest = .ai_check_about(probs[!user, , drop = FALSE], probs),
       settled = if (any(user)) unique(probs[user, names(none), drop = FALSE]) else none)
}

# The fix text's language: the study's (study.yml's ai: language), "ja" for
# Japanese, else "en"
.ai_fix_language <- function(path) {
  f <- tflspec::.study_path("study", path)
  y <- if (file.exists(f)) tryCatch(yaml::read_yaml(f), error = function(e) NULL)
  l <- tolower(as.character(y$ai$language %||% "")[1L])
  if (!is.na(l) && l %in% c("ja", "japanese", "jp")) "ja" else "en"
}

# The places a report's SPEC leaves to confirm (tflplanner::tfl_ai_confirm()):
# its drafts' and the adopted ones'; NULL when tflspec cannot say
.ai_confirm <- function(path) {
  d <- tryCatch(tfl_ai_confirm(path, where = "both"), error = function(e) NULL)
  if (!is.data.frame(d)) return(NULL)
  for (k in c("output_id", "where", "item", "why", "file")) {
    if (is.null(d[[k]])) d[[k]] <- rep(NA_character_, nrow(d))
  }
  d
}

# A check's three levels as the user says them (the collect's status):
# ERROR the SPEC does not read; WARNING it reads, no program can be made
# from it yet; OK a program can be made.  "no answer": no draft yet; "not
# known": the check stopped.
.ai_check_level <- function(status) {
  unname(c(ok = "OK", warning = "WARNING", error = "ERROR", `no answer` = "no draft",
           `not known` = "not known")[status])
}

# a request's status: its worst report's (ok < warning < no answer < error);
# NA for a request the check has not seen
.ai_request_status <- function(requests, reports) {
  if (is.null(reports) || !nrow(reports)) return(rep(NA_character_, length(requests)))
  vapply(requests, function(q) {
    s <- .ai_state_of(reports)[reports$request == q]
    if (!length(s)) NA_character_ else s[which.max(.ai_status_rank[s])]
  }, "", USE.NAMES = FALSE)
}

# a request's status as the list says it, in the check's level words:
# "ERROR 1", "OK 3", "no draft"
# (`t` the app's words)
.ai_status_label <- function(requests, reports, t = identity) {
  st <- .ai_request_status(requests, reports)
  vapply(seq_along(requests), function(i) {
    if (is.na(st[i])) return(NA_character_)
    if (identical(st[i], "no answer")) return(t(.ai_check_level(st[i])))
    paste(t(.ai_check_level(st[i])), sum(reports$request == requests[i] & .ai_state_of(reports) == st[i]))
  }, "")
}

# The status line's counts: requests, answers, reports by status
.ai_counts <- function(requests, collected = NULL) {
  r <- collected$reports
  st <- if (is.null(r)) character() else .ai_state_of(r)
  # (each report once, though two requests list it: a conventions request
  # and the report's own -- as step 4's list counts them)
  ids <- function(x) {
    v <- trimws(unlist(strsplit(as.character(x %||% character()), ",", fixed = TRUE)))
    unique(v[!is.na(v) & nzchar(v)])
  }
  reports <- ids(requests$outputs)
  list(requests = nrow(requests), drafts = length(intersect(ids(requests$drafted), reports)),
       reports = length(reports),
       status = vapply(names(.ai_status_rank), function(s) sum(st == s), 0L))
}

# The study read again from its definition files after a check wrote its
# reports (spec/outputs/<id>.yml): the files changed are taken in, which
# records their fingerprints, so that no save sees them as made outside the
# app.  Never over unsaved changes: they would have to be merged (the
# Reload dialog does that), an error of class tflplanner_ai_unsaved here.
.ai_reload_study <- function(study_id, unsaved, home = tflplanner_home()) {
  if (isTRUE(unsaved)) {
    stop(structure(class = c("tflplanner_ai_unsaved", "error", "condition"),
                   list(message = "Save first: the study has unsaved changes.", call = NULL)))
  }
  st <- .read_state(study_id, home)
  if (is.null(st)) stop("No study '", study_id, "' is registered.", call. = FALSE)
  .reload_study(st, home)
}

# ---- step 1: the requests prepared (tfl_ai_prepare()) -----------------------

# the data files of an ADaM folder (their names); NULL for no such folder
.ai_adam_files <- function(dir) {
  dir <- trimws(dir %||% "")
  if (!nzchar(dir) || !dir.exists(dir)) return(NULL)
  sort(list.files(dir, "[.](xpt|sas7bdat|rds)$", ignore.case = TRUE))
}

# The ADaM folder a study's data catalog points to: the folder of its first
# ADaM dataset that is there (a path from the study's folder, or one of its
# own), else the study's data/adam
.ai_adam_default <- function(study) {
  ds <- .study_rows(study$planner, "datasets")
  path <- study$path
  if (!is.null(ds) && nrow(ds) && !is.null(ds$path)) {
    p <- ds$path[!is.na(ds$path) & nzchar(ds$path)]
    # (a path of its own, or from the study's folder: .data_file())
    for (f in .data_file(path, p)) {
      if (file.exists(f)) return(normalizePath(dirname(f), "/"))
    }
  }
  d <- file.path(path, study_layout()[["adam"]])
  if (dir.exists(d)) normalizePath(d, "/") else ""
}

# The sheets of the TOC workbook and of the shell workbooks, their names
# only (readxl::excel_sheets(), not their cells), named as
# tfl_ai_read_shell() names them: a shell workbook's sheet whose name is
# taken already is "<sheet> [<workbook>]".  sheet, book (the file's name),
# toc (in the TOC workbook); none for a file that cannot be read.
.ai_sheet_names <- function(toc = NULL, shells = character()) {
  read <- function(f) {
    if (!is.character(f) || length(f) != 1L || is.na(f) || !file.exists(f)) return(character())
    tryCatch(readxl::excel_sheets(f), error = function(e) character())
  }
  sheet <- read(toc %||% NA_character_)
  out <- data.frame(sheet = sheet, book = rep(basename(toc %||% ""), length(sheet)),
                    toc = rep(TRUE, length(sheet)), stringsAsFactors = FALSE)
  for (f in shells) {
    s <- read(f)
    s <- ifelse(s %in% out$sheet, sprintf("%s [%s]", s, basename(f)), s)
    out <- rbind(out, data.frame(sheet = s, book = rep(basename(f), length(s)),
                                 toc = rep(FALSE, length(s)), stringsAsFactors = FALSE))
  }
  out
}

# The sheets' labels in the lists: with their workbook when there are
# several ("Safety [more.xlsx]" named so already)
.ai_sheet_labels <- function(sheet, book = NULL) {
  if (is.null(book) || length(unique(book)) < 2L) return(sheet)
  ifelse(grepl("\\]$", sheet), sheet, sprintf("%s [%s]", sheet, book))
}

# The requests a dry run would write at another `size`, from its TOC
# (tfl_ai_prepared$toc): its tables in batches (tfl_ai_batches()), each
# figure a request of its own -- as tfl_ai_prepare(dry_run = TRUE) counts
# them.  request, n.
.ai_dry_requests <- function(toc, size) {
  # (the tables: tfl_ai_batches()'s types = "table"; each figure apart)
  b <- if (nrow(toc)) tfl_ai_batches(toc, size = size) else
    data.frame(output_id = character(), batch = character())
  figs <- toc$output_id[toc$type %in% "figure"]
  b <- b[!b$output_id %in% figs, , drop = FALSE]
  bt <- c(unique(b$batch), if (length(figs)) paste0("figure-", seq_along(figs)))
  n <- c(as.integer(table(factor(b$batch, unique(b$batch)))), rep(1L, length(figs)))
  # (one report a request: named after it, as tfl_ai_write_requests() does)
  if (isTRUE(as.integer(size) == 1L)) bt <- .ai_one_names(c(b$output_id, figs))
  data.frame(request = bt, n = n, stringsAsFactors = FALSE)
}

# The requests' names when each holds one report (size = 1): the report's number (t.15.1.5.1), what a file name cannot
# hold made "-", a name twice made unique ("-1") -- the tables', then the
# figures', in order
.ai_one_names <- function(ids) {
  x <- trimws(as.character(ids))
  y <- gsub("^-+|-+$", "", gsub("[^A-Za-z0-9._-]+", "-", x))
  make.unique(ifelse(grepl("^[A-Za-z0-9._-]+$", x), x, y), sep = "-")
}

# Said when what the read was for has changed (the workbooks, their sheets)
.ai_stale_msg <- "The workbook or its sheets changed: press \"Read and check\" again to count the requests."

# The reports a request holds by default: one for a coding agent (it
# answers, checks and fixes each report in turn), tflspec's 3 for a chat
.ai_size_default <- function(mode = "chat") if (identical(mode, "agent")) 1 else 3

# The ADaM folder put in step 1's field: the open study's
# (.ai_adam_default()); for a new study (`study` NULL),
# studies_root/<new_id>/data/adam when it is there; else "" (never another
# study's folder)
.ai_adam_auto <- function(study = NULL, new_id = "", root = studies_root()) {
  if (!is.null(study)) return(.ai_adam_default(study))
  id <- trimws(as.character(new_id %||% ""))
  if (length(id) != 1L || is.na(id) || !nzchar(id) || grepl("[/\\\\]", id) ||
      id %in% c(".", "..")) {
    return("")
  }
  d <- file.path(root, id, study_layout()[["adam"]])
  if (dir.exists(d)) normalizePath(d, "/") else ""
}

# Why a new study cannot be made under `root` with this id, or NULL (`t`
# the app's words)
.ai_new_study_problem <- function(id, root = studies_root(), home = tflplanner_home(),
                                  t = identity) {
  id <- trimws(id %||% "")
  if (!nzchar(id)) return(t("Give the study an ID."))
  if (!grepl("^[A-Za-z0-9][A-Za-z0-9._-]*$", id)) {
    return(t("Use letters, digits, '.', '_' or '-' only (e.g. ABC-101)."))
  }
  if (id %in% list_studies(home)$study_id) return(t("A study with this ID is already registered."))
  path <- tryCatch(.study_path(root, id), error = function(e) e)
  if (inherits(path, "error")) return(.error_view(conditionMessage(path), t))
  # (a folder with no study.yml yet -- the ADaM put in its data/adam first --
  # becomes the study; one that is a study is registered instead)
  if (file.exists(tflspec::.study_path("study", path))) {
    return(sprintf(t("A folder %s is already there: choose another ID, or register that folder (Study > Register a folder)."),
                   path))
  }
  NULL
}

# Whether the file `path` is inside the study folder `dir` (any depth)
.ai_in_study <- function(path, dir) {
  if (!dir.exists(dir) || !file.exists(path)) return(FALSE)
  d <- sub("/+$", "", normalizePath(dir, "/"))
  startsWith(tolower(normalizePath(path, "/")), paste0(tolower(d), "/"))
}

# An ADaM folder inside the study folder, written relative to it
# (`data/adam`): the study's files then hold no path of this computer, so
# the folder copied elsewhere still finds its data (tflspec reads a relative
# `adam` from `dir`); a folder outside stays absolute.
.ai_adam_in_study <- function(adam, dir) {
  d <- sub("/+$", "", normalizePath(dir, "/", mustWork = FALSE))
  a <- sub("/+$", "", adam)
  inside <- startsWith(tolower(a), paste0(tolower(d), "/"))
  if (inside) substring(a, nchar(d) + 2L) else adam
}

# tfl_ai_prepare() as the screen calls it: no printing, the ADaM folder
# absolute.  `args`: toc_sheet, sheets, size, language, workbook,
# instructions, max_chars, datasets, max_levels, adam_summary, mode, templates, add,
# overwrite (NULL ones left out); `shells` the shell workbooks apart from
# the TOC's.
.ai_prepare <- function(dir, toc, adam, args = list(), dry_run = TRUE, study_id = NULL,
                        title = NULL, shells = NULL) {
  adam <- normalizePath(trimws(adam), "/", mustWork = FALSE)
  if (!dir.exists(adam)) stop(sprintf("No ADaM folder %s.", adam), call. = FALSE)
  adam <- .ai_adam_in_study(adam, dir)
  a <- c(list(dir = dir, toc = toc, adam = adam, dry_run = dry_run, quiet = TRUE),
         if (!is.null(study_id)) list(study_id = study_id),
         if (!is.null(title) && nzchar(title)) list(title = title),
         if (length(shells)) list(shells = unname(shells)),
         Filter(Negate(is.null), args),
         if (!isTRUE(dry_run) && is.null(args$area)) list(area = TRUE))
  # (the AI's drafts in their area, ai/spec/outputs, always -- for a study
  # with reports of its own too, whose files the AI must not write over;
  # step 4 lists the drafts and adopts them into spec/outputs)
  # (add = TRUE, overwrite = TRUE: the requests asked again alone -- the
  # study's own files and the agent's are kept)
  # (a dry run on a folder not made yet: its path is not there to normalize)
  # (a study answered before: its drafts put apart first, adopted as they are)
  if (!isTRUE(dry_run)) .ai_ensure_area(dir)
  # (6-2-3-4-4: the lists on the screen are the whole ones, also when the
  # requests are added to those there)
  was <- options(tflplanner.ai_whole_lists = TRUE)
  on.exit(options(was), add = TRUE)
  suppressWarnings(do.call(tfl_ai_prepare, a))
}

# The reports of a dry run already asked for in the study's requests
# (add): output_id, request
.ai_already_asked <- function(path, ids) {
  r <- if (is.null(path)) NULL else tryCatch(tfl_ai_requests(path), error = function(e) NULL)
  none <- data.frame(output_id = character(), request = character(), stringsAsFactors = FALSE)
  if (is.null(r) || !nrow(r)) return(none)
  asked <- strsplit(r$outputs, ", ", fixed = TRUE)
  had <- data.frame(output_id = unlist(asked), request = rep(r$request, lengths(asked)),
                    stringsAsFactors = FALSE)
  had[had$output_id %in% ids, , drop = FALSE]
}

# Whether an error of tfl_ai_prepare(add = TRUE) is a report asked for
# already (asked again with overwrite = TRUE)
.ai_is_asked_again <- function(msg) grepl("already asked for", msg, fixed = TRUE)

# A workbook chosen with Browse... for a study (`dir`, its folder): inside
# the study, its own path; outside it, copied into the study's docs/ (made
# when missing) and the copy's path -- the study then holds what it is read
# from.  No study folder yet (`dir` NULL or missing): the path as it is.
# A copy of another file of that name already in docs/ stops.
.ai_book_into_docs <- function(f, dir) {
  if (is.null(dir) || !nzchar(dir) || !dir.exists(dir) || !file.exists(f)) return(f)
  if (.ai_in_study(f, dir)) return(normalizePath(f, "/"))
  to <- file.path(dir, "docs", basename(f))
  if (file.exists(to)) {
    same <- identical(unname(tools::md5sum(f)), unname(tools::md5sum(to)))
    if (same) return(normalizePath(to, "/"))
    stop(sprintf(paste0("The study's docs/ has another %s already: rename one, or choose the one in docs/. ",
                        "To replace it, put the new file over docs/%s."),
                 basename(f), basename(f)), call. = FALSE)
  }
  dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
  if (!isTRUE(file.copy(f, to))) {
    stop(sprintf("Could not copy %s into %s: is it open in another program (Excel)?",
                 basename(f), dirname(to)), call. = FALSE)
  }
  normalizePath(to, "/")
}

# The TOC / SHELL workbook kept in the study (docs/<its name>, where
# Browse... puts one too: .ai_book_into_docs()): what was read.  Gives the
# copy's path.  A workbook already inside the study folder (its docs/, say)
# is not copied: its own path (tflspec writes it from the study folder).
# Another file of that name already in docs/ stops, as for Browse....
.ai_keep_toc <- function(dir, toc, name = basename(toc)) {
  msg <- .ai_toc_problem(toc)
  if (!is.null(msg)) stop(msg, call. = FALSE)
  if (.ai_in_study(toc, dir)) return(normalizePath(toc, "/"))
  to <- file.path(dir, "docs", basename(name))
  if (identical(normalizePath(toc, "/", mustWork = FALSE),
                normalizePath(to, "/", mustWork = FALSE))) return(to)
  if (file.exists(to)) {
    if (identical(unname(tools::md5sum(toc)), unname(tools::md5sum(to)))) return(to)
    stop(sprintf(paste0("The study's docs/ has another %s already: rename one, or choose the one in docs/. ",
                        "To replace it, put the new file over docs/%s."),
                 basename(name), basename(name)), call. = FALSE)
  }
  dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
  if (!isTRUE(suppressWarnings(file.copy(toc, to)))) {
    stop(sprintf("Could not copy %s to %s: is it open in another program (Excel)?", name, to),
         call. = FALSE)
  }
  to
}

# Why the TOC / SHELL workbook at `path` cannot be read, or NULL (`t` the
# app's words): no such file, not a workbook, or not readable (open in a
# program that locks it)
.ai_toc_problem <- function(path, t = identity) {
  path <- trimws(path %||% "")
  if (!nzchar(path)) return(t("Choose the TOC / SHELL workbook first."))
  if (!file.exists(path) || dir.exists(path)) return(sprintf(t("No file %s."), path))
  if (!grepl("[.]xls[xm]$", path, ignore.case = TRUE)) {
    return(t("The TOC / SHELL workbook is an .xlsx or .xlsm file."))
  }
  ok <- tryCatch({
    con <- file(path, "rb")
    on.exit(close(con))
    length(readBin(con, "raw", 4L)) == 4L
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (!ok) return(sprintf(t("%s cannot be read: is it open in another program (Excel)?"), path))
  NULL
}

# The shell workbooks kept in the study (ai/<their names>), as the TOC's:
# `shells` a list of list(path, name).  Gives the copies' paths.
.ai_keep_shells <- function(dir, shells) {
  vapply(shells, function(s) .ai_keep_toc(dir, s$path, s$name), "", USE.NAMES = FALSE)
}

# The requests written into a study open in the app (its study.yml and
# spec/ kept): the workbooks copied into docs/ first.  The tfl_ai_prepared.
.ai_write_requests <- function(path, toc, toc_name, adam, args = list(), shells = list()) {
  toc <- .ai_keep_toc(path, toc, toc_name)
  .ai_prepare(path, toc, adam, args, dry_run = FALSE, shells = .ai_keep_shells(path, shells))
}

# A new study made from the TOC and the ADaM folder, in this order: the
# study's copy of its `series` (canon 11-24: chosen when the study is made),
# first, so that the requests and the agent's files describe that series
# (its page, its cells), not tflspec's own; then tfl_ai_prepare() writes
# study.yml, spec/data.yml, spec/defaults.yml and the requests
# (create_study() first would leave no data.yml: its study.yml would stop
# tfl_ai_study_init()); then register_study().  Gives list(study, prepared).
.ai_new_study <- function(id, toc, toc_name, adam, args = list(), title = NULL,
                          root = studies_root(), home = tflplanner_home(), shells = list(),
                          series) {
  msg <- .ai_new_study_problem(id, root, home)
  if (!is.null(msg)) stop(msg, call. = FALSE)
  series <- .check_series(series)
  id <- trimws(id)
  dir <- .study_path(root, id)
  # what the folder held before (its data/adam put there first): kept when
  # making the study fails; only what this call wrote is taken away
  before <- if (dir.exists(dir)) list.files(dir, all.files = TRUE, no.. = TRUE) else NULL
  p <- tryCatch({
    toc <- .ai_keep_toc(dir, toc, toc_name)
    .study_series_copy(dir, series)
    .ai_prepare(dir, toc, adam, args, dry_run = FALSE, study_id = id, title = title,
                shells = .ai_keep_shells(dir, shells))
  }, error = function(e) {
    # nothing half made is left behind -- but what was there stays
    if (is.null(before)) {
      unlink(dir, recursive = TRUE)
    } else {
      made <- setdiff(list.files(dir, all.files = TRUE, no.. = TRUE), before)
      unlink(file.path(dir, made), recursive = TRUE)
    }
    stop(e)
  })
  list(study = register_study(dir, home = home), prepared = p)
}

# ---- the computer's own dialogs (Browse...) ----------------------------------

# Whether a dialog to choose a folder or a file can be opened: on Windows
# (utils::choose.dir() / choose.files()), else with tcltk.  A server sets
# options(tflplanner.file_dialog = FALSE): the dialog would open on the
# server, not before the user.  Loading tcltk on a machine with no display
# warns ("no DISPLAY variable so Tk is not available") though it loads: the
# warning is dropped here, a UI is built on such a machine all the same.
.ai_dialog_ok <- function() {
  if (isFALSE(getOption("tflplanner.file_dialog", TRUE))) return(FALSE)
  .Platform$OS.type == "windows" ||
    (isTRUE(capabilities("tcltk")) &&
       suppressWarnings(requireNamespace("tcltk", quietly = TRUE)))
}

# Where Browse... opens (a folder, "/" separated; "" when none is there):
# the folder of the path already given; else of the other files step 1
# has (`also`, the last first: the AI sample's inputs/, the TOC chosen just
# before); else the study's folder (the open study's, or for a new one
# studies_root/<ID> when it is there, else studies_root, else the home) --
# its data/adam for the ADaM folder, its docs for the files, when there
.ai_browse_start <- function(kind = c("adam", "toc", "shells", "adam_spec", "refs"), field = "",
                             study_dir = NULL, root = studies_root(), new_id = "", also = character(),
                             home = tflplanner_home()) {
  kind <- match.arg(kind)
  here <- function(d) {
    d <- as.character(d)
    length(d) == 1L && !is.na(d) && nzchar(d) && dir.exists(d)
  }
  done <- function(d) normalizePath(d, "/", mustWork = FALSE)
  paths <- function(x) {
    x <- trimws(unlist(strsplit(as.character(unlist(x) %||% ""), "\n", fixed = TRUE)))
    gsub('^"|"$', "", x[!is.na(x) & nzchar(x)])
  }
  for (g in rev(c(paths(also), paths(field)))) {
    if (here(g)) return(done(g))
    if (file.exists(g) && here(dirname(g))) return(done(dirname(g)))
  }
  id <- trimws(new_id %||% "")
  study <- if (here(study_dir)) {
    study_dir
  } else if (length(id) == 1L && !is.na(id) && nzchar(id) && !grepl("[/\\\\]", id) &&
             here(file.path(root, id))) {
    file.path(root, id)
  } else if (here(root)) {
    root
  } else if (here(home)) {
    return(done(home))
  }
  if (is.null(study)) return("")
  sub <- file.path(study, if (identical(kind, "adam")) study_layout()[["adam"]] else "docs")
  done(if (here(sub)) sub else study)
}

# What a file dialog is given to open in `start`: a file, itself; a folder,
# on Windows the folder's mask ("C:\\dir\\*.*", see ?choose.files), with
# tcltk a name in it (tk_choose.files() opens at its dirname())
.ai_file_default <- function(start, windows = .Platform$OS.type == "windows") {
  start <- as.character(start %||% "")
  if (length(start) != 1L || is.na(start) || !nzchar(start)) return("")
  if (dir.exists(start)) {
    if (windows) paste0(normalizePath(start, "\\", mustWork = FALSE), "\\*.*") else
      file.path(start, "*.xlsx")
  } else if (file.exists(start)) {
    if (windows) normalizePath(start, "\\", mustWork = FALSE) else start
  } else {
    ""
  }
}

# A folder / a file chosen in the dialog (its path, "/" separated), NA when
# cancelled.  The dialog holds the app's R session while it is open (a
# local app's one user waits on it anyway).  The tests put their own chooser
# in options(tflplanner.choose_dir = , tflplanner.choose_file = ).
.ai_choose_dir <- function(default = "") {
  f <- getOption("tflplanner.choose_dir")
  out <- if (is.function(f)) f(default) else if (.Platform$OS.type == "windows") {
    # (in front of the browser: R/ai_dialog_win.R; else utils's)
    .ps_dialog("dir", default, "ADaM folder") %||% .ai_dialog_try(
    # (Windows only: looked up, not named, for the check on other systems)
    getExportedValue("utils", "choose.dir")(default = if (dir.exists(default)) {
      normalizePath(default, "\\", mustWork = FALSE)
    } else "",
                                            caption = "ADaM folder"))
  } else {
    tcltk::tk_choose.dir(default = default, caption = "ADaM folder")
  }
  .ai_chosen(out)
}

.ai_choose_file <- function(default = "") {
  f <- getOption("tflplanner.choose_file")
  out <- if (is.function(f)) f(default) else if (.Platform$OS.type == "windows") {
    filters <- rbind(c("Excel workbook (*.xlsx, *.xlsm)", "*.xlsx;*.xlsm"), c("All files (*.*)", "*.*"))
    .ps_dialog("file", default, "TOC / SHELL workbook") %||% .ai_dialog_try(
      getExportedValue("utils", "choose.files")(default = .ai_file_default(default),
                                                caption = "TOC / SHELL workbook",
                                                multi = FALSE, filters = filters))
  } else {
    tcltk::tk_choose.files(default = .ai_file_default(default), caption = "TOC / SHELL workbook", multi = FALSE,
                           filters = matrix(c("Excel workbook", ".xlsx", "Excel workbook", ".xlsm"),
                                            ncol = 2, byrow = TRUE))
  }
  .ai_chosen(out)
}

# The ADaM spec chosen in the dialog: a P21 Spec workbook or a define.xml.
# `caption` the dialog's title (translated by the caller); `xls` TRUE: an
# .xls workbook may be chosen too ([Data] -> ADaM levels reads one)
.ai_choose_adam_spec <- function(default = "", caption = "ADaM spec (P21 Spec workbook or define.xml)",
                                 xls = FALSE) {
  f <- getOption("tflplanner.choose_file")
  ext <- c(if (xls) "xls", "xlsx", "xml")
  pat <- paste0("*.", ext, collapse = ";")
  out <- if (is.function(f)) f(default) else if (.Platform$OS.type == "windows") {
    filters <- rbind(c(sprintf("%s (%s)", caption, gsub(";", ", ", pat, fixed = TRUE)), pat),
                     c("All files (*.*)", "*.*"))
    .ps_dialog("file", default, caption,
               filter = sprintf("%s (%s)|%s|All files (*.*)|*.*", caption, pat, pat)) %||%
      .ai_dialog_try(getExportedValue("utils", "choose.files")(default = .ai_file_default(default),
                                                               caption = caption, multi = FALSE,
                                                               filters = filters))
  } else {
    tcltk::tk_choose.files(default = .ai_file_default(default), caption = caption, multi = FALSE,
                           filters = matrix(c(rep("ADaM spec", length(ext)), paste0(".", ext)),
                                            ncol = 2))
  }
  .ai_chosen(out)
}

# The ADaM spec field as tfl_ai_prepare()'s argument: a workbook as
# adam_spec, an .xml as define; empty, none.  A problem with the path: its
# message (`t` translating), else NULL -- .ai_adam_spec_problem()
.ai_adam_spec_args <- function(field) {
  f <- gsub('^"|"$', "", trimws(as.character(field %||% "")))
  if (length(f) != 1L || is.na(f) || !nzchar(f)) return(list())
  f <- normalizePath(f, "/", mustWork = FALSE)
  if (grepl("[.]xml$", f, ignore.case = TRUE)) list(define = f) else list(adam_spec = f)
}
.ai_adam_spec_problem <- function(field, t = identity) {
  a <- .ai_adam_spec_args(field)
  if (!length(a)) return(NULL)
  f <- a[[1L]]
  if (!grepl("[.](xlsx|xml)$", f, ignore.case = TRUE)) {
    return(t("The ADaM spec is a P21 Spec workbook (.xlsx) or a define.xml."))
  }
  if (!file.exists(f)) return(sprintf(t("No ADaM spec %s."), f))
  NULL
}

# Shell workbooks chosen in the dialog (several), their paths; none when
# cancelled
.ai_choose_files <- function(default = "") {
  f <- getOption("tflplanner.choose_files")
  out <- if (is.function(f)) f(default) else if (.Platform$OS.type == "windows") {
    filters <- rbind(c("Excel workbook (*.xlsx, *.xlsm)", "*.xlsx;*.xlsm"), c("All files (*.*)", "*.*"))
    .ps_dialog("file", default, "Shell workbooks", multi = TRUE) %||% .ai_dialog_try(
      getExportedValue("utils", "choose.files")(default = .ai_file_default(default),
                                                caption = "Shell workbooks",
                                                multi = TRUE, filters = filters))
  } else {
    tcltk::tk_choose.files(default = .ai_file_default(default), caption = "Shell workbooks", multi = TRUE,
                           filters = matrix(c("Excel workbook", ".xlsx", "Excel workbook", ".xlsm"),
                                            ncol = 2, byrow = TRUE))
  }
  out <- as.character(out)
  out <- out[!is.na(out) & nzchar(out)]
  normalizePath(out, "/", mustWork = FALSE)
}

# Reference files chosen in the dialog (any kind, several): their paths;
# none when cancelled
.ai_choose_refs <- function(default = "") {
  f <- getOption("tflplanner.choose_refs")
  out <- if (is.function(f)) f(default) else if (.Platform$OS.type == "windows") {
    .ps_dialog("file", default, "References", multi = TRUE, filter = "All files (*.*)|*.*") %||%
      .ai_dialog_try(getExportedValue("utils", "choose.files")(default = .ai_file_default(default),
                                                               caption = "References", multi = TRUE))
  } else {
    .ai_dialog_try(tcltk::tk_choose.files(default = .ai_file_default(default), caption = "References",
                                          multi = TRUE))
  }
  out <- as.character(out)
  out <- out[!is.na(out) & nzchar(out)]
  normalizePath(out, "/", mustWork = FALSE)
}

# The documents a study already has, as step 1's references before any request
# is written: those in its docs/ -- not the workbooks (the TOC, the shells, the
# ADaM spec: step 1 has fields for them, and a data guide is added by hand) nor
# a define.xml -- and the documents an earlier version put into ai/docs/ (a
# SAP the study came with, say), not the text made from one (sap.md beside
# sap.docx), which the requests write themselves.  Their paths ("/"
# separated); none when there is no such folder
.ai_docs_in_study <- function(dir) {
  if (is.null(dir)) return(character())
  list_in <- function(d) if (dir.exists(d)) list.files(d, full.names = FALSE) else character()
  docs <- list_in(file.path(dir, "docs"))
  ext <- tolower(tools::file_ext(docs))
  docs <- docs[ext %in% names(.ai_doc_formats()) & !ext %in% c("xlsx", "xlsm", "xls") &
                 !grepl("^define.*[.]xml$", docs, ignore.case = TRUE)]
  f <- list_in(file.path(dir, "ai", "docs"))
  stem <- tools::file_path_sans_ext(f)
  ext <- tolower(tools::file_ext(f))
  # (a .md written from a document of the same name -- there or in docs/ --: its text;
  # a copy of one in docs/)
  conv <- setdiff(.ai_doc_exts(), "md")
  from <- c(stem[ext %in% conv], tools::file_path_sans_ext(docs)[tolower(tools::file_ext(docs)) %in% conv])
  made <- ext == "md" & stem %in% from
  f <- f[!made & !f %in% docs]
  out <- c(if (length(docs)) file.path(dir, "docs", docs), if (length(f)) file.path(dir, "ai", "docs", f))
  if (!length(out)) return(character())
  normalizePath(out, "/", mustWork = FALSE)
}

# 6-2-3-4-5-1: how many of the person's documents go with the requests -- those
# the last writing of the requests was given, their text in ai/docs/ (what a
# send takes along, .ai_api_docs()) -- as the status line says it.  In the
# warning colour when the study has documents and none goes.
.ai_refs_count <- function(dir) {
  f <- unique(sub("^ai/", "", as.character(.ai_agent_inputs_read(dir)$docs)))
  sum(file.exists(file.path(dir, "ai", f)) & tolower(tools::file_ext(f)) %in% names(.ai_doc_formats()))
}
.ai_refs_said <- function(dir, t) {
  n <- tryCatch(.ai_refs_count(dir), error = function(e) 0L)
  if (n) return(shiny::span(class = "ai-refs-n", sprintf(t("references %d"), n)))
  shiny::span(class = paste("ai-refs-n", if (length(.ai_docs_in_study(dir))) "text-warning-emphasis fw-bold"), t("references: none"))
}

# A dialog of utils (or tcltk) that could not open: said so, with what to
# do instead
.ai_dialog_try <- function(expr) {
  tryCatch(expr, error = function(e) {
    stop("The computer's dialog cannot be opened here: paste the path into the field instead.",
         call. = FALSE)
  })
}

.ai_chosen <- function(x) {
  x <- as.character(x)
  if (length(x) != 1L || is.na(x) || !nzchar(x)) return(NA_character_)
  normalizePath(x, "/", mustWork = FALSE)
}

# ---- the coding agent -------------------------------------------------------

# The agent's prompt, one for the whole study, as tfl_ai_prepare() gives it
# (its `agent_prompt`): ai/agent_prompt.md, which it writes too; a plain one
# when there is none (a study of an older tflspec), its paths from the study
# folder
.aitab_agent_prompt <- function(path) {
  f <- file.path(path, "ai", "agent_prompt.md")
  if (file.exists(f)) {
    txt <- tryCatch(.aitab_read_text(f), error = function(e) NULL)
    if (!is.null(txt)) return(sub("\n+$", "", txt))
  }
  paste0("Follow ai/AGENTS.md. Do every request of ai/requests/index.md, in its order: ",
         "ask me here what you cannot decide, then write each report's SPEC draft as ",
         "ai/spec/outputs/<id>.yml. When I say \"continue\", go on from where you stopped.")
}

# A study whose AI drafts are still written into spec/outputs (prepared
# before the drafts had their own folder, or a study with reports of its
# own): its drafts put apart, ai/spec/outputs (tflplanner::tfl_ai_migrate();
# the study's files kept, as adopted), before answers are checked or run.R
# runs -- so neither writes over a report the person changed
.ai_ensure_area <- function(path) {
  if (is.null(path) || dir.exists(file.path(path, "ai", "spec", "outputs"))) return(invisible(FALSE))
  if (!dir.exists(file.path(path, "ai"))) return(invisible(FALSE))
  tryCatch(tfl_ai_migrate(path), error = function(e) {
    message("tflplanner: the AI's drafts not put apart: ", conditionMessage(e))
  })
  invisible(TRUE)
}

# ---- the review depth (study.yml's ai: review) -------------------------------
# How deep the agent checks what it built, a level a kind of report: "none"
# (the agent does not build that kind), 0 (the check), 1 (+ the program),
# 2 (+ the facts), 3 (+ the output).  Held here as the select's text:
# "none", "0" ... "3".

.ai_review_kinds <- c("figure", "table", "listing")
.ai_review_default <- c(figure = "3", table = "2", listing = "1")

# One level as the select's text; NA when it is not one
.ai_review_level <- function(v) {
  v <- unlist(v)[1L]
  if (is.null(v) || is.na(v)) return(NA_character_)
  if (isFALSE(v) || (is.character(v) && tolower(trimws(v)) %in% c("none", "off", "no"))) return("none")
  n <- suppressWarnings(as.integer(v))
  if (is.na(n) || !n %in% 0:3) NA_character_ else as.character(n)
}

# The levels a yml file says (its ai: review: a value for every kind, or a
# list of kinds); a kind it does not say is NA
.ai_review_file <- function(f) {
  none <- stats::setNames(rep(NA_character_, 3L), .ai_review_kinds)
  y <- tryCatch(yaml::read_yaml(f), error = function(e) NULL)
  r <- if (is.list(y)) y$ai$review else NULL
  if (is.null(r)) return(none)
  if (!is.list(r)) r <- stats::setNames(rep(list(r), 3L), .ai_review_kinds)
  vapply(.ai_review_kinds, function(k) {
    if (is.null(r[[k]])) NA_character_ else .ai_review_level(r[[k]])
  }, "")
}

# The company standard's levels (its settings ai_review_figure, _table,
# _listing); a kind it does not say, or says wrongly, has the default
.ai_review_company <- function(std = company_standards()) {
  vapply(.ai_review_kinds, function(k) {
    v <- .ai_review_level(.std_setting(paste0("ai_review_", k), NA_character_, std = std))
    if (is.na(v)) .ai_review_default[[k]] else v
  }, "")
}

# A study's levels as tflspec reads them: study.yml, over spec/defaults.yml,
# over the company standard, over the default
.ai_review_read <- function(path) {
  out <- .ai_review_company()
  if (is.null(path)) return(out)
  for (f in tflspec::.study_path(c("defaults", "study"), path)) {
    if (!file.exists(f)) next
    v <- .ai_review_file(f)
    out[!is.na(v)] <- v[!is.na(v)]
  }
  out
}

# The levels written into study.yml's ai: review (the three kinds), every
# other line of the file as it is (.yml_set_key(): its tags and comments
# kept).  `levels`: figure, table, listing as the select's text.
.aitab_review_write <- function(path, levels) {
  f <- tflspec::.study_path("study", path)
  review <- stats::setNames(lapply(.ai_review_kinds, function(k) {
    v <- levels[[k]]
    if (identical(v, "none")) "none" else as.integer(v)
  }), .ai_review_kinds)
  .study_yml_write(.yml_set_key(.study_yml_lines(f), "review", review, under = "ai"), f)
}

# The agent's AGENTS.md written again with the study's settings now:
# tflplanner::tfl_ai_refresh_agents() fills it from study.yml and the inputs
# recorded when the requests were written.  FALSE when the study has no
# AGENTS.md yet, or the installed tflspec does not have the function.
.ai_agent_refresh <- function(path) {
  if (!file.exists(file.path(path, "ai", "AGENTS.md"))) return(FALSE)
  tfl_ai_refresh_agents(path)
  TRUE
}

# The levels set for a study: written into study.yml, the agent's files made
# again.  The levels already there: nothing written.
.ai_review_set <- function(path, levels) {
  levels <- levels[.ai_review_kinds]
  if (identical(unname(.ai_review_read(path)), unname(unlist(levels)))) return(FALSE)
  .aitab_review_write(path, levels)
  .ai_agent_refresh(path)
  TRUE
}

# ---- how the agent works through the requests (study.yml's ai: run) ----------
# "one" (the default, recommended): one request at a time, then it asks what
# next; "batch": every request with defaults, all questions once at the end.

.ai_run_default <- "one"
.ai_run_values <- c("one", "batch")

# One value as the select's text; NA when it is not one
.ai_run_value <- function(v) {
  v <- unlist(v)[1L]
  if (is.null(v) || is.na(v) || !is.character(v)) return(NA_character_)
  v <- tolower(trimws(v))
  if (v %in% .ai_run_values) v else NA_character_
}

# What a yml file says (its ai: run); NA when it says none
.ai_run_file <- function(f) {
  y <- tryCatch(yaml::read_yaml(f), error = function(e) NULL)
  if (!is.list(y) || !is.list(y$ai)) return(NA_character_)
  .ai_run_value(y$ai$run)
}

# A study's value as tflspec reads it: study.yml, over spec/defaults.yml, over
# the default
.ai_run_read <- function(path) {
  out <- .ai_run_default
  if (is.null(path)) return(out)
  for (f in tflspec::.study_path(c("defaults", "study"), path)) {
    if (!file.exists(f)) next
    v <- .ai_run_file(f)
    if (!is.na(v)) out <- v
  }
  out
}

# The value written into study.yml's ai: run, every other line of the file
# as it is (.yml_set_key(): its tags and comments kept)
.ai_run_write <- function(path, value) {
  f <- tflspec::.study_path("study", path)
  .study_yml_write(.yml_set_key(.study_yml_lines(f), "run", value, under = "ai"), f)
}

# The value set for a study: written into study.yml, the agent's files made
# again.  The value already there: nothing written.
.ai_run_set <- function(path, value) {
  value <- .ai_run_value(value)
  if (is.na(value) || identical(.ai_run_read(path), value)) return(FALSE)
  .ai_run_write(path, value)
  .ai_agent_refresh(path)
  TRUE
}

# ---- step 1's settings kept with the study (ai/step1.yml, #512) ---------------
# After a restart everything in step 1 had to be typed again.  tflplanner
# keeps what step 1 holds in the study's ai/step1.yml (a file it owns; the
# report numbers stay in tflspec's ai/sheet_numbers.csv, not here):
#   toc, toc_sheet, shells, adam, adam_spec, docs, language, templates,
#   agent_reads, agent_max_reads, sheets, sheet_roles
# A path inside the study folder is stored relative to it (the study copied
# elsewhere finds its files), any other absolute.  `sheet_roles` is the
# roles as the person corrected them, keyed by sheet name.

.ai_step1_file <- function(dir) file.path(dir, "ai", "step1.yml")

# Whether `p` is an absolute path (a drive, a leading / or ~)
.ai_is_abs <- function(p) grepl("^([A-Za-z]:|[/~])", p)

# The paths `p` as stored: relative to the study folder `dir` when inside it,
# else as given (slashes forward, quotes and blanks off).  Empty ones are left out.
.ai_path_store <- function(p, dir) {
  p <- trimws(gsub("\\", "/", as.character(p), fixed = TRUE))
  p <- gsub('^"|"$', "", p)
  p <- p[!is.na(p) & nzchar(p)]
  d <- sub("/+$", "", .ai_norm_path(dir))
  vapply(p, function(x) {
    if (!.ai_is_abs(x)) return(x)
    # (a file not there yet too: named as its folder is)
    n <- .ai_norm_path(path.expand(x))
    if (startsWith(tolower(n), paste0(tolower(d), "/"))) substring(n, nchar(d) + 2L) else x
  }, "", USE.NAMES = FALSE)
}

# The paths stored read back: a relative one is taken from the study folder
.ai_path_resolve <- function(p, dir) {
  p <- as.character(unlist(p))
  p <- p[!is.na(p) & nzchar(p)]
  vapply(p, function(x) {
    if (.ai_is_abs(x)) x else normalizePath(file.path(dir, x), "/", mustWork = FALSE)
  }, "", USE.NAMES = FALSE)
}

# Where a workbook of the TOC / shells ends up kept in the study `dir`
# (.ai_keep_toc(): inside the study, its own path; else its copy in docs/).
# When that copy is not there yet but the workbook `path` is (the requests
# are not written yet), the path as given; an upload has only a temporary
# path, so its copy's: it is there once the requests are written.
.ai_kept_path <- function(path, name = basename(path), dir, upload = FALSE) {
  copy <- file.path(dir, "docs", basename(name))
  if (!upload && .ai_in_study(path, dir)) return(normalizePath(path, "/"))
  if (file.exists(copy) || upload || !nzchar(path)) return(copy)
  path
}

# Step 1's settings `x` (a list with the fields above, paths absolute or as
# typed; NULL ones left out) written into the study `dir`'s ai/step1.yml.
# Gives the file.
.ai_step1_write <- function(dir, x) {
  f <- .ai_step1_file(dir)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  one <- function(v) if (is.null(v) || !length(v) || is.na(v[1L])) NULL else v[[1L]]
  many <- function(v) as.list(as.character(unlist(v)))
  paths <- function(v) many(.ai_path_store(v, dir))
  roles <- x$sheet_roles
  y <- list(
    toc = one(if (length(x$toc)) .ai_path_store(x$toc[1L], dir)),
    toc_sheet = one(x$toc_sheet),
    shells = paths(x$shells),
    adam = one(if (length(x$adam)) .ai_path_store(x$adam[1L], dir)),
    adam_spec = one(if (length(x$adam_spec)) .ai_path_store(x$adam_spec[1L], dir)),
    docs = paths(x$docs),
    language = one(x$language),
    templates = if (is.null(x$templates)) NULL else isTRUE(x$templates),
    agent_reads = many(x$agent_reads),
    agent_max_reads = if (is.null(one(x$agent_max_reads))) NULL else as.integer(one(x$agent_max_reads)),
    max_levels = if (is.null(one(x$max_levels))) NULL else as.integer(one(x$max_levels)),
    sheets = many(x$sheets),
    # (only a choice: a file without it has all the ADaM's datasets)
    datasets = if (length(x$datasets)) many(x$datasets),
    sheet_roles = if (length(roles)) as.list(stats::setNames(as.character(roles), names(roles))) else list())
  y <- y[!vapply(y, is.null, TRUE)]
  yaml::write_yaml(y, f)
  invisible(f)
}

# The settings kept for the study `dir`: a list of the fields (paths absolute;
# an absent field NULL for a single value, empty for several), or NULL when
# there is no file or it cannot be read.
.ai_step1_read <- function(dir) {
  f <- .ai_step1_file(dir)
  if (!file.exists(f)) return(NULL)
  y <- tryCatch(yaml::read_yaml(f), error = function(e) {
    message("tflplanner: ", f, " cannot be read: ", conditionMessage(e))
    NULL
  })
  if (!is.list(y)) return(NULL)
  one <- function(v) if (is.null(v) || !length(v)) NULL else as.character(v[[1L]])
  many <- function(v) as.character(unlist(v))
  roles <- unlist(y$sheet_roles)
  list(
    toc = one(.ai_path_resolve(y$toc, dir)),
    toc_sheet = one(y$toc_sheet),
    shells = .ai_path_resolve(y$shells, dir),
    adam = one(.ai_path_resolve(y$adam, dir)),
    adam_spec = one(.ai_path_resolve(y$adam_spec, dir)),
    docs = .ai_path_resolve(y$docs, dir),
    language = one(y$language),
    templates = if (is.null(y$templates)) NULL else isTRUE(y$templates),
    agent_reads = many(y$agent_reads),
    agent_max_reads = if (is.null(y$agent_max_reads)) NULL else as.integer(y$agent_max_reads),
    max_levels = if (is.null(y$max_levels)) NULL else as.integer(y$max_levels),
    sheets = many(y$sheets),
    datasets = many(y$datasets),
    sheet_roles = if (length(roles)) stats::setNames(as.character(roles), names(roles)))
}

# Step 1 as tflspec kept it in the study's ai/prepare.yml (the last call that
# wrote the requests; tfl_ai_prepare_settings(), tflspec#708), in the shape
# .ai_step1_read() gives, except that a field the file does not have is NULL
# (the screen keeps its default).  Gives list(x, error): `x` NULL when there is
# no file, or this tflspec has no such function; `error` the message when the
# file could not be read (damaged, or a newer version of the format); `time`
# when the file was written (its `written`, else its modified time).
.ai_step1_prepared <- function(dir) {
  s <- tryCatch(tfl_ai_prepare_settings(dir), error = function(e) e)
  if (inherits(s, "error")) return(list(x = NULL, error = conditionMessage(s)))
  if (is.null(s)) return(list(x = NULL, error = NULL))
  time <- suppressWarnings(as.POSIXct(attr(s, "written"), format = "%Y-%m-%d %H:%M:%S"))
  if (length(time) != 1L || is.na(time)) time <- file.mtime(attr(s, "file"))
  one <- function(v) if (is.null(v) || !length(v)) NULL else as.character(v[[1L]])
  many <- function(v) if (is.null(v)) NULL else as.character(unlist(v))
  list(x = list(
    toc = one(s$toc), toc_sheet = one(s$toc_sheet), shells = many(s$shells),
    adam = one(s$adam), adam_spec = one(s$adam_spec %||% s$define), docs = many(s$docs),
    language = one(s$language), templates = if (is.null(s$templates)) NULL else isTRUE(s$templates),
    agent_reads = many(s$agent_reads),
    agent_max_reads = if (is.null(s$agent_max_reads)) NULL else as.integer(s$agent_max_reads),
    max_levels = if (is.null(s$max_levels)) NULL else as.integer(s$max_levels),
    sheets = many(s$sheets),
    datasets = many(s$datasets),
    sheet_roles = if (length(s$sheet_roles)) s$sheet_roles), error = NULL, time = time)
}

# The sheet roles kept (named by sheet) taken to the sheets `sheets` the
# workbooks have now: the roles of the sheets of that name, and the names
# kept for sheets that are gone.  Gives list(roles, gone).
.ai_step1_roles <- function(saved, sheets) {
  has <- names(saved) %in% sheets
  list(roles = if (any(has)) saved[has], gone = names(saved)[!has])
}

# ---- step 3: what the agent assumed and left to confirm ---------------------

# A report's `ai:` block as step 3's row shows it: the items to confirm
# first, as a block of their own (a warning-coloured left border), then the
# assumptions under their own heading.  `asm`: the draft's `ai: assumptions`
# (a list); `cf`: the report's rows of the collect's `confirm` (a data
# frame, or NULL); `adopted`: the report is in the study (its place to
# confirm opens in the builder).  No confirm items: no block.
.ai_notes_block <- function(asm, cf, id, adopted, ns_prefix, t) {
  txt <- function(x) if (is.null(x)) "" else paste(as.character(unlist(x)), collapse = " ")
  asm <- asm %||% list()
  has_cf <- !is.null(cf) && nrow(cf) > 0L
  shiny::div(
    class = "ms-2",
    if (has_cf) shiny::div(
      class = "ai-confirm-block border-start border-warning border-4 ps-2 mb-2",
      shiny::div(class = "fw-bold mt-1 text-warning-emphasis",
                 paste0("\u26a0 ", t("To confirm"), " (ai: confirm)")),
      shiny::tags$ul(class = "mb-1", lapply(seq_len(nrow(cf)), function(i) shiny::tags$li(
        shiny::span(class = "text-muted", cf$where[i] %||% ""), " ", shiny::code(cf$item[i] %||% ""), " ",
        cf$why[i] %||% "", " ",
        if (adopted) shiny::tags$button(
          type = "button", class = "btn btn-sm btn-outline-primary py-0 ai-open",
          `data-ns` = ns_prefix, `data-id` = id,
          `data-item` = if (identical(cf$where[i], "content")) cf$item[i] else "",
          t("Open in Make a report"))
        else shiny::span(class = "text-muted", t("Copy it into the study first (step 4)")))))),
    if (length(asm)) shiny::div(
      class = "ai-assumption-block",
      shiny::div(class = "fw-bold mt-1", paste0(t("What the agent assumed"), " (ai: assumptions)")),
      shiny::tags$ul(class = "mb-1", lapply(asm, function(a) shiny::tags$li(
        shiny::span(class = "text-muted", txt(a$where)), " ", shiny::code(txt(a$item)), " ",
        txt(a$assumption),
        if (length(a$from)) shiny::span(class = "badge text-bg-info ms-1",
                                        sprintf(t("from %s"), txt(a$from))))))),
    if (!length(asm) && !has_cf)
      shiny::div(class = "text-muted", t("Nothing assumed, nothing to confirm.")))
}
