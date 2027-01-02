# ============================================================================
#  A draft written anew by a send: the copy before, the changes made since
#  the AI wrote it, and whether they are still there (spec 6-6-1-2-5,
#  6-6-1-2-6, 6-6-1-2-7)
# ============================================================================
#
#  ai/.backup/<stamp>-<request>/    the drafts a send replaced, at their paths
#    under the study; ai/api/written/<id>.yml beside them as it was
#  ai/api/written/<id>.yml          the draft as the last send of its request
#    wrote it.  What differs from it in the draft is a change made since: by
#    hand, by a mending (`fix`), in the talk
#  ai/api/passed/<request>.rds     the drafts that passed, while a review's
#    reply may replace them
#  ai/api/rewritten/<id>.yml        the changes a send did not keep, until
#    they are back, or the person takes the new draft as it is

.ai_api_written_file <- function(study_dir, id) file.path(study_dir, "ai", "api", "written", paste0(id, ".yml"))
.ai_api_rewritten_file <- function(study_dir, id) file.path(study_dir, "ai", "api", "rewritten", paste0(id, ".yml"))

.ai_copy_to <- function(from, to) {
  dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
  if (!file.copy(from, to, overwrite = TRUE, copy.date = TRUE)) stop("Could not write ", to, ".", call. = FALSE)
  invisible(to)
}

# The draft as the AI last wrote it (a file; NULL when it is not known): the
# state kept after the send, else (a send of before 6-6-1-2-5) the last
# reply's in the logs
.ai_api_written <- function(study_dir, id, request) {
  f <- .ai_api_written_file(study_dir, id)
  if (file.exists(f)) return(f)
  for (log in rev(list.dirs(file.path(study_dir, "ai", "api", "logs"), recursive = FALSE))) {
    if (!is.null(.ai_api_job_read(log)$fix$id)) next
    r <- list.files(log, full.names = TRUE)
    r <- r[startsWith(basename(r), paste0(request, "-round")) & endsWith(r, "-reply.txt")]
    r <- r[order(as.integer(sub("^.*-round([0-9]+)-reply[.]txt$", "\\1", r)), decreasing = TRUE)]
    for (x in r) {
      files <- .ai_api_files(.aitab_read_text(x))
      k <- which(sub("^(\\./)?(ai/)?", "", files$path) == paste0("spec/outputs/", id, ".yml"))
      if (!length(k)) next
      out <- tempfile("written-", fileext = ".yml")
      writeLines(enc2utf8(files$text[k[length(k)]]), out, useBytes = TRUE)
      return(out)
    }
  }
  NULL
}

.ai_paths_or_null <- function(f) if (!is.null(f) && file.exists(f)) tryCatch(.ai_yaml_paths(f), error = function(e) NULL)

# What differs in the draft file `new` from the draft file `old`: where,
# change, now, new; NULL when `new` is no YAML
.ai_draft_diff <- function(old, new) {
  n <- .ai_paths_or_null(new)
  if (!length(n)) return(NULL)
  o <- .ai_paths_or_null(old) %||% character()
  keys <- union(names(o), names(n))
  o <- unname(o[keys])
  n <- unname(n[keys])
  keep <- is.na(o) | is.na(n) | o != n
  data.frame(where = keys[keep], change = ifelse(is.na(o), "added", ifelse(is.na(n), "removed", "changed"))[keep],
             now = o[keep], new = n[keep], stringsAsFactors = FALSE)
}

# The changes in a report's draft since the AI wrote it (`mine`: as it is
# now, NA where it was taken out; `ai`: as the AI had it); its notes (`ai:`)
# are not counted.  NULL: none, or not known
.ai_api_mends <- function(study_dir, id, request) {
  f <- .ai_api_fix_draft(study_dir, id)
  was <- .ai_api_written(study_dir, id, request)
  if (is.null(was) || !file.exists(f) || is.null(.ai_paths_or_null(was))) return(NULL)
  d <- .ai_draft_diff(was, f)
  d <- d[!grepl("^ai([.[]|$)", d$where), , drop = FALSE]
  if (is.null(d) || !nrow(d)) return(NULL)
  data.frame(where = d$where, change = d$change, mine = d$new, ai = d$now, stringsAsFactors = FALSE)
}

# Before a reply's files are written: a copy of each draft they replace, one
# folder a send.  `own`: the md5 of the drafts this send wrote itself (no
# copy of those, nor of a draft the reply gives as it is).  Gives, by
# report, the copy's path and the changes in it
.ai_api_drafts_keep <- function(study_dir, files, ids, request, own = character()) {
  out <- list()
  to <- NULL
  for (id in ids) {
    f <- .ai_api_fix_draft(study_dir, id)
    k <- which(vapply(files$path, function(p) identical(.ai_api_path(p, ids)[["path"]], paste0("spec/outputs/", id, ".yml")), NA))
    if (!length(k) || !file.exists(f) || identical(unname(tools::md5sum(f)), unname(own[id]))) next
    lines <- function(x) strsplit(sub("[[:space:]]+$", "", gsub("\r", "", x, fixed = TRUE)), "\n", fixed = TRUE)[[1L]]
    if (identical(lines(enc2utf8(files$text[k[length(k)]])), lines(enc2utf8(.aitab_read_text(f))))) next
    if (is.null(to)) to <- .ai_api_backup_dir(study_dir, request)
    rel <- file.path(to, "ai", "spec", "outputs", paste0(id, ".yml"))
    .ai_copy_to(f, file.path(study_dir, rel))
    w <- .ai_api_written_file(study_dir, id)
    if (file.exists(w)) .ai_copy_to(w, file.path(study_dir, to, "ai", "api", "written", basename(w)))
    # (one changed while the send ran: what is the AI's in it is not known)
    m <- if (is.na(own[id])) .ai_api_mends(study_dir, id, request)
    # (all of them noted already now, `open`: should the PC go off before
    # .ai_api_drafts_after(), tfl_ai_api_rewritten() compares them itself)
    if (!is.null(m)) .ai_api_rewritten_put(study_dir, id, request, rel, m, open = TRUE)
    out[[id]] <- list(path = rel, mends = m)
  }
  if (!is.null(to)) message("  The draft before is kept in ", to, "/.")
  out
}

.ai_api_rewritten_put <- function(study_dir, id, request, kept, m, open = FALSE) {
  .ai_api_ask_write(.ai_api_rewritten_file(study_dir, id), c(
    list(at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), request = request, kept = kept), if (open) list(open = TRUE),
    list(rows = lapply(seq_len(nrow(m)), function(i) Filter(Negate(is.na), as.list(m[i, ]))))))
}

.ai_api_backup_dir <- function(study_dir, request) {
  base <- file.path("ai", ".backup", paste(c(format(Sys.time(), "%Y%m%d-%H%M%S"), request), collapse = "-"))
  to <- base
  i <- 1L
  while (dir.exists(file.path(study_dir, to))) to <- paste0(base, "-", i <- i + 1L)
  to
}

# After a send (also one that stopped): the changes made before that are
# not in the drafts `ids` it wrote (6-6-1-2-7).  `kept` as
# .ai_api_drafts_keep() gives it.  A mending (`fix`) is itself a change since
# the AI wrote the draft, and may change a place that was changed before: of
# those only the ones that went back to the AI's own are told
.ai_api_drafts_after <- function(study_dir, ids, kept, request, fix = FALSE) {
  for (id in ids) {
    f <- .ai_api_fix_draft(study_dir, id)
    if (!file.exists(f)) next
    m <- kept[[id]]$mends
    if (!is.null(m)) {
      now <- .ai_paths_or_null(f)
      m$now <- unname(now[m$where])
      m <- m[if (fix) .ai_same(m$now, m$ai) else !.ai_same(m$now, m$mine), , drop = FALSE]
      if (nrow(m)) .ai_api_rewritten_put(study_dir, id, request, kept[[id]]$path, m) else
        unlink(.ai_api_rewritten_file(study_dir, id))
    }
  }
}

# The drafts `ids` as this send has them now noted as the AI's own, at once
# when they are written or put back: a send that is stopped (its process
# ends, the PC goes off) has noted them too, and a change a person makes
# while the send goes on is not taken for the AI's
.ai_api_written_note <- function(study_dir, ids) {
  for (id in ids) .ai_copy_to(.ai_api_fix_draft(study_dir, id), .ai_api_written_file(study_dir, id))
}

# The drafts that had passed the check, on disk while a review's reply may
# replace them (6-6-4-3): a send whose process ends in between gives them
# back all the same, .ai_api_passed_back().  `snap`, `own`, `hand` as
# .ai_api_restore() takes them; `fix`: the send mends a draft
.ai_api_passed_file <- function(study_dir, request) file.path(study_dir, "ai", "api", "passed", paste0(request, ".rds"))
.ai_api_passed_put <- function(study_dir, request, snap, own, hand, fix) {
  f <- .ai_api_passed_file(study_dir, request)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  names(snap) <- sub("[.]yml$", "", basename(names(snap)))
  # (whole or not at all: the process may end while it is written)
  tmp <- paste0(f, ".new")
  saveRDS(list(snap = snap, own = own, hand = hand, fix = fix, pid = Sys.getpid(),
               created = format(.proc_created(Sys.getpid()), digits = 15)), tmp)
  if (!file.rename(tmp, f)) stop("Could not write ", f, ".", call. = FALSE)
}

# ... given back, of each send whose process is gone (`ended`: or has just
# been ended): a draft as that send wrote it last, never one a person has
# changed since.  The ids put back
.ai_api_passed_back <- function(study_dir, ended = FALSE) {
  back <- character()
  for (f in list.files(file.path(study_dir, "ai", "api", "passed"), "[.]rds$", full.names = TRUE)) {
    x <- tryCatch(readRDS(f), error = function(e) NULL)
    if (is.null(x)) next
    if (!ended && .ai_api_job_alive(x)) next
    snap <- x$snap
    names(snap) <- .ai_api_fix_draft(study_dir, names(snap))
    ids <- .ai_api_restore(study_dir, snap, x$own, x$hand)
    if (!isTRUE(x$fix)) .ai_api_written_note(study_dir, ids)
    unlink(f)
    back <- c(back, ids)
  }
  if (length(back)) {
    message("The send ended before its review's changes were checked: the drafts that had passed were put back (",
            paste(back, collapse = ", "), ").")
  }
  invisible(back)
}
.ai_same <- function(a, b) (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)

# The present drafts of a request, for its send (6-6-1-2-6): NULL when it has
# none yet
.ai_api_again_text <- function(study_dir, request) {
  ai <- file.path(study_dir, "ai")
  ids <- .ai_api_request_ids(study_dir)[[request]]
  ids <- ids[file.exists(.ai_api_fix_draft(study_dir, ids))]
  if (!length(ids)) return(NULL)
  mends <- unlist(lapply(ids, function(id) {
    m <- .ai_api_mends(study_dir, id, request)
    if (!is.null(m)) sprintf("- %s, %s: %s", id, m$where, ifelse(is.na(m$mine), "(taken out)", m$mine))
  }))
  paste(c(.ai_prompt_file("again"), "\n=== THE PRESENT DRAFTS ===",
          unlist(lapply(ids, function(id) .ai_api_file_block(ai, file.path("spec", "outputs", paste0(id, ".yml"))))),
          if (length(mends)) c("=== CHANGED SINCE YOU WROTE THEM: KEEP ===", .ai_gate(study_dir)(mends, quoted = FALSE))),
        collapse = "\n")
}

# The drafts a send of `requests` writes anew, those with changes first:
# output_id, request, changes (how many)
.ai_api_again_list <- function(study_dir, requests) {
  ids <- .ai_api_request_ids(study_dir)[requests]
  d <- do.call(rbind, lapply(names(ids), function(r) {
    k <- ids[[r]][file.exists(.ai_api_fix_draft(study_dir, ids[[r]]))]
    if (length(k)) data.frame(output_id = k, request = r, changes = vapply(k, function(id) NROW(.ai_api_mends(study_dir, id, r)), 0L),
                              stringsAsFactors = FALSE)
  }))
  if (is.null(d)) return(data.frame(output_id = character(), request = character(), changes = integer()))
  d <- d[order(-d$changes, method = "radix"), , drop = FALSE]
  rownames(d) <- NULL
  d
}

#' Changes in a draft that a send did not keep
#'
#' A send writes its request's drafts anew.  The present drafts go along with
#' it, with the changes made in them since the AI wrote them (by hand, by a
#' mending, in the talk with the AI), and the AI is asked to keep these.
#' Whether it did is not left to the AI: after the send the changes are
#' looked for in the new drafts, and `tfl_ai_api_rewritten()` lists those
#' that are not there.  A change that is back, however it came back, is not
#' listed.  `tfl_ai_api_draft_back()` puts the draft before back in its place
#' -- the new one is kept in `ai/.backup/` -- and checks it, or, with `back =
#' FALSE`, takes the new draft as it is.
#'
#' The draft before does not have the answers the send was made for.
#'
#' @param study_dir The study folder.
#' @param output_id One report's id.
#' @param back `TRUE`: the draft before is put back; `FALSE`: the new one
#'   stays, and its changes are listed no more.
#' @return `tfl_ai_api_rewritten()`: a data frame, a row a place:
#'   `output_id`, `at` (when the send ended), `request`, `where`, `change`
#'   (`"added"`, `"removed"`, `"changed"`: what had been done there), `mine`
#'   (as it was before the send), `now`, `kept` (the draft before, a path in
#'   the study).  `tfl_ai_api_draft_back()`: invisibly, the check's level of
#'   the report (`"OK"`, `"WARNING"`, `"ERROR"`); `NA` with `back = FALSE`.
#' @seealso [tfl_ai_api_start()]
#' @examples
#' \dontrun{
#' tfl_ai_api_rewritten("study")
#' tfl_ai_api_draft_back("study", "14.3.4.2")
#' }
#' @export
tfl_ai_api_rewritten <- function(study_dir) {
  none <- data.frame(output_id = character(), at = character(), request = character(), where = character(), change = character(),
                     mine = character(), now = character(), kept = character(), stringsAsFactors = FALSE)
  fs <- list.files(file.path(study_dir, "ai", "api", "rewritten"), "[.]yml$", full.names = TRUE)
  out <- lapply(fs, function(f) {
    id <- sub("[.]yml$", "", basename(f))
    x <- .ai_api_ask_read(f)
    if (isTRUE(x$open) && any(tfl_ai_api_jobs(study_dir)$state == "running")) return(NULL)
    now <- .ai_paths_or_null(.ai_api_fix_draft(study_dir, id))
    if (is.null(x) || !length(x$rows)) return(NULL)
    one <- function(k) vapply(x$rows, function(r) as.character(r[[k]] %||% NA_character_), "")
    d <- data.frame(output_id = id, at = as.character(x$at), request = as.character(x$request), where = one("where"),
                    change = one("change"), mine = one("mine"), now = NA_character_, kept = as.character(x$kept),
                    stringsAsFactors = FALSE)
    if (!is.null(now)) d$now <- unname(now[d$where])
    d[!.ai_same(d$now, d$mine), , drop = FALSE]
  })
  out <- do.call(rbind, c(list(none), out))
  rownames(out) <- NULL
  out
}

#' @rdname tfl_ai_api_rewritten
#' @export
tfl_ai_api_draft_back <- function(study_dir, output_id, back = TRUE) {
  f <- .ai_api_rewritten_file(study_dir, output_id)
  x <- .ai_api_ask_read(f)
  if (is.null(x)) .ai_api_stop("No send left out a change of ", output_id, ".")
  if (!isTRUE(back)) {
    unlink(f)
    return(invisible(NA_character_))
  }
  j <- tfl_ai_api_jobs(study_dir)
  if (any(j$state == "running")) .ai_api_stop("A send is going on: put the draft back when it has ended.")
  old <- file.path(study_dir, x$kept)
  if (!file.exists(old)) .ai_api_stop("The draft before is not there any more: ", x$kept, ".")
  now <- .ai_api_fix_draft(study_dir, output_id)
  if (file.exists(now)) {
    .ai_copy_to(now, file.path(study_dir, .ai_api_backup_dir(study_dir, x$request), "ai", "spec", "outputs", basename(now)))
  }
  .ai_copy_to(old, now)
  # (and what the AI had written then: the changes count from there again)
  w <- file.path(sub("/ai/spec/outputs$", "", dirname(old)), "ai", "api", "written", basename(old))
  if (file.exists(w)) .ai_copy_to(w, .ai_api_written_file(study_dir, output_id)) else
    unlink(.ai_api_written_file(study_dir, output_id))
  unlink(f)
  invisible(.ai_check_level(.ai_state_of(.ai_check_again(study_dir, output_id))))
}

# One report checked and built again, and the kept check brought up to it
# (step 3 shows the same), the others as they were known; the report's row of it
.ai_check_again <- function(study_dir, id) {
  f <- .ai_check_keep_file(study_dir)
  co <- if (file.exists(f)) tryCatch(readRDS(f)$collected, error = function(e) NULL)
  if (!is.list(co)) co <- list(checks = list())
  fresh <- suppressMessages(tfl_ai_collect_answers(study_dir))
  new <- .ai_check_drafts(study_dir, build = TRUE, output_id = id)
  old <- co$checks
  put <- function(a, b) {
    if (is.null(a)) return(b)
    a <- a[!a$output_id %in% id, , drop = FALSE]
    if (is.null(b)) a else rbind(a, b[b$output_id %in% id, names(a), drop = FALSE])
  }
  ck <- list(reports = put(old$reports, new$reports),
             fix = c(old$fix[!names(old$fix) %in% id], new$fix[names(new$fix) %in% id]),
             problems = put(old$problems, new$problems), settled = put(old$settled, new$settled))
  co[names(fresh)] <- fresh
  co$time <- Sys.time()
  co$confirm <- .ai_confirm(study_dir)
  co$checks <- ck
  co$reports <- .ai_add_state(study_dir, .ai_merge_levels(fresh$reports, ck), ck, checked = id)
  .ai_check_keep(study_dir, co)
  co$reports[match(id, co$reports$output_id), ]
}
