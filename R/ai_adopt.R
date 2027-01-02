# ============================================================================
#  The AI's drafts apart, adopted into the study by a person (10/25)
# ----------------------------------------------------------------------------
#  The flow: the agent drafts the report files, the person answers its
#  questions and asks for corrections, the agent rewrites the drafts -- two
#  or three rounds -- and a finished draft is ADOPTED into the study's own
#  report files.  So the drafts live apart: `ai/spec/outputs/` (written by
#  every collection), built into `ai/output/` by run.R; the study's
#  `spec/outputs/` holds what was adopted, which the AI never writes over.
#  A study is in this form once `ai/spec/outputs/` is there
#  (tfl_ai_migrate()); one without it works as before.
# ============================================================================

# The AI's drafts' folder, relative to the study folder; NULL: the study
# keeps its drafts in spec/outputs (the form before)
.ai_area <- function(study_dir) {
  a <- file.path("ai", "spec", "outputs")
  if (dir.exists(file.path(study_dir, a))) a else NULL
}

# The options under which the AI's drafts are the study's report files
# (read, checked, built): NULL when the study has no drafts' folder
.ai_area_options <- function(study_dir) {
  a <- .ai_area(study_dir)
  if (is.null(a)) return(NULL)
  options(tflspec.outputs_dir = a)
}

.ai_adopted_file <- function(study_dir) file.path(study_dir, "ai", "adopted.csv")

.ai_adopted_read <- function(study_dir) {
  f <- .ai_adopted_file(study_dir)
  empty <- data.frame(output_id = character(), adopted = character(), md5 = character(),
                      stringsAsFactors = FALSE)
  if (!file.exists(f)) return(empty)
  x <- tryCatch(tflspec::.csv_read(f, stringsAsFactors = FALSE, colClasses = "character"),
                error = function(e) empty)
  x[intersect(names(empty), names(x))]
}

#' Adopt the AI's drafts into the study's report files
#'
#' The AI drafts a study's report files apart from the study's own (in a
#' study with `ai/spec/outputs/`, [tfl_ai_migrate()]): every collection
#' ([tfl_ai_collect_answers()], `run.R`) writes the drafts there and builds
#' them into `ai/output/`.  A draft the person finds finished is adopted:
#' copied to `spec/outputs/`, where the study's lists, programs and runs
#' read it, and the AI never writes over it.  Adopting again after the AI
#' redrafted a report replaces the adopted file only with `overwrite =
#' TRUE` -- a person may have changed it since.
#'
#' A draft that has no column widths (it went through neither
#' [tfl_ai_collect_answers()] nor `run.R`) gets tflspec's first, as
#' [tfl_fill_widths()] writes them -- into the draft, so that the adopted
#' file is the draft -- with their assumption; a report that has its widths
#' is adopted as it is.  Where they cannot be filled, the report is adopted
#' without, and a message says so.
#'
#' A draft that does not read -- its YAML cannot be read as a report file --
#' is never copied, and never written over a study file: it is skipped
#' (`skipped (error)`), the other drafts are adopted, and one message names
#' each skipped report with its first error.  A draft that reads is copied
#' whatever the check found in it (an unknown template, analysis set or
#' variable: step 3 says WARNING, "reads, no program can be made yet"); the
#' check's record and the files' times do not decide it.  When every draft
#' asked for has an error, nothing is copied (and it is not an R error).
#' A report with no draft (a request never answered) is `no draft`, quietly.
#'
#' Before anything is copied, each draft's R is checked for the functions an
#' AI-written draft may use ([tfl_ai_check_r()], the list
#' in `ai/AGENTS.md`): a draft that calls another is never copied, its
#' status `refused` (with `dry_run` too), the function and the place of the
#' R in `problem`, and a message names it.
#'
#' @param study_dir The study folder.
#' @param outputs The reports to adopt (their ids); `NULL`, every draft.
#' @param overwrite `TRUE` to write over a report already adopted (or
#'   written by hand) that differs from its draft.
#' A report adopted that the study's `spec/toc.yml` does not list (a part
#' the AI wrote, a report it named otherwise) gets an entry there -- after
#' its number's, else at the end -- so the study's report list shows it.
#'
#' @param dry_run `TRUE` to copy nothing and say what adopting would do:
#'   `status` `new` (no study file yet), `replace` (the study's file differs
#'   from the draft: adopting writes over it, with `overwrite = TRUE`),
#'   `same`, `no draft`, `refused` -- for a screen's question before it
#'   adopts.
#' @return A data frame, one row a report: `output_id`, `status`
#'   (`adopted`, `same` -- the study's file is the draft already --, `kept`
#'   -- the study's file differs and was left, pass `overwrite = TRUE` --,
#'   `skipped (error)` -- the draft has an error and was not copied; the
#'   error is in `problem` --, `refused` -- the draft's R calls a function a
#'   draft may not; not copied --, `no draft`), `file` (the study's file;
#'   `NA` for `skipped (error)`, `refused` and `no draft`), `problem` (the
#'   draft's first error for `skipped (error)`; for `refused`, each function
#'   and the place of its R; else `NA`), `toc` (`added`: its entry was
#'   added to `spec/toc.yml`; with `dry_run`, `add`), `title` and `label`
#'   (a draft with no `label:` of its own: `filled`, and `label` the title the
#'   list of reports (`spec/toc.yml`) gave it, written as the draft's and the
#'   study's `label:`; or `missing`, the list has none either, copied without
#'   -- the Check shows the ERROR --; a draft's own label is never touched,
#'   `NA`).  The adoptions are recorded in
#'   `ai/adopted.csv` (the report, when, the draft's md5).
#' @seealso [tfl_ai_migrate()], [tfl_ai_collect_answers()]
#' @export
tfl_ai_adopt <- function(study_dir, outputs = NULL, overwrite = FALSE, dry_run = FALSE) {
  a <- .ai_area(study_dir)
  if (is.null(a)) {
    tflspec::.ard_stop(sprintf(paste0("tfl_ai_adopt(): %s keeps the AI's drafts in spec/outputs (no ",
                             "ai/spec/outputs): they are the study's already. tfl_ai_migrate() ",
                             "puts them apart."), study_dir))
  }
  # (the list of reports first: one that cannot be read stops the adoption before anything is copied)
  in_toc <- .ai_toc_ids(study_dir)
  drafts <- list.files(file.path(study_dir, a), "[.]ya?ml$", full.names = TRUE)
  ids <- tools::file_path_sans_ext(basename(drafts))
  want <- outputs %||% ids
  # (a draft that does not read is not adopted: it would make the study
  # unreadable; nor one whose R calls a function a draft may not, before
  # anything reads it further, 6-5-1-2.  One function says it, 6-5-1-8: the
  # same step 3 and step 4 show)
  stt <- .ai_draft_state(study_dir, a, want)
  bad <- stats::setNames(stt$why[stt$kind %in% "unreadable"], stt$output_id[stt$kind %in% "unreadable"])
  refused <- stats::setNames(stt$why[stt$kind %in% "refused"], stt$output_id[stt$kind %in% "refused"])
  bad <- c(bad, refused)
  want_ok <- setdiff(want, names(bad))
  dest_dir <- file.path(tflspec::.spec_dir(study_dir), "outputs")
  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
  # (a draft with no `label:`: the list of reports' title, else none)
  titles <- .ai_label_plan(study_dir, drafts[match(want_ok, ids)], want_ok)
  # (a draft about to be adopted that has no widths gets tflspec's first,
  # written into the draft: the study's file is then the draft, as when the
  # draft went through tfl_ai_collect_answers() or tfl_ai_run())
  if (!isTRUE(dry_run)) {
    src_of <- drafts[match(want_ok, ids)]
    dest_of <- file.path(dest_dir, paste0(want_ok, ".yml"))
    todo <- !is.na(src_of) & (!file.exists(dest_of) | isTRUE(overwrite))
    both <- todo & file.exists(dest_of)
    todo[both] <- unname(tools::md5sum(src_of[both])) != unname(tools::md5sum(dest_of[both]))
    if (any(todo)) {
      .ai_adopt_overall(study_dir, a, want_ok[todo])
      .ai_adopt_widths(study_dir, a, want_ok[todo])
    }
    .ai_label_write(src_of[todo], want_ok[todo], titles)
  }
  log <- .ai_adopted_read(study_dir)
  rows <- lapply(want, function(id) {
    src <- drafts[match(id, ids)]
    dest <- file.path(dest_dir, paste0(id, ".yml"))
    rel <- file.path(tflspec::.study_path("outputs"), paste0(id, ".yml"))
    if (is.na(src)) return(data.frame(output_id = id, status = "no draft", file = NA_character_))
    if (id %in% names(refused)) {
      return(data.frame(output_id = id, status = "refused", file = NA_character_))
    }
    if (id %in% names(bad)) {
      return(data.frame(output_id = id, status = "skipped (error)", file = NA_character_))
    }
    md5 <- unname(tools::md5sum(src))
    if (isTRUE(dry_run)) {
      st <- if (!file.exists(dest)) "new" else
        if (identical(unname(tools::md5sum(dest)), md5)) "same" else "replace"
      return(data.frame(output_id = id, status = st, file = rel))
    }
    if (file.exists(dest)) {
      if (identical(unname(tools::md5sum(dest)), md5)) {
        return(data.frame(output_id = id, status = "same", file = rel))
      }
      if (!isTRUE(overwrite)) return(data.frame(output_id = id, status = "kept", file = rel))
    }
    .file_copy_safe(src, dest)
    log <<- rbind(log[log$output_id != id, , drop = FALSE],
                  data.frame(output_id = id, adopted = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                             md5 = md5, stringsAsFactors = FALSE))
    data.frame(output_id = id, status = "adopted", file = rel)
  })
  out <- do.call(rbind, c(list(data.frame(output_id = character(), status = character(),
                                          file = character())), rows))
  rownames(out) <- NULL
  out$problem <- unname(bad[out$output_id])
  # (the title of a draft with no label: only for a draft that is copied)
  k <- out$status %in% c("adopted", "new", "replace")
  out$title <- ifelse(k, attr(titles, "state")[out$output_id], NA_character_)
  out$label <- ifelse(k & out$title %in% "filled", unname(titles[out$output_id]), NA_character_)
  out <- out[c("output_id", "status", "file", "problem", "title", "label")]
  # (the report list shows what spec/toc.yml lists: a report adopted that
  # it does not -- a part, a report the AI named -- gets its entry)
  if (isTRUE(dry_run)) {
    out$toc <- ifelse(out$status %in% c("new", "replace", "same") & !out$output_id %in% in_toc,
                      "add", NA_character_)
    return(out)
  }
  added <- .ai_toc_add(study_dir, out$output_id[out$status == "adopted" &
                                                  !out$output_id %in% in_toc])
  out$toc <- ifelse(out$output_id %in% added, "added", NA_character_)
  tflspec::.csv_write(log, .ai_adopted_file(study_dir))
  rownames(out) <- NULL
  filled <- out[out$title %in% "filled" & !is.na(out$title), , drop = FALSE]
  if (nrow(filled)) {
    message(sprintf("tfl_ai_adopt(): %s had no `label:`; the title from the list of reports was filled in: %s.",
                    if (nrow(filled) == 1L) "a draft" else sprintf("%d drafts", nrow(filled)),
                    paste(sprintf("%s: \"%s\"", filled$output_id, filled$label), collapse = "; ")))
  }
  nolab <- out$output_id[out$title %in% "missing" & !is.na(out$title)]
  if (length(nolab)) {
    message(sprintf(paste0("tfl_ai_adopt(): %s has no `label:` and the list of reports has no title for it either; ",
                           "copied without. The Check shows the ERROR: write the report's Description."),
                    paste(nolab, collapse = ", ")))
  }
  skipped <- out$output_id[out$status == "skipped (error)"]
  if (length(skipped)) {
    all_bad <- all(out$status %in% c("skipped (error)", "no draft"))
    n <- length(skipped)
    message(sprintf("tfl_ai_adopt(): %s: %s. They were not copied; fix %s in the agent's chat and check again.",
                    if (all_bad) "nothing was copied, every draft has an error" else
                      sprintf("%d draft%s with an error", n, if (n == 1L) "" else "s"),
                    paste(sprintf("%s (%s)", skipped, bad[skipped]), collapse = "; "),
                    if (n == 1L) "it" else "them"))
  }
  ref <- out$output_id[out$status == "refused"]
  if (length(ref)) {
    message(sprintf(paste0("tfl_ai_adopt(): not adopted, the R calls a function a draft may not: %s. ",
                           "Fix the draft (the functions it may use are listed in ai/AGENTS.md) and ",
                           "check again."),
                    paste(sprintf("%s (%s)", ref, refused[ref]), collapse = "; ")))
  }
  kept <- out$output_id[out$status == "kept"]
  if (length(kept)) {
    message(sprintf(paste0("tfl_ai_adopt(): %s left as the study has them (they differ from the ",
                           "drafts); pass overwrite = TRUE to adopt the drafts."),
                    paste(kept, collapse = ", ")))
  }
  out
}

# A report's title in the list of reports (spec/toc.yml): its `label`, NA
# when the list has none
.ai_toc_title <- function(study_dir, id) {
  f <- file.path(tflspec::.spec_dir(study_dir), tflspec::.study_file("toc"))
  e <- if (file.exists(f)) tryCatch(tflspec::.yaml_read(f)$outputs, error = function(e) NULL) %||% list() else list()
  for (x in e) if (is.list(x) && identical(as.character(x$id %||% NA), id)) {
    l <- x$label
    if (is.character(l) && length(l) == 1L && !is.na(l) && nzchar(trimws(l))) return(trimws(l))
  }
  NA_character_
}

# A draft with no `label:`: its report's title in the list of reports
# (spec/toc.yml), else none.  Named by report id: the title ("" for a draft
# with a label of its own, or with no title in the list too), attribute
# `state`: "filled" (the list gave one), "missing" (the list has none either),
# NA (the draft has its own label: never touched, or it does not read)
.ai_label_plan <- function(study_dir, src, ids) {
  list_title <- function(id) .ai_toc_title(study_dir, id)
  state <- rep(NA_character_, length(ids))
  title <- rep("", length(ids))
  for (i in seq_along(ids)) {
    if (is.na(src[i])) next
    o <- tryCatch(suppressMessages(suppressWarnings(tflspec::tfl_read_output(src[i]))), error = function(e) NULL)
    if (is.null(o)) next
    lab <- unlist(o$label)
    if (length(lab) && !all(is.na(lab) | !nzchar(trimws(as.character(lab))))) next
    t <- list_title(ids[i])
    if (is.na(t)) state[i] <- "missing" else {
      state[i] <- "filled"
      title[i] <- t
    }
  }
  structure(stats::setNames(title, ids), state = stats::setNames(state, ids))
}

# The titles filled in: `label: <title>` written after the draft's `kind:` line
# (else after `id:`), into the draft -- the study's file is then the draft, as
# with the widths.  `src`: the drafts' files, `titles` the plan's, the same order.
.ai_label_write <- function(src, ids, titles) {
  st <- attr(titles, "state")[ids]
  titles <- titles[ids]
  for (i in seq_along(src)) {
    if (!identical(unname(st[i]), "filled") || is.na(src[i])) next
    x <- readLines(src[i], warn = FALSE, encoding = "UTF-8")
    k <- c(grep("^kind:", x), grep("^id:", x), 0L)[1L]
    line <- paste0("label: ", .ai_yaml_str(unname(titles[i])))
    writeLines(enc2utf8(append(x, line, after = k)), src[i], useBytes = TRUE)
  }
  invisible()
}

# The drafts whose R calls a function a draft may not
# (tfl_ai_check_r(), 6-5-1-3), named by report id: their problems,
# each the function and the place, joined by "; ".  `src`: the drafts'
# files (NA: none), `ids` theirs.
.ai_adopt_refused <- function(study_dir, src, ids) {
  out <- character()
  has <- which(!is.na(src))
  if (!length(has)) return(out)
  # (a draft checked already, unchanged, with everything the check reads
  # the same: its result again, not a second check; a changed draft, study
  # file or allow-list is checked again)
  sig <- .ai_study_sig(study_dir)
  keys <- vapply(has, function(i) .ai_check_key("refused", sig, src[i], ids[i]), "")
  hit <- !is.na(keys) & vapply(keys, exists, NA, envir = .ai_check_cache, inherits = FALSE)
  for (j in which(hit)) {
    m <- get(keys[j], envir = .ai_check_cache, inherits = FALSE)
    if (nzchar(m)) out[ids[has[j]]] <- m
  }
  miss <- has[!hit]
  if (length(miss)) {
    r <- .ai_adopt_refused_run(study_dir, src[miss], ids[miss])
    for (j in which(!hit)) {
      m <- unname(r[ids[has[j]]])
      if (is.na(m)) m <- ""
      if (!is.na(keys[j])) assign(keys[j], m, envir = .ai_check_cache)
      if (nzchar(m)) out[ids[has[j]]] <- m
    }
  }
  out
}

# What the check reads besides a draft, as one text: the study's definition
# files outside spec/outputs (its copy of the series and of the standards,
# the functions they register), the study's own functions, the allow-list,
# the options tflspec reads, the series' search folders and the packages
# series name, and the versions of R, tflspec and tflplanner.  NA when it
# cannot be worked out: then nothing is kept.
.ai_study_sig <- function(study_dir) {
  tryCatch({
    under <- function(d) if (dir.exists(d)) list.files(d, recursive = TRUE, full.names = TRUE, all.files = TRUE) else character()
    sp <- under(file.path(study_dir, "spec"))
    sp <- sp[!grepl("/spec/(outputs|[.]rejected|[.]backup)/", sp)]
    fn <- under(file.path(study_dir, "programs", "ard", "functions"))
    files <- base::sort(c(sp, fn))
    sf <- c(system.file("ai", "r_allowlist.csv", package = "tflplanner"))
    dirs <- unique(c(getOption("tflspec.series_dir"), .home_series_dir()))
    dirs <- dirs[nzchar(dirs) & dir.exists(dirs)]
    sd <- unlist(lapply(dirs, function(d) {
      f <- list.files(d, recursive = TRUE, full.names = TRUE)
      i <- file.info(f)
      paste(f, i$size, as.numeric(i$mtime))
    }))
    pk <- unique(unlist(lapply(files[grepl("series[.]yml$", files)], function(f) {
      x <- readLines(f, warn = FALSE)
      trimws(sub("^package:[ \t]*", "", grep("^package:", x, value = TRUE)))
    })))
    pk <- pk[nzchar(pk)]
    pv <- vapply(base::sort(pk), function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) "none"), "")
    op <- options()
    op <- op[order(names(op))]
    op <- op[grepl("^(tflspec|tflplanner)[.]", names(op))]
    txt <- paste(c(unname(tools::md5sum(c(files, sf))), sub(study_dir, "", files, fixed = TRUE), sd,
                   paste(names(pv), pv), paste(deparse(op), collapse = ""), as.character(getRversion()),
                   as.character(utils::packageVersion("tflspec")),
                   as.character(utils::packageVersion("tflplanner"))), collapse = "|")
    f <- tempfile("sig")
    on.exit(unlink(f), add = TRUE)
    writeLines(txt, f)
    unname(tools::md5sum(f))
  }, error = function(e) NA_character_)
}

# The key of one draft's check: its kind, the draft's md5, its id and the
# study's signature; NA when the draft or the signature cannot be read
.ai_check_key <- function(kind, sig, file, id) {
  if (is.na(sig)) return(NA_character_)
  md5 <- unname(tools::md5sum(file))
  if (is.na(md5)) return(NA_character_)
  paste(kind, md5, id, sig, sep = "|")
}

# Check results kept in this R session only (never on disk)
.ai_check_cache <- new.env(parent = emptyenv())

.ai_adopt_refused_run <- function(study_dir, src, ids) {
  out <- character()
  has <- which(!is.na(src))
  if (!length(has)) return(out)
  # (one check of every draft: the study's functions and methods read once.
  # A check's rows name the report by the id its file writes, so they are
  # the draft's when each file's id is its name; else each file on its own)
  named <- .ai_file_ids(src[has])
  r <- if (!anyNA(named) && all(named == ids[has])) .ai_r_allow_rows(src[has], study_dir)
  # (a row of no draft's id -- a file the check could not name -- and the
  # drafts are checked each on its own, as before)
  if (!is.null(r) && all(r$output_id %in% ids[has])) {
    for (i in has) {
      m <- r$message[r$output_id %in% ids[i]]
      if (length(m)) out[ids[i]] <- paste(unique(m), collapse = "; ")
    }
    return(out)
  }
  for (i in has) {
    r <- .ai_r_allow_rows(src[i], study_dir)
    if (nrow(r)) out[ids[i]] <- paste(unique(r$message), collapse = "; ")
  }
  out
}

# The `id:` each report file writes at its top level (NA: none found), read
# from its lines without the YAML reader
.ai_file_ids <- function(files) {
  vapply(files, function(f) {
    x <- tryCatch(readLines(f, warn = FALSE, encoding = "UTF-8"), error = function(e) character())
    hit <- grep("^id:[ \t]*", x, value = TRUE)
    if (!length(hit)) return(NA_character_)
    v <- trimws(sub("[ \t]+#.*$", "", sub("^id:[ \t]*", "", hit[1L])))
    gsub("^(['\"])(.*)\\1$", "\\2", v)
  }, "", USE.NAMES = FALSE)
}

# A draft's state as step 3 and the copy say it (6-5-1-8): one row a report
# id, `state` "error" for a draft that does not read as a report file
# (`kind` "unreadable") or whose R calls a function a draft may not
# (`kind` "refused"), with `why`; "reads" for the others (a finding of the
# SPEC check, even an error finding, does not stop the copy: the report then
# says WARNING); NA for no draft.  The findings' own levels are the check's.
.ai_draft_state <- function(study_dir, a, ids) {
  one <- .ai_draft_src(study_dir, a, ids)
  src <- one$src
  out <- data.frame(output_id = ids, state = ifelse(is.na(src), NA_character_, "reads"),
                    kind = NA_character_, why = NA_character_, stringsAsFactors = FALSE)
  bad <- .ai_adopt_errors(study_dir, a, src, ids)
  out$kind[match(names(bad), ids)] <- "unreadable"
  out$why[match(names(bad), ids)] <- unname(bad)
  rest <- setdiff(ids[!is.na(src) & !one$dup], names(bad))
  ref <- .ai_adopt_refused(study_dir, src[match(rest, ids)], rest)
  out$kind[match(names(ref), ids)] <- "refused"
  out$why[match(names(ref), ids)] <- unname(ref)
  # (two files for one report, `<id>.yml` and `<id>.yaml`: which one is the draft is not
  # said, so neither is adopted)
  out$kind[one$dup] <- "refused"
  out$why[one$dup] <- sprintf("%s.yml and %s.yaml are both there: keep one of them", ids[one$dup], ids[one$dup])
  out$state[!is.na(out$kind)] <- "error"
  out
}

# The file of each report's draft, whatever its ending (`.yml`, `.yaml`: the one
# way in for a draft file); `dup` where both are there
.ai_draft_src <- function(study_dir, a, ids) {
  d <- file.path(study_dir, a)
  y <- file.path(d, paste0(ids, ".yml"))
  w <- file.path(d, paste0(ids, ".yaml"))
  src <- ifelse(file.exists(y), y, ifelse(file.exists(w), w, NA_character_))
  list(src = src, dup = file.exists(y) & file.exists(w))
}

# A report's level as every screen says it, from the check's finding level
# (`status`: ok, warning, error, no answer) and the draft's state: an error
# finding on a draft that reads is a WARNING (it is copied; no program can be
# made yet), and only a draft that does not read, or is not allowed, an ERROR
.ai_shown_level <- function(status, state) {
  status <- as.character(status)
  down <- status %in% "error" & state %in% "reads"
  status[down] <- "warning"
  status
}

# The drafts that do not read, named by report id: the first error, one
# line (a draft whose YAML cannot be read as a report file).  The check's
# record (ai/manifest.csv) and the files' times play no part: .ai_draft_state()
# says the state.  `src`: the drafts' files (NA: none), `ids` theirs.
.ai_adopt_errors <- function(study_dir, a, src, ids) {
  out <- character()
  has <- !is.na(src)
  # (an unchanged draft read already, the study's files the same: its
  # result again, as the check of its R)
  sig <- .ai_study_sig(study_dir)
  for (i in which(has)) {
    key <- .ai_check_key("read", sig, src[i], ids[i])
    if (!is.na(key) && exists(key, envir = .ai_check_cache, inherits = FALSE)) {
      m <- get(key, envir = .ai_check_cache, inherits = FALSE)
      if (nzchar(m)) out[ids[i]] <- m
      next
    }
    r <- tryCatch(tflspec::tfl_read_output(src[i]), error = function(e) e)
    m <- if (inherits(r, "error")) {
      tflspec::.ai_one_line(paste("the YAML cannot be read as a report file:", conditionMessage(r)))
    } else ""
    if (!is.na(key)) assign(key, m, envir = .ai_check_cache)
    if (nzchar(m)) out[ids[i]] <- m
  }
  out
}

# What the check adds to a draft for itself (.ai_answer_overall(): the
# overall row's `over_variables`), written into the drafts about to be
# adopted, as their widths are: the check only reads them (6-4-1-7)
.ai_adopt_overall <- function(study_dir, a, ids) {
  for (id in ids) {
    f <- file.path(study_dir, a, paste0(id, ".yml"))
    o <- tryCatch(tflspec::tfl_read_output(f), error = function(e) NULL)
    if (is.null(o)) next
    x <- .ai_answer_overall(list(outputs = stats::setNames(list(o), id)))
    if (!is.null(x$assumption_rows)) tflspec::tfl_write_output(x$outputs[[id]], f)
  }
  invisible()
}

# What the copy will write into these drafts, before it does (step 4's dialog
# names it): `overall` the reports whose overall row gets `over_variables`,
# `widths` those without column widths
.ai_adopt_adds <- function(study_dir, ids) {
  a <- .ai_area(study_dir)
  out <- list(overall = character(), widths = character())
  if (is.null(a) || !length(ids)) return(out)
  old <- options(tflspec.outputs_dir = a)
  on.exit(options(old), add = TRUE)
  st <- tryCatch(tflspec::tfl_read_study_spec(study_dir), error = function(e) NULL)
  for (id in ids) {
    o <- tryCatch(tflspec::tfl_read_output(file.path(study_dir, a, paste0(id, ".yml"))), error = function(e) NULL)
    if (is.null(o)) next
    outs <- stats::setNames(list(o), id)
    if (!is.null(.ai_answer_overall(list(outputs = outs))$assumption_rows)) out$overall <- c(out$overall, id)
    # (widths that the study's defaults or the template give are there)
    has <- tryCatch(tflspec::.ai_has_widths(tflspec::tfl_resolve_output(o, st)), error = function(e) TRUE)
    if (length(tflspec::.ai_widths_unset(outs)) && !has) out$widths <- c(out$widths, id)
  }
  out
}

# The widths of the drafts about to be adopted, as tfl_fill_widths() writes
# them into reports that have none: written into the drafts in the drafts' folder `a`, with their
# assumption.  A draft that has widths is not touched.  A failure never
# stops the adoption: it says so, one line.
.ai_adopt_widths <- function(study_dir, a, ids) {
  old <- options(tflspec.outputs_dir = a)
  on.exit(options(old), add = TRUE)
  set <- tryCatch(tflspec::tfl_fill_widths(study_dir, output_id = ids), error = function(e) {
    message(sprintf("tfl_ai_adopt(): column widths were not filled (%s); the reports are adopted as they are.",
                    conditionMessage(e)))
    character()
  })
  if (length(set)) {
    message(sprintf("tfl_ai_adopt(): %s had no column widths; tflspec's were written (see the assumptions).",
                    paste(set, collapse = ", ")))
  }
  invisible(set)
}

#' Put a study's AI drafts apart from its own report files
#'
#' Makes `ai/spec/outputs/`, the AI's drafts' folder (see [tfl_ai_adopt()]),
#' and copies there the report files the AI wrote -- those its answers name
#' (`ai/manifest.csv`, `spec/_assumptions.yml`) -- so that later rounds
#' redraft them there.  The study's own `spec/outputs/` keep them, recorded
#' as adopted (they were the study's), so nothing a person changed is lost.
#' From then on the collection and `run.R` write the drafts apart, and
#' `run.R` builds them into `ai/output/`.  A study already apart is left as
#' it is.
#'
#' @param study_dir The study folder.
#' @return The ids of the drafts copied apart, invisibly.
#' @seealso [tfl_ai_adopt()]
#' @export
tfl_ai_migrate <- function(study_dir) {
  if (!is.null(.ai_area(study_dir))) return(invisible(character()))
  area <- file.path(study_dir, "ai", "spec", "outputs")
  dir.create(area, recursive = TRUE, showWarnings = FALSE)
  # the AI's reports: those its answers named
  mf <- file.path(study_dir, "ai", "manifest.csv")
  ids <- character()
  if (file.exists(mf)) {
    m <- tryCatch(tflspec::.csv_read(mf, stringsAsFactors = FALSE),
                  error = function(e) NULL)
    if (!is.null(m$output_id)) ids <- m$output_id[!is.na(m$output_id)]
  }
  asm <- tflspec::.ai_folder_assumptions(study_dir)
  ids <- unique(c(ids, asm$output_id[!is.na(asm$output_id)]))
  src <- file.path(tflspec::.spec_dir(study_dir), "outputs", paste0(ids, ".yml"))
  ids <- ids[file.exists(src)]
  src <- src[file.exists(src)]
  .file_copy_safe(src, area)
  if (length(ids)) {
    log <- .ai_adopted_read(study_dir)
    log <- rbind(log[!log$output_id %in% ids, , drop = FALSE],
                 data.frame(output_id = ids, adopted = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                            md5 = unname(tools::md5sum(src)), stringsAsFactors = FALSE))
    tflspec::.csv_write(log, .ai_adopted_file(study_dir))
  }
  invisible(ids)
}

#' What the AI changed in a report since it was adopted
#'
#' A report adopted from the AI's draft ([tfl_ai_adopt()]) and redrafted by
#' the AI since ([tfl_ai_outputs()]'s `adopted` `yes, draft newer`): its
#' study file and its draft compared field by field, for the person to see
#' before adopting again.  The two YAML files are read as they are written
#' (an `!r` value as its text), each value under its path: `label`,
#' `page.titles.2.center`, `analysis[AE].where` (an item of a list
#' named by its `id`, else by its place, `[2]`).
#'
#' @param study_dir The study folder.
#' @param output_id The report; `NULL`, every report whose draft is newer
#'   than its adoption, or whose study file was edited since.
#' @return A data frame, one row a value that differs: `output_id`, `where`
#'   (the path), `change` (`changed`, `added` -- in the draft only --,
#'   `removed` -- in the study's file only), `adopted` and `draft` (the
#'   value, one line: a short YAML; `NA` where there is none); no row when
#'   they are the same.  Its attribute `text` says how many, for a screen.
#' @seealso [tfl_ai_adopt()], [tfl_ai_outputs()]
#' @export
tfl_ai_adopted_diff <- function(study_dir = ".", output_id = NULL) {
  a <- .ai_area(study_dir)
  empty <- data.frame(output_id = character(), where = character(), change = character(),
                      adopted = character(), draft = character(), stringsAsFactors = FALSE)
  if (is.null(a)) return(structure(empty, text = "no drafts apart (ai/spec/outputs)"))
  if (is.null(output_id)) {
    o <- tfl_ai_outputs(study_dir)
    output_id <- o$output_id[o$adopted %in% c("yes, draft newer", "yes, changed in the study")]
  }
  rows <- lapply(output_id, function(id) {
    f_new <- file.path(study_dir, a, paste0(id, ".yml"))
    f_old <- file.path(tflspec::.spec_dir(study_dir), "outputs", paste0(id, ".yml"))
    old <- if (file.exists(f_old)) .ai_yaml_paths(f_old) else character()
    new <- if (file.exists(f_new)) .ai_yaml_paths(f_new) else character()
    keys <- union(names(old), names(new))
    if (!length(keys)) return(NULL)
    o <- unname(old[keys])
    n <- unname(new[keys])
    ch <- ifelse(is.na(o), "added", ifelse(is.na(n), "removed", "changed"))
    keep <- is.na(o) | is.na(n) | o != n
    if (!any(keep)) return(NULL)
    data.frame(output_id = id, where = keys[keep], change = ch[keep], adopted = o[keep],
               draft = n[keep], stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, c(list(empty), rows))
  rownames(out) <- NULL
  n_out <- length(unique(out$output_id))
  structure(out, text = if (!nrow(out)) "no differences" else
    sprintf("%d difference%s in %d report%s", nrow(out), if (nrow(out) == 1L) "" else "s",
            n_out, if (n_out == 1L) "" else "s"))
}

# A report file's values, each as one line of YAML under its path (an `!r`
# value as its text)
.ai_yaml_paths <- function(f) {
  h <- tflspec::.yaml_handlers()
  h$r <- function(x) paste("!r", x)
  h$unset <- function(x) "!unset"
  y <- tflspec::.yaml_read_file(f, handlers = h)
  out <- character()
  one <- function(v) {
    if (is.null(v)) return("~")
    if (is.atomic(v) && length(v) == 1L) return(as.character(v))
    gsub("\n", " ", sub("\n$", "", yaml::as.yaml(v, line.sep = "\n", column.major = FALSE)),
         fixed = TRUE)
  }
  walk <- function(x, path) {
    if (is.list(x) && length(x)) {
      nm <- names(x)
      for (i in seq_along(x)) {
        el <- x[[i]]
        key <- if (!is.null(nm) && nzchar(nm[i])) {
          if (nzchar(path)) paste(path, nm[i], sep = ".") else nm[i]
        } else {
          id <- if (is.list(el) && length(el[["id"]]) == 1L) as.character(el[["id"]])
          sprintf("%s[%s]", path, id %||% i)
        }
        walk(el, key)
      }
    } else {
      out[[path]] <<- one(x)
    }
  }
  walk(y, "")
  out
}

# The ids spec/toc.yml lists
.ai_toc_ids <- function(study_dir) {
  f <- file.path(tflspec::.spec_dir(study_dir), tflspec::.study_file("toc"))
  if (!file.exists(f)) return(character())
  e <- tflspec::.yaml_read(f)$outputs %||% list()
  vapply(e, function(x) as.character(x$id %||% NA_character_), "")
}

# Reports adopted into the study's spec/toc.yml: each an entry from its
# report file (id, kind, label, population), after the entry of its number
# (a part t.15.1.5.1.a after t.15.1.5.1 and its parts there), else at the
# end.  The ids added.  The file is written by the list's one writer
# (.spec_put_toc(): the lines it has stay as written; an id `14.10` or a
# word `No` is not turned into a number or a truth value); a toc.yml that
# cannot be read stops the adoption with the reader's reason, and is not
# overwritten.
.ai_toc_add <- function(study_dir, ids) {
  if (!length(ids)) return(character())
  rel <- tflspec::.study_path("toc")
  f <- file.path(study_dir, rel)
  st <- tflspec::tfl_read_study_spec(study_dir)
  toc <- st$toc
  entries <- toc$outputs %||% list()
  base_key <- function(id) {
    k <- tryCatch(tflspec::.ai_id_key(id), error = function(e) NA_character_)
    if (is.na(k)) k else sub("([0-9])[A-Z]$", "\\1", k)
  }
  added <- character()
  for (id in ids) {
    o <- tryCatch(tflspec::tfl_read_output(file.path(tflspec::.spec_dir(study_dir), "outputs", paste0(id, ".yml"))),
                  error = function(e) NULL)
    e <- list(id = id, kind = o$kind %||% "table")
    if (!is.null(o) && !is.na(o$label %||% NA)) e$label <- o$label
    # (the report's set as the page reads it: its data's, its rows')
    if (!is.null(o) && !is.na(tflspec::.report_set(o))) e$population <- tflspec::.report_set(o)
    b <- base_key(id)
    near <- which(vapply(entries, function(x) identical(base_key(x$id %||% ""), b), NA))
    if (!is.na(b) && length(near)) {
      entries <- append(entries, list(e), after = max(near))
    } else {
      entries[[length(entries) + 1L]] <- e
    }
    added <- c(added, id)
  }
  toc$outputs <- entries
  old <- if (file.exists(f)) readLines(f, warn = FALSE, encoding = "UTF-8") else character()
  put <- .spec_put_toc(list(study = st, text = stats::setNames(list(old), rel)), toc)
  tflspec::.ai_write_text(put$text[[rel]], f)
  added
}
