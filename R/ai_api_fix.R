# ============================================================================
#  One report's draft mended through the API (spec 6-6-1-2-2): the check of
#  step 3 left an ERROR or WARNING, and the fix text goes to the AI with the
#  present draft and, if the person has one, an instruction
# ============================================================================
#
#  tfl_ai_api_start(fix = ) sends it as a job like any other (one way of
#  sending).  Its first message is the request's, as ever, and after it the
#  part made here.  The reply may write this one draft only (.ai_api_path()),
#  the draft before is kept in ai/.backup/<stamp>/, the request's questions
#  and answers stay.  The instruction goes into ai/decisions.md when the
#  first reply has come: a send that never got through leaves none there.

# What is to be mended: `fix` a report's id.  list(id, request, text -- what
# the copy button gives --, instruction)
.ai_api_fix <- function(study_dir, fix, instruction = NULL, findings = NULL) {
  if (!is.character(fix) || length(fix) != 1L || is.na(fix) || !nzchar(fix)) {
    .ai_api_stop("`fix` is one report's id (\"14.3.4.2\").")
  }
  one <- function(x) is.null(x) || (is.character(x) && length(x) == 1L && !is.na(x))
  if (!one(instruction) || !one(findings)) .ai_api_stop("`instruction` and `findings` are one text each, or NULL.")
  ids <- .ai_api_request_ids(study_dir)
  req <- names(ids)[vapply(ids, function(x) fix %in% x, NA)]
  if (!length(req)) .ai_api_stop("No AI request has the report ", fix, ".")
  if (!file.exists(.ai_api_fix_draft(study_dir, fix))) .ai_api_stop("The report ", fix, " has no draft to mend.")
  if (is.null(findings)) findings <- .ai_api_fix_findings(study_dir, fix, req[1L])
  say <- trimws(instruction %||% "")
  gate <- .ai_gate(study_dir)
  list(id = fix, request = req[1L], text = gate(findings, quoted = FALSE),
       instruction = if (nzchar(say)) gate(gsub("\\s*[\r\n]+\\s*", " / ", say), quoted = FALSE))
}

# What the check says of the report, as the copy button gives it
.ai_api_fix_findings <- function(study_dir, fix, request) {
  # (the last check, while the drafts are the same; else this one checked now)
  chk <- .ai_check_kept(study_dir)$checks %||% .ai_check_drafts(study_dir, build = TRUE, output_id = fix)
  # (without its last paragraph: "say so here when it is saved" is for an
  # agent's chat, which copies the text whole)
  text <- sub("\n\n[^\n]*$", "", chk$fix[fix])
  # (a draft that does not read as one: the request's repair, as the last
  # check wrote it and the copy button gives it)
  if (!length(text) || is.na(text)) {
    f <- file.path(study_dir, .ai_repairs_dir, paste0(request, ".md"))
    text <- if (file.exists(f)) .aitab_read_text(f) else ""
  }
  if (!nzchar(text)) {
    .ai_api_stop("The check finds nothing in the draft of ", fix, " that the AI could mend.")
  }
  unname(text)
}

.ai_api_fix_draft <- function(study_dir, id) file.path(study_dir, "ai", "spec", "outputs", paste0(id, ".yml"))

# The instruction of the report's last mending when that was stopped (its
# words are in no decision then): for the dialog's field, not to be typed again
.ai_api_fix_said <- function(study_dir, id) {
  j <- tfl_ai_api_jobs(study_dir)
  j <- j[j$fix %in% id, , drop = FALSE]
  if (!nrow(j) || (identical(j$state[1L], "done") && j$stopped[1L] == 0L)) return(NULL)
  .ai_api_job_read(j$log_dir[1L])$fix$instruction
}

# The part of the first message for the mending
.ai_api_fix_text <- function(study_dir, fix) {
  ai <- file.path(study_dir, "ai")
  others <- setdiff(.ai_api_request_ids(study_dir)[[fix$request]], fix$id)
  block <- function(id) .ai_api_file_block(ai, file.path("spec", "outputs", paste0(id, ".yml")))
  n <- .ai_api_question_last(study_dir, fix$request)
  paste(c(
    .ai_prompt_file("fix"),
    sprintf("\n=== THE DRAFT TO MEND: report %s ===", fix$id), block(fix$id),
    unlist(lapply(others, function(id) if (!is.null(b <- block(id))) c("=== FOR READING ONLY ===", b))),
    sprintf("=== WHAT THE CHECK FOUND IN %s ===", fix$id), fix$text,
    if (!is.null(fix$instruction)) c("\n=== THE PERSON'S INSTRUCTION (it goes before what the check's text says to leave) ===", fix$instruction),
    sprintf("\nReturn spec/outputs/%s.yml whole, and no other report file.", fix$id),
    if (n > 0L) sprintf("The request has questions up to Q%d: number a new one from Q%d.", n, n + 1L)),
    collapse = "\n")
}

# The highest number of a request's questions (0: none)
.ai_api_question_last <- function(study_dir, request) {
  q <- .ai_api_questions_read(study_dir)
  n <- suppressWarnings(as.integer(sub("^Q", "", q$id[q$request == request])))
  max(0L, n, na.rm = TRUE)
}

# The instruction into ai/decisions.md, for this report, once
.ai_api_fix_decide <- function(study_dir, fix) {
  if (is.null(fix$instruction)) return(invisible(FALSE))
  unlock <- .ai_decisions_lock(study_dir)
  on.exit(unlock(), add = TRUE)
  have <- tfl_ai_decisions_read(study_dir)
  if (any(have$scope == fix$id & have$topic %in% "instruction" & have$decision == fix$instruction)) return(invisible(FALSE))
  tfl_ai_decisions_write(study_dir, data.frame(scope = fix$id, topic = "instruction", decision = fix$instruction,
                                               source = "person", stringsAsFactors = FALSE))
  invisible(TRUE)
}

# The draft kept before a reply replaces it, in ai/.backup/<stamp>/ as the
# instruction files are, unless it is what this send left there (`left`, its
# md5): a person's change is never lost.  The folder from the study's, or NULL
.ai_api_fix_keep <- function(study_dir, id, left = NULL) {
  f <- .ai_api_fix_draft(study_dir, id)
  if (!file.exists(f) || identical(unname(tools::md5sum(f)), left)) return(NULL)
  base <- file.path("ai", ".backup", format(Sys.time(), "%Y%m%d-%H%M%S"))
  to <- base
  i <- 1L
  while (dir.exists(file.path(study_dir, to))) to <- paste0(base, "-", i <- i + 1L)
  at <- file.path(study_dir, to, "ai", "spec", "outputs")
  dir.create(at, recursive = TRUE)
  if (!file.copy(f, at, copy.date = TRUE)) stop("Could not keep the draft of ", id, " in ", to, ".", call. = FALSE)
  message("  The draft before is kept in ", to, "/.")
  to
}

# The request's questions with the new ones of a mending added: those there
# stay, with their answers; a new one whose number is taken gets a free one
.ai_api_questions_add <- function(study_dir, request, questions) {
  old <- .ai_api_questions_read(study_dir)
  old <- old[old$request == request, , drop = FALSE]
  have <- lapply(seq_len(nrow(old)), function(i) {
    c(list(id = old$id[i], text = old$text[i], blocker = old$blocker[i]), if (old$late[i]) list(late = TRUE))
  })
  n <- .ai_api_question_last(study_dir, request)
  for (q in questions) {
    if (.ai_api_question_key(q$text) %in% .ai_api_question_key(vapply(have, function(h) h$text, ""))) next
    if (is.na(q$id) || q$id %in% vapply(have, function(h) h$id, "")) {
      id <- paste0("Q", n + 1L)
      q$text <- if (is.na(q$id)) paste(id, q$text) else sub("^Q[0-9]+", id, q$text)
      q$id <- id
    }
    n <- max(n, suppressWarnings(as.integer(sub("^Q", "", q$id))), na.rm = TRUE)
    have <- c(have, list(q))
  }
  have
}
