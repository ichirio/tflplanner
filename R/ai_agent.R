# ============================================================================
#  tfl_ai_prepare(): the study folder as a coding agent's work
# ----------------------------------------------------------------------------
#  A coding agent (GitHub Copilot's agent in VS Code, and the like) asks the
#  person in the chat what defines each report and is not settled, keeps
#  the answers in ai/decisions.md, writes each report's skeleton as a draft
#  (ai/spec/outputs/<id>.yml, with an `ai:` block: assumptions, confirm)
#  and stops; the person checks the drafts (tflplanner's "Check",
#  tfl_ai_collect_answers(), or run.R -> tfl_ai_run(): collect, ARD, RTF,
#  ai/status.md), finishes them in the builder and adopts them.  The
#  instructions are AGENTS.md and .github/copilot-instructions.md (the same
#  text; R/ai_route_spec.R fills its settings).
#
#    .ai_agent_files()   the instructions, run.R, questions / decisions
#    tfl_ai_refresh_agents()  the instructions again, from the installed version
#                        (R/ai_kit_version.R: the backup, the versions)
#    tfl_ai_run()        collect, build, status, questions
# ============================================================================

# The ARS guide for the agent (tfl_ai_prepare(ars = TRUE)): the kit's
# inst/ai/ars/ copied to ai/ars/, written again at each call.  The paths written.
.ai_ars_guide <- function(dir) {
  src <- list.files(system.file("ai", "ars", package = "tflplanner"), full.names = TRUE)
  to <- file.path(dir, "ai", "ars", basename(src))
  dir.create(file.path(dir, "ai", "ars"), recursive = TRUE, showWarnings = FALSE)
  for (i in seq_along(src)) {
    tflspec::.ai_write_text(readLines(src[i], warn = FALSE, encoding = "UTF-8"), to[i])
  }
  to
}

# The agent's files of a study folder: the instructions, run.R, and the
# questions / decisions files (never written over: the person's answers
# and decisions are in them).  `adam`, `book`: where the ADaM and the TOC /
# SHELL workbook are, from the study folder, as AGENTS.md says them.  The
# paths written.
.ai_agent_files <- function(dir, overwrite = FALSE, templates = FALSE, adam = NULL,
                            book = NULL, reads = character(), docs = character(),
                            docs_from = character(), max_reads = 3L, root = overwrite) {
  src <- system.file("ai", "agent", package = "tflplanner")
  rd <- function(f) paste(readLines(file.path(src, f), warn = FALSE, encoding = "UTF-8"),
                          collapse = "\n")
  out <- character()
  put <- function(to, text, again = FALSE) {
    f <- file.path(dir, to)
    if (file.exists(f) && !(again && isTRUE(overwrite))) return(invisible())
    tflspec::.ai_write_text(text, f)
    out <<- c(out, f)
  }
  # the instructions, with the study's settings (study.yml's ai: keys)
  agents <- .ai_spec_agents(rd("AGENTS.md"), tflspec::.ai_spec_settings(dir),
                            list(one = rd("AGENTS-run-one.md"), batch = rd("AGENTS-run-batch.md")))
  place <- function(p) if (length(p) && !is.na(p[1L])) sprintf("`%s`", p[1L]) else
    "(where the request says)"
  # the company's conventions (tfl_ai_reference_build()) and hints (the agent's
  # company_hints.yml): a copy in ai/reference/, read before the usual convention
  ref <- .ai_reference_copy(dir)
  out <- c(out, ref)
  has_conv <- file.exists(file.path(dir, "ai", "reference", "conventions.md"))
  has_hints <- file.exists(file.path(dir, "ai", "reference", "company_hints.yml"))
  # what the agent may open besides the requests: the company's reference, the
  # workbook and the ADaM when the person allows them, the documents the person
  # gave; read with whatever the PC has, not R alone
  more <- c(
    if (has_conv || has_hints) paste0(
      "
- the company's reference, ",
      paste(sprintf("`ai/reference/%s`", c(if (has_conv) "conventions.md",
                                           if (has_hints) "company_hints.yml")), collapse = " and "),
      ", for the second of the three steps below (the usual convention): read once and ",
      "follow it for every request;"),
    if ("workbook" %in% reads) paste0(
      "\n- the TOC / SHELL workbook {{workbook}}, to check what a shell's text leaves ",
      "unclear (its shape, merged cells, a text that looks cut): read only the place ",
      "the request names (the sheet, the cells);"),
    if ("adam" %in% reads) paste0(
      "\n- the ADaM in {{adam}}, only to settle what `ai/adam_summary.md` does not (a ",
      "value as the data write it, a variable): never in the editor, and print only ",
      "what settles it (a variable's values, counts), not subjects' records;"),
    if (file.exists(file.path(dir, "ai", "ars", "README.md"))) paste0(
      "\n- the ARS guide `ai/ars/README.md` and its example ",
      "`ai/ars/example-reporting-event.json`, only when the person asks for a CDISC ARS ",
      "reporting event: follow it (a compound subset's every sub-clause with its ",
      "`subClauseId` or condition, `level` and `order`) and check what you write with ",
      "`tfl_check_ars()` until it gives no rows;"),
    if (length(docs)) paste0(
      "\n- the documents the person gave, for what a request leaves unclear: ",
      paste(sprintf("`%s`%s", docs, ifelse(
        is.na(docs_from %||% NA) | !nzchar(docs_from %||% ""), "",
        # (an original in the study's docs/ is outside ai/, where the agent works)
        sprintf(" (the text of %s%s)", ifelse(startsWith(docs_from %||% "", "ai/"), "", "../"), docs_from %||% ""))),
        collapse = ", "),
      "."))
  tools <- if (any(c("workbook", "adam") %in% reads)) paste0(
    "\n\nRead the workbook or the data with a tool this PC has -- PowerShell, ",
    "Python, R -- whichever works; install nothing. In PowerShell, put a text with ",
    "`$` in single quotes ('...'), or `$` is read as a variable. Do not open a ",
    "data file (`.xpt`, `.sas7bdat`) in the editor.")
  # the reports the agent builds and checks itself, as deep as study.yml's
  # ai: review says for each kind
  review <- tflspec::.ai_spec_settings(dir)$review
  build <- .ai_build_on(dir)
  agents <- .ai_fill(agents, list(
    check_rule = if (build) {
      "You build and check each request yourself, as *Build and check* says (below)."
    } else "You cannot run the check yourself, so be exact.",
    run_rule = if (build) {
      "Run only `Rscript ../run.R <request>`, to build a request as *Build and check* says; nothing else."
    } else "Do not run `run.R`.",
    reads = paste(c(more, tools), collapse = ""),
    # (ai/reference/ is a common file only when it is listed under "What you read")
    ref_common = if (has_conv || has_hints) ", `ai/reference/`" else "",
    max_reads = as.character(max_reads),
    # (the functions a draft's R may call: inst/ai/r_allowlist.csv, 6-2-6-1)
    r_functions = .ai_r_functions_text(),
    run_r = if (any(c("workbook", "adam") %in% reads)) {
      "Run a command only to read the files listed under \"What you read\"; nothing else."
    } else if (build) "Run no other program." else "Do not run R or any other program."))
  agents <- .ai_fill(agents, list(workbook = place(book), adam = place(adam)))
  # the build-and-check loop, before "Before you stop"
  if (build) {
    loop <- .ai_fill(rd("AGENTS-build-review.md"),
                     list(build_cmd = .ai_build_cmd(dir), levels = .ai_review_text(review)))
    agents <- sub("\n## Before you stop", paste0("\n", loop, "\n\n## Before you stop"), agents,
                  fixed = TRUE)
  }
  if (has_conv || has_hints) {
    agents <- sub(.ai_step2_usual, .ai_step2_with(has_conv, has_hints), agents, fixed = TRUE)
  }
  # with templates: a template where it fits (each request lists them)
  if (isTRUE(templates)) agents <- paste(agents, rd("AGENTS-templates.md"), sep = "\n\n")
  # the common instructions in ai/; the study folder's own AGENTS.md (what
  # an agent reads on its own) and the Copilot copy point to them
  put(file.path("ai", "AGENTS.md"), agents, again = TRUE)
  # (the files outside ai/ are the study folder's: made again only when
  # `root` says so, as before 6-2-7; their own rule is 6-2-7-2-1, to come)
  put("AGENTS.md", rd("AGENTS-root.md"), again = isTRUE(root))
  put(file.path(".github", "copilot-instructions.md"), rd("AGENTS-root.md"), again = isTRUE(root))
  # (the workspace on ai/ alone: Copilot's copy there too, its paths from ai/)
  put(file.path("ai", ".github", "copilot-instructions.md"), rd("AGENTS-root.md"), again = TRUE)
  # (Claude Code: CLAUDE.md that imports AGENTS.md, and the project settings)
  out <- c(out, .ai_claude_files(dir, overwrite = overwrite))
  put("run.R", .ai_fill(rd("run.R"), list(who_runs = if (build) {
    paste0("the person runs it; the agent runs it only for a request it built: ",
           "`Rscript ../run.R <request>` from `ai/`")
  } else "the person runs it; the agent does not")), again = isTRUE(root))
  put(file.path("ai", "decisions.md"), rd("decisions.md"))
  # the STAT know-how (6-8-1): the kit's inst/ai/knowledge/ in ai/knowledge/,
  # its index and the entries AGENTS.md says to read by the report's kind
  for (f in .ai_knowledge_files()) {
    put(file.path("ai", "knowledge", basename(f)),
        paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n"), again = TRUE)
  }
  out
}

# The STAT know-how's files (6-8-1): the index first, then its entries
.ai_knowledge_files <- function() {
  src <- system.file("ai", "knowledge", package = "tflplanner")
  f <- sort(list.files(src, "[.]md$", full.names = TRUE))
  c(f[basename(f) == "index.md"], f[basename(f) != "index.md"])
}

# The levels as AGENTS.md says them, a kind a line
.ai_review_text <- function(review) {
  what <- c("the check alone (`ai/status.md`, the repairs)", "the check and the program",
            "the check, the program and the facts", "the check, the program, the facts and the output")
  kinds <- c(figure = "Figures", table = "Tables", listing = "Listings")
  lines <- vapply(names(kinds), function(k) {
    v <- review[[k]]
    if (is.na(v)) return(sprintf("- %s: not built by you (the person runs the check).", kinds[[k]]))
    extra <- if (identical(k, "table") && v == 2L) " (and the pages, when it is more than one page)" else ""
    sprintf("- %s: level **%d** -- %s%s.", kinds[[k]], v, what[v + 1L], extra)
  }, "", USE.NAMES = FALSE)
  paste(lines, collapse = "\n")
}

# The command that builds one request's reports, from the agent's workspace
# `ai/`: Rscript on ../run.R (no path of this PC: the study folder may move); in
# PowerShell, R's own when Rscript is not on the PATH
# Whether the agent builds and checks itself: some review level is not none
.ai_build_on <- function(dir) any(!is.na(tflspec::.ai_spec_settings(dir)$review))

.ai_build_cmd <- function(dir) {
  paste0("`Rscript ../run.R <request>`, run from this folder (`ai/`; `run.R` is in the study folder ",
         "above it; the request's name, `figure-2`).  When `Rscript` is not found, in PowerShell: ",
         "`& (Get-ChildItem \"$env:ProgramFiles/R/R-*/bin/Rscript.exe\", ",
         "\"$env:LOCALAPPDATA/Programs/R/R-*/bin/Rscript.exe\" -ErrorAction SilentlyContinue | ",
         "Select-Object -Last 1).FullName ../run.R <request>`")
}

# AGENTS.md's second step, and the same with the company's conventions and
# hints first (what ai/reference/ holds)
.ai_step2_usual <- "**Else the usual convention settles it.**  Decide it as"
.ai_step2_with <- function(conventions = TRUE, hints = TRUE) {
  paste0(
    "**Else the company's ",
    paste(c(if (conventions) "conventions", if (hints) "hints"), collapse = ", then its "),
    ", then the usual convention, settle it.**  ",
    if (conventions) paste0(
      "`ai/reference/conventions.md` is the company standard's, by kind of report: take what it ",
      "says, as an assumption with `from: \"company convention\"`.  "),
    if (hints) paste0(
      "`ai/reference/company_hints.yml` is how this company's past reports were made, by kind ",
      "(`kinds: <kind>: <point>: {value, seen, of}`, a kind's own point before `all`'s): a hint ",
      "settles only what the shell, the SAP, the study's documents and the company standard leave ",
      "open -- where one of them says the point, it wins, and the hint is not used.  Take a hint as ",
      "an assumption with `from: \"company hints\"`; a hint seen in fewer than half the files read ",
      "(`seen` below half of `of`) is weak: take it and add the point to `ai: confirm`.  A point ",
      "under `conflicts:` is the standard's: follow the standard.  "),
    "Else decide it as")
}

# The lines a request starts with: the agent's steps, so a request read
# alone says them.  `ids`: the request's reports, whose drafts it writes.
.ai_agent_request_head <- function(request, ids = character(), build = FALSE) {
  files <- paste(sprintf("`ai/spec/outputs/%s.yml`", ids), collapse = ", ")
  c("<!-- tflspec: agent -->",
    paste0("> **For the agent** (ai/AGENTS.md): read `ai/decisions.md` and the decisions below, ",
           "then settle each open point as ai/AGENTS.md says -- the documents, else the usual ",
           "convention (an assumption), else a question (only what you may not decide ",
           "alone): in the chat when you run this one request, and wait for the answers; in a batch, ",
           "take your default and note it in `ai/questions-end.md`, as ai/AGENTS.md says. ",
           "Then write each report's skeleton as its file: ", files, ". ",
           "Record the answers in `ai/decisions.md`; mark what you could not settle under `ai: confirm`. ",
           "Read only this request and the files it names; do not look for others, install nothing, ",
           if (build) paste0("run only `Rscript ../run.R ", request, "`, as ai/AGENTS.md's *Build and check* says. ") else
             "run nothing. ",
           "Write nothing of the look but the column widths."),
    "", "---", "")
}

# A path made absolute.  A file that does not exist yet is put under its
# nearest folder that does, so that both get the same long name and
# resolved links (Windows short names, macOS /var -> /private/var).
.ai_norm_path <- function(p) {
  if (is.na(p)) return(NA_character_)
  if (file.exists(p)) return(normalizePath(p, winslash = "/"))
  up <- dirname(p)
  if (identical(up, p)) return(normalizePath(p, winslash = "/", mustWork = FALSE))
  paste0(sub("/$", "", .ai_norm_path(up)), "/", basename(p))
}

# A path as seen from the study folder `dir`: the part below it when it is
# inside (however it was given), else the whole path
.ai_from_study <- function(dir, p) {
  if (is.null(p) || !length(p) || is.na(p[1L])) return(NA_character_)
  root <- paste0(.ai_norm_path(dir), "/")
  q <- vapply(p, .ai_norm_path, "", USE.NAMES = FALSE)
  same <- if (.Platform$OS.type == "windows") startsWith(tolower(q), tolower(root)) else
    startsWith(q, root)
  ifelse(same, substring(q, nchar(root) + 1L), q)
}

#' Run the study's AI drafts through: collect, build, status
#'
#' The person's check from the command line (`run.R` of [tfl_ai_prepare()]
#' calls it): [tfl_ai_collect_answers()] (read the agent's drafts, check
#' them, write the report files, a repair prompt for a draft with errors),
#' then the SPEC checks with the study's data ([tflspec::tfl_check_spec()])
#' of the reports to build -- an error keeps a report from being built,
#' warnings only do not; both go into its status, and its errors and the
#' warnings of the checks with the data (a `!=` dropping the rows where the
#' variable is NA, a header N against the counts, an n of subjects counting
#' a subject twice) into the request's repair
#' (`ai/repairs/<request>-check.md`, which asks for a fix only where a
#' document shows the cause, else a question for the statistician) --
#' then each report written (`ok`, `warning`) built -- its ARD
#' ([tfl_build_ard()]) and its RTF (rtfreporter) into the study's
#' `output_path` -- one report's failure not stopping the others.  It writes
#' `ai/status.md` (each report's status, its RTF or why none, each
#' request's next step).  Nothing is sent anywhere.
#'
#' A report is built again only when it changed: its report file, the
#' study's files (`study.yml`, `spec/data.yml`, `spec/defaults.yml`, its
#' templates), the ADaM it reads or the packages' versions -- else its RTF
#' (and PNG) of the last run is kept, as `ai/built.csv` says.  A report
#' that passed its checks but could not be built gets a repair
#' (`ai/repairs/<request>-build.md`) with why, which stays until the
#' request's reports are built; its RTF (and PNG) of an earlier run are
#' removed, and `ai/built.csv` keeps why, so that a run of other requests
#' still says it.  A report not built yet (only other requests run) says
#' so in `ai/status.md`.
#'
#' When the study's instruction files were made by another tflplanner or
#' tflspec than the installed one, they are made again first, as
#' [tfl_ai_refresh_agents()] does (the old ones in `ai/.backup/<stamp>/`),
#' and one line says so; the requests, decisions and drafts do not change.
#'
#' @param study_dir The study folder.
#' @param rtf `FALSE` to build the ARDs only (no rtfreporter).
#' @param requests The requests whose reports are built (`"ae-1"`); `NULL`
#'   (the default): every request's.  Every answer is still read and
#'   checked, and `ai/status.md` lists them all.  `Rscript run.R ae-1`
#'   passes them.
#' @param rebuild `TRUE` to build every report again, changed or not.
#' @return A `tfl_ai_collected` (as [tfl_ai_collect_answers()]) whose
#'   `reports` also have `rtf` (the file made, else `NA`), `rtf_problem`
#'   and `built` (`"built"`, `"kept"` -- unchanged since the last run --
#'   or `NA`), invisibly.
#' @seealso [tfl_ai_prepare()], [tfl_ai_outputs()].
#' @export
tfl_ai_run <- function(study_dir = ".", rtf = TRUE, requests = NULL, rebuild = FALSE) {
  # (an error out of the run is read by the agent too: no subject)
  here <- normalizePath(study_dir, winslash = "/", mustWork = FALSE)
  tryCatch(.ai_run(study_dir, rtf, requests, rebuild), error = function(e) {
    e$message <- .ai_gate(here)(conditionMessage(e))
    stop(e)
  })
}

# The step a run is in, said at once on stderr where the option asks for it
# (the API's check, .ai_api_check(): when its R process breaks off, its last
# lines tell where)
.ai_step_mark <- "[tflplanner step] "
.ai_step_said <- function(...) {
  if (isTRUE(getOption("tflplanner.ai_steps"))) cat(.ai_step_mark, ..., "\n", sep = "", file = stderr())
}

.ai_run <- function(study_dir, rtf, requests, rebuild) {
  fn <- "tfl_ai_run()"
  # (the study's reports read once for the run -- the drafts' checks, the
  # builds -- not again for each report: tflspec's keep, when it has one; a
  # file the run writes, a draft or its widths, is read again)
  if (.ai_outputs_once_open()) on.exit(.ai_outputs_once_close(), add = TRUE)
  # 6-2-7-4: instruction files of another version made again before the
  # run; inside the API's send (its check, .ai_api_check()) only said: the
  # send made them before it started
  if (isTRUE(getOption("tflplanner.ai_kit_keep"))) {
    kit <- .ai_kit_note(study_dir)
    if (length(kit)) message(kit)
  } else .ai_kit_remake(study_dir)
  # (the study's own path: the run builds from inside it)
  here <- normalizePath(study_dir, winslash = "/", mustWork = FALSE)
  # the agent's study facts again when spec/ changed since they were written
  .ai_written_guard(study_dir, .ai_study_facts_write(study_dir, if_older = TRUE), "tfl_ai_run()")
  # (not in the check of a send under way: the send made it, or the person is asked first)
  if (!isTRUE(getOption("tflplanner.ai_kit_keep"))) .ai_summary_renew(study_dir, "tfl_ai_run()")
  # the run's messages (the template notes, the ARD's unused rows) go to
  # ai/build.log, appended per run; warnings and errors stay on the console
  log_lines <- character()
  log_message <- function(m) {
    log_lines <<- c(log_lines, sub("\n$", "", conditionMessage(m)))
    invokeRestart("muffleMessage")
  }
  # (6-6-4-3-2: what goes to the AI names no subject, R/ai_subjects.R: the
  # problems, the build log and the warnings the agent sees in its terminal)
  gate <- .ai_gate(here)
  log_warning <- function(w) {
    said <- conditionMessage(w)
    kept <- gate(said)
    if (identical(kept, enc2utf8(said))) return(invisible())
    warning(kept, call. = FALSE)
    invokeRestart("muffleWarning")
  }
  subjects <- NULL
  subject_ids <- function() {
    if (is.null(subjects)) subjects <<- .ai_subject_ids(here)
    subjects
  }
  # (what one subject alone has, and the words the AI has: R/ai_facts_rule.R)
  alone <- NULL
  alone_words <- function() {
    if (is.null(alone)) alone <<- .ai_alone_words(here)
    alone
  }
  # (what an analysis of a draft's own code holds is seen in its ARD)
  own_by_subject <- function(o, id, ard = NULL) {
    if (!.ai_has_custom(o)) return(FALSE)
    if (is.list(ard) && !is.data.frame(ard)) ard <- ard$ard
    tryCatch({
      if (is.null(ard)) ard <- suppressMessages(tflspec::tfl_build_ard(st, dir = ".", output_id = id, save = FALSE))
      .ai_ard_by_subject(ard, subject_ids(), .ai_study_facts_of(here)$subjects)
    }, error = function(e) TRUE)
  }
  .ai_step_said("read the drafts")
  res <- withCallingHandlers(tfl_ai_collect_answers(study_dir), message = log_message,
                             warning = log_warning)
  r <- res$reports
  r$rtf <- NA_character_
  r$png <- NA_character_
  r$rtf_problem <- NA_character_
  r$built <- NA_character_
  if (!is.null(requests)) {
    bad <- setdiff(requests, r$request)
    if (length(bad)) {
      tflspec::.ard_stop(sprintf("%s: no request %s; the requests are %s.", fn,
                        paste(sQuote(bad, FALSE), collapse = ", "),
                        paste(unique(r$request), collapse = ", ")))
    }
  }
  # 6-4-3-3: the SPEC checks with the study's data (tflspec::tfl_check_spec())
  # of the reports to build, before they are built: their errors and
  # warnings in each report's status (an error: not built; warnings only:
  # built).  6-4-3-4: the errors and the data checks' warnings go into the
  # request's repair; the other warnings are only said.  `repair_warn`: a
  # report whose warnings ask for a repair (the collect's own, as before,
  # and the data checks'), for the API route's loop
  r$repair_warn <- r$status %in% "warning"
  ask <- which(r$status %in% c("ok", "warning") & !is.na(r$file) &
                 (is.null(requests) | r$request %in% requests))
  if (length(ask)) {
    .ai_step_said("check the drafts: ", paste(unique(r$output_id[ask]), collapse = ", "))
    checks <- withCallingHandlers(
      .ai_check_drafts(study_dir, output_id = unique(r$output_id[ask]), area = .ai_area(study_dir)),
      message = log_message, warning = log_warning)
    if (!is.null(checks)) r[ask, ] <- .ai_merge_levels(r[ask, , drop = FALSE], checks)
    res$settled <- checks$settled
    p <- checks$problems
    if (is.data.frame(p)) p <- p[p$level == "error" | .ai_repair_check(p$message), , drop = FALSE]
    r$repair_warn[ask] <- r$repair_warn[ask] |
      r$output_id[ask] %in% p$output_id[p$level %in% "warning"]
    # (what the agent reads has the check's values as the AI may have them)
    if (is.data.frame(p) && nrow(p)) p$message <- .ai_values_said(p$message, study_dir)
    res$check_repairs <- .ai_check_repairs(study_dir, r[ask, , drop = FALSE], p)
  }
  todo <- which(r$status %in% c("ok", "warning") & !is.na(r$file))
  # the reports not asked for this time: as the last run left them
  done <- .ai_built_read(study_dir)
  keep_as <- function(i) {
    b <- done[match(r$output_id[i], done$output_id), , drop = FALSE]
    if (!nrow(b) || is.na(b$output_id)) return(FALSE)
    # its last build failed: still so
    if (!is.na(b$problem) && nzchar(b$problem)) {
      r$rtf_problem[i] <<- gate(b$problem)
      return(TRUE)
    }
    if (.ai_built_there(study_dir, b)) {
      r$rtf[i] <<- b$rtf
      r$png[i] <<- b$png
      r$built[i] <<- "kept"
      TRUE
    } else FALSE
  }
  if (!is.null(requests)) {
    for (i in setdiff(todo, which(r$request %in% requests))) keep_as(i)
    todo <- intersect(todo, which(r$request %in% requests))
  }
  # (6-6-1-2-3: the check of one draft being mended, .ai_api_check(only = ):
  # the request's others are not built -- no time lost on them, and none of
  # their problems in the mending)
  only <- getOption("tflplanner.ai_only")
  if (!is.null(only)) {
    for (i in todo[!r$output_id[todo] %in% only]) keep_as(i)
    todo <- todo[r$output_id[todo] %in% only]
  }
  built_any <- length(todo) > 0L
  withCallingHandlers(if (length(todo)) {
    old <- setwd(study_dir)
    on.exit(setwd(old), add = TRUE)
    # (a study with the AI's drafts apart: they are read and built, into ai/output)
    area_opt <- .ai_area_options(".")
    if (!is.null(area_opt)) on.exit(options(area_opt), add = TRUE)
    st <- tryCatch(tflspec::tfl_read_study_spec("."), error = function(e) e)
    outs <- if (!inherits(st, "error")) {
      tryCatch(suppressWarnings(tflspec::tfl_read_outputs(".", skip_bad = TRUE)), error = function(e) e)
    }
    # (what the check adds to a draft, .ai_answer_overall(): for the build too)
    # (the ARD is built from the report files: from a copy that has them)
    from <- NULL
    if (is.list(outs) && !inherits(outs, "error")) {
      a <- .ai_answer_overall(list(outputs = outs))
      if (!is.null(a$assumption_rows)) {
        from <- tempfile("ai-run-outputs-")
        dir.create(from)
        on.exit(unlink(from, recursive = TRUE), add = TRUE)
        file.copy(list.files(tflspec::.outputs_dir("."), full.names = TRUE), from)
        for (id in unique(a$assumption_rows$output_id)) {
          tflspec::tfl_write_output(a$outputs[[id]], file.path(from, paste0(id, ".yml")))
        }
        from <- normalizePath(from, winslash = "/")
        outs <- a$outputs
      }
    }
    if (inherits(st, "error") || inherits(outs, "error")) {
      e <- if (inherits(st, "error")) st else outs
      r$rtf_problem[todo] <- gate(paste("the study could not be read:",
                                        tflspec::.ai_one_line(conditionMessage(e))))
    } else {
      # (the study's rounding, as the programs' setup sets it)
      old_r <- tflspec::.study_rounding_option(st)
      on.exit(options(old_r), add = TRUE)
      out_dir <- st$study$settings$output_path %||% tflspec::tfl_study_layout()[["tfl"]]
      # (the drafts' RTF under ai/, as the study's under its output path)
      if (!is.null(area_opt)) out_dir <- file.path("ai", out_dir)
      common <- .ai_built_common(st)
      for (i in todo) {
        id <- r$output_id[i]
        # unchanged since the last run, its files there: kept
        key <- .ai_built_key(id, common)
        b <- done[match(id, done$output_id), , drop = FALSE]
        if (!isTRUE(rebuild) && nrow(b) && identical(b$key, key) && .ai_built_there(".", b) &&
            (!isTRUE(rtf) || !is.na(b$rtf))) {
          r$rtf[i] <- b$rtf
          r$png[i] <- b$png
          r$built[i] <- "kept"
          next
        }
        .ai_step_said("build ", id)
        made <- tryCatch({
          # (a listing whose columns have no widths: fitted to its data, for
          # this build alone, as a table's below)
          outs[[id]] <- tflspec::.ai_listing_widths_set(outs[id], ".")$outs[[id]]
          o <- tflspec::tfl_resolve_output(outs[[id]], st)
          dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
          f <- file.path(out_dir, paste0(id, ".rtf"))
          if (identical(o$kind, "figure")) {
            # drawn by its program, as tflplanner draws it: the PNG, then the RTF
            fig <- .ai_fig_draw(st, o, out_dir)
            # what it drew, in words, beside the PNG (the agent's check)
            tryCatch(.ai_fig_facts_write(fig$plot, fig$png, subject_ids(),
                                         .ai_fig_summary_only(o, .ai_study_datasets(st), by_subject = own_by_subject(o, id)),
                                         known = .ai_known_words(here), alone = alone_words()),
                     error = function(e) NULL)
            .ai_review_write(o, st, id, f)
            if (isTRUE(rtf)) {
              suppressMessages(rtfreporter::generate_rtfreport(
                tflspec::tfl_report(o, content = fig$plot, study = st), f, overwrite = tflspec::tfl_report_overwrite(o)))
            }
            list(rtf = if (isTRUE(rtf)) f, png = fig$png)
          } else if (identical(o$kind, "listing") && identical(tflspec::tfl_content_source(o)$kind, "records")) {
            # a listing: its records (read with rtf = FALSE too), laid out
            recs <- tflspec::.listing_data_of(o, st, ".")
            doc <- if (isTRUE(rtf)) {
              plan <- suppressMessages(tflspec::tfl_content_run(o, recs, study = st))
              doc <- tflspec::tfl_report(o, content = plan, study = st)
              suppressMessages(rtfreporter::generate_rtfreport(doc, f, overwrite = tflspec::tfl_report_overwrite(o)))
              doc
            }
            # its program and what it came out as, for the agent's review
            .ai_review_write(o, st, id, f, doc, subject_ids(), alone = alone_words())
            list(rtf = if (isTRUE(rtf)) f)
          } else {
            # (a table with parts -- a listing with its summary, pk_conc --
            # reads each object by name: the ARD, the records)
            # (a table of its own content code: what it reads, as its program
            # reads it, .own_content_data())
            files <- options(tflspec.outputs_dir = from %||% getOption("tflspec.outputs_dir"))
            ard <- tryCatch(
              if (inherits(o$content, "tfl_r")) tflspec::.own_content_data(o, st, ".") else
                if (any(vapply(o$content, tflspec::.is_part, NA))) tflspec::.parts_objects(o, st, ".") else {
                  a <- suppressMessages(tflspec::tfl_build_ard(st, dir = ".", output_id = id, save = FALSE))
                  if (!is.null(a$output_id)) a[a$output_id %in% id, , drop = FALSE] else a
                }, finally = options(files))
            # a table whose columns have no widths: the usual layout's
            # (the stub wider), for this build alone -- the draft is read, not
            # written; step 4 writes them when it copies it (.ai_adopt_widths())
            .ai_step_said("build ", id, ": lay out")
            if (isTRUE(rtf)) {
              plan <- suppressMessages(tflspec::tfl_content_run(o, ard, study = st))
              w <- tflspec::.ai_table_widths(outs[[id]], o, plan)
              if (!is.null(w)) {
                o <- tflspec::tfl_resolve_output(w, st)
                plan <- suppressMessages(tflspec::tfl_content_run(o, ard, study = st))
              }
            }
            doc <- if (isTRUE(rtf)) {
              doc <- tflspec::tfl_report(o, content = plan, study = st)
              suppressMessages(rtfreporter::generate_rtfreport(doc, f, overwrite = tflspec::tfl_report_overwrite(o)))
              doc
            }
            # (more than the ARD read -- records: a table's own content
            # code, its parts)
            .ai_review_write(o, st, id, f, doc, subject_ids(),
                             records = !is.data.frame(ard) && length(setdiff(names(ard), "ard")) > 0L,
                             alone = alone_words(), by_subject = own_by_subject(o, id, ard))
            list(rtf = if (isTRUE(rtf)) f)
          }
        }, error = function(e) structure(tflspec::.ai_one_line(conditionMessage(e)), class = "failed"))
        if (inherits(made, "failed")) {
          r$rtf_problem[i] <- gate(unclass(made))
          # the last run's RTF and PNG are not this answer's: gone
          old_files <- c(file.path(out_dir, paste0(id, c(".rtf", ".png", "-facts.txt", ".R"))), b$rtf, b$png)
          old_files <- unique(old_files[!is.na(old_files) & nzchar(old_files)])
          unlink(old_files[file.exists(old_files)])
          # (said again by a run that does not build it)
          done <- rbind(done[!done$output_id %in% id, , drop = FALSE],
                        data.frame(output_id = id, key = key, rtf = NA_character_,
                                   png = NA_character_, problem = r$rtf_problem[i],
                                   stringsAsFactors = FALSE))
        } else {
          if (!is.null(made$rtf)) r$rtf[i] <- gsub("\\\\", "/", made$rtf)
          if (!is.null(made$png)) r$png[i] <- gsub("\\\\", "/", made$png)
          r$built[i] <- "built"
          done <- rbind(done[!done$output_id %in% id, , drop = FALSE],
                        data.frame(output_id = id, key = key, rtf = r$rtf[i], png = r$png[i],
                                   problem = NA_character_, stringsAsFactors = FALSE))
        }
      }
      done$problem <- gate(done$problem)
      .ai_built_write(".", done)
    }
  }, message = log_message, warning = log_warning)
  .ai_step_said("write what was found")
  if (built_any || length(log_lines)) .ai_build_log_write(study_dir, gate(log_lines))
  # a report that passed its checks but could not be built: a repair, as
  # for an answer with errors
  .ai_build_repairs(study_dir, r)
  # the requests built in this run: their rows in ai/progress.md
  .ai_progress_built(study_dir, r, todo)
  res$reports <- r
  res$settled_language <- .ai_fix_language(study_dir)
  res <- .ai_run_next(res)
  # every default the drafts took, the most important first
  .ai_defaults_write(study_dir)
  tflspec::.ai_write_text(.ai_status_text(res, study_dir), file.path(study_dir, "ai", "status.md"))
  message(sprintf("%s; see ai/status.md.", .ai_count_text(res)))
  invisible(res)
}

# The build's messages, appended to ai/build.log under the run's date
.ai_build_log_write <- function(dir, lines) {
  f <- file.path(dir, "ai", "build.log")
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  old <- if (file.exists(f)) readLines(f, warn = FALSE, encoding = "UTF-8") else character()
  tflspec::.ai_write_text(c(old, if (length(old)) "",
                   sprintf("# %s: run.R", format(Sys.time(), "%Y-%m-%d %H:%M")),
                   if (length(lines)) lines else "(no messages)"), f)
  invisible(f)
}

# ---- what the last run built: ai/built.csv ---------------------------------------
# A report's key: its report file's md5, the study's files' (study.yml,
# spec/data.yml, spec/defaults.yml, spec/templates/), the ADaM files' size
# and time, the packages' versions.  The same key, its RTF / PNG there:
# nothing to build.

.ai_built_file <- function(dir) file.path(dir, "ai", "built.csv")

.ai_built_read <- function(dir) {
  f <- .ai_built_file(dir)
  empty <- data.frame(output_id = character(), key = character(), rtf = character(),
                      png = character(), problem = character(), stringsAsFactors = FALSE)
  if (!file.exists(f)) return(empty)
  x <- tryCatch(tflspec::.csv_read(f, stringsAsFactors = FALSE, colClasses = "character"),
                error = function(e) empty)
  # (a file of an older tflspec: no problem column, every row built)
  if (nrow(x) && !"problem" %in% names(x)) x$problem <- NA_character_
  if (!all(names(empty) %in% names(x))) return(empty)
  x[names(empty)]
}

.ai_built_write <- function(dir, x) {
  dir.create(file.path(dir, "ai"), recursive = TRUE, showWarnings = FALSE)
  tflspec::.csv_write(x[order(x$output_id), , drop = FALSE], .ai_built_file(dir))
}

# its RTF (and PNG) are still there
.ai_built_there <- function(dir, b) {
  ok <- function(p) is.na(p) || !nzchar(p) || file.exists(file.path(dir, p))
  !is.na(b$rtf) && ok(b$rtf) && ok(b$png)
}

# what every report reads: the study's files (its rounding too), its templates
# and copies of series, the ADaM, the packages
.ai_built_common <- function(st) {
  md5 <- function(f) {
    f <- f[file.exists(f)]
    if (length(f)) paste(basename(f), unname(tools::md5sum(f)), collapse = ";") else ""
  }
  # (the datasets' paths: from the study folder, or whole)
  data <- unlist(lapply(st$data$datasets %||% list(), function(d) d$path), use.names = FALSE)
  data <- data %||% character()
  fi <- file.info(data[file.exists(data)])
  adam <- if (nrow(fi)) paste(rownames(fi), fi$size, format(fi$mtime, "%Y%m%d%H%M%S"), collapse = ";") else ""
  pk <- function(p) if (requireNamespace(p, quietly = TRUE)) format(utils::packageVersion(p)) else "-"
  # (the packages whose version changes what a program makes: a new one
  # builds every report again)
  # ("facts 2": what the facts beside an RTF or a PNG hold changed,
  # 6-6-4-3-2 -- those of a run before are made again)
  # (the programs the report's own build runs through: the study's own ARD functions and the
  # setup files, by what they hold, so an RTF made before they changed is not current)
  prog <- c(list.files(.study_fun_dir, "[.][Rr]$", full.names = TRUE),
            unname(.tflspec_fn(".setup_paths")(tflspec::tfl_study_layout())))
  paste("facts 4", md5(tflspec::.study_path(c("study", "data", "defaults", "options"))), .study_series_md5("."),
        md5(prog), adam,
        "tflspec", pk("tflspec"), "rtfreporter", pk("rtfreporter"), "cards", pk("cards"),
        "cardx", pk("cardx"), "ggplot2", pk("ggplot2"), sep = "|")
}

.ai_built_key <- function(id, common) {
  # (the drafts' folder in a study with the AI's drafts apart)
  f <- file.path(tflspec::.outputs_dir("."), paste0(id, ".yml"))
  own <- if (file.exists(f)) unname(tools::md5sum(f)) else ""
  rlang::hash(paste(own, common, sep = "|"))
}

# A report that passed its checks but could not be built: its repair --
#   ai/repairs/<request>-build.md: a file of its own, run.R's -- the checks'
#   repair (<request>.md) is tfl_ai_collect_answers()'s, which removes it
#   when the answer passes; this one stays until the request's reports are
#   built (a collect run in between, a screen's reload, leaves it)
.ai_build_repair_file <- function(dir, request) {
  file.path(dir, "ai", "repairs", paste0(request, "-build.md"))
}

# The SPEC checks with the data before the build (6-4-3-3, 6-4-3-4): their
# repair -- ai/repairs/<request>-check.md, run.R's, written again each run
# of the request and removed when the checks find nothing for it (its
# errors, its data checks' warnings).  A warning of a
# data check says what the data show, not where the cause is: the repair
# asks for a fix only when a document shows it, else a question.  `r` the
# rows of the reports checked, `problems` .ai_check_drafts()'s.
# A warning of the data checks whose warnings go into the repair (6-4-3-4:
# tflspec 5-11-7, a `!=` that drops the rows where the variable is NA;
# 5-11-8, the header N against the counts; 5-11-8-1, an n of subjects that
# counts a subject twice), by its message
.ai_repair_check <- function(message) {
  grepl(paste0("^(the header N [(]|n counts records, not subjects)|",
               " drops [0-9]+ rows? of \\S+ where \\S+ is NA [(]a filter keeps only TRUE[)]"),
        ifelse(is.na(message), "", message))
}

.ai_check_repair_file <- function(dir, request) {
  file.path(dir, "ai", "repairs", paste0(request, "-check.md"))
}

.ai_check_repairs <- function(dir, r, problems) {
  p <- if (is.data.frame(problems)) problems[!is.na(problems$output_id), , drop = FALSE]
  # (the requests given one: their reports, for the next step)
  out <- list()
  for (q in unique(r$request)) {
    f <- .ai_check_repair_file(dir, q)
    pq <- if (!is.null(p)) p[p$output_id %in% r$output_id[r$request == q], , drop = FALSE]
    if (is.null(pq) || !nrow(pq)) {
      if (file.exists(f)) unlink(f)
      next
    }
    line <- function(x) {
      if (!nrow(x)) return("- (none)")
      sprintf("- %s: %s%s: %s", x$output_id, x$part, ifelse(!is.na(x$item) & nzchar(x$item), paste0(", ", x$item), ""),
              x$message)
    }
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    tflspec::.ai_write_text(c(
      sprintf("# Repair: %s -- the checks with the study's data", q), "",
      "The drafts read, and the program checked them with the study's data before building them.",
      "A report with an error is not built; one with warnings only is built. (Other warnings",
      "are in ai/status.md; they ask for no repair.)", "",
      "A check says what the data show; it cannot know where the cause is (the draft, the data,",
      "or what the shell means). For each problem:", "",
      "- When a document (the shell, the SAP, the ADaM specification) shows the cause, fix the",
      "  draft (ai/spec/outputs/<id>.yml) and return it whole.",
      "- When none does, leave the draft as it is and write a question for the statistician,",
      "  as you write your other questions: quote the problem and say what you would check.", "",
      sprintf("Then run `Rscript ../run.R %s` from `ai/`.", q), "",
      "## Errors", "", line(pq[pq$level == "error", , drop = FALSE]), "",
      "## Warnings", "", line(pq[pq$level == "warning", , drop = FALSE])), f)
    out[[q]] <- unique(pq$output_id)
  }
  invisible(out)
}

# The package a build problem says is missing (R's "there is no package
# called 'x'", tflspec's "needs the x package"), else NA: the PC's to
# install, no fault of the answer
.ai_missing_package <- function(x) {
  rx <- c("there is no package called [^A-Za-z0-9.]*([A-Za-z][A-Za-z0-9.]*)",
          "needs the ([A-Za-z][A-Za-z0-9.]*) package")
  out <- rep(NA_character_, length(x))
  for (re in rx) {
    hit <- is.na(out) & !is.na(x) & grepl(re, x, perl = TRUE)
    out[hit] <- sub(paste0("^.*?", re, ".*$"), "\\1", x[hit], perl = TRUE)
  }
  out
}

.ai_build_repairs <- function(dir, r) {
  bad <- r[!is.na(r$rtf_problem), , drop = FALSE]
  # (a missing package is no repair of the answer: status.md says to install it)
  bad <- bad[is.na(.ai_missing_package(bad$rtf_problem)), , drop = FALSE]
  # a request whose reports are all built (or kept) now: its build repair goes
  ok <- setdiff(unique(r$request[r$built %in% c("built", "kept")]), bad$request)
  for (q in ok) {
    f <- .ai_build_repair_file(dir, q)
    if (file.exists(f)) unlink(f)
  }
  if (!nrow(bad)) return(invisible())
  rd <- file.path(dir, "ai", "repairs")
  dir.create(rd, recursive = TRUE, showWarnings = FALSE)
  for (q in unique(bad$request)) {
    b <- bad[bad$request == q, , drop = FALSE]
    tflspec::.ai_write_text(c(
      sprintf("# Repair: %s -- could not be built", q), "",
      "The drafts passed their checks, but a report could not be built. Fix its draft",
      sprintf("(ai/spec/outputs/<id>.yml) and run `Rscript ../run.R %s` from `ai/`.", q), "",
      "## Could not be built", "",
      sprintf("- %s: %s", b$output_id, b$rtf_problem)), .ai_build_repair_file(dir, q))
    # (counted as a repair of the request's first draft, for tfl_ai_compare())
    a <- file.path(dir, "ai", "spec", "outputs", paste0(b$output_id[1L], ".yml"))
    if (file.exists(a)) .ai_repair_log(rd, q, a)
  }
  invisible()
}

# ---- ai/status.md -----------------------------------------------------------------

# The count of the reports: those the answers have (a report asked for and
# not in its answer, or not answered yet, is not one) and the TOC items,
# and how many have an RTF
.ai_count_text <- function(res) {
  r <- res$reports
  made <- sum(!is.na(r$rtf))
  m <- res$toc_items %||% NA_integer_
  if (is.na(m)) return(sprintf("%d of %d reports have an RTF", made, nrow(r)))
  have <- r$status != "no answer" & !grepl("^not in the answer", ifelse(is.na(r$first), "", r$first))
  sprintf("Reports (in the answers) %d, TOC items %d: %d have an RTF", sum(have), m, made)
}

# The run's own next steps, over the collection's: a report that passed its
# checks and was not built in this run, or could not be built (a package
# missing, or a build error).  The text, and its kind and values (as
# tfl_ai_collect_answers()'s `next_kind` / `next_args`).  `res` with them.
.ai_run_next <- function(res) {
  r <- res$reports
  nxt <- res$next_steps
  nk <- res$next_kind %||% stats::setNames(rep(NA_character_, length(nxt)), names(nxt))
  na <- res$next_args %||% stats::setNames(vector("list", length(nxt)), names(nxt))
  bad <- r[!is.na(r$rtf_problem), , drop = FALSE]
  # passed its checks, never built (a run of other requests only)
  wait <- r[r$status %in% c("ok", "warning") & is.na(r$rtf) & is.na(r$rtf_problem) &
              is.na(r$built), , drop = FALSE]
  for (w in unique(wait$request)) {
    ids <- wait$output_id[wait$request == w]
    nxt[w] <- sprintf("the answer passed its checks; %s not built yet: run `Rscript run.R %s`",
                      paste(ids, collapse = ", "), w)
    nk[w] <- "not_built"
    na[[w]] <- list(reports = ids)
  }
  # the SPEC checks with the data found problems (6-4-3-4): their repair
  for (w in names(res$check_repairs)) {
    ids <- res$check_repairs[[w]]
    f <- sprintf("ai/repairs/%s-check.md", w)
    nxt[w] <- sprintf(paste0("the checks with the study's data found problems in %s: follow %s (fix a ",
                             "draft only where a document shows the cause, else ask the statistician)"),
                      paste(ids, collapse = ", "), f)
    nk[w] <- "check_problems"
    na[[w]] <- list(reports = ids, repair = f)
  }
  pkg <- .ai_missing_package(bad$rtf_problem)
  for (i in seq_len(nrow(bad))) {
    w <- bad$request[i]
    if (!is.na(pkg[i])) {
      nxt[w] <- sprintf(paste0("the answer passed its checks but %s could not be built: R has no ",
                               "package %s on this PC -- not the answer's fault, do not change it. ",
                               "Ask the person to install it (install.packages(\"%s\")) in a ",
                               "question, go on with the next request, and run `Rscript run.R %s` ",
                               "again once it is installed"),
                        bad$output_id[i], pkg[i], pkg[i], w)
      nk[w] <- "no_package"
      na[[w]] <- list(report = bad$output_id[i], package = pkg[i])
    } else {
      nxt[w] <- sprintf(paste0("the answer passed its checks but %s could not be built (%s): ",
                               "fix the answer (ai/repairs/%s-build.md) and run again"),
                        bad$output_id[i], bad$rtf_problem[i], w)
      nk[w] <- "build_failed"
      na[[w]] <- list(report = bad$output_id[i], problem = bad$rtf_problem[i],
                      repair = sprintf("ai/repairs/%s-build.md", w))
    }
  }
  res$next_steps <- nxt
  res$next_kind <- nk
  res$next_args <- na
  res
}

.ai_status_text <- function(res, study_dir = NULL) {
  r <- res$reports
  # (a file of single subjects: its path is not given, 6-6-4-3-2)
  rtf <- ifelse(is.na(r$rtf), "none", r$rtf)
  if (!is.null(study_dir)) {
    hide <- !is.na(r$rtf) & vapply(r$rtf, function(f) !is.na(f) && .ai_single_subjects(study_dir, f), NA,
                                   USE.NAMES = FALSE)
    rtf[hide] <- ifelse(r$type[hide] %in% "figure", "built; its picture is not for the agent",
                        "built; the file holds single subjects and is not for the agent")
  }
  cell <- function(x) ifelse(is.na(x), "", gsub("|", "/", x, fixed = TRUE))
  nxt <- res$next_steps
  c(sprintf("# Status (written by run.R, %s; the defaults the drafts took: ai/defaults.md)",
            format(Sys.time(), "%Y-%m-%d %H:%M")),
    "",
    "Messages: ai/build.log",
    "",
    paste0(.ai_count_text(res), "."),
    "",
    .ai_templates_status(res$templates),
    "",
    "| request | report | answer | RTF | the first problem |",
    "|---|---|---|---|---|",
    sprintf("| %s | %s | %s | %s | %s |", r$request, r$output_id, r$status,
            rtf, cell(ifelse(is.na(r$rtf_problem), .ai_values_said(r$first, study_dir),
                                                              r$rtf_problem))),
    "",
    "## Next, each request",
    "",
    if (length(nxt)) sprintf("- %s: %s", names(nxt), nxt) else "- (no request)",
    if (length(res$stray)) c("", sprintf(paste0("Not read (no request asks for them): %s -- ",
                                                "a draft's name is its report's id."),
                                         paste(res$stray, collapse = ", "))),
    .ai_settled_text(res$settled, res$settled_language))
}

# What the checks leave to the person (tflspec's rows marked `settled_by`
# "user", .ai_split_settled()): the section of ai/status.md, headed with the
# phrase the app uses for what is set by hand (en, ja); none for no row
.ai_settled_text <- function(settled, language = "en") {
  if (!is.data.frame(settled) || !nrow(settled)) return(character())
  ja <- identical(language, "ja")
  c("", paste("##", if (ja) "\u624b\u3067\u8a2d\u5b9a" else "To set by hand"), "",
    if (ja) "\u4e0b\u306e\u9805\u76ee\u306f\u4e0b\u66f8\u304d\u3067\u306f\u76f4\u305b\u307e\u305b\u3093\u3002\u3042\u306a\u305f\u304c\u8a2d\u5b9a\u3057\u3066\u304f\u3060\u3055\u3044\u3002" else
      "A draft cannot settle these; they are for you to set.",
    "",
    sprintf("- %s: %s%s: %s", ifelse(is.na(settled$output_id), "(study)", settled$output_id), settled$part,
            ifelse(!is.na(settled$item) & nzchar(settled$item), paste0(", ", settled$item), ""),
            settled$message))
}

# ---- spec/toc.yml -------------------------------------------------------------------

# The TOC read from the workbook as spec/toc.yml, in tflplanner's form: the
# reports in the TOC's order, each with its kind, its title, its section
# (the number's first parts: 14.1 of 14.1.1) and its analysis set when the
# TOC row names one of spec/data.yml's (its id or its label) and no other.
# Written when the study has none (or `overwrite`); the path, else nothing.
.ai_toc_yml <- function(dir, shell, overwrite = FALSE, add = FALSE) {
  f <- tflspec::.study_path("toc", dir)
  t <- shell$toc
  # added to a study (add): the TOC there, these reports at its end
  had <- if (isTRUE(add) && file.exists(f)) {
    tryCatch(tflspec::.yaml_read(f)$outputs, error = function(e) NULL)
  }
  if (length(had)) {
    have <- vapply(had, function(e) e$id %||% NA_character_, "")
    t <- t[!t$output_id %in% have, , drop = FALSE]
    if (!nrow(t)) return(character())
  } else if (!nrow(t) || (file.exists(f) && !isTRUE(overwrite))) return(character())
  pop_of <- function(txt) .ai_population_of(dir, txt)$id %||% NA_character_
  # the id written at the top of each item's shell (its best sheet): the
  # file name's {shell_code}; the study's own form (study.yml `ai:
  # shell_code`, the AI kit's settings)
  sy <- tflspec::.study_path("study", dir)
  code_rx <- if (file.exists(sy)) tryCatch(tflspec::.yaml_read(sy)$ai$shell_code,
                                           error = function(e) NULL)
  code_of <- function(i) {
    s <- if (!is.null(t$sheets)) strsplit(tflspec::.na_or(t$sheets[i], ""), " | ", fixed = TRUE)[[1L]][1L]
    if (is.null(s) || is.na(s) || is.null(shell$cells)) return(NA_character_)
    tflspec::.shell_code_of(shell$cells[shell$cells$sheet == s, , drop = FALSE], code_rx)
  }
  # a report written in parts (tfl_ai_read_shell()$toc$parts): a TOC entry
  # a part, in the report's place
  if (!is.null(t$parts) && any(!is.na(t$parts))) {
    t <- do.call(rbind, lapply(seq_len(nrow(t)), function(i) {
      if (is.na(t$parts[i])) return(t[i, , drop = FALSE])
      p <- strsplit(t$parts[i], " | ", fixed = TRUE)[[1L]]
      r <- t[rep(i, length(p)), , drop = FALSE]
      r$output_id <- p
      r$key <- tflspec::.ai_id_key(p)
      r
    }))
  }
  outs <- lapply(seq_len(nrow(t)), function(i) {
    num <- sub("^[A-Z]*", "", t$key[i] %||% "")
    parts <- strsplit(num, ".", fixed = TRUE)[[1L]]
    e <- list(id = t$output_id[i], kind = if (is.na(t$type[i])) "table" else t$type[i])
    if (!is.na(t$title[i]) && nzchar(t$title[i])) e$label <- t$title[i]
    if (length(parts) >= 3L) e$section <- paste(parts[seq_len(length(parts) - 1L)], collapse = ".")
    p <- pop_of(t$text[i])
    if (!is.na(p)) e$population <- p
    sc <- code_of(i)
    if (!is.na(sc)) e$shell_code <- sc
    # its batches (a TOC_<batch> sheet, a column of marks): `sets`, the
    # key the study's planner sheet reads and writes (" | " between them)
    if (!is.null(t$batches) && !is.na(t$batches[i])) {
      e$sets <- as.list(strsplit(t$batches[i], " | ", fixed = TRUE)[[1L]])
    }
    e
  })
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  outs <- c(had %||% list(), outs)
  tflspec::.ai_write_text(yaml::as.yaml(list(outputs = outs), indent.mapping.sequence = TRUE), f)
  f
}

# The analysis set a TOC row names: the one of spec/data.yml whose label or
# id the row's text holds, and no other; NULL when none or several.  As
# tfl_ai_context(population = ): id, label and where.
.ai_population_of <- function(dir, txt) {
  dy <- tflspec::.study_path("data", dir)
  if (is.null(txt) || is.na(txt) || !file.exists(dy)) return(NULL)
  pops <- tryCatch(tflspec::.yaml_read(dy, handlers = list(r = function(x) x))$populations,
                   error = function(e) NULL)
  if (!length(pops)) return(NULL)
  low <- tolower(txt)
  hit <- vapply(pops, function(p) {
    lab <- p$label %||% NA_character_
    id <- p$id %||% NA_character_
    (!is.na(lab) && grepl(tolower(lab), low, fixed = TRUE)) ||
      (!is.na(id) && grepl(sprintf("(^|[^a-z0-9])%s([^a-z0-9]|$)", tolower(id)), low))
  }, NA)
  if (sum(hit) != 1L) return(NULL)
  p <- pops[[which(hit)]]
  out <- list(id = p$id, label = p$label, where = if (!is.null(p$where)) as.character(p$where))
  out[!vapply(out, is.null, NA)]
}

# The agent's one message: the study folder's name (its paths are from
# it); `templates`: a template where one fits; `language`: the chat's.
# The requests are not named: the agent does every one of
# ai/requests/index.md in order, and "continue" goes on from the first
# with a draft missing.
.ai_agent_prompt <- function(study, templates = FALSE, language = "en", run = "one", build = FALSE) {
  paste0("First read ai/AGENTS.md in this folder and follow it. ",
    "The workspace is the ai folder of the study ", study,
    ": every path is from it; open nothing outside it. ",
    "Go on from ai/progress.md: the first request not done. ",
    "Process each request on its own: read ai/progress.md, ai/decisions.md and that request ",
    "(only it), write its drafts", if (isTRUE(templates)) " (a template where one fits, ai/AGENTS.md)" else "",
    ", nothing of the look but the column widths, and mark what you could not settle under ai: confirm. ",
    if (identical(run, "batch")) paste0(
      "Start with a batch of ALL the requests that are left, as ai/AGENTS.md says: do not ask me now; ",
      "take your defaults and note every question in ai/questions-end.md; ",
      if (build) "build and check each request; when all are built, post" else
        "write each request's drafts; when all are drafted, post",
      " the questions and the defaults in one message, in ",
      .ai_language_name(language), ", and wait for my answers. ") else paste0(
      "Start with ONE request: ask me here, in ", .ai_language_name(language),
      ", only what defines its reports and neither the documents nor the usual convention ",
      "settles (ai/AGENTS.md: what to decide yourself, what to confirm, what to ask), numbered, with the ",
      "choices and your default -- then wait for my answers. Record them in ai/decisions.md, write the drafts, ",
      if (build) "build and check them, and then stop and show the menu. " else
        "and then stop and show the menu. "),
    "At the menu I answer with c (the next request), a number (that many requests together) or ",
    "a (all the rest together). Read only the request and the files it names; ",
    if (build) paste0("run only `Rscript ../run.R <request>` (ai/AGENTS.md: *Build and check*), ",
                      "install nothing. ") else "run nothing, install nothing. ",
    "If I say \"stop\", finish the step in hand, write ai/progress.md and stop, saying where; ",
    "when I say \"continue\" or c, go on from ai/progress.md. ",
    "When every request is done, review each draft against the list under \"Before you ",
    "stop\" in ai/AGENTS.md and fix what fails; then stop and tell me the files written, ",
    "the decisions added, what is to confirm, and what the review changed.")
}

# ai/progress.md, the agent's work queue: one row a request, status todo.
# Never written over (the agent keeps it, and a new prepare must not undo it).
.ai_progress_write <- function(dir, req) {
  f <- file.path(dir, "ai", "progress.md")
  if (file.exists(f) || is.null(req) || !nrow(req)) return(invisible(NULL))
  tflspec::.ai_write_text(c("# Progress", "",
                   "| request | reports | status | batch | questions |",
                   "|---|---|---|---|---|",
                   sprintf("| %s | %s | todo | | |", req$request, req$outputs)), f)
  invisible(f)
}

# After a run, the status of the requests it built, in ai/progress.md (when
# it is there): `built` when all the request's reports built, `failed` when
# one did not.  A row at `checked` or `reworked` stays, unless the build
# failed; the other columns are not touched.  `r` is the run's reports,
# `todo` the rows it built.
.ai_progress_built <- function(dir, r, todo) {
  f <- file.path(dir, "ai", "progress.md")
  if (!file.exists(f) || !length(todo)) return(invisible(NULL))
  req <- unique(r$request[todo])
  req <- req[!is.na(req)]
  failed <- vapply(req, function(q) {
    any(!is.na(r$rtf_problem[r$request %in% q]) & nzchar(r$rtf_problem[r$request %in% q]))
  }, NA)
  ok <- vapply(req, function(q) all(r$built[r$request %in% q] %in% c("built", "kept")), NA)
  new <- ifelse(failed, "failed", ifelse(ok, "built", NA_character_))
  names(new) <- req
  x <- readLines(f, warn = FALSE, encoding = "UTF-8")
  head <- grep("^[|]", x)
  if (!length(head)) return(invisible(NULL))
  cells <- strsplit(x[head[1L]], "|", fixed = TRUE)[[1L]]
  at <- match("status", trimws(cells))
  if (is.na(at)) return(invisible(NULL))
  changed <- FALSE
  for (i in head[-1L]) {
    cl <- strsplit(x[i], "|", fixed = TRUE)[[1L]]
    q <- trimws(cl[2L])
    if (length(cl) < at || !q %in% req || is.na(new[[q]])) next
    old <- trimws(cl[at])
    if (identical(old, new[[q]]) || (old %in% c("checked", "reworked") && new[[q]] != "failed")) next
    pad <- regmatches(cl[at], regexec("^(\\s*).*?(\\s*)$", cl[at]))[[1L]]
    cl[at] <- paste0(if (nzchar(pad[2L])) pad[2L] else " ", new[[q]], if (nzchar(pad[3L])) pad[3L] else " ")
    x[i] <- paste0(paste(cl, collapse = "|"), if (grepl("[|]\\s*$", x[i])) "|" else "")
    changed <- TRUE
  }
  if (changed) tflspec::.ai_write_text(x, f)
  invisible(f)
}

# The inputs tfl_ai_prepare() gave .ai_agent_files(), kept in
# ai/agent_inputs.yml for tfl_ai_refresh_agents().  With `add`, merged into
# the file there: docs (with their docs_from) the union, in order; the
# other values from this call.  From the screen, whose list is the whole one
# (.ai_whole_lists()), the docs are this call's too: one taken off is not sent.
.ai_agent_inputs_write <- function(dir, templates, adam, book, reads, docs, docs_from,
                                   max_reads, add = FALSE) {
  f <- file.path(dir, "ai", "agent_inputs.yml")
  docs <- as.character(docs %||% character())
  from <- as.character(docs_from %||% character())
  if (length(from) != length(docs)) from <- c(from, rep("", length(docs)))[seq_along(docs)]
  old <- if (isTRUE(add) && !.ai_whole_lists() && file.exists(f)) .ai_agent_inputs_read(dir)
  if (!is.null(old) && length(old$docs)) {
    fresh <- !old$docs %in% docs
    docs <- c(old$docs[fresh], docs)
    from <- c(old$docs_from[fresh], from)
  }
  lst <- function(x) as.list(as.character(x %||% character()))
  one <- function(x) if (length(x) && !is.na(x[1L])) as.character(x[1L])
  x <- list(templates = isTRUE(templates), adam = one(adam), book = one(book),
            reads = lst(reads), docs = lst(docs), docs_from = lst(from),
            max_reads = as.integer(max_reads))
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  tryCatch(tflspec::.yaml_write(x, f), error = function(e) NULL)
  invisible(f)
}

# The kept inputs as .ai_agent_files() takes them; NULL when there is no file
.ai_agent_inputs_read <- function(dir) {
  f <- file.path(dir, "ai", "agent_inputs.yml")
  if (!file.exists(f)) return(NULL)
  x <- tflspec::.yaml_read(f)
  # (a file with the versions alone, .ai_kit_record(): no inputs kept)
  if (is.list(x) && length(x) && all(names(x) %in% c("tflplanner", "tflspec", "kit_md5"))) return(NULL)
  chr <- function(v) as.character(unlist(v, use.names = FALSE))
  docs <- chr(x$docs)
  from <- chr(x$docs_from)
  if (length(from) != length(docs)) from <- c(from, rep("", length(docs)))[seq_along(docs)]
  list(templates = isTRUE(x$templates), adam = x$adam, book = x$book,
       reads = chr(x$reads), docs = docs, docs_from = from,
       max_reads = as.integer(x$max_reads %||% 3L))
}

#' Make the agent's instruction files again from the installed version
#'
#' The instruction files in a study's `ai/` are the package's, not the
#' person's: `ai/AGENTS.md`, `ai/instructions-table.md` and
#' `ai/instructions-figure.md`, `ai/.github/copilot-instructions.md`,
#' `ai/CLAUDE.md` and `ai/.claude/settings.json`, `ai/agent_prompt.md` and
#' the know-how in `ai/knowledge/`.  Do not edit them: they are made again,
#' whole, from the installed tflplanner and tflspec.  The study folder's
#' `AGENTS.md`, `.github/copilot-instructions.md` and `run.R` are the
#' study's: written only when missing, never replaced.  A study's own wishes go in its settings (`study.yml`'s `ai:`
#' keys, [tfl_ai_prepare()]'s arguments), in `ai/decisions.md`, or in the
#' company's reference ([tfl_ai_reference_build()]).
#'
#' This call makes those in `ai/` again from the installed version -- after a
#' package update, or after `study.yml`'s `ai:` keys change (review,
#' language, ...) -- with the study's settings and the inputs
#' [tfl_ai_prepare()] recorded (`ai/agent_inputs.yml`; a study prepared
#' before it was recorded: the defaults).  Each file it replaces with a
#' different text is first copied to `ai/.backup/<date-time>/`, at its path
#' from the study folder, and a message names them all -- among them
#' `ai/.claude/settings.json`: permissions added there by hand are replaced
#' too, and are in the backup.  The requests, the drafts (`ai/spec/`),
#' `ai/decisions.md`, `ai/study_facts.md`, `ai/adam_summary.md`,
#' `ai/templates.md`, the progress, questions and defaults and the study's
#' SPEC are not touched.  The versions that made the files are kept in
#' `ai/agent_inputs.yml` (and `ai/prepare.yml`); while the installed ones
#' differ, tflplanner's AI tab offers "Update" (this call), and `run.R`
#' ([tfl_ai_run()]), the API's send ([tfl_ai_api_start()]) and making or
#' adding requests ([tfl_ai_prepare()], [tfl_ai_write_requests()]) make
#' them again first, as this call does.
#'
#' @param study_dir The study folder (default: the working directory).
#' @return The files written, invisibly, with the attributes `replaced`
#'   (the files replaced with a different text, from the study folder) and
#'   `backup` (the folder of their old copies; `NULL` when none changed).
#' @seealso [tfl_ai_prepare()]
#' @export
tfl_ai_refresh_agents <- function(study_dir = ".") {
  fn <- "tfl_ai_refresh_agents()"
  snap <- .ai_kit_snapshot(study_dir)
  # (an earlier version's ADaM summary goes with them; one that cannot be
  # made again now is said at the send, .ai_summary_renew())
  summary <- if (.ai_summary_old(study_dir)) tryCatch(.ai_summary_again(study_dir), error = function(e) NULL)
  summary_edited <- !is.null(summary) && .ai_summary_edited(study_dir)
  before <- .ai_written_snapshot(study_dir)
  if (!is.null(summary)) snap[[.ai_summary_rel]] <- before[[.ai_summary_rel]]
  x <- .ai_agent_inputs_read(study_dir)
  if (is.null(x)) {
    message(fn, ": no ai/agent_inputs.yml (prepared before it was recorded): ",
            "the defaults; run tfl_ai_prepare() again to keep the documents and reads.")
    out <- .ai_agent_files(study_dir, overwrite = TRUE, root = FALSE)
  } else {
    out <- .ai_agent_files(study_dir, overwrite = TRUE, root = FALSE, templates = x$templates,
                           adam = x$adam, book = x$book, reads = x$reads, docs = x$docs,
                           docs_from = x$docs_from, max_reads = x$max_reads)
  }
  # the first message follows `ai: run`
  ai <- file.path(study_dir, "ai")
  if (dir.exists(ai)) {
    s <- tflspec::.ai_spec_settings(study_dir)
    tflspec::.ai_write_text(tflspec::.ai_paths_from_ai(.ai_agent_prompt(
      basename(normalizePath(study_dir, mustWork = FALSE)), templates = isTRUE(x$templates),
      language = s$language, run = s$run, build = .ai_build_on(study_dir))), file.path(ai, "agent_prompt.md"))
    out <- c(out, file.path(ai, "agent_prompt.md"))
    # the shared instructions of each task, from the study's settings
    out <- c(out, .ai_instructions_remake(study_dir))
  }
  if (!is.null(summary)) tflspec::.ai_write_text(summary, file.path(study_dir, .ai_summary_rel))
  rep <- .ai_kit_backup(study_dir, snap, fn)
  edited <- intersect(rep, .ai_kit_edited(study_dir, snap))
  .ai_kit_record(study_dir)
  if (!is.null(summary)) {
    .ai_written_record(study_dir, before)
    if (.ai_summary_rel %in% rep) .ai_summary_note(study_dir, list(edited = summary_edited, backup = attr(rep, "backup")))
  }
  invisible(structure(unique(out), replaced = as.character(rep), edited = edited, backup = attr(rep, "backup")))
}

# tflspec's keep of the study's reports for a pass (R/outputs_once.R there):
# open it (TRUE when this call opened it, to close it after) and close it.
# A tflspec without it: nothing kept, every build reads as before
.ai_outputs_once_open <- function() {
  f <- get0(".outputs_once_open", envir = asNamespace("tflspec"), mode = "function", inherits = FALSE)
  is.function(f) && isTRUE(f())
}

.ai_outputs_once_close <- function() {
  f <- get0(".outputs_once_close", envir = asNamespace("tflspec"), mode = "function", inherits = FALSE)
  if (is.function(f)) f()
  invisible()
}
