# ============================================================================
#  The agent's work: it asks, the drafts are the answers (2026-10-29, the
#  AI flow made again)
# ----------------------------------------------------------------------------
#  tfl_ai_prepare(): the agent writes each report's skeleton as a draft
#  (ai/spec/outputs/<id>.yml) after asking the person in the chat what
#  defines the report and is not settled; it keeps the answers in
#  ai/decisions.md (one structured line a decision) and marks what it could
#  not settle under the draft's `ai: confirm`.  The person's check
#  (tfl_ai_collect_answers() / run.R) reads the drafts as the answers of
#  their requests -- the same checks, repairs, assumptions, status -- and
#  puts the drafts' `ai:` blocks back.
#
#    .ai_spec_settings()      study.yml's ai: keys over the defaults
#    tfl_ai_decisions_*()     ai/decisions.md read and written
#    .ai_decisions_block()    a request's "Decisions that may apply"
#    .ai_drafts_to_answers()  the drafts as the check's answers
#    tfl_ai_confirm()         what is marked to confirm
# ============================================================================

# ---- the settings ------------------------------------------------------------

# AGENTS-spec.md filled from the settings.  AGENTS.md always holds both ways
# of running (AGENTS-run-one.md: one request, then the menu; AGENTS-run-batch.md:
# a batch, the questions at the end); `run` only decides how the agent starts
# (agent_prompt.md).  `runs` holds the two texts (named `one`, `batch`), else
# they are read from the package
.ai_spec_agents <- function(text, s, runs = NULL) {
  lang <- .ai_language_name(s$language)
  if (is.null(runs)) {
    src <- system.file("ai", "agent", package = "tflplanner")
    rd <- function(f) paste(readLines(file.path(src, f), warn = FALSE, encoding = "UTF-8"),
                            collapse = "\n")
    runs <- list(one = rd("AGENTS-run-one.md"), batch = rd("AGENTS-run-batch.md"))
  }
  # what depends on the agent building and checking itself (review not none
  # everywhere): the texts of the two ways of running
  build <- any(!is.na(s$review))
  n <- s$requests_per_chat
  .ai_fill(text, list(
    run_one = runs$one,
    run_batch = runs$batch,
    run_except = if (build) ", except to run `../run.R` as *Build and check* says" else "",
    one_build = if (build) paste0(", then build\n   and check them at the study's review depth ",
                                  "(*Build and check*)") else "",
    batch_build = if (build) ", then build and check them (*Build and check*)" else "",
    batch_done = if (build) "built and checked" else "drafted",
    batch_defaults = if (build) paste0(
      "then **the defaults you chose yourself**, from the first section of\n",
      "  `ai/defaults.md`, *For the person: the defaults the agent chose* (the\n",
      "  defaults whose source is no document -- your conventions -- merged by\n",
      "  topic across the reports): its groups 1 and 2 in full (*Changes the\n",
      "  numbers*, *Changes the rows or statistics*), then the count of the rest\n",
      "  (group 3 and the defaults a document gave), with \"see ai/defaults.md\".\n",
      "  `run.R` writes that file from the drafts' assumptions, the most important\n",
      "  first; read it before you post, and say in a line that **the defaults can\n",
      "  differ from run to run, so the person should read them too**") else paste0(
      "no list of the defaults you chose yourself: `ai/defaults.md` is written by\n",
      "  `run.R`, which you do not run, so do not read it or cite it; each default you\n",
      "  took is in its entry above"),
    rework_build = if (build) "Build and check only the reworked requests (*Build and check*)." else
      "Do not build or check them: the person runs the check.",
    per_chat = if (isTRUE(n > 0L)) sprintf(paste0(
      "\n- After %d requests in this chat, finish the current one, update ",
      "`ai/progress.md` and stop with \"Open a new chat and give it ai/agent_prompt.md ",
      "(it starts: First read AGENTS.md in this folder and follow it); ",
      "it goes on from ai/progress.md\"."), n) else "",
    language = lang,
    carry_section = if ("section" %in% s$carry) " or its TOC section" else "",
    shell_footnotes = .ai_footnotes_text(s$shell_footnotes),
    titles_rule = .ai_titles_text(s$titles_in_header)))
}

# The titles: the shell's (the TOC's when the shell has none for the report), as `page: titles`, plus a
# line the study's general conventions ask of every output that the shell leaves out (tflspec#960) --
# unless the study standard's header prints the label, the title and the population from the report's
# `label:` and its data's analysis set (its tokens): then none, or they print twice
.ai_titles_text <- function(tokens) {
  if (!length(tokens)) return(paste0("`page: titles`, from the shell (the TOC's title only when none for this ",
                                  "report can be read from the shell; an assumption when it differs from `label`), ",
                                  "plus each line the study's general conventions ask of every output and this ",
                                  "shell leaves out (a population line, written as the other shells write it): an assumption, ",
                                  "`item: titles`, `from:` the conventions' section;"))
  sprintf(paste0("**no `page: titles`**: the study's header prints the report's label, title ",
                 "and population itself (%s) from `label:` and its data's analysis set -- write those two ",
                 "keys (the title as the shell shows it, in `label:`), and no titles, or they print twice;"),
          paste0("{", tokens, "}", collapse = ", "))
}

# A kit text's YAML examples without their titles: each line `titles:` (a
# key alone on its line, as a report's `page:` writes it) and the lines
# indented under it go, and a `page:` left with nothing under it goes too.
# For a study whose header prints the titles (.ai_titles_text()).
.ai_drop_page_titles <- function(txt) {
  x <- strsplit(txt, "\n", fixed = TRUE)[[1L]]
  ind <- function(l) nchar(l) - nchar(sub("^ +", "", l))
  keep <- rep(TRUE, length(x))
  i <- 1L
  while (i <= length(x)) {
    if (grepl("^ *titles:\\s*$", x[i])) {
      d <- ind(x[i])
      j <- i + 1L
      while (j <= length(x) && nzchar(trimws(x[j])) && ind(x[j]) > d) j <- j + 1L
      keep[i:(j - 1L)] <- FALSE
      i <- j
    } else {
      i <- i + 1L
    }
  }
  x <- x[keep]
  # (a `page:` with nothing under it now)
  pg <- which(grepl("^ *page:\\s*$", x))
  gone <- pg[vapply(pg, function(k) k == length(x) || !nzchar(trimws(x[k + 1L])) ||
                      ind(x[k + 1L]) <= ind(x[k]), NA)]
  if (length(gone)) x <- x[-gone]
  paste(x, collapse = "\n")
}

# The output tokens a study's header prints (its titles rule): none without
# a study, or when its settings cannot be read
.ai_prompt_titles_in_header <- function(study_dir) {
  if (is.null(study_dir) || !dir.exists(study_dir)) return(character())
  tryCatch(tflspec::.ai_spec_settings(study_dir)$titles_in_header, error = function(e) character())
}

# Where the shell's footnotes go, as the study standard says: the page's
# footer band (`page: footer`, the package's default) or the table's own
# footnotes (`page: footnotes`)
.ai_footnotes_text <- function(at) {
  if (identical(at, "table")) {
    paste0("this study puts them under the table: `page: footnotes: {\"1\": {left: <text>}, ",
           "\"2\": ...}` (the study's standard).")
  } else {
    paste0("this study puts them in the page's footer: `page: footer: {\"1\": {left: <text>}, ",
           "\"2\": ...}` (the study's standard; the study's own footer lines stay above them).")
  }
}

# a language's name, from its code or itself
.ai_language_name <- function(x) {
  x <- as.character(x %||% "en")[1L]
  names_ <- c(en = "English", ja = "Japanese", de = "German", fr = "French", es = "Spanish",
              zh = "Chinese", ko = "Korean", it = "Italian", pt = "Portuguese")
  if (tolower(x) %in% names(names_)) unname(names_[tolower(x)]) else x
}

# ---- decisions: ai/decisions.md -----------------------------------------------

#' The decisions of a study's AI drafts
#'
#' `ai/decisions.md` holds what the reports follow over the agent's own
#' choices, one line a decision: `- D<n> [<scope>] <topic>: <decision>
#' (<source>)`.  `scope` is `all`, a dataset, a TOC section or report ids;
#' `topic` the item decided.  The agent adds the person's chat answers
#' there ([tfl_ai_prepare()]) and applies
#' a decision to a later report when its scope covers it.  A line of the
#' older form, `- Q<n> (<reports>): <decision>`, is read too (its scope the
#' reports, no topic), and a person's own line without a scope is `all`.
#'
#' `tfl_ai_decisions_read()` reads the file; `tfl_ai_decisions_write()` adds
#' decisions (a data frame with `scope`, `topic`, `decision` and `source`;
#' their ids are given) and returns the file's path.  A row whose `id` is a
#' decision of the file (`"D3"`) replaces that line, in its place; the
#' file's other lines are kept.
#'
#' @param study_dir The study folder.
#' @param x The decisions to add: a data frame with `scope`, `topic`,
#'   `decision`, `source` (`source` may be left out: `"person"`), and
#'   optionally `id`: the decision a row replaces (`NA`: a new one).
#' @return `tfl_ai_decisions_read()`: a data frame, one row a decision:
#'   `id`, `scope`, `topic`, `decision`, `source`, `line` (the line's number
#'   in the file); no rows when the file has none.
#' @examples
#' d <- file.path(tempfile(), "study")
#' dir.create(file.path(d, "ai"), recursive = TRUE)
#' tfl_ai_decisions_write(d, data.frame(scope = "all", topic = "treatment_var.SAF",
#'                                      decision = "TRT01A", source = "person"))
#' tfl_ai_decisions_read(d)
#' @export
tfl_ai_decisions_read <- function(study_dir) {
  empty <- data.frame(id = character(), scope = character(), topic = character(),
                      decision = character(), source = character(), line = integer(),
                      stringsAsFactors = FALSE)
  f <- file.path(study_dir, "ai", "decisions.md")
  if (!file.exists(f)) return(empty)
  lines <- readLines(f, warn = FALSE, encoding = "UTF-8")
  rows <- list(empty)
  in_code <- FALSE
  for (i in seq_along(lines)) {
    l <- lines[i]
    if (grepl("^```", l)) { in_code <- !in_code; next }
    if (in_code || !grepl("^- ", l)) next
    body <- trimws(sub("^- ", "", l))
    # - D3 [ADAE] teae.where: TRTEMFL == "Y" (chat, T-14-3-1)
    m <- regmatches(body, regexec("^(D[0-9]+)\\s+\\[([^]]*)\\]\\s+([^:]+):\\s*(.*)$", body))[[1L]]
    if (length(m)) {
      dec <- m[5L]
      src <- regmatches(dec, regexec("\\(([^()]*)\\)\\s*$", dec))[[1L]]
      if (length(src)) dec <- trimws(sub("\\([^()]*\\)\\s*$", "", dec))
      rows[[length(rows) + 1L]] <- data.frame(
        id = m[2L], scope = trimws(m[3L]), topic = trimws(m[4L]), decision = dec,
        source = if (length(src)) src[2L] else NA_character_, line = i, stringsAsFactors = FALSE)
      next
    }
    # - Q2 (T-14-3-1, T-14-3-2): the decision   (a question's line, before)
    m <- regmatches(body, regexec("^(Q[0-9]+)\\s+\\(([^)]*)\\):\\s*(.*)$", body))[[1L]]
    if (length(m)) {
      rows[[length(rows) + 1L]] <- data.frame(
        id = m[2L], scope = trimws(m[3L]), topic = NA_character_, decision = trimws(m[4L]),
        source = m[2L], line = i, stringsAsFactors = FALSE)
      next
    }
    # the person's own line: every report
    rows[[length(rows) + 1L]] <- data.frame(
      id = NA_character_, scope = "all", topic = NA_character_, decision = body,
      source = "person", line = i, stringsAsFactors = FALSE)
  }
  do.call(rbind, rows)
}

#' @rdname tfl_ai_decisions_read
#' @export
tfl_ai_decisions_write <- function(study_dir, x) {
  .ai_decisions_locked(study_dir, function() .ai_decisions_write1(study_dir, x))
}

# One writer of ai/decisions.md at a time.  A send's own process merges a
# reply's decisions into the file while the person saves answers on the
# screen (6-6-6-3); each reads the file, changes it and writes it whole,
# so without this the later write drops what the other just wrote -- an
# answer, or the AI's decisions.  `fun` runs while this process holds the
# lock: the folder ai/.decisions.lock, made by the one who holds it
# (making a folder either works or fails, on every system) and removed at
# the end.  Whoever finds it waits; a lock older than 20 s is one a
# stopped process left, and is taken over.  Within a process the lock is
# held once (an answer's save holds it and calls the write).
.ai_decisions_lock_held <- new.env()
.ai_decisions_lock_wait <- function() Sys.sleep(0.05)
.ai_decisions_locked <- function(study_dir, fun, wait = 30, stale = 20) {
  lock <- file.path(study_dir, "ai", ".decisions.lock")
  key <- normalizePath(lock, winslash = "/", mustWork = FALSE)
  if (isTRUE(.ai_decisions_lock_held[[key]])) return(fun())
  dir.create(dirname(lock), recursive = TRUE, showWarnings = FALSE)
  t0 <- Sys.time()
  while (!dir.create(lock, showWarnings = FALSE)) {
    age <- as.numeric(difftime(.ai_decisions_now(dirname(lock)), file.mtime(lock), units = "secs"))
    if (!is.na(age) && age > stale) {
      unlink(lock, recursive = TRUE)
      next
    }
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > wait) {
      tflspec::.ard_stop(paste0("ai/decisions.md is being written by another process (", lock,
                                "); nothing was written. Try again."))
    }
    .ai_decisions_lock_wait()
  }
  assign(key, TRUE, envir = .ai_decisions_lock_held)
  on.exit({
    rm(list = key, envir = .ai_decisions_lock_held)
    unlink(lock, recursive = TRUE)
  }, add = TRUE)
  fun()
}

# The time "now" as the drive of `dir` stamps it (a network drive's clock
# is the server's, not this PC's): that of a file just made there
.ai_decisions_now <- function(dir) {
  p <- tempfile(".decisions-now-", tmpdir = dir)
  on.exit(unlink(p), add = TRUE)
  if (!file.create(p, showWarnings = FALSE)) return(Sys.time())
  m <- file.mtime(p)
  if (is.na(m)) Sys.time() else m
}

# ai/decisions.md written whole or not at all (6-6-6-4-1): into a file
# beside it, then renamed over it, so that a reader never sees half of it
# (file.rename() replaces an existing file, on Windows too:
# MoveFileEx(..., MOVEFILE_REPLACE_EXISTING)).  A program holding the file
# open can refuse the rename on Windows: tried again for 2 s, then the
# write stops and the file is as it was.
.ai_decisions_rename <- function(from, to) suppressWarnings(file.rename(from, to))
.ai_decisions_put <- function(text, f) {
  tmp <- file.path(dirname(f), sprintf(".decisions-%d.tmp", Sys.getpid()))
  tflspec::.ai_write_text(text, tmp)
  for (i in seq_len(40L)) {
    if (isTRUE(.ai_decisions_rename(tmp, f))) return(invisible(f))
    .ai_decisions_lock_wait()
  }
  unlink(tmp)
  tflspec::.ard_stop(paste0("Could not write ", f, ": another program holds it open. ",
                            "Nothing was written; close it and try again."))
}

.ai_decisions_write1 <- function(study_dir, x) {
  x <- as.data.frame(x, stringsAsFactors = FALSE)
  for (k in c("scope", "topic", "decision")) {
    if (!k %in% names(x)) tflspec::.ard_stop(sprintf("tfl_ai_decisions_write(): the decisions have `%s`.", k))
  }
  if (!"source" %in% names(x)) x$source <- "person"
  f <- file.path(study_dir, "ai", "decisions.md")
  if (!file.exists(f)) {
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    tflspec::.ai_write_text(paste(readLines(system.file("ai", "agent", "decisions.md", package = "tflplanner"),
                                   warn = FALSE, encoding = "UTF-8"), collapse = "\n"), f)
  }
  have <- tfl_ai_decisions_read(study_dir)
  n <- suppressWarnings(as.integer(sub("^D", "", have$id[grepl("^D[0-9]+$", have$id %||% "")])))
  next_id <- if (length(n)) max(n) + 1L else 1L
  old <- readLines(f, warn = FALSE, encoding = "UTF-8")
  if (!"id" %in% names(x)) x$id <- NA_character_
  lines <- character()
  for (i in seq_len(nrow(x))) {
    sc <- trimws(as.character(x$scope[i]))
    if (!nzchar(sc) || is.na(sc)) sc <- "all"
    # (a decision of the file: its line replaced, where it is)
    at <- if (!is.na(x$id[i])) have$line[which(have$id == x$id[i])[1L]] else NA_integer_
    id <- if (!is.na(at)) x$id[i] else sprintf("D%d", next_id)
    line <- sprintf("- %s [%s] %s: %s (%s)", id, sc, trimws(x$topic[i]),
                    trimws(x$decision[i]), trimws(x$source[i]))
    if (!is.na(at)) {
      old[at] <- line
      next
    }
    lines <- c(lines, line)
    next_id <- next_id + 1L
  }
  .ai_decisions_put(c(old, lines), f)
  invisible(f)
}

# The decisions that apply to a report (`id`), its dataset(s) and its
# section, under the settings' `carry`: the rows, with `how` ("apply":
# applied without asking; "ask": other reports' only, to ask about)
.ai_decisions_for <- function(study_dir, id, datasets = character(), section = NA_character_,
                              settings = tflspec::.ai_spec_settings(study_dir)) {
  d <- tfl_ai_decisions_read(study_dir)
  if (!nrow(d)) { d$how <- character(); return(d) }
  key <- tflspec::.ai_id_key(id)
  carry <- settings$carry
  how <- vapply(seq_len(nrow(d)), function(i) {
    parts <- trimws(strsplit(d$scope[i], ",", fixed = TRUE)[[1L]])
    if ("all" %in% tolower(parts)) return(if ("all" %in% carry) "apply" else "ask")
    ids <- parts[!is.na(tflspec::.ai_id_key(parts))]
    if (any(vapply(ids, function(p) .ai_id_same(tflspec::.ai_id_key(p), key), NA))) return("apply")
    if ("dataset" %in% carry && length(datasets) && any(toupper(parts) %in% toupper(datasets))) return("apply")
    if ("section" %in% carry && !is.na(section) && any(tolower(parts) == tolower(section))) return("apply")
    "ask"
  }, "")
  d$how <- how
  d
}

# The lines a request carries: the decisions that apply to its reports and
# those to ask about (a request's "Decisions that may apply")
.ai_decisions_block <- function(study_dir, ids, datasets = character(), section = NA_character_) {
  s <- tflspec::.ai_spec_settings(study_dir)
  rows <- do.call(rbind, lapply(ids, function(id) {
    d <- .ai_decisions_for(study_dir, id, datasets, section, s)
    if (nrow(d)) d$report <- id
    d
  }))
  if (is.null(rows) || !nrow(rows)) return(character())
  line_of <- function(r) sprintf("- %s [%s] %s: %s", r$id %||% "", r$scope, r$topic %||% "", r$decision)
  apply_ <- rows[rows$how == "apply", , drop = FALSE]
  ask <- rows[rows$how == "ask", , drop = FALSE]
  apply_ <- apply_[!duplicated(apply_$line), , drop = FALSE]
  ask <- ask[!duplicated(ask$line), , drop = FALSE]
  c("## Decisions that may apply", "",
    if (nrow(apply_)) c(paste0("Judge each one for these reports: apply it (`from: D<n>`) only when it clearly ",
                               "holds for this report; else ask, as AGENTS.md *Decisions* says:"), "",
                        vapply(seq_len(nrow(apply_)), function(i) line_of(apply_[i, ]), "")),
    if (nrow(ask)) c("", "These were decided for other reports; ask whether they hold here too:", "",
                     vapply(seq_len(nrow(ask)), function(i) line_of(ask[i, ]), "")),
    "")
}

# ---- the drafts as answers: the person's check --------------------------------

# Where the YAML parser stopped, for the agent: the offending line of the
# file (trimmed, cut to 120 characters) and, for a `"` inside a
# double-quoted text, the one fix.  "" when the error names no line or the
# file cannot be read as text.
.ai_yaml_error_line <- function(msg, file) {
  at <- regmatches(msg, gregexpr("line ([0-9]+)", msg))[[1L]]
  if (!length(at) || !file.exists(file)) return("")
  txt <- tryCatch(suppressWarnings(readLines(file, warn = FALSE, encoding = "UTF-8")),
                  error = function(e) character())
  # the line where it stopped; the line where the construct began when that
  # is past the file's end or blank (a flow never closed)
  ns <- rev(as.integer(sub("line ", "", at, fixed = TRUE)))
  ns <- ns[!is.na(ns) & ns >= 1L & ns <= length(txt)]
  ns <- ns[nzchar(trimws(txt[ns]))]
  if (!length(ns)) return("")
  n <- ns[1L]
  ln <- trimws(txt[n])
  # the first `"` opens a value (after `: `, `[`, `, ` or `- `), and a `"` after
  # it, not escaped, is followed by more text
  ln_ <- gsub("\\\\\"", "", ln)
  quoted <- grepl("did not find expected|mapping values are not allowed", msg) &&
    grepl("^[^\"]*(: |\\[ ?|, |(^|[[:space:]])- )\"[^\"]*\"([[:alnum:]_(]|\")", ln_)
  show <- if (nchar(ln) > 120L) paste0(substr(ln, 1L, 117L), "...") else ln
  tflspec::.ai_one_line(paste0(
    "Line ", n, " reads: ", show,
    if (quoted) paste(" -- a `\"` inside a double-quoted text ends it; write a condition in a text",
                      "with single quotes (`TRTEMFL == 'Y'`).")))
}

# A draft's `ai:` block (assumptions, confirm), by report, from
# ai/spec/outputs/*.yml; kept while the check writes the drafts anew.  A
# file YAML cannot read, with no `id`, or that is no report file (a call's
# `args` given as a text ...), is in `bad` (by the file's name) with why:
# the check refuses it alone, and the agent fixes its form; the other
# drafts are read and built.
.ai_draft_blocks <- function(study_dir) {
  area <- file.path(study_dir, "ai", "spec", "outputs")
  out <- list(blocks = list(), bad = character())
  if (!dir.exists(area)) return(out)
  for (f in list.files(area, "[.]ya?ml$", full.names = TRUE)) {
    id <- sub("[.]ya?ml$", "", basename(f))
    y <- tryCatch(tflspec::.yaml_read_file(f, handlers = tflspec::.yaml_handlers()), error = function(e) e)
    if (inherits(y, "error")) {
      out$bad[id] <- trimws(paste("the YAML cannot be read:", tflspec::.ai_one_line(conditionMessage(y)),
                                  .ai_yaml_error_line(conditionMessage(y), f)))
    } else if (!is.list(y) || is.null(y$id)) {
      out$bad[id] <- "not a report file: no `id`"
    } else if (!identical(.ai_file_id(y$id), id) &&
               !isTRUE(.ai_id_same(tflspec::.ai_id_key(as.character(y$id)[1L]), tflspec::.ai_id_key(id)))) {
      # (the same report number written another way -- "Table 14.1.1" in
      # T-14-1-1.yml -- is the same report)
      out$bad[id] <- sprintf("its `id` is %s, not the file's name: name the file after the id",
                             as.character(y$id)[1L])
    } else {
      # read as the file's id: the same report written another way is no error here
      y_id <- y
      y_id$id <- id
      rd <- tryCatch(tflspec::.output_from_list(y_id, f), error = function(e) e)
      if (inherits(rd, "error")) {
        why <- tflspec::.ai_one_line(conditionMessage(rd))
        if (grepl("`args` is a named list", why, fixed = TRUE)) {
          why <- paste0(why, " A call's `args` (plot.add, a `call` layer) is a mapping, one key an ",
                        "argument, `!r` for R: {fn: theme, args: {axis.text.x: !r element_text(angle = 45)}}.")
        }
        out$bad[id] <- paste("the report file cannot be read:", why)
      } else {
        out$blocks[[id]] <- list(file = f, ai = y$ai, y = y)
      }
    }
  }
  out
}

# The drafts the agent wrote, as the answers the check reads: for each
# request, its reports' draft files become one answer (`answers`/<request>.md,
# a folder of the check's own) in the answer's form -- a table's: the
# header, the outputs, the assumptions; a figure's: its header and its
# template report's parts (`template`, `data`, `content`, as the file
# writes them) -- so tfl_ai_collect_answers() checks,
# repairs, numbers the assumptions and writes the status as it does for an
# answer.  A list: `blocks` (the drafts' `ai:` blocks, to be put back
# after), `bad` (the files refused, with why) and `stray` (the drafts no
# request asks for).
.ai_drafts_to_answers <- function(study_dir, ctxs, answers) {
  .ai_drafts_footer_below(study_dir)
  d <- .ai_draft_blocks(study_dir)
  blocks <- d$blocks
  used <- character()
  files <- list()
  keys <- tflspec::.ai_id_key(names(blocks))
  for (nm in names(ctxs)) {
    ids <- .ai_file_id(ctxs[[nm]]$ids)
    task <- ctxs[[nm]]$context$task %||% "table"
    have <- names(blocks)[vapply(keys, function(k) any(vapply(tflspec::.ai_id_key(ids), .ai_id_same, NA, b = k)), NA)]
    if (!length(have)) next
    used <- c(used, have)
    # (the files read as the request's drafts: their R's functions are checked, 6-4-1-5)
    files[[nm]] <- vapply(have, function(id) blocks[[id]]$file, "", USE.NAMES = FALSE)
    asm <- do.call(c, lapply(have, function(id) {
      a <- blocks[[id]]$ai$assumptions %||% list()
      lapply(a, function(e) { e$output_id <- id; e })
    }))
    if (identical(task, "figure")) {
      # (the figure's template report as its file writes it: an answer's
      # parts are the file's, read again by the answer's reader)
      y <- blocks[[have[1L]]]$y
      body <- c(list(tflspec_ai = list(task = "figure", version = 1L, output_id = have[1L])),
                y[intersect(names(y), .ai_answer_keys$figure)], list(assumptions = asm %||% list()))
    } else {
      outs <- lapply(have, function(id) {
        y <- blocks[[id]]$y
        y$ai <- NULL
        y
      })
      body <- list(tflspec_ai = list(task = "table", version = 1L, outputs = have),
                   outputs = outs, assumptions = asm %||% list())
    }
    txt <- c(sprintf("The report files of %s, from ai/spec/outputs/.", paste(have, collapse = ", ")),
             "", "```yaml",
             sub("\n$", "", yaml::as.yaml(body, indent.mapping.sequence = TRUE, handlers = tflspec::.yaml_out_handlers())),
             "```", "")
    tflspec::.ai_write_text(txt, file.path(answers, paste0(nm, ".md")))
  }
  list(blocks = blocks, bad = d$bad, stray = setdiff(names(blocks) %||% character(), used),
       files = files)
}

# A draft's footer lines (the shell's footnotes, written as `page: footer`)
# are body lines: the study's configuration prints its `last` lines (the
# program, the date) below them, and nothing is moved.
.ai_drafts_footer_below <- function(study_dir) {
  # (the study's footer lines are its configuration's `last` block: a draft's
  # footer lines are body lines, printed above them, so they cannot collide)
  invisible(NULL)
}

# The drafts' `ai:` blocks put back on the files the check wrote (the check
# writes a draft from the answer, without it); a draft the check did not
# write (an answer refused) keeps the agent's file as it was.  What the
# check assumed on its own -- the column widths it filled (item `widths`,
# spec/_assumptions.yml) -- joins the draft's assumptions, so that the next
# check, finding the widths there, still says they were the default ones.
.ai_draft_blocks_restore <- function(study_dir, blocks) {
  area <- file.path(study_dir, "ai", "spec", "outputs")
  af <- tflspec::.study_path("assumptions", study_dir)
  asm <- if (file.exists(af)) tryCatch(tflspec::.yaml_read(af), error = function(e) NULL)
  if (!is.list(asm)) asm <- list()
  for (id in names(blocks)) {
    f <- file.path(area, paste0(id, ".yml"))
    if (!file.exists(f)) next
    o <- tryCatch(tflspec::tfl_read_output(f), error = function(e) NULL)
    if (is.null(o)) next
    ai <- blocks[[id]]$ai
    own <- Filter(function(e) is.list(e) && identical(.ai_file_id(e$output_id %||% ""), id) &&
                    identical(e$item, "widths"), asm)
    had <- any(vapply(ai$assumptions %||% list(), function(e) identical(e$item, "widths"), NA))
    if (length(own) && !had) {
      ai$assumptions <- c(ai$assumptions %||% list(), lapply(own, function(e) {
        e[intersect(names(e), c("where", "item", "assumption", "value", "question"))]
      }))
    }
    if (is.null(ai)) next
    o$ai <- ai
    tflspec::tfl_write_output(o, f)
  }
  invisible(NULL)
}

# ---- what is marked to confirm ----------------------------------------------------

#' What the AI marked to confirm in a study's drafts
#'
#' The agent marks, in a report file's `ai: confirm`, what it
#' could not settle and the person decides in the builder: one row a mark,
#' from the drafts (`ai/spec/outputs/`) and the adopted reports
#' (`spec/outputs/`).  [tfl_check_spec()] lists them too (`level`
#' `"check"`), and the AI review as rule K19.
#'
#' @param study_dir The study folder.
#' @param where `"drafts"`, `"adopted"` or `"both"` (default).
#' @return A data frame: `output_id`, `where`, `item`, `why`, `file`.
#' @export
tfl_ai_confirm <- function(study_dir, where = c("both", "drafts", "adopted")) {
  where <- match.arg(where)
  dirs <- c(if (where != "adopted") file.path(study_dir, "ai", "spec", "outputs"),
            if (where != "drafts") tflspec::.study_path("outputs", study_dir))
  rows <- list(data.frame(output_id = character(), where = character(), item = character(),
                          why = character(), file = character(), stringsAsFactors = FALSE))
  for (d in dirs) {
    if (!dir.exists(d)) next
    for (f in list.files(d, "[.]yml$", full.names = TRUE)) {
      o <- tryCatch(tflspec::tfl_read_output(f), error = function(e) NULL)
      if (is.null(o)) next
      r <- tflspec::.ai_confirm_rows(o)
      if (nrow(r)) { r$file <- .ai_rel_path(study_dir, f); rows[[length(rows) + 1L]] <- r }
    }
  }
  do.call(rbind, rows)
}

.ai_rel_path <- function(study_dir, f) {
  root <- paste0(normalizePath(study_dir, winslash = "/", mustWork = FALSE), "/")
  q <- normalizePath(f, winslash = "/", mustWork = FALSE)
  if (startsWith(q, root)) substring(q, nchar(root) + 1L) else q
}

# The TOC section of a request's reports (the first's), from the shell as
# tfl_ai_read_shell() read it; NA when the TOC has no section
.ai_request_section <- function(shell, outputs) {
  t <- shell$toc
  if (is.null(t) || is.null(t$section)) return(NA_character_)
  ids <- strsplit(outputs, ", ", fixed = TRUE)[[1L]]
  s <- t$section[match(ids, t$output_id)]
  s <- s[!is.na(s) & nzchar(s)]
  if (length(s)) s[1L] else NA_character_
}

# The skeleton's section, under the shared instructions of each task
# (ai/instructions-table.md, -figure.md), from inst/ai/agent/instructions-spec.md
.ai_instructions_spec <- function(study_dir) {
  txt <- paste(readLines(system.file("ai", "agent", "instructions-spec.md", package = "tflplanner"),
                         warn = FALSE, encoding = "UTF-8"), collapse = "
")
  s <- tflspec::.ai_spec_settings(study_dir)
  txt <- .ai_fill(txt, list(shell_footnotes = .ai_footnotes_text(s$shell_footnotes),
                            titles_rule = .ai_titles_text(s$titles_in_header)))
  txt <- .ai_series_names(txt, study_dir)
  # (its examples without `page: titles` when the study's header prints
  # them, as the prompts and ai/templates.md: else a draft copied from one
  # prints them twice)
  if (length(s$titles_in_header)) txt <- .ai_drop_page_titles(txt)
  for (f in list.files(file.path(study_dir, "ai"), "^instructions-.*[.]md$", full.names = TRUE)) {
    old <- readLines(f, warn = FALSE, encoding = "UTF-8")
    if (any(grepl("^## The skeleton (what a draft holds)", old, fixed = TRUE))) next
    # (the figure's file ends with what a template or a step cannot do)
    lim <- if (basename(f) == "instructions-figure.md") {
      readLines(system.file("ai", "agent", "instructions-figure-limits.md", package = "tflplanner"),
                warn = FALSE, encoding = "UTF-8")
    }
    # (the chat-paste form below is for a chat without files; here the answer is the files)
    at <- which(old == "## Your answer")
    if (length(at)) {
      old <- append(old, c("", paste0(
        "**In the study kit your answer is the files** `ai/spec/outputs/<id>.yml`, one a report ",
        "(see *The skeleton*, below); the form that follows, one fenced block, is for a chat ",
        "without files.")), after = at[1L])
    }
    tflspec::.ai_write_text(c(old, "", txt, if (length(lim)) c("", lim)), f)
  }
  invisible(NULL)
}

# One of study.yml's ai: keys set (the others kept): tfl_ai_prepare(language =)
# writes the chat's language there
.ai_study_yml_set <- function(study_dir, key, value) {
  f <- tflspec::.study_path("study", study_dir)
  y <- if (file.exists(f)) tflspec::.yaml_read(f) else list()
  if (!is.list(y)) y <- list()
  if (!is.list(y$ai)) y$ai <- list()
  if (identical(y$ai[[key]], value)) return(invisible(f))
  y$ai[[key]] <- value
  tflspec::.ai_write_text(sub("
$", "", yaml::as.yaml(y, indent.mapping.sequence = TRUE, handlers = tflspec::.yaml_out_handlers())), f)
  invisible(f)
}
