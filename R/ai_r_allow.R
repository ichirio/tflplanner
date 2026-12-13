# ============================================================================
#  The R functions an AI-written draft may use (spec 6-2-6-1, 6-4-1-4..6,
#  6-4-3-1..2, 6-5-1-2..4, 6-6-1-2-1, 6-1-6-3)
# ----------------------------------------------------------------------------
#  A draft's R runs with the user's rights when its report is built.  The
#  drafts the AI writes (ai/spec/outputs/, and a person's edits there) are
#  checked with tflspec's tfl_check_r_allowlist() against its table
#  (inst/spec/ai_r_allowlist.csv) before anything evaluates them: the
#  collection's check (tfl_ai_check(), so tfl_ai_run() and the API loop
#  build nothing from such a draft and send the errors back as a repair)
#  and the adoption (tfl_ai_adopt(): `refused`).  The prompt and
#  ai/AGENTS.md list the table's allowed functions.  A person's own SPEC,
#  the adopted reports and the templates are not checked.
#
#  The check is tflspec's (tflspec#1258); with a tflspec that has it not,
#  nothing is checked and no list is written, and a warning says so once a
#  session.  (Until tflspec's check is merged; then the fallback goes.)
# ============================================================================

# whether tflspec has the check
.ai_r_allow_ok <- function() "tfl_check_r_allowlist" %in% getNamespaceExports("tflspec")

.ai_r_allow_store <- new.env(parent = emptyenv())

# The warning, once a session, that the installed tflspec cannot check the
# drafts' R
.ai_r_allow_warn <- function() {
  if (isTRUE(.ai_r_allow_store$warned)) return(invisible())
  .ai_r_allow_store$warned <- TRUE
  warning(paste("The installed tflspec has no tfl_check_r_allowlist(): the R of the AI-written drafts",
                "is not checked against the functions a draft may use. Update tflspec."), call. = FALSE)
}

# The check's error rows of drafts (report files, or reports): tflspec's
# rows (output_id, part, item, level, message); none without the check.
# `study_dir`: the study, for its copy of the series.
.ai_r_allow_rows <- function(drafts, study_dir = NULL) {
  none <- data.frame(output_id = character(), part = character(), item = character(),
                     level = character(), message = character(), stringsAsFactors = FALSE)
  if (!.ai_r_allow_ok()) {
    .ai_r_allow_warn()
    return(none)
  }
  if (!length(drafts)) return(none)
  chk <- getExportedValue("tflspec", "tfl_check_r_allowlist")
  r <- chk(drafts, study = study_dir)
  r[r$level == "error", , drop = FALSE]
}

# The rows as an answer's problems: `where` the report and the place of the
# R (`T-14-3-1 R data$adae_sub$where`, which says the report), the message
.ai_r_allow_problems <- function(rows) {
  if (!nrow(rows)) return(.ai_problems())
  .ai_problems(sprintf("%s R %s", rows$output_id, rows$item), rows$message, "error")
}

# Is a row of the check a field naming a function that neither the
# dictionary, the series nor the table knows (a card misspelt): nothing a
# check could run, said by the schema's checks as well (tflspec's `kind`
# "unknown")
.ai_r_allow_unknown <- function(rows) {
  if (!"kind" %in% names(rows)) return(rep(FALSE, nrow(rows)))
  rows$kind %in% "unknown"
}

# Is a problem's `where` one of this check's
.ai_r_allow_is <- function(where) grepl("^\\S+ R \\S+$", where)

# The allowed functions, for the prompt and ai/AGENTS.md: one line a use,
# from the table's allow rows (`name*`: the names that start so); "" without
# the check
.ai_r_functions_text <- function() {
  if (!.ai_r_allow_ok()) return("")
  t <- getExportedValue("tflspec", "tfl_ai_r_allowlist")()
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
          "(`dplyr::filter`) or by its name alone. A card or a `method` may also name a",
          "function of the series or of the templates' cards."),
    "", lines, "",
    paste("Anything else -- reading or writing files, running commands, the environment",
          "(`Sys.*`), the network, `eval`, `get`, `do.call` -- makes the draft an error: it is",
          "neither built nor adopted. Never give a value to one of these names (`filter <- ...`),",
          "and call a function by its name (not `(f)(x)`).")), collapse = "\n")
}
