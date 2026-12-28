# The app speaks English, or Japanese.  Every text is written in English in
# the code and looked up in inst/i18n/strings/*.csv (columns `en`, `ja`;
# a file per R file that shows the texts, common.csv for those of several);
# a text the table lacks stays English.

.i18n <- new.env()

.strings <- function() {
  if (is.null(.i18n$table)) {
    d <- system.file("i18n", "strings", package = "tflplanner")
    fs <- if (nzchar(d)) sort(list.files(d, "[.]csv$", full.names = TRUE)) else character()
    .i18n$table <- if (length(fs)) {
      do.call(rbind, lapply(fs, function(f) {
        utils::read.csv(f, fileEncoding = "UTF-8", stringsAsFactors = FALSE,
                        na.strings = character())
      }))
    } else {
      data.frame(en = character(), ja = character())
    }
  }
  .i18n$table
}

#' The app's languages
#'
#' `tr()` translates an English text of the app; `tflplanner_language()` is
#' the language set with [setup_tflplanner()] (English by default).
#'
#' @param x English text.
#' @param lang `"en"` or `"ja"`.
#' @return The text in `lang`.
#' @noRd
tr <- function(x, lang = tflplanner_language()) {
  if (identical(lang, "en") || !length(x)) return(x)
  t <- .strings()
  if (!lang %in% names(t)) return(x)
  i <- match(x, t$en)
  out <- t[[lang]][i]
  ifelse(is.na(i) | !nzchar(out), x, out)
}

#' @rdname tr
#' @noRd
tflplanner_language <- function() {
  l <- tryCatch(tflplanner_config()$language, error = function(e) NULL)
  # the user's choice, else the company standards', else English
  if (is.null(l)) l <- tryCatch(.std_setting("language", "en"),
                                error = function(e) "en")
  if (!l %in% app_languages()) "en" else l
}

#' @rdname tr
#' @noRd
app_languages <- function() c(English = "en", "\u65e5\u672c\u8a9e" = "ja")

# An error's message on screen: R's and tflplanner's errors are written in
# English; the common ones get a lead in the app's language, the message
# itself (the names in it) kept after it.  A message no pattern knows, and
# the English app, show the message alone.
.error_leads <- list(
  c("^A study id is letters", "The study ID cannot be used"),
  c("^Study '.+' is already registered", "The study is already registered"),
  c("^A folder '.+' is already there", "A folder of that name is already there"),
  c("^Not a study folder", "This is not a study folder"),
  c("^The home .+ is inside ", "The home cannot be inside the study folders"),
  c("^No study '.+': not registered", "There is no such study"),
  c("^Report '.+' is already on the list", "A report of that ID is already on the list"),
  c("^Report '.+' already exists", "A report of that ID is already on the list"),
  c("^An output_id is a single non-blank string", "The report ID is empty"),
  c("^output_id '.+' has a character a file name cannot hold", "The report ID has a character a file name cannot hold"),
  c("^A code list is an [.]xlsx or a [.]csv file", "A code list is an .xlsx or a .csv file"),
  c("^The code list has no column", "The code list lacks a column"),
  c("^Reading [.].+ files needs the .+ package", "A package is needed to read this file"),
  c("^No file ", "The file is not there"),
  c("^The study has no analyses in its ARD definition", "The ARD definition has no analyses"),
  c("^The study ARD has no rows for .+: make its ARD first", "Make the report's ARD first"),
  c("^There is an ARD function .+ already", "An ARD function of that name is already there"),
  c("^An ARD function's name starts with ard_", "An ARD function's name starts with ard_"),
  c("^The company standards' folder cannot be written", "The company standards' folder cannot be written"),
  c("^The company has no ARD function", "The company standards have no such ARD function"),
  c("^No ARD function ", "There is no such ARD function"),
  c("^No dataset .+ in the ARD definition", "The ARD definition has no such dataset"),
  c("^The report has no code yet", "The report has no code yet"),
  c("^The definition files were changed outside tflplanner", "The definition files were changed"),
  c("^The definition files do not read", "The definition files do not read"))

# Errors said whole in the app's language: their English form (sprintf's,
# each %s a name), and after it an English sentence the app also knows
.error_templates <- c(
  "The file is not whole.",
  "They were written by an earlier tflplanner: the saved study is as it was, and what was not saved has to be made again.",
  "Report '%s' is already on the list (%s): an ID is used once, whatever its kind and its case.",
  "Report '%s' is already on the list as '%s' (%s): an ID is used once, whatever its kind and its case.",
  "A study folder cannot go in %s: the home %s is inside it.",
  "A study folder cannot go in %s: it is inside the study folder %s.",
  "Could not make the folder %s (%s).",
  "The home %s is inside %s, where new study folders go: tidying the studies would delete it.",
  "The home %s is inside the study folder %s.",
  paste0("`%s` is a string that is not a neutral condition (column names, numbers, strings, ",
         "== != < <= > >=, & | !, %%in%% c(...), is.na(), parentheses; refused: %s); ",
         "write it as `!r <R>`."),
  "`%s` is `!r` holding a string literal (\"%s\"); write the condition itself, without the quotes.",
  # (tflspec's: a page's token nothing gives a value to)
  paste0("{%s} has no value (%s line %s): give it in the report's `tokens:` (or `tokens =`), ",
         "or under `tokens:` in study.yml or options.yml (`''` prints empty)"),
  # (tflspec's: a report with analyses and no object named `ard`, the one
  # object that joins the study ARD -- tflspec#1037)
  paste0("%s: the report has no object named `ard`, the one object that joins the study ARD ",
         "(its analyses %s make no ARD). Name its ARD `ard`, or bind several into one: ",
         "`ard <- bind_rows(ard_1, ard_2) |> tidy_ard_column_order()`."),
  # (tflspec's: a report with no `label:`, the Check's sentence, 5-1-5-1-1)
  paste0("the report has no `label:`: every report has one (its title, {OUTPUT_TITLE}); ",
         "write it in `label:` (the report's Description in the app)."),
  # (a study with the bundled series' old template names, 1-1-8-3:
  # .old_names_check())
  paste0("The study has old names of the bundled templates (%s), which this tflspec ",
         "no longer reads, so it is not opened. Write their new names in those report files ",
         "(each file's error says its new name), then open it again."),
  # (a save that did not finish, or a file that could not be written:
  # R/save_journal.R)
  "Could not write %s: another program (a virus scanner, a sync tool) may be holding it. The file is as it was; try again.",
  "Could not put back %s: close what holds it and open the study again.",
  "This save was stopped: another session has put the study's files back meanwhile. Your changes are still unsaved here; save again.",
  "Could not write %s: it is read-only, or open in another program. The study is as it was.",
  "Could not keep a copy of %s in %s, so it was not written over. The study is as it was.",
  "The files of this study were put back by another session while it was being saved; nothing was saved.",
  # (the AI settings' form and key dialogs: R/ai_api_connect.R)
  "A connection's name is letters, digits, '.', '_' and '-'.",
  "A connection of kind \"%s\" needs its `endpoint`.",
  "A connection of kind \"bedrock_runtime\" needs its `model`: an inference profile ID with a region prefix, e.g. \"jp.anthropic.claude-sonnet-5-5\".",
  "A connection of kind \"other\" needs its `endpoint`, `auth` and `model`.",
  "A connection of kind \"%s\" needs its `region`.",
  "Type the key or token for the connection \"%s\".",
  "Give the access key ID and the secret access key of the connection \"%s\" (and the session token, when the keys are temporary).",
  paste0("The AWS keys of the connection \"%s\" were not saved: the OS keyring refused them ",
         "(is it locked, or not available in this session?). Nothing of them is kept; the keys saved before are gone too."),
  # (what refuses or stops a send, a question to the AI or a mend:
  # R/ai_api_job.R, ai_api_connect.R, ai_api_fix.R, ai_api_ask.R,
  # ai_api_answers.R, ai_api_keep.R, ai_api_run.R)
  "An AI send of %s is going on (started %s): wait until it has finished, or stop it (tfl_ai_api_stop()).",
  "The study has no AI requests: prepare it first (tfl_ai_prepare()).",
  "The study has no AI send before this one.",
  "No request %s; the requests are %s.",
  "The study has no ai/%s: prepare it first (tfl_ai_prepare()).",
  paste0("study.yml names no AI API connection (ai: connection): ",
         "choose a connection again in the AI tab's \"0 AI settings\"."),
  paste0("study.yml's AI API connection \"%s\" is not among your connections (tfl_ai_api_connections()): ",
         "choose a connection again in the AI tab's \"0 AI settings\"."),
  "There is no AI API connection named \"%s\". Your connections: tfl_ai_api_connections().",
  "This tflspec does not take study.yml's `ai: connection` yet: give the connection to tfl_ai_api_run(connection = \"%s\").",
  "study.yml's `ai: repair_rounds` is a whole number, 0 or more.",
  "No AI request has the report %s.",
  "The report %s has no draft to mend.",
  "The check finds nothing in the draft of %s that the AI could mend.",
  "The talk could not be written: %s.",
  "No question %s of request %s: see tfl_ai_api_questions().",
  "The question %s of %s is not asked any more as it stood there (a reply came in): nothing was saved.",
  "The study has no request %s any more (it was prepared again): %s is not asked now, nothing was written.",
  "Not every answer is in ai/decisions.md after the write: %s. Look at the file, and answer again.",
  "No question %s: see tfl_ai_api_questions().",
  "The study has no request %s any more: its questions cannot be asked about.",
  "The AI is still being asked about this question.",
  "No send left out a change of %s.",
  "A send is going on: put the draft back when it has ended.",
  "The draft before is not there any more: %s.",
  "ai/decisions.md is being written by another R: nothing was changed. Try again.",
  "Nothing was sent: a subject's ID of the study's data is in what would go to the AI. Take it out and send again: %s.",
  "Nothing was sent: none of the study's datasets could be read, so it is not known whether a subject's ID is in what would go to the AI. Put the data files right and send again.",
  "Nothing was sent: the study's list of its datasets (spec/data.yml) could not be read, so it is not known whether a subject's ID is in what would go to the AI. Put it right and send again.",
  "Nothing was sent: the study's data give no subject's ID yet, so none could be looked for in what would go to the AI. Send again knowing this, or give the study its data first.",
  "Nothing was sent: these datasets could not be read, so the subjects' IDs in them were not looked for: %s. Put the data files right, or send again knowing this.",
  "Nothing was sent: a subject's ID of the study's data is in the text you typed. Take it out and send again.",
  # (the transport's stops that a screen shows in their words,
  # R/ai_api_transport.R; the other stages have words of their own)
  paste0("The connection \"%s\" stopped at: no key. Put its key in the keyring entry \"%s\" / \"%s\" ",
         "(tfl_ai_api_key_set(\"%s\")) or the environment variable %s."),
  paste0("The connection \"%s\" stopped at: no key. Put its key in the keyring entry \"%s\" / \"%s\" ",
         "(tfl_ai_api_key_set(\"%s\")) or the environment variables %s."),
  "The connection \"%s\" stopped at: no key. Put its key in the keyring entry \"%s\" / \"%s\" (tfl_ai_api_key_set(\"%s\")).",
  "The connection \"%s\" stopped at: no network (%s could not be reached: %s).",
  "The connection \"%s\" stopped at: no network (%s could not be reached).",
  paste0("The connection \"%s\" stopped at: a time-out (no reply in time: %s). The reply may still have been made ",
         "and billed: check the usage in the provider's console before sending again."),
  paste0("The connection \"%s\" stopped at: a time-out (no reply in time). The reply may still have been made ",
         "and billed: check the usage in the provider's console before sending again."),
  "The connection \"%s\" stopped at: an error (HTTP %s).",
  # (why a request of a job stopped, as the run stored it: R/ai_api_run.R)
  "refused (%s)",
  "the reply reached the length limit (max_tokens %s)",
  "the check stopped: %s",
  "the build failed on this PC (not the drafts): %s",
  "R lacks a package: %s",
  "blocked (a question with no default): %s",
  "interrupted",
  # (the shortest, last: it would take the start of the longer ones above)
  "Could not write %s.")

# Places in files as a message lists them ("ai/decisions.md line 18; ...",
# .ai_send_found()) in the page's language
.place_view <- function(x, t = identity) {
  vapply(strsplit(x, "; ", fixed = TRUE), function(p) {
    at <- regmatches(p, regexec("^(.+) line ([0-9]+)$", p))
    paste(vapply(seq_along(p), function(i) {
      if (length(at[[i]])) sprintf(t("%s line %s"), at[[i]][2L], at[[i]][3L]) else t(p[i])
    }, ""), collapse = "; ")
  }, "")
}

# `msg` said by the first of the `templates` it is, NULL when it is none
.error_by_template <- function(msg, templates, t = identity) {
  for (tp in templates) {
    rx <- gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", tp)
    rx <- gsub("%%", "%", rx, fixed = TRUE)
    # (a sentence after it starts with a space: a dot inside the last name,
    # "14.3.4.2" or a file's, does not end it)
    rx <- paste0("^", gsub("%s", "(.+?)", rx, fixed = TRUE), "(\\s.*)?$")
    m <- regmatches(msg, regexec(rx, msg))[[1L]]
    if (length(m)) {
      n <- lengths(regmatches(tp, gregexpr("%s", tp, fixed = TRUE)))
      parts <- m[seq_len(n) + 1L]
      parts[parts == "the report"] <- t("the report")
      if (startsWith(tp, "Nothing was sent: a subject's ID")) parts <- .place_view(parts, t)
      out <- do.call(sprintf, c(list(t(tp)), as.list(parts)))
      rest <- trimws(m[n + 2L])
      return(if (nzchar(rest)) paste(out, t(rest)) else out)
    }
  }
  NULL
}

# An error's message as the app shows it: in the UI language where it knows
# the message, and without the functions that said it in front ("fn(): fn2():
# ...", #1390): they are no word of the screen
.error_view <- function(msg, t = identity) {
  bare <- sub("^(([A-Za-z][A-Za-z0-9.]*:::?)?[A-Za-z.][A-Za-z0-9._]*[(][)]: )+", "", msg)
  for (m in unique(c(msg, bare))) {
    out <- .error_by_template(m, c(.error_templates, .tpl_rule_texts), t)
    if (!is.null(out)) return(out)
  }
  for (p in .error_leads) {
    if (grepl(p[1L], msg) || grepl(p[1L], bare)) {
      lead <- t(p[2L])
      return(if (identical(lead, p[2L])) bare else paste0(lead, "\uff1a", bare))
    }
  }
  bare
}
