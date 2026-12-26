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
         "(is it locked, or not available in this session?). Nothing of them is kept; the keys saved before are gone too."))

# `msg` said by the first of the `templates` it is, NULL when it is none
.error_by_template <- function(msg, templates, t = identity) {
  for (tp in templates) {
    rx <- gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", tp)
    rx <- gsub("%%", "%", rx, fixed = TRUE)
    rx <- paste0("^", gsub("%s", "(.+?)", rx, fixed = TRUE), "(.*)$")
    m <- regmatches(msg, regexec(rx, msg))[[1L]]
    if (length(m)) {
      n <- lengths(regmatches(tp, gregexpr("%s", tp, fixed = TRUE)))
      parts <- m[seq_len(n) + 1L]
      parts[parts == "the report"] <- t("the report")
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
