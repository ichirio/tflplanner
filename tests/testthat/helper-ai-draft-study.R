# The study of the AI drafts' tests (test-ai-draft.R, test-ai-draft-step1.R,
# test-ai-draft-added.R).  Every test file reads this one: what takes time
# (`ai_prepared`) is made when it is first asked for, by those three alone.

# A study prepared once for the file (tfl_ai_prepare() on tflspec's own
# example workbook and data; a request a shell
# sheet -- demographics-1, efficacy-1, ae-1 (the Safety sheet: T-14-3-1 and
# T-14-3-5), figure-1); each test copies it into its own home.  tflspec's
# example drafts beside it (drafts/<id>.yml).
ai_example <- system.file("ai", "example", package = "tflplanner")
delayedAssign("ai_prepared", local({
  d <- file.path(tempfile("ai-prep-"), "XYZ-1")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae", "adrs", "adlb")) {
    df <- getExportedValue("tflspec", x)
    for (v in names(df)) if (is.factor(df[[v]])) df[[v]] <- as.character(df[[v]])
    haven::write_xpt(df, file.path(d, "adam", paste0(x, ".xpt")))
  }
  # the example's KM figure reads ADTTE: the sample study's
  file.copy(system.file("sample", "SAMPLE-01", "data", "adam", "adtte.rds", package = "tflplanner"),
            file.path(d, "adam"))
  # (as the AI tab prepares it, .ai_prepare(): a new study's drafts in the
  # AI's area, ai/spec/outputs, with a tflspec that has it)
  utils::capture.output(suppressMessages(tfl_ai_prepare(
    d, file.path(ai_example, "onco_toc_shell.xlsx"), study_id = "XYZ-1", size = 3)))
  # (the study's copy of its series, as the AI tab's new study has it:
  # tflspec's kit copies none)
  invisible(tfl_copy_templates(d, series = test_series))
  d
}))

# where a study's AI drafts are (from its folder): the AI's area when it
# has one (tflspec >= #488), else the study's spec/outputs
ai_drafts <- function(path) {
  if (dir.exists(file.path(path, "ai", "spec", "outputs"))) "ai/spec/outputs" else "spec/outputs"
}

# the drafts adopted into the study (step 4), when they are apart
ai_adopt_all <- function(path) {
  if (identical(ai_drafts(path), "ai/spec/outputs")) {
    utils::capture.output(suppressMessages(tfl_ai_adopt(path)))
  }
  invisible(path)
}

# the prepared study in this test's home, registered: its folder
ai_study <- function(register = TRUE) {
  root <- studies_root()
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  file.copy(ai_prepared, root, recursive = TRUE)
  path <- file.path(root, "XYZ-1")
  if (register) suppressMessages(register_study(path))
  path
}

# the agent's draft of a report, as it writes it (ai/spec/outputs/<id>.yml):
# tflspec's example draft
ai_draft <- function(path, id, from = id) {
  d <- file.path(path, "ai", "spec", "outputs")
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  file.copy(file.path(ai_example, "drafts", paste0(from, ".yml")), file.path(d, paste0(id, ".yml")),
            overwrite = TRUE)
}

# the drafts of a request's reports
ai_drafts_of <- function(path, request) {
  r <- .ai_requests(path)
  for (id in trimws(strsplit(r$outputs[r$request == request], ",", fixed = TRUE)[[1L]])) ai_draft(path, id)
}

ai_toc <- file.path(ai_example, "onco_toc_shell.xlsx")
delayedAssign("ai_adam", normalizePath(file.path(ai_prepared, "adam"), "/"))
