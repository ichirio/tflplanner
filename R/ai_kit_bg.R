# ============================================================================
#  The agent's instruction files made again in the background (the app)
# ----------------------------------------------------------------------------
#  6-2-7-3: when a study is opened in the app (1) and when the AI tab is
#  opened (2), instruction files made by another tflplanner or tflspec are
#  made again as tfl_ai_refresh_agents() does (6-2-7-2: the old ones in
#  ai/.backup/<stamp>/) -- in an R process of its own, so the screen does
#  not stop (8-7-7, 2).  The operations that use the files (writing the
#  requests, the check and build, "Update") wait for it: a click on one
#  before it has ended waits in the session, which shows the ring in the
#  middle (8-7-7) only then.  When it has ended, a notice names the backup.
#
#    .ai_kit_refresh_bg()   started for a study when its files differ
#    .ai_kit_bg_state()     "running", "done" (to collect) or NULL
#    .ai_kit_bg_wait()      waited for; its result collected
#    .ai_kit_bg_collect()   the result of one that has ended, once
#    .ai_kit_bg_line()      the notice
# ============================================================================

# The study folders' processes (this R's: the app's sessions share them),
# by the study's folder
.ai_kit_bg <- new.env(parent = emptyenv())

.ai_kit_bg_key <- function(dir) normalizePath(dir, winslash = "/", mustWork = FALSE)

# Started for a study whose files were made by another version (a quick
# look at two small files here; the remake in the process).  One at a time
# a study.  Never an error: the "Update" strip stays for one that fails.
# The process, invisibly; NULL when none was started.
.ai_kit_refresh_bg <- function(dir) {
  if (is.null(dir) || !nzchar(dir)) return(invisible(NULL))
  tryCatch({
    k <- .ai_kit_bg_key(dir)
    st <- .ai_kit_bg_state(k)
    if (identical(st, "running")) return(invisible(NULL))
    # (one that ended with no one to collect it: the app with no AI tab)
    if (identical(st, "done")) .ai_kit_bg_collect(k)
    v <- .ai_kit_versions(k)
    if (is.null(v) || !isTRUE(v$differ)) return(invisible(NULL))
    tmp <- tempfile("ai-kit-bg")
    dir.create(tmp)
    opts <- options()
    opts <- opts[startsWith(names(opts), "tflplanner.") & !vapply(opts, is.function, NA)]
    inp <- list(study_dir = k, options = opts, dev = .ai_api_dev_path(), out = file.path(tmp, "out.rds"))
    saveRDS(inp, file.path(tmp, "in.rds"))
    script <- c(
      "inp <- readRDS(commandArgs(TRUE)[1L])",
      "options(inp$options)",
      "if (!is.null(inp$dev)) {",
      "  suppressMessages(pkgload::load_all(inp$dev, quiet = TRUE, helpers = FALSE, export_all = FALSE))",
      "} else loadNamespace(\"tflplanner\")",
      "saveRDS(tflplanner:::.ai_kit_bg_main(inp$study_dir), inp$out)")
    writeLines(script, file.path(tmp, "kit.R"))
    px <- processx::process$new(
      file.path(R.home("bin"), "Rscript"),
      c("--no-init-file", "--no-environ", file.path(tmp, "kit.R"), file.path(tmp, "in.rds")),
      wd = k, env = c("current", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)),
      stdout = file.path(tmp, "output.txt"), stderr = "2>&1", cleanup = TRUE)
    assign(k, list(process = px, tmp = tmp, out = inp$out), envir = .ai_kit_bg)
    invisible(px)
  }, error = function(e) invisible(NULL))
}

# In the process: the files made again when they still differ (another
# session may have made them).  list(remade, replaced, backup)
.ai_kit_bg_main <- function(dir) {
  v <- .ai_kit_versions(dir)
  if (is.null(v) || !isTRUE(v$differ)) return(list(remade = FALSE))
  w <- suppressMessages(tfl_ai_refresh_agents(dir))
  list(remade = TRUE, replaced = as.character(attr(w, "replaced")),
       edited = as.character(attr(w, "edited")), backup = attr(w, "backup"))
}

# "running", "done" (ended, its result not collected yet) or NULL (none)
.ai_kit_bg_state <- function(dir) {
  if (is.null(dir)) return(NULL)
  j <- get0(.ai_kit_bg_key(dir), envir = .ai_kit_bg, inherits = FALSE)
  if (is.null(j)) return(NULL)
  if (isTRUE(tryCatch(j$process$is_alive(), error = function(e) FALSE))) "running" else "done"
}

# The result of a process that has ended, taken once (the study's entry
# removed): list(remade, replaced, backup); list(remade = FALSE) when it
# failed; NULL when none had ended
.ai_kit_bg_collect <- function(dir) {
  if (!identical(.ai_kit_bg_state(dir), "done")) return(NULL)
  k <- .ai_kit_bg_key(dir)
  j <- get(k, envir = .ai_kit_bg, inherits = FALSE)
  rm(list = k, envir = .ai_kit_bg)
  res <- if (file.exists(j$out)) tryCatch(readRDS(j$out), error = function(e) NULL)
  unlink(j$tmp, recursive = TRUE)
  if (!is.list(res)) list(remade = FALSE) else res
}

# Waited for (`timeout` seconds; one still running then is stopped), then
# collected as .ai_kit_bg_collect()
.ai_kit_bg_wait <- function(dir, timeout = 300) {
  if (identical(.ai_kit_bg_state(dir), "running")) {
    j <- get(.ai_kit_bg_key(dir), envir = .ai_kit_bg, inherits = FALSE)
    tryCatch({
      j$process$wait(timeout * 1000)
      if (j$process$is_alive()) j$process$kill()
    }, error = function(e) NULL)
  }
  .ai_kit_bg_collect(dir)
}

# The notice of a result (NULL: nothing was made again), in `t`'s language:
# the same as "Update"'s.  Files edited by hand (.ai_kit_edited()) are named,
# and where a line of one's own belongs
.ai_kit_bg_line <- function(res, t = tr) {
  if (!isTRUE(res$remade)) return(NULL)
  rep <- res$replaced
  if (length(res$edited)) {
    sprintf(t("The AI instructions were made again. Files you had edited were replaced: %s (yours are in %s). Lines of your own belong in ai/decisions.md: it is never replaced."),
            paste(res$edited, collapse = ", "), res$backup)
  } else if (length(rep)) {
    sprintf(t("The AI instructions were made again: %d files replaced (the old ones are in %s)."),
            length(rep), res$backup)
  } else t("The AI instructions were made again: no file changed.")
}
