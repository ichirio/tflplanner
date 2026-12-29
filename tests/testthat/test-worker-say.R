said <- character()
say <- function(...) said <<- c(said, paste(...))
same <- function(a, b, at = "") {
  if (identical(a, b)) return(invisible())
  if (is.list(a) && is.list(b)) {
    for (k in union(names(a), names(b))) same(a[[k]], b[[k]], paste0(at, "$", k))
    if (is.null(names(a))) say(at, "unnamed list differs")
  } else {
    say("DIFF", at, "|", substr(paste(deparse(a), collapse = ""), 1, 400), "|", substr(paste(deparse(b), collapse = ""), 1, 400))
  }
}
test_that("the worker's record of the 37-report study", {
  skip_on_cran()
  home <- withr::local_tempdir()
  withr::local_options(tflplanner.home = home)
  suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
  made <- suppressMessages(tflplanner::create_sample_study(run = FALSE))
  id <- basename(made$path)
  root <- made$path
  for (case in c("made by this session", "cache emptied")) {
    say("=====", case)
    if (case != "made by this session") unlink(file.path(home, "cache"), recursive = TRUE)
    .code_hash_rec$file <- NULL
    .code_hash_rec$entries <- NULL
    .code_hash_rec$dirty <- FALSE
    start <- .runs_state_bg_start
    kept <- NULL
    test <- environment()
    s <- suppressMessages(open_study(root))
    suppressWarnings(suppressMessages(shiny::testServer(function(input, output, session) app_server(input, output, session, s), {
      rv <- session$userData$rv
      session$setInputs(nav = "outputs")
      for (i in 1:20) session$elapse(500)
      .use_study(rv$study$path)
      say("warm at the start", .runs_state_warm(), "a worker known", length(ls(.runs_state_bg)))
      env <- .code_hash_env()
      k <- ls(.runs_state_bg)
      if (length(k)) {
        px <- .runs_state_bg[[k[1L]]]$process
        tmp <- .runs_state_bg[[k[1L]]]$tmp
        t0 <- Sys.time()
        px$wait(600000)
        say("ended after", round(as.numeric(Sys.time() - t0, units = "secs"), 1), "s, exit", px$get_exit_status())
        say("OUTPUT", paste(readLines(file.path(tmp, "output.txt"), warn = FALSE), collapse = " // "))
        # the same start again, the environment told
        l <- readLines(file.path(tmp, "state.R"))
        l[length(l)] <- "tflplanner:::.use_study(inp$study$path); saveRDS(list(env = tflplanner:::.code_hash_env(), ctx = as.list(tflplanner:::.code_context), file = tflplanner:::.code_hash_file(), home = tflplanner:::tflplanner_home()), commandArgs(TRUE)[2L])"
        writeLines(l, file.path(tmp, "env.R"))
        out <- tempfile(fileext = ".rds")
        r <- processx::run(file.path(R.home("bin"), "Rscript"), c("--no-init-file", "--no-environ", file.path(tmp, "env.R"), file.path(tmp, "in.rds"), out),
                           wd = root, env = .child_r_env(), error_on_status = FALSE)
        say("env run", r$status, substr(gsub("\n", " / ", r$stderr), 1, 300))
        w <- readRDS(out)
        say("files", .code_hash_file(), w$file)
        same(env, w$env)
        disk <- if (file.exists(.code_hash_file())) readRDS(.code_hash_file()) else list()
        say("on disk", length(disk), "names", paste(utils::head(names(disk), 60), collapse = ","))
      }
      running <- .runs_state_bg_running(rv$study$path)
      say("running", running, "warm", .runs_state_warm())
      n <- 0L
      code <- .program_code_last
      made_now <- character()
      testthat::with_mocked_bindings({
        .with_study_code(.fig_setup_libs(rv$p))
      }, .program_code_last = function(...) { made_now <<- c(made_now, "one"); code(...) }, .package = "tflplanner")
      say("figure programs made", length(made_now))
    })))
  }
  for (x in said) fail(paste("SAY", gsub("[\r\n]+", " / ", x)))
})
