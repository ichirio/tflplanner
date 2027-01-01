test_that("look", {
  x <- parse(test_path("test-ard-fingerprint.R")); e <- environment(); for (k in x) if (is.call(k) && identical(k[[1]], quote(`<-`))) eval(k, e)
  fp_home(); s <- suppressMessages(create_sample_study(run = FALSE)); id <- "T-14-1-1"
  show <- function(at, s) { r <- .read_ard_status(s); r <- r[r$output_id == id, ]; now <- .ard_hash_accepted(s, id); st <- fp_state(s, id); made <- .ard_made_now(s, id, stats::setNames(list(now), id)); prog <- file.path(s$path, study_layout()[["programs_ard"]], .ard_prog_name(id))
    cat("\nLOOK", at, "state", st, "| def in now", r$definition %in% now, "|", r$definition, "|", now, "| rec", .ard_recorded_setup(r), "| setup other", .ard_setup_other(id, r, made, s$path), "| work", is.null(.work_ard_made(s, id)), "| own", identical(.code_file_md5(prog), made$program(id, own = TRUE)), "\n") }
  fp_console_build(s, id); show("console", s); fp_record_as(s, id, fp_legacy(s, id)); show("legacy", s); fp_record_as(s, id, "an earlier definition"); show("nothing like", s)
  fp_record_as(s, id, .ard_hash_now(s, id)); show("record now", s); s <- fp_set_rounding(s, "r"); show("r before", s); fp_console_build(s, id); show("r built", s)
  f <- file.path(s$path, study_layout()[["programs_ard"]], .ard_prog_name(id)); l <- unlist(strsplit(.ard_code_lines(s$planner, s$path, id, .ard_code_rows(s$planner)(id)), "\n")); d <- readLines(f); cat("LOOK on disk only:\n", paste("LOOK -", setdiff(d, l)), sep = "\n"); cat("LOOK made only:\n", paste("LOOK +", setdiff(l, d)), sep = "\n")
  cat("LOOK again", fp_state(s, id), "\n"); Sys.sleep(3); cat("LOOK later", fp_state(s, id), "\n")
  expect_true(TRUE)
})
