# ============================================================================
#  Program    : programs/autoexec_all.R
#  Official run: the ARD programs, then the report programs.
#    Rscript programs/autoexec_all.R                  every program
#    Rscript programs/autoexec_all.R T-14-1-1         only these
#    Rscript programs/autoexec_all.R --no-code        the batch folder without the code
#    Rscript programs/autoexec_all.R --data           with the data files the programs read
#  Run it from the study folder.  It makes a batch folder
#  runs/<date>_<time>_<what>/, copies the study into it and runs the
#  programs there: each program's log (logrx), what the run made, the
#  programs and definition workbooks it ran, the R and package versions
#  (session_info.txt) and, with --data, the data it read.  The study's
#  output/ is not touched.  The folder's own autoexec_*.R run it again.
#  Generated  : tflplanner 0.0.2.9286.4, 2026-12-25
#  Checksum   : c4ae4e67cc2ae35f2bd3c39f5487d4f6
# ============================================================================

if (!file.exists("study.yml")) {
  stop("Run it from the study folder (the one with study.yml).")
}
source("programs/batch.R")
run_batch(c("ard", "tfl"), commandArgs(trailingOnly = TRUE))

