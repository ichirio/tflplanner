# ============================================================================
#  Program    : programs/ard/autoexec_ard.R
#  Official run of the ARD programs, one per output.
#    Rscript programs/ard/autoexec_ard.R                  every program
#    Rscript programs/ard/autoexec_ard.R T-14-1-1         only these
#    Rscript programs/ard/autoexec_ard.R --no-code        the batch folder without the code
#    Rscript programs/ard/autoexec_ard.R --data           with the data files the programs read
#  Run it from the study folder.  It makes a batch folder
#  runs/<date>_<time>_<what>/, copies the study into it and runs the
#  programs there: each program's log (logrx), what the run made, the
#  programs and definition workbooks it ran, the R and package versions
#  (session_info.txt) and, with --data, the data it read.  The study's
#  output/ is not touched.  The folder's own autoexec_*.R run it again.
#  Generated  : tflplanner 0.0.2.9286.4, 2026-12-25
#  Checksum   : 082f47b780f7bb515870159d518d8087
# ============================================================================

if (!file.exists("study.yml")) {
  stop("Run it from the study folder (the one with study.yml).")
}
source("programs/batch.R")
run_batch("ard", commandArgs(trailingOnly = TRUE))

