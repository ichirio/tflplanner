# ============================================================================
#  Program    : programs/tfl/autoexec_report.R
#  Official run of the report programs, in the report list's order.
#    Rscript programs/tfl/autoexec_report.R                  every program
#    Rscript programs/tfl/autoexec_report.R T-14-1-1.R       only these
#    Rscript programs/tfl/autoexec_report.R --no-code        the batch folder without the code
#    Rscript programs/tfl/autoexec_report.R --data           with the data files the programs read
#  Run it from the study folder.  It makes a batch folder
#  runs/<date>_<time>_<what>/, copies the study into it and runs the
#  programs there: each program's log (logrx), what the run made, the
#  programs and definition workbooks it ran, the R and package versions
#  (session_info.txt) and, with --data, the data it read.  The study's
#  output/ is not touched.  The folder's own autoexec_*.R run it again.
#  Generated  : tflplanner 0.0.2.9286.4, 2026-12-25
#  Checksum   : a388a1ed2ca149145b9365cbe54bfd57
# ============================================================================

if (!file.exists("study.yml")) {
  stop("Run it from the study folder (the one with study.yml).")
}
source("programs/batch.R")
run_batch("tfl", commandArgs(trailingOnly = TRUE))

