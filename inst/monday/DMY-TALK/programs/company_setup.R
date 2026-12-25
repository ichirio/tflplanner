# The company's code (programs/company_setup.R): copied from the company
# standards (tflplanner draft standards 0.1 of 2026-09-27) on 2026-12-25.  The study's own now: tflplanner
# never writes it again.  Every program runs it first (study_setup.R).

library(cards)
library(dplyr)
library(rtfreporter)
options(warn = 1)
days_per_week <- 7
days_per_month <- 30.4375
days_per_year <- 365.25
