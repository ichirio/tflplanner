# The trial run's program texts made in an R of their own, from the study as it
# was at the press (.own_r_start(), R/own_r.R):
# .trial_texts_start(study, id, given, ard_id), .trial_made()'s arguments;
# .trial_texts_finish(job) its list, or its error.
.trial_texts_start <- function(study, id, given, ard_id) {
  .own_r_start(".trial_made", list(study = study, id = id, given = given, ard_id = ard_id), study$path)
}

.trial_texts_finish <- function(job) .own_r_finish(job, "The program texts could not be made.")
