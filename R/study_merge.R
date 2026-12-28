# A save over another session's: what each changed since both opened the
# study is kept (R/study_units.R)

# A planner with its spec's files in one order: opened, they are as the folder
# lists them, saved as they were written
.files_in_order <- function(p) {
  for (k in c("text", "outputs", "where")) {
    x <- p$spec[[k]]
    if (!is.null(names(x))) p$spec[[k]] <- x[order(names(x), method = "radix")]
  }
  p
}

.merge_saved <- function(study, base, home) {
  # (nobody saved since this session did: the state on disk is the one it
  # wrote, from the planner it is based on -- nothing to merge, #417)
  f <- .state_file(study$meta$study_id, home)
  seen <- .state_seen[[f]]
  if (!is.null(seen) && file.exists(f) && identical(unname(tools::md5sum(f)), seen$md5) &&
      identical(.files_in_order(base$planner), .files_in_order(seen$planner))) {
    return(study)
  }
  st <- .read_state(study$meta$study_id, home)
  if (is.null(st)) return(study)
  if (is.null(base$planner$spec) || is.null(study$planner$spec)) return(study)
  # (files that do not read: the save's own check of them stops it)
  there <- tryCatch(.spec_load(study$path), error = function(e) NULL)
  if (is.null(there)) return(study)
  base$planner <- .study_spec_keys(base$planner)
  study$planner <- .study_spec_keys(study$planner)
  was <- .spec_now(base$planner)
  # (the files are this session's own: nothing saved since)
  if (identical(.files_in_order(list(spec = there["text"])), .files_in_order(list(spec = was["text"])))) return(study)
  m <- .merge_units(.study_units(base, was), .study_units(study),
                    .study_units(list(meta = .read_meta(study$path)), there))
  clash <- m$clash
  if (length(clash)) {
    cond <- structure(class = c("tflplanner_conflict", "error", "condition"),
      list(message = paste0(
        "Someone else saved changes to the same part(s) since you opened the study: ",
        paste(unique(.part_labels(clash)), collapse = ", "),
        ".  Open the study again to see them (your unsaved changes to those parts would be lost)."),
        call = NULL, parts = clash))
    stop(cond)
  }
  .put_units(study, m$take, m$ids, m$reorder)
}
