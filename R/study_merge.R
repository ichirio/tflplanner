# The parts a study is saved in, each merged on its own.
# Split from R/study.R by section; no code changed.

# The parts a study is saved in, each merged on its own.
.study_parts <- function(s) {
  p <- s$planner
  c(stats::setNames(lapply(.study_fields(), function(k) s$meta[[k]]),
                    paste0("meta:", .study_fields())),
    list(`study keys` = p$study, setup = p$setup,
         `report list` = p$outputs),
    stats::setNames(p$sheets, paste0("sheet:", names(p$sheets))),
    stats::setNames(p$ard, paste0("ard:", names(p$ard))),
    stats::setNames(p$lf %||% .empty_lf(), paste0("lf:", .lf_sheet_names)),
    # each figure's list (the sheets' figures: .fig_list())
    if (length(p$fig_designs))
      stats::setNames(p$fig_designs, paste0("fig:", names(p$fig_designs))))
}

.set_study_part <- function(s, part, value) {
  kind <- sub(":.*$", "", part)
  name <- sub("^[^:]*:", "", part)
  switch(kind,
    meta = s$meta[[name]] <- value,
    sheet = s$planner$sheets[[name]] <- value,
    ard = s$planner$ard[[name]] <- value,
    lf = s$planner$lf[[name]] <- value,
    fig = s$planner <- .set_fig_list(s$planner, name, value),
    `study keys` = s$planner$study <- value,
    setup = s$planner$setup <- value,
    `report list` = s$planner$outputs <- value)
  s
}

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
  disk <- .study_from_state(st)
  base$planner <- .study_spec_keys(base$planner)
  study$planner <- .study_spec_keys(study$planner)
  mine <- .study_parts(study)
  was <- .study_parts(base)
  now <- .study_parts(disk)
  clash <- character()
  opened <- study
  # a figure's design is a part when either side has it
  for (k in union(names(mine), union(names(was), names(now)))) {
    changed_here <- !identical(mine[[k]], was[[k]])
    changed_there <- !identical(now[[k]], was[[k]])
    if (!changed_here && changed_there) {
      study <- .set_study_part(study, k, now[[k]])
    } else if (changed_here && changed_there &&
               !identical(mine[[k]], now[[k]])) {
      clash <- c(clash, k)
    }
  }
  # (a figure's list is its report's file in another form: merged there)
  figs <- startsWith(clash, "fig:")
  if (all(figs)) {
    m <- .merge_saved_spec(study$planner, opened, base, disk)
    study$planner <- m$planner
    clash <- c(setdiff(clash, paste0("fig:", m$merged)), m$clash)
  }
  if (length(clash)) {
    cond <- structure(class = c("tflplanner_conflict", "error", "condition"),
      list(message = paste0(
        "Someone else saved changes to the same part(s) since you opened the study: ",
        paste(clash, collapse = ", "),
        ".  Open the study again to see them (your unsaved changes to those parts would be lost)."),
        call = NULL, parts = clash))
    stop(cond)
  }
  study
}

# The SPEC of a save over another session's (.merge_saved()): the sheets are
# merged by their parts, but a report's template and its arguments, and the
# study's files the sheets have no part for, are in the SPEC alone -- saved
# as this session opened them, they took the other's change back without a
# word.  `p`: the planner with the parts merged; `mine`, `base`, `disk`: the
# study as this session has it, as it opened it, and as it was saved since.
# A report or file changed there alone is taken as saved; changed on both
# sides, in different places: both changes; in the same place: a clash.
# list(planner, clash, merged = the reports taken or merged here)
.merge_saved_spec <- function(p, mine, base, disk) {
  as_is <- list(planner = p, clash = character())
  if (is.null(p$spec) || is.null(base$planner$spec)) return(as_is)
  # (files that do not read: the save's own check of them stops it)
  there <- tryCatch(.spec_load(disk$path), error = function(e) NULL)
  if (is.null(there)) return(as_is)
  # (the files are this session's own: nothing saved since)
  if (identical(.files_in_order(list(spec = there["text"])),
                .files_in_order(list(spec = base$planner$spec["text"])))) return(as_is)
  here <- .spec_now(mine$planner)
  was <- .spec_now(base$planner)
  clash <- character()

  # the study's files but those the sheets write whole
  files <- union(names(there$text), names(was$text))
  files <- setdiff(files, c(there$where, was$where, .study_file(), tflspec::.study_path("toc"),
                            tflspec::.study_path("data")))
  files <- files[!startsWith(files, paste0(study_layout()[["spec"]], "/series/"))]
  took <- character()
  for (f in files) {
    if (identical(there$text[[f]], was$text[[f]]) || identical(there$text[[f]], here$text[[f]])) next
    if (identical(here$text[[f]], was$text[[f]])) took <- c(took, f) else clash <- c(clash, paste0("file:", f))
  }

  # the reports
  lines_of <- function(o) {
    f <- tempfile("tflplanner-output", fileext = ".yml")
    on.exit(unlink(f), add = TRUE)
    tflspec::tfl_write_output(o, f)
    readLines(f, encoding = "UTF-8", warn = FALSE)
  }
  outs <- list()
  for (id in union(names(there$outputs), names(was$outputs))) {
    t1 <- there$outputs[[id]]
    w1 <- was$outputs[[id]]
    h1 <- here$outputs[[id]]
    if (identical(t1, w1) || identical(t1, h1)) next
    if (identical(h1, w1)) {
      outs[id] <- list(t1)
      next
    }
    both <- if (!is.null(t1) && !is.null(h1) && !is.null(w1)) {
      a <- .merge3(t1, w1, h1)
      if (identical(lines_of(a), lines_of(.merge3(h1, w1, t1)))) a
    }
    if (!is.null(both)) {
      outs[id] <- list(both)
    } else {
      clash <- c(clash, paste0("report:", id))
    }
  }
  if (length(clash)) return(list(planner = p, clash = clash))
  if (length(took)) {
    sp <- p$spec
    text <- sp$text
    for (f in took) text[[f]] <- there$text[[f]]
    p$spec <- .draft_spec_back(list(text = text, gone = setdiff(names(there$text), names(text)),
                                    base = .planner_state(sp$base), meta = sp$meta), disk$path)
  }
  for (id in names(outs)) p <- .spec_set_output(p, id, outs[[id]])
  list(planner = p, clash = clash, merged = names(outs))
}
