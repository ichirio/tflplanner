fp_looks <- function(s, id) {
  fp_state <- function(s, id) { st <- ard_status(s); st$state[st$output_id == id] }
  st <- fp_state(s, id)
  if (!identical(st, "built")) local({
    sink(Sys.getenv("LOOK_FILE", "/tmp/look.txt")); on.exit(sink())
    r <- .read_ard_status(s); r <- r[r$output_id == id, ]; now <- .ard_hash_accepted(s, id); made <- .ard_made_now(s, id, stats::setNames(list(now), id)); prog <- file.path(s$path, study_layout()[["programs_ard"]], .ard_prog_name(id))
    cat("state", st, "| def in now", r$definition %in% now, "|", r$definition, "|", now, "| rec", .ard_recorded_setup(r), "| setup other", .ard_setup_other(id, r, made, s$path), "| work", is.null(.work_ard_made(s, id)), "| own", identical(.code_file_md5(prog), made$program(id, own = TRUE)), "run", identical(made$program(id), made$program(id, own = TRUE)), "\n")
    l <- unlist(strsplit(.ard_code_lines(s$planner, s$path, id, .ard_code_rows(s$planner)(id)), "\n")); d <- readLines(prog); cat("ON DISK ONLY", setdiff(d, l), "MADE ONLY", setdiff(l, d), sep = "\n")
    cat("fresh md5s", .ard_code_made(s$planner, s$path, id), .code_md5(d), "kept", made$program(id, own = TRUE), "file kept", .code_file_md5(prog), "\n")
    o <- options(); str(o[grepl("tflspec|tflplanner|rtfreporter|cards", names(o))]); print(loadedNamespaces()); print(search()); print(.code_context$opts)
    e <- .ard_fp_spec(s); str(unclass(e)[c("rounding", "options")]); print(.ard_hash_now(open_study(s$path), id))
    for (k in ls(.rv_kept)) assign(k, list(), envir = .rv_kept); cat("rows forgotten:", fp_state(s, id), "\n"); rm(list = ls(.ard_made_cache), envir = .ard_made_cache); cat("made forgotten:", fp_state(s, id), "\n")
    rm(list = ls(.code_file_cache), envir = .code_file_cache); rm(list = ls(.md5_kept_cache), envir = .md5_kept_cache); cat("files forgotten:", fp_state(s, id), "\n")
  })
  st
}
