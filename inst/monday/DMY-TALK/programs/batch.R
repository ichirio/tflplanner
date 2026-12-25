# ============================================================================
#  Program    : programs/batch.R
#  The runner of the study's official runs: programs/ard/autoexec_ard.R,
#  programs/tfl/autoexec_report.R and programs/autoexec_all.R source it.
#  Each run makes a batch folder runs/<date>_<time>_<what>/ with the
#  logs, what the run made, and the code it ran.
#  Generated  : tflplanner 0.0.2.9286.4, 2026-12-25
#  Checksum   : f519761f62fac06b9211f21ab2e8d04f
# ============================================================================

# ---- the study's programs, in the order they run ---------------------------
.batch_root <- "runs"
.batch_study <- "DMY-003"
.batch_spec <- "spec"
.batch_programs <- list(
  ard = c(
    "programs/ard/14.1.1.R"),
  tfl = c(
    "programs/tfl/14.1.1.R")
)
# the output each ARD program makes
.batch_ard_outputs <- c(
  `14.1.1.R` = "14.1.1")
# the output each report program makes
.batch_report_ids <- c(
  `programs/tfl/14.1.1.R` = "14.1.1")
# a report program -> the reports whose ARD it reads (a run that selects
# the report but not these reports does not start)
.batch_needs <- list(
  `programs/tfl/14.1.1.R` = c(
    "14.1.1"))
# a report program -> why the ARD it reads cannot be worked out (a run
# that selects it does not start)
.batch_unresolved <- character()
# the named batches (the report list's `batches`): name -> outputs
.batch_sets <- list()
# what each report program makes
.batch_outputs <- list(
  `programs/tfl/14.1.1.R` = c("output/tfl/14.1.1.rtf"))
# kept with the code of a run
.batch_support <- list(
  ard = c(
    "programs/ard/autoexec_ard.R",
    "spec/data.yml",
    "spec/defaults.yml",
    "spec/options.yml",
    "spec/toc.yml",
    "spec/outputs/14.1.1.yml"),
  tfl = c(
    "programs/tfl/fig_setup.R",
    "programs/tfl/autoexec_report.R",
    "spec/data.yml",
    "spec/defaults.yml",
    "spec/options.yml",
    "spec/toc.yml",
    "spec/outputs/14.1.1.yml"),
  all = c(
    "programs/company_setup.R",
    "programs/study_setup.R",
    "programs/study_user.R",
    "programs/study_helpers.R",
    "programs/batch.R",
    "programs/autoexec_all.R",
    "study.yml")
)
# the data files each program reads (the data catalog's; --data keeps them)
.batch_data <- list(
  `programs/ard/14.1.1.R` = c("data/adam/adsl.xpt"),
  `programs/tfl/14.1.1.R` = character())
# a catalog path -> the data-folder variable that reads it ("": none)
.batch_data_vars <- c(
  `data/adam/adsl.xpt` = "path_adam")
# the data folders: copied with --data; no string of the code may start with one
.batch_data_dirs <- c(
  `adam` = "data/adam",
  `sdtm` = "data/sdtm",
  `other` = "data/other")
# the files the study's keys `source` name: inside programs/, spec/ or input/
.batch_sources <- character()
# the study's own code, scanned for paths outside the folder
.batch_check_code <- c("programs/company_setup.R", "programs/study_user.R")
# run or preview
.batch_kind <- "run"
# a preview's files outside the study (data, company_setup, study_user, output)
.batch_paths <- list()

# ---- the runner ------------------------------------------------------------
# (tflplanner writes the lists above for the study; this part is the same
# for every study)

.rscript <- file.path(R.home("bin"), "Rscript")

# A program's R reads neither the user's .Rprofile nor .Renviron (B2, the
# user's decision 2026-11-24): the same programs give the same results
# whoever runs them.  The library paths come from this R (R_LIBS, set by
# run_batch()); a company's Rprofile.site still applies.
.batch_r_flags <- c("--no-init-file", "--no-environ")

# logrx's "Errors:" / "Warnings:" section: the tab-indented lines under it
.batch_section <- function(lines, head) {
  i <- match(head, lines)
  if (is.na(i)) return(character())
  out <- character()
  for (l in lines[-seq_len(i)]) {
    if (!startsWith(l, "\t")) break
    if (nzchar(trimws(l))) out <- c(out, trimws(l))
  }
  out
}

# the end of a run started from Rscript with a non-zero status (one place,
# so the tests that source this file can catch it instead of ending R)
.batch_quit <- function(status) quit(save = "no", status = status)

# R's message prefixes, in English and Japanese (Error: U+30A8 U+30E9 U+30FC;
# Warning: U+8B66 U+544A; "Warning messages:" is U+8B66 U+544A U+30E1 U+30C3
# U+30BB U+30FC U+30B8 and a colon)
.batch_re_error <- "^(Error|エラー)"
.batch_re_warning <- "^(Warning|警告)"
.batch_re_warnings <- "^(Warning messages:|警告メッセージ:)"

# the issue lines of an R CMD BATCH log: ^Error lines, ^Warning lines (the
# numbered lines under "Warning messages:" one each), and "There were N
# warnings" as N rows (English and Japanese).  A data frame: level, text.
.batch_log_issues <- function(lines) {
  lv <- character()
  tx <- character()
  add <- function(level, text) {
    lv <<- c(lv, level)
    tx <<- c(tx, text)
  }
  n <- length(lines)
  for (i in seq_len(n)) {
    l <- lines[i]
    if (grepl(.batch_re_error, l)) {
      add("error", l)
    } else if (grepl(.batch_re_warnings, l)) {
      k <- i + 1L
      got <- 0L
      while (k <= n && grepl("^[0-9]+: ", lines[k])) {
        add("warning", lines[k])
        got <- got + 1L
        k <- k + 1L
      }
      if (!got) add("warning", l)
    } else if (grepl("^There w(ere|as) [0-9]+", l)) {
      N <- as.integer(sub("^There w(?:ere|as) ([0-9]+).*$", "\\1", l, perl = TRUE))
      for (j in seq_len(N)) add("warning", l)
    } else if (grepl(.batch_re_warning, l)) {
      # (the Japanese count line starts with the word for warning and holds
      # the number and warnings(): N rows, as the English one)
      N <- 1L
      if (!grepl("^Warning", l) && grepl("[0-9]+.*warnings[(][)]", l)) {
        N <- as.integer(sub("^[^0-9]*([0-9]+).*$", "\\1", l))
      }
      for (j in seq_len(max(N, 1L, na.rm = TRUE))) add("warning", l)
    }
  }
  data.frame(level = lv, text = tx, stringsAsFactors = FALSE)
}

# one program in its own R process, from the working directory, with its log
.batch_run <- function(part, prog, log_dir, engine) {
  log <- file.path(log_dir, sub("[.][Rr]$", ".log", basename(prog)))
  t0 <- Sys.time()
  # no program to run: the study was not saved since, or its ARD
  # definition does not hold (saving then writes no ARD program)
  if (!file.exists(prog)) {
    note <- paste0("no program ", prog, ": save the study (an ARD definition ",
                   "that does not hold writes none; see the Review tab)")
    cat(sprintf("%-5s %-4s %-32s %s\n", "ERROR", part, basename(prog), note))
    r <- data.frame(part = part, program = prog, status = "ERROR",
                    errors = 1L, warnings = 0L, note = note,
                    started = format(t0, "%Y-%m-%d %H:%M:%S"), seconds = 0,
                    md5 = NA_character_, log = NA_character_,
                    stringsAsFactors = FALSE)
    return(.batch_with_issues(r, "error", note))
  }
  if (engine == "logrx") {
    expr <- sprintf("logrx::axecute('%s', log_name = '%s', log_path = '%s')",
                    prog, basename(log), log_dir)
    # what R says on stderr is kept beside the log: an error that stops the
    # program before logrx can log it (a package too old) is only there
    err <- sub("[.]log$", ".err", log)
    rc <- system2(.rscript, c(.batch_r_flags, "-e", shQuote(expr)), stdout = FALSE,
                  stderr = err)
    lines <- if (file.exists(log)) readLines(log, warn = FALSE) else character()
    errs <- .batch_section(lines, "Errors:")
    warns <- .batch_section(lines, "Warnings:")
    if (!identical(rc, 0L) && !length(errs) && file.exists(err)) {
      e <- grep(.batch_re_error, readLines(err, warn = FALSE), value = TRUE)
      if (length(e)) errs <- e[length(e)]
    }
    if (file.exists(err) && !file.size(err)) unlink(err)
    iss <- data.frame(level = c(rep("error", length(errs)), rep("warning", length(warns))),
                      text = c(errs, warns), stringsAsFactors = FALSE)
  } else {
    rc <- system2(file.path(R.home("bin"), "R"),
                  c("CMD", "BATCH", "--no-save", "--no-restore", .batch_r_flags, "--quiet",
                    shQuote(prog), shQuote(log)))
    lines <- if (file.exists(log)) readLines(log, warn = FALSE) else character()
    iss <- .batch_log_issues(lines)
    errs <- iss$text[iss$level == "error"]
    warns <- iss$text[iss$level == "warning"]
  }
  status <- if (identical(rc, 0L)) "OK" else "ERROR"
  secs <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)
  cat(sprintf("%-5s %-4s %-32s %6.1fs\n", status, part, basename(prog), secs))
  r <- data.frame(part = part, program = prog, status = status,
                  errors = length(errs), warnings = length(warns),
                  note = if (length(errs)) errs[1L] else "",
                  started = format(t0, "%Y-%m-%d %H:%M:%S"), seconds = secs,
                  md5 = unname(tools::md5sum(prog)), log = log,
                  stringsAsFactors = FALSE)
  attr(r, "issues") <- iss
  attr(r, "rc") <- rc
  r
}

# a run row that carries its issues (level, text) as an attribute
.batch_with_issues <- function(r, level, text) {
  attr(r, "issues") <- data.frame(level = level, text = text,
                                  stringsAsFactors = FALSE)
  r
}

# the fixed place of the reports' own ARD files (output/ard/report/<id>.rds)
# and their records (<id>.csv): the study helpers' save_ard()
.batch_report_ard_dir <- file.path("output", "ard", "report")

# whether this folder holds a report's ARD file
.batch_have_ard <- function() {
  length(list.files(.batch_report_ard_dir, "[.]rds$")) > 0L
}

# an ARD program that failed: its report's ARD file is left as it is, and
# its error is recorded in the report's record (<id>.csv)
.batch_ard_error <- function(output_id, note) {
  sf <- file.path(.batch_report_ard_dir,
                  paste0(gsub("[^A-Za-z0-9._-]", "_", output_id), ".csv"))
  row <- data.frame(output_id = output_id, definition = "",
                    built = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                    rows = "", error = if (nzchar(note)) note else "failed",
                    stringsAsFactors = FALSE)
  dir.create(dirname(sf), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(row, sf, row.names = FALSE)
}

# The study ARD, once, at the end of a run that made ARDs: the study's own
# collect_ard() (programs/study_helpers.R) binds the reports' files into
# output/ard/ard.rds and their records into ard_status.csv.  "" when it was
# made, else why not.
.batch_collect_ard <- function() {
  f <- file.path("programs", "study_helpers.R")
  if (!file.exists(f)) {
    return(paste("the study ARD was not collected:", f, "is not there"))
  }
  e <- new.env(parent = globalenv())
  tryCatch({
    sys.source(f, envir = e)
    e$collect_ard(unname(.batch_ard_outputs))
    ""
  }, error = function(err) {
    paste("the study ARD was not collected:", conditionMessage(err))
  })
}

.batch_env <- function() environment(.batch_env)

# a path with / for \ and no leading ./
.batch_norm <- function(p) sub("^(\\./+)+", "", gsub("\\\\", "/", p))

# why a path is not inside the study ("" when it is): judged by its
# segments -- absolute (/, \, C:, C:foo, ~) or a .. segment
.batch_bad_path <- function(p) {
  q <- gsub("\\\\", "/", p)
  if (is.na(q) || !nzchar(q)) return("is empty")
  if (startsWith(q, "/") || grepl("^[A-Za-z]:", q) || startsWith(q, "~")) {
    return("is an absolute path")
  }
  if (".." %in% strsplit(q, "/", fixed = TRUE)[[1L]]) return("has a .. segment")
  ""
}

# the same test for a string literal in the study's code, where a string is
# often not a path: only what reads as one (/dir, \\server, C:/, ~/, a ..
# segment between slashes, or a start in a data folder)
.batch_bad_literal <- function(s) {
  if (is.na(s) || nchar(s) < 2L || grepl("\n", s, fixed = TRUE)) return("")
  q <- gsub("\\\\", "/", s)
  # an absolute path needs a path shape: /dir/, //server/, C:/, ~/ (so "/$",
  # "/N", "/100 PY", "N:" and two backslashes are not paths)
  if (grepl("^/[^/[:space:]]+/", q) || grepl("^//[^/]+/", q) ||
      grepl("^[A-Za-z]:/", q) || grepl("^~/", q)) {
    return("an absolute path")
  }
  # a .. segment counts only in a string that holds a separator (the string
  # ".." alone is a prefix, as in study_helpers.R)
  if (grepl("/", q, fixed = TRUE) && ".." %in% strsplit(q, "/", fixed = TRUE)[[1L]]) {
    return("a path with a .. segment")
  }
  n <- tolower(gsub("/+", "/", .batch_norm(s)))
  for (d in tolower(unname(.batch_data_dirs))) {
    if (identical(n, d) || startsWith(n, paste0(d, "/"))) {
      return("a path in a data folder (it bypasses the data root)")
    }
  }
  ""
}

# What stops a run before any folder is made, one line each (empty: all well)
.batch_check_paths <- function(selected) {
  out <- character()
  allowed <- if (identical(.batch_kind, "preview")) {
    as.character(unlist(.batch_paths$data, use.names = FALSE))
  } else character()
  for (p in unique(unlist(selected, use.names = FALSE))) {
    for (f in .batch_data[[p]]) {
      if (f %in% allowed) next
      why <- .batch_bad_path(f)
      if (nzchar(why)) {
        out <- c(out, sprintf(paste0("Data path '%s' (%s) %s, outside the study folder: ",
                                     "move the file under data/ or give it through the data root."),
                              f, p, why))
        next
      }
      if (startsWith(.batch_norm(f), "input/ard/")) next
      v <- unname(.batch_data_vars[c(f, .batch_norm(f))])
      if (!any(!is.na(v) & nzchar(v))) {
        keys <- names(.batch_data_dirs)
        keys <- if (length(keys) > 1L) {
          paste0(paste(keys[-length(keys)], collapse = ", "), " or ", keys[length(keys)])
        } else keys
        out <- c(out, sprintf(paste0("Data path '%s' (%s) is not mapped to a data-folder variable: ",
                                     "add its folder as a data key of the layout (%s in study.yml), ",
                                     "or move the file under one of: %s."),
                              f, p, keys, paste(unname(.batch_data_dirs), collapse = ", ")))
      }
    }
  }
  for (s in .batch_sources) {
    why <- .batch_bad_path(s)
    if (!nzchar(why) &&
        !strsplit(.batch_norm(s), "/", fixed = TRUE)[[1L]][1L] %in% c("programs", "spec", "input")) {
      why <- "is not inside programs/, spec/ or input/"
    }
    if (nzchar(why)) {
      out <- c(out, sprintf(paste0("Study source file '%s' %s: it must lie inside programs/, ",
                                   "spec/ or input/ (they are copied into the batch folder)."), s, why))
    }
  }
  for (f in .batch_check_code[file.exists(.batch_check_code)]) {
    pd <- tryCatch(utils::getParseData(parse(
      text = readLines(f, warn = FALSE, encoding = "UTF-8"), keep.source = TRUE)),
      error = function(e) NULL)
    if (is.null(pd)) {
      out <- c(out, sprintf("%s: cannot be read as R code, so it cannot be checked for paths.", f))
      next
    }
    # a line that ends in the comment `# tfl: not a path` is not scanned
    marked <- pd$line1[pd$token == "COMMENT" &
                         grepl("^#\\s*tfl:\\s*not a path\\s*$", pd$text)]
    pd <- pd[pd$token == "STR_CONST" & !pd$line1 %in% marked, , drop = FALSE]
    for (i in seq_len(nrow(pd))) {
      v <- tryCatch(parse(text = pd$text[i], keep.source = FALSE)[[1L]],
                    error = function(e) NA_character_)
      if (!is.character(v) || length(v) != 1L) next
      why <- .batch_bad_literal(v)
      if (nzchar(why)) {
        out <- c(out, sprintf(paste0("%s:%d: the string %s is %s; a run touches only its batch ",
                                     "folder and the data root. If it is not a path, end the ",
                                     "line with the comment  # tfl: not a path"),
                              f, pd$line1[i], substr(pd$text[i], 1L, 60L), why))
      }
    }
  }
  out
}

# The run's selection: the parts, the names / --exclude / --batch, checked,
# and the programs selected.  A selected report that reads the ARD of one the
# run does not make stops it, before anything is made (have_ard: the ARD of
# the batch folder is there, as in a reports-only run again).
.batch_plan <- function(parts, args = character(), have_ard = FALSE) {
  data <- "--data" %in% args
  ex_args <- grep("^--exclude=", args, value = TRUE)
  exclude <- sub("^--exclude=", "", ex_args)
  args <- args[!grepl("^--data-root=", args)]
  # a named batch: --batch Topline, or --batch=Topline
  set <- NULL
  b <- match("--batch", args)
  if (!is.na(b)) {
    set <- args[b + 1L]
    args <- args[-c(b, b + 1L)]
  }
  b <- grep("^--batch=", args)
  if (length(b)) {
    set <- sub("^--batch=", "", args[b[1L]])
    args <- args[-b]
  }
  if (!is.null(set)) {
    if (is.na(set) || !set %in% names(.batch_sets)) {
      stop("No batch named '", set, "': the study's are ",
           paste(names(.batch_sets), collapse = ", "), ".")
    }
    # its reports without a program to run (not saved yet, or none of the
    # parts run): said, and run what there is
    progs_of <- c(.batch_ard_outputs, .batch_report_ids)
    gone <- setdiff(.batch_sets[[set]], progs_of)
    if (length(gone)) {
      message("Batch '", set, "': no program for ", paste(gone, collapse = ", "),
              " (save the study to write them); the rest runs.")
    }
  }
  only <- setdiff(args, c("--no-code", "--data", ex_args))
  # the ARD is made before the reports, whatever order `parts` came in
  if (!length(parts) || !all(parts %in% c("ard", "tfl"))) {
    stop("parts must be \"ard\", \"tfl\", or both (not ",
         if (length(parts)) paste(setdiff(parts, c("ard", "tfl")), collapse = ", ") else "empty", ").")
  }
  parts <- intersect(c("ard", "tfl"), parts)
  # the programs of a part, and the output id each one makes
  id_of <- function(part, progs) {
    unname(if (part == "ard") .batch_ard_outputs[basename(progs)] else
      .batch_report_ids[progs])
  }
  all_ids <- unique(stats::na.omit(c(.batch_ard_outputs, .batch_report_ids)))
  # a name -> the output ids it stands for: an id, or the file name (with or
  # without .R) of that id's ARD program or report program.  A name that
  # stands for two ids stops the run; one that stands for none runs nothing.
  resolve <- function(tokens) {
    ids <- character()
    for (tk in tokens) {
      hit <- character()
      for (part in c("ard", "tfl")) {
        progs <- if (part == "ard") names(.batch_ard_outputs) else names(.batch_report_ids)
        # (the ARD outputs are named by file name, the reports by path)
        key <- basename(progs)
        of <- unname(if (part == "ard") .batch_ard_outputs else .batch_report_ids)
        m <- key == tk | sub("[.][Rr]$", "", key) == tk
        hit <- c(hit, of[m])
      }
      hit <- unique(c(hit, all_ids[all_ids == tk]))
      # a name that stands for nothing (a typing slip) would silently run
      # nothing, or leave nothing out: said
      if (!length(hit)) {
        stop("The name '", tk, "' stands for no output.", call. = FALSE)
      }
      if (length(hit) > 1L) {
        stop("The name '", tk, "' stands for more than one output: ",
             paste(hit, collapse = ", "), ".  Name the output id.", call. = FALSE)
      }
      ids <- c(ids, hit)
    }
    ids
  }
  only_ids <- resolve(only)
  exclude_ids <- resolve(exclude)
  excluded <- character()
  # the programs of a part the run selects (the outputs named, the batch's,
  # less those excluded); `track`: the ones left out are kept for the record
  select <- function(part, track = FALSE) {
    progs <- .batch_programs[[part]]
    of <- id_of(part, progs)
    if (length(only)) {
      progs <- progs[!is.na(of) & of %in% only_ids]
      of <- id_of(part, progs)
    }
    if (!is.null(set)) {
      keep <- !is.na(of) & of %in% .batch_sets[[set]]
      if (track) excluded <<- c(excluded, progs[!keep])
      progs <- progs[keep]
      of <- id_of(part, progs)
    }
    gone <- !is.na(of) & of %in% exclude_ids
    if (track) excluded <<- c(excluded, progs[gone])
    progs[!gone]
  }
  # the ARD is made for the selected reports only (#790): a selected report
  # that reads the ARD of one not selected stops the run, before anything is
  # made (the app asks to tick them; here the run is started again)
  selected <- lapply(stats::setNames(parts, parts), select, track = TRUE)
  # (only an ARD program this run runs counts: a report whose ARD program is
  # left out would read older rows -- except in a batch folder that has its
  # own ARD, where a reports-only run again reads that one)
  chosen <- if ("ard" %in% parts) {
    unname(.batch_ard_outputs[basename(select("ard"))])
  } else character()
  met <- have_ard && !"ard" %in% parts
  lacking <- NULL
  for (p in selected[["tfl"]]) {
    if (met) break
    for (need in setdiff(unlist(.batch_needs[p], use.names = FALSE), chosen)) {
      lacking <- c(lacking, sprintf("%s reads the ARD of %s",
                                    .batch_report_ids[[p]], need))
    }
  }
  # a selected report whose ARD read cannot be worked out stops it too
  if (exists(".batch_unresolved", inherits = TRUE)) {
    unres <- get(".batch_unresolved", inherits = TRUE)
    for (p in intersect(selected[["tfl"]], names(unres))) {
      lacking <- c(lacking, sprintf("%s: %s", .batch_report_ids[[p]], unres[[p]]))
    }
  }
  if (length(lacking)) {
    msg <- c("The run was not started: a selected report reads the ARD of a report the run does not select, or what it reads cannot be worked out.",
             paste0("  ", lacking),
             "Select the reports it reads too (or leave this report out), fix the others, then start again.")
    cat(msg, sep = "\n")
    message(paste(msg, collapse = "\n"))
    .batch_quit(1L)
  }
  what <- if (length(parts) > 1L) "all" else
    c(ard = "ard", tfl = "report")[[parts]]
  if (!is.null(set)) what <- paste0(what, "_", gsub("[^A-Za-z0-9._-]", "_", set))
  list(parts = parts, only = only, set = set, selected = selected,
       excluded = excluded, data = data, what = what)
}

# run_paths.R: where the data and the study are, seen from the batch folder
# (.tfl_data_root, .tfl_study_root); "." and "../.." as defaults
.batch_read_paths <- function() {
  out <- list(data = ".", study = "../..")
  if (!file.exists("run_paths.R")) return(out)
  e <- new.env()
  tryCatch(sys.source("run_paths.R", envir = e), error = function(err) NULL)
  one <- function(nm) {
    r <- get0(nm, envir = e, inherits = FALSE)
    if (is.character(r) && length(r) == 1L && !is.na(r)) r else NULL
  }
  if (!is.null(one(".tfl_data_root"))) out$data <- one(".tfl_data_root")
  if (!is.null(one(".tfl_study_root"))) out$study <- one(".tfl_study_root")
  out
}

.batch_paths_lines <- function(data_root, study_root) {
  c(sprintf(".tfl_data_root <- %s", encodeString(data_root, quote = "\"")),
    sprintf(".tfl_study_root <- %s", encodeString(study_root, quote = "\"")))
}

.batch_is_abs <- function(p) grepl("^([A-Za-z]:|/|~)", gsub("\\\\", "/", p))

# the path from a batch folder back to the study: one .. per segment of the
# folder's path below the study, or the study's absolute path when the runs'
# root is absolute (a preview) or has a .. in it
.batch_study_root <- function(batch_dir, study_dir) {
  q <- .batch_norm(batch_dir)
  seg <- strsplit(q, "/", fixed = TRUE)[[1L]]
  seg <- seg[nzchar(seg) & seg != "."]
  if (.batch_is_abs(q) || ".." %in% seg) {
    return(normalizePath(study_dir, winslash = "/", mustWork = FALSE))
  }
  paste(rep("..", length(seg)), collapse = "/")
}

# where the runner itself reads a data file of the catalog: through the data
# root when a data-folder variable maps it; an input/ard/ file as the copy in
# the folder; a preview's own data file as it is
.batch_data_at <- function(f, root) {
  allowed <- as.character(unlist(.batch_paths$data, use.names = FALSE))
  one <- function(f) {
    n <- .batch_norm(f)
    v <- unname(.batch_data_vars[c(f, n)])
    if (f %in% allowed) f
    else if (startsWith(n, "input/ard/")) n
    else if (any(!is.na(v) & nzchar(v))) file.path(root, n)
    else f
  }
  vapply(f, one, "", USE.NAMES = FALSE)
}

# the files under a folder, as paths from the working directory; no dot
# names (.git, .backup, .Rhistory), no editor files (~, .tmp)
.batch_walk <- function(dirs) {
  f <- unlist(lapply(dirs[dir.exists(dirs)], function(d) {
    file.path(d, list.files(d, recursive = TRUE, all.files = TRUE))
  }))
  f <- as.character(f)
  f[!grepl("(^|/)[.]", f) & !grepl("(~|[.]tmp)$", f) &
      !grepl("(^|/)~[$]", f) &
      !grepl("(^|/)(Thumbs[.]db|desktop[.]ini)$", f, ignore.case = TRUE)]
}

# The data files the run's programs read (.batch_data, by the data
# catalog; under the data root), listed with their size, md5 and time in
# data_manifest.csv.  Returns the manifest.
.batch_keep_data <- function(progs, root) {
  files <- unique(unlist(.batch_data[intersect(names(.batch_data), progs)],
                         use.names = FALSE))
  files <- files[file.exists(.batch_data_at(files, root))]
  at <- .batch_data_at(files, root)
  man <- data.frame(
    path = files, kept = files,
    size = unname(file.size(at)),
    md5 = unname(tools::md5sum(at)),
    modified = format(file.mtime(at), "%Y-%m-%d %H:%M:%S"),
    stringsAsFactors = FALSE)
  utils::write.csv(man, "data_manifest.csv", row.names = FALSE)
  man
}

# The data files the run's programs read (.batch_data), read through the
# data root, with their size and md5 when the run starts, in data_read.csv:
# written by every run, kept data or not, so a later change of the data is seen.
.batch_data_read <- function(progs, root) {
  rows <- lapply(intersect(names(.batch_data), progs), function(p) {
    f <- .batch_data[[p]]
    if (!length(f)) return(NULL)
    at <- .batch_data_at(f, root)
    there <- file.exists(at)
    data.frame(program = p, file = f,
               size = ifelse(there, file.size(at), NA_real_),
               md5 = ifelse(there, unname(tools::md5sum(at)), NA_character_),
               stringsAsFactors = FALSE)
  })
  read <- do.call(rbind, c(list(data.frame(
    program = character(), file = character(), size = numeric(),
    md5 = character(), stringsAsFactors = FALSE)), rows))
  utils::write.csv(read, "data_read.csv", row.names = FALSE)
}

# The imported ARDs (input/ard/) the run's programs read, in inputs.csv:
# kept apart from the ARD the run made.
.batch_inputs <- function(progs) {
  f <- unique(unlist(.batch_data[intersect(names(.batch_data), progs)],
                     use.names = FALSE))
  f <- .batch_norm(f)
  f <- f[startsWith(f, "input/ard/")]
  md5 <- if (length(f)) unname(tools::md5sum(f)) else character()
  utils::write.csv(data.frame(file = f, kind = rep("imported ARD", length(f)),
                              md5 = md5, stringsAsFactors = FALSE),
                   "inputs.csv", row.names = FALSE)
}

# One md5 of the study's spec folder (each file's path and md5, in path
# order), for the record and to tell two runs' specs apart.  Not a freshness
# test.  Left out: spec/.backup/ and editor temporary files (~, .tmp).
.batch_spec_md5 <- function() {
  if (!dir.exists(.batch_spec)) return("none")
  # (the same files as the copy: .batch_walk(); radix: the same order in
  # every locale, so the same md5 on every machine)
  f <- substring(.batch_walk(.batch_spec), nchar(.batch_spec) + 2L)
  f <- sort(f, method = "radix")
  if (!length(f)) return("none")
  tmp <- tempfile()
  on.exit(unlink(tmp))
  writeLines(paste(f, tools::md5sum(file.path(.batch_spec, f))), tmp,
             useBytes = TRUE)
  unname(tools::md5sum(tmp))
}

# The versions study.yml's `packages:` names (the ones the study was saved
# with), read in base R from its block of "  name: version" lines: a named
# character vector (none: character())
.batch_study_packages <- function(f = "study.yml") {
  out <- character()
  if (!file.exists(f)) return(out)
  x <- readLines(f, warn = FALSE, encoding = "UTF-8")
  i <- grep("^packages:[[:space:]]*$", x)
  if (length(i) != 1L) return(out)
  re <- "^[[:space:]]+([A-Za-z][A-Za-z0-9.]*):[[:space:]]*['\"]?([^'\"[:space:]]*)['\"]?[[:space:]]*$"
  for (l in x[-seq_len(i)]) {
    if (!grepl("^[[:space:]]", l)) break
    m <- regmatches(l, regexec(re, l))[[1L]]
    if (length(m) == 3L) out[[m[2L]]] <- m[3L]
  }
  out
}

# study.yml's packages against the versions installed where the run runs
# (the libraries of .libPaths(): the programs' R processes get the same):
# package, study (study.yml's), installed (NA: not installed), same
.batch_packages_check <- function(f = "study.yml") {
  want <- .batch_study_packages(f)
  pk <- if (length(want)) names(want) else character()
  have <- vapply(pk, function(p) {
    v <- suppressWarnings(utils::packageDescription(p, fields = "Version"))
    if (is.character(v) && length(v) == 1L && !is.na(v)) v else NA_character_
  }, "", USE.NAMES = FALSE)
  data.frame(package = pk, study = unname(want), installed = have,
             same = !is.na(have) & have == unname(want),
             stringsAsFactors = FALSE)
}

# The differences of .batch_packages_check(), one text ("" when none)
.batch_packages_differ <- function(chk) {
  d <- chk[!chk$same, , drop = FALSE]
  if (!nrow(d)) return("")
  paste(sprintf("%s %s (study.yml %s)", d$package,
                ifelse(is.na(d$installed), "not installed", d$installed), d$study),
        collapse = ", ")
}

# The packages the run's programs name (library(), require(), pkg::), with
# the versions installed here, the library paths, study.yml's packages
# against those installed (`pkg_check`: .batch_packages_check()), and
# sessionInfo() once they are loaded: session_info.txt.  The study's
# renv.lock is in the batch folder, as the record.  Never the end of a run:
# what cannot be read is said in the file.
.batch_session_info <- function(progs, pkg_check = .batch_packages_check()) {
  ver <- tryCatch({
    # the R files only (the support files are workbooks too)
    progs <- progs[grepl("[.][Rr]$", progs) & file.exists(progs)]
    code <- unlist(lapply(progs, readLines, warn = FALSE, encoding = "UTF-8"))
    code <- sub("#.*$", "", code, useBytes = TRUE)
    lib <- unlist(regmatches(code, gregexpr(
      "(library|require|requireNamespace)\\(\\s*['\"]?[A-Za-z][A-Za-z0-9.]*", code,
      perl = TRUE, useBytes = TRUE)))
    lib <- sub("^.*\\(\\s*['\"]?", "", lib, useBytes = TRUE)
    ns <- unlist(regmatches(code, gregexpr("[A-Za-z][A-Za-z0-9.]*(?=:::?)", code,
                                           perl = TRUE, useBytes = TRUE)))
    pkgs <- sort(unique(c(lib, ns)))
    pkgs <- pkgs[vapply(pkgs, function(p) nzchar(system.file(package = p)), NA)]
    for (p in pkgs) try(suppressPackageStartupMessages(loadNamespace(p)), silent = TRUE)
    vapply(pkgs, function(p) as.character(utils::packageVersion(p)), "")
  }, error = function(e) structure(character(), note = conditionMessage(e)))
  writeLines(c(
    "The R and packages of the run: the packages its programs name, with",
    "the versions installed where it ran, then sessionInfo() once they are loaded.",
    "",
    sprintf("%-24s %s", c("package", names(ver)), c("version", ver)),
    if (!is.null(attr(ver, "note"))) paste("(the programs could not be read:",
                                           attr(ver, "note"), ")"),
    "",
    "The library paths the programs' R used (R_LIBS; no .Rprofile, no .Renviron):",
    paste0("  ", .libPaths()),
    "",
    "study.yml's packages against those installed:",
    if (nrow(pkg_check)) trimws(sprintf("%-24s %-16s %-16s %s",
                                 c("package", pkg_check$package),
                                 c("study.yml", pkg_check$study),
                                 c("installed", ifelse(is.na(pkg_check$installed),
                                                       "(not installed)", pkg_check$installed)),
                                 c("", ifelse(pkg_check$same, "", "DIFFERS"))), "right")
    else "  (study.yml names no packages)",
    "",
    utils::capture.output(print(utils::sessionInfo()))),
    "session_info.txt")
  invisible(ver)
}

# The conditions kept in an ARD's error / warning columns (cards does not
# stop when one analysis fails): output_id, level, text; no rows when there
# is none, or no ARD.  (The logic of tflspec::tfl_ard_conditions(), in base R.)
.batch_ard_conditions <- function(f) {
  none <- data.frame(output_id = character(), level = character(),
                     text = character(), stringsAsFactors = FALSE)
  if (!file.exists(f)) return(none)
  a <- tryCatch(readRDS(f), error = function(e) NULL)
  if (!is.data.frame(a) || !nrow(a)) return(none)
  first <- function(x) {
    x <- unlist(x)
    if (length(x)) as.character(x[1L]) else NA_character_
  }
  oid <- if ("output_id" %in% names(a)) a[["output_id"]] else rep(NA_character_, nrow(a))
  oid_one <- function(i) first(if (is.list(oid)) oid[[i]] else oid[i])
  out <- list()
  for (level in c("error", "warning")) {
    if (!level %in% names(a)) next
    for (i in seq_len(nrow(a))) {
      m <- unlist(a[[level]][i])
      m <- m[!is.na(m) & nzchar(m)]
      for (one in unique(m)) {
        out[[length(out) + 1L]] <- data.frame(output_id = oid_one(i), level = level,
                                              text = one, stringsAsFactors = FALSE)
      }
    }
  }
  if (!length(out)) return(none)
  d <- do.call(rbind, out)
  d[!duplicated(d), , drop = FALSE]
}

# what a re-run clears: the outputs and logs (a reports-only run: the
# reports' only)
.batch_clear <- function(parts, report_ids = character()) {
  if (identical(parts, "tfl")) {
    unlink(c("output/tfl", "logs/tfl"), recursive = TRUE)
    # (and the conditions the selected reports wrote)
    unlink(file.path("logs", "conditions", paste0(report_ids, ".csv")))
  } else {
    unlink(c("output", "logs"), recursive = TRUE)
  }
}

# The stage: in the study folder, check the paths, make the batch folder,
# copy what the programs need, check the copy, write the entry files, and
# run in the folder.  Nothing is made when a check stops it; a failure after
# the folder exists removes it.
.batch_stage <- function(parts, args = character()) {
  if (!file.exists("study.yml")) {
    stop("Run it from the study folder (the one with study.yml).")
  }
  args <- args[!grepl("^--data-root=", args)]
  plan <- .batch_plan(parts, args, have_ard = FALSE)
  if (!length(unlist(plan$selected))) stop("Nothing to run.")
  problems <- .batch_check_paths(plan$selected)
  if (length(problems)) {
    msg <- c("The run was not started: it would read or write outside its batch folder.",
             paste0("  ", problems))
    cat(msg, sep = "\n")
    message(paste(msg, collapse = "\n"))
    .batch_quit(1L)
    stop("The run was not started.")
  }
  started <- Sys.time()
  base <- file.path(.batch_root, paste0(format(started, "%Y%m%d_%H%M%S"), "_",
                                        plan$what))
  dir.create(.batch_root, recursive = TRUE, showWarnings = FALSE)
  # the folder is taken by dir.create() itself, which fails when it exists: a
  # run started in the same second as another gets _2, _3
  dir <- base
  n <- 1L
  while (!dir.create(dir, showWarnings = FALSE)) {
    n <- n + 1L
    if (n > 500L) stop("Cannot make a batch folder in ", .batch_root, ".")
    dir <- paste0(base, "_", n)
  }
  cat("Batch folder:", dir, "\n\n")
  # the path from the batch folder back to the study
  study_root <- .batch_study_root(dir, getwd())
  fail <- function(msg) {
    unlink(dir, recursive = TRUE, force = TRUE)
    cat(msg, "\n")
    message(msg)
    .batch_quit(1L)
    stop(msg)
  }
  res <- tryCatch({
    files <- c(.batch_walk(c("programs", "spec", "input")),
               c("study.yml", "renv.lock")[file.exists(c("study.yml", "renv.lock"))])
    if (plan$data) files <- c(files, .batch_walk(.batch_data_dirs))
    files <- unique(files)
    before <- unname(tools::md5sum(files))
    size <- unname(file.size(files))
    for (f in files) {
      dir.create(file.path(dir, dirname(f)), recursive = TRUE, showWarnings = FALSE)
      if (!file.copy(f, file.path(dir, f), copy.date = TRUE)) {
        stop("could not copy ", f)
      }
    }
    utils::write.csv(data.frame(path = files, size = size, md5 = before,
                                stringsAsFactors = FALSE),
                     file.path(dir, "snapshot.csv"), row.names = FALSE)
    copy <- unname(tools::md5sum(file.path(dir, files)))
    after <- unname(tools::md5sum(files))
    bad <- files[is.na(copy) | copy != before | is.na(after) | after != before]
    if (length(bad)) {
      paste0("The copy does not match the study (something was saved while it was made): ",
             paste(utils::head(bad, 5L), collapse = ", "))
    } else {
      writeLines(.batch_paths_lines(if (plan$data) "." else study_root, study_root),
                 file.path(dir, "run_paths.R"))
      writeLines(args, file.path(dir, "run_args.txt"))
      for (e in c(all = "all", ard = "ard", report = "report")) {
        p <- switch(e, all = "c(\"ard\", \"tfl\")", ard = "\"ard\"", report = "\"tfl\"")
        writeLines(c(paste0("# Entry file of this batch folder: run it from here (",
                            "Rscript autoexec_", e, ".R)."),
                     "source(\"programs/batch.R\")",
                     paste0("run_batch(", p, ", commandArgs(TRUE))")),
                   file.path(dir, paste0("autoexec_", e, ".R")))
      }
      NULL
    }
  }, error = function(e) paste("The batch folder could not be made:", conditionMessage(e)))
  if (is.character(res)) fail(res)
  # hand over: the same code the entry files of the folder call, in this
  # process, with the folder as the working directory
  assign(".batch_staged", TRUE, envir = .batch_env())
  old <- setwd(dir)
  on.exit({
    setwd(old)
    assign(".batch_staged", FALSE, envir = .batch_env())
  })
  .batch_execute(parts, args, plan = plan)
}

# An official run, in its batch folder (the working directory): the programs
# of `parts` ("ard", "tfl"), each logged, and what the run made:
#   logs/      one log per program (logrx; R CMD BATCH without logrx)
#   output/    the ARD the run made, the reports it made
#   programs/, spec/, input/, study.yml, renv.lock  the study as copied
#   data/      with --data: the data folders as copied
#   run_paths.R, run_args.txt, autoexec_*.R  how the folder runs again
#   snapshot.csv   the copied files: path, size, md5
#   run.csv    one row per program: its output id, status, errors, warnings,
#              time, md5, empty (a report: TRUE, FALSE or unknown)
#   issues.csv   program, output_id, level, source, text: the log lines, the
#              conditions kept in the ARD, a declared output not made, an
#              empty report (a note)
#   data_read.csv  the data files each program read: size and md5 as the
#              run started (every run, kept data or not)
#   inputs.csv     the imported ARDs the programs read
#   session_info.txt  the R and package versions, the library paths, and
#              study.yml's packages against those installed
#   batch.txt  the study, the md5 of its spec, who, where, when, which R,
#              whether the packages are study.yml's (a difference: a
#              warning, the run goes on), what was kept; "Verified : yes" last
# A first run comes from the stage (.batch_staged is set).  An entry file run
# by hand runs again: it stops inside a study's runs/, elsewhere it clears
# the outputs, keeps the first run.csv as run_1.csv, uses run_args.txt when
# no names are given, and notes "Re-run".  `args`: --data (the stage);
# --data-root=<dir> (a re-run: where the data are); program or output
# names to run only those; --exclude=<name> (again for another) to leave a
# program out; --batch <name> (or --batch=<name>) to run a named batch of
# `.batch_sets`; --no-code is accepted and does nothing.
.batch_execute <- function(parts, args = character(), plan = NULL) {
  staged <- isTRUE(get0(".batch_staged", envir = .batch_env(), inherits = FALSE))
  rerun <- !staged
  paths <- .batch_read_paths()
  if (rerun && identical(.batch_kind, "run")) {
    sr <- paths$study
    in_study <- file.exists(file.path(sr, "study.yml"))
    if (in_study && .batch_is_abs(sr)) {
      # (an absolute study path: in place only when this folder lies in it)
      # (Windows paths ignore case: "C:/Study" is "c:/study")
      np <- function(p) {
        p <- normalizePath(p, winslash = "/", mustWork = FALSE)
        if (.Platform$OS.type == "windows") tolower(p) else p
      }
      in_study <- startsWith(np(getwd()), paste0(np(sr), "/"))
    }
    if (in_study) {
      stop("Official results cannot be overwritten: copy this folder elsewhere and run it there.",
           call. = FALSE)
    }
  }
  root_arg <- sub("^--data-root=", "", grep("^--data-root=", args, value = TRUE))
  args <- args[!grepl("^--data-root=", args)]
  if (rerun && !length(args) && file.exists("run_args.txt")) {
    args <- readLines("run_args.txt", warn = FALSE)
  }
  root <- if (length(root_arg)) root_arg[[length(root_arg)]] else paths$data
  # a reports-only run again reads this folder's own ARD files
  if (rerun && identical(intersect(c("ard", "tfl"), parts), "tfl") &&
      !.batch_have_ard()) {
    stop("No ARD in this batch folder: run autoexec_ard.R or autoexec_all.R first.",
         call. = FALSE)
  }
  if (is.null(plan)) plan <- .batch_plan(parts, args, have_ard = .batch_have_ard())
  parts <- plan$parts
  # (checked before anything is cleared)
  if (!length(unlist(plan$selected[parts]))) stop("Nothing to run.")
  # no data: none of the selected programs' mapped data files is under the root
  if (rerun) {
    mapped <- names(.batch_data_vars)[nzchar(.batch_data_vars)]
    need <- unique(unlist(.batch_data[intersect(names(.batch_data),
                                                unlist(plan$selected[parts], use.names = FALSE))],
                          use.names = FALSE))
    need <- need[need %in% c(mapped, .batch_norm(mapped))]
    if (length(need) && !any(file.exists(.batch_data_at(need, root)))) {
      stop("This batch folder has no data: run it with --data-root=<the study folder> or make it with the data kept.",
           call. = FALSE)
    }
  }
  old_rerun <- character()
  if (rerun) {
    if (file.exists("batch.txt")) {
      old_rerun <- grep("^Re-run", readLines("batch.txt", warn = FALSE), value = TRUE)
    }
    if (file.exists("run.csv") && !file.exists("run_1.csv")) file.copy("run.csv", "run_1.csv")
    if (file.exists("issues.csv") && !file.exists("issues_1.csv")) file.copy("issues.csv", "issues_1.csv")
    rep_ids <- unname(.batch_report_ids[plan$selected[["tfl"]]])
    .batch_clear(parts, rep_ids[!is.na(rep_ids)])
    if (length(root_arg)) writeLines(.batch_paths_lines(root, paths$study), "run_paths.R")
  }
  # the programs' own R processes find the packages this one does
  libs <- Sys.getenv("R_LIBS", unset = NA)
  Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  on.exit(if (is.na(libs)) Sys.unsetenv("R_LIBS") else Sys.setenv(R_LIBS = libs),
          add = TRUE)
  # study.yml's package versions against those installed here: a difference
  # is a warning, the run goes on (session_info.txt and batch.txt say it)
  pkg_check <- .batch_packages_check()
  pkg_differ <- .batch_packages_differ(pkg_check)
  if (nzchar(pkg_differ)) {
    warning("The installed packages are not study.yml's: ", pkg_differ, ".",
            call. = FALSE, immediate. = TRUE)
  }
  dir.create(file.path("output", "ard"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path("output", "tfl"), recursive = TRUE, showWarnings = FALSE)
  selected <- plan$selected
  excluded <- plan$excluded
  only <- plan$only
  set <- plan$set
  started <- Sys.time()
  engine <- if (requireNamespace("logrx", quietly = TRUE)) "logrx" else "batch"
  if (engine == "batch") message("logrx is not installed: the logs are R CMD BATCH's.")
  # the data and the spec as the run starts
  .batch_data_read(unlist(selected[parts], use.names = FALSE), root)
  spec_md5 <- .batch_spec_md5()
  rows <- list()
  issues <- data.frame(program = character(), output_id = character(),
                       level = character(), source = character(),
                       text = character(), stringsAsFactors = FALSE)
  add_issues <- function(program, output_id, level, source, text) {
    if (!length(text)) return(invisible())
    issues <<- rbind(issues, data.frame(
      program = program, output_id = output_id, level = level, source = source,
      text = text, stringsAsFactors = FALSE))
  }
  # the reports whose ARD program failed in this run
  failed_ard <- character()
  for (part in parts) {
    progs <- selected[[part]]
    if (!length(progs)) next
    log_dir <- file.path("logs", part)
    dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
    for (p in progs) {
      # a report whose ARD program failed in this run is not run on the
      # rows an earlier run left: it is recorded as failed
      bad <- intersect(unlist(.batch_needs[p], use.names = FALSE), failed_ard)
      if (part == "tfl" && length(bad)) {
        note <- paste0("not run: the ARD of ", paste(bad, collapse = ", "), " failed in this run")
        cat(sprintf("%-5s %-4s %-32s %s\n", "ERROR", part, basename(p), note))
        r <- data.frame(
          part = part, program = p, status = "ERROR", errors = 1L, warnings = 0L,
          note = note, started = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), seconds = 0,
          md5 = NA_character_, log = NA_character_, stringsAsFactors = FALSE)
        rows[[length(rows) + 1L]] <- .batch_with_issues(r, "error", note)
        next
      }
      r <- .batch_run(part, p, log_dir, engine)
      if (part == "ard" && r$status != "OK") {
        failed_ard <- c(failed_ard, unname(.batch_ard_outputs[basename(p)]))
        .batch_ard_error(.batch_ard_outputs[[basename(p)]], r$note)
      }
      rows[[length(rows) + 1L]] <- r
    }
  }
  result <- do.call(rbind, rows)
  if (is.null(result)) stop("Nothing to run.")
  # the study ARD: collected once, at the end of a run that made ARDs
  # (a report's ARD file or record there: the run's ARD programs made them)
  if ("ard" %in% parts && length(selected[["ard"]]) &&
      length(list.files(.batch_report_ard_dir, "[.](rds|csv)$"))) {
    why <- .batch_collect_ard()
    if (nzchar(why)) add_issues("", "", "error", "ard", why)
  }
  if (length(excluded)) {
    cat("\nLeft out:", paste(basename(excluded), collapse = ", "), "\n")
  }
  # the output each program made or was for (the screens find a report's
  # latest run by it)
  oid <- ifelse(result$part == "ard",
                unname(.batch_ard_outputs[basename(result$program)]),
                unname(.batch_report_ids[result$program]))
  oid[is.na(oid)] <- ""
  # the program that made an output id (a report's, else the ARD's)
  prog_of <- function(id) {
    k <- which(oid == id & result$part == "tfl")
    if (!length(k)) k <- which(oid == id & result$part == "ard")
    if (length(k)) result$program[k[[1L]]] else ""
  }
  # the log lines
  for (k in seq_along(rows)) {
    a <- attr(rows[[k]], "issues")
    if (!is.null(a) && nrow(a)) {
      add_issues(result$program[k], oid[k], a$level, "log", a$text)
    }
  }
  # a declared output not made: the program did not do its job
  for (k in seq_len(nrow(result))) {
    p <- result$program[k]
    if (result$status[k] == "OK" && p %in% names(.batch_outputs)) {
      outs <- as.character(.batch_outputs[[p]])
      gone <- outs[!file.exists(outs)]
      if (length(gone)) {
        result$status[k] <- "ERROR"
        result$note[k] <- paste("missing output:", paste(gone, collapse = ", "))
        add_issues(p, oid[k], "error", "output", paste("declared output not made:", gone))
      }
    }
  }
  # the conditions kept in the ARD
  ac <- .batch_ard_conditions(file.path("output", "ard", "ard.rds"))
  if (nrow(ac)) {
    ap <- result$program[result$part == "ard"]
    ai <- oid[result$part == "ard"]
    pr <- ap[match(ac$output_id, ai)]
    pr[is.na(pr)] <- ""
    add_issues(pr, ac$output_id, ac$level, "ard", ac$text)
  }
  # the conditions a generated program wrote (logs/conditions/<output_id>.csv)
  for (cf in list.files(file.path("logs", "conditions"), pattern = "[.]csv$",
                        full.names = TRUE)) {
    cd <- tryCatch(utils::read.csv(cf, colClasses = "character"), error = function(e) NULL)
    if (is.null(cd) || !nrow(cd) || !all(c("output_id", "class", "message") %in% names(cd))) next
    id <- ifelse(is.na(cd$output_id) | !nzchar(cd$output_id),
                 sub("[.]csv$", "", basename(cf)), cd$output_id)
    cl <- tolower(cd$class)
    add_issues(vapply(id, prog_of, "", USE.NAMES = FALSE), id,
               ifelse(grepl("error", cl), "error", ifelse(grepl("warning", cl), "warning", "note")),
               "condition", cd$message)
  }
  # an empty report (report_status.csv's `empty`): a note, not a failure
  empty <- ifelse(result$part == "tfl", "unknown", "")
  rs <- file.path("output", "tfl", "report_status.csv")
  st <- if (file.exists(rs)) tryCatch(utils::read.csv(rs, colClasses = "character"),
                                      error = function(e) NULL)
  if (!is.null(st) && all(c("output_id", "empty") %in% names(st))) {
    tf <- which(result$part == "tfl")
    v <- toupper(trimws(st$empty[match(oid[tf], st$output_id)]))
    empty[tf] <- ifelse(!is.na(v) & v %in% c("TRUE", "FALSE"), v, "unknown")
    for (k in tf[empty[tf] == "TRUE"]) {
      add_issues(result$program[k], oid[k], "note", "output", "no rows")
    }
  }
  # one rule for errors: a program is ERROR when its exit status is not 0, or
  # it has an error-level issue from any source; an ERROR program with no
  # error issue gets one, from the log
  for (k in seq_len(nrow(result))) {
    errs_k <- issues$text[issues$program == result$program[k] & issues$level == "error"]
    if (length(errs_k)) {
      if (result$status[k] == "OK") {
        result$status[k] <- "ERROR"
        result$note[k] <- errs_k[[1L]]
      }
    } else if (result$status[k] == "ERROR") {
      rc <- attr(rows[[k]], "rc")
      lg <- result$log[k]
      txt <- sprintf("the program ended with status %s; see %s",
                     if (is.null(rc)) "?" else rc, if (is.na(lg)) "its log" else lg)
      add_issues(result$program[k], oid[k], "error", "log", txt)
      if (!nzchar(result$note[k])) result$note[k] <- txt
    }
  }
  # errors and warnings: as issues.csv has them
  result$errors <- vapply(result$program, function(p)
    sum(issues$program == p & issues$level == "error"), 1L, USE.NAMES = FALSE)
  result$warnings <- vapply(result$program, function(p)
    sum(issues$program == p & issues$level == "warning"), 1L, USE.NAMES = FALSE)
  n_err <- sum(issues$level == "error")
  n_warn <- sum(issues$level == "warning")
  man <- NULL
  if (identical(root, ".")) man <- .batch_keep_data(result$program, root)
  progs_all <- unique(c(result$program, unlist(.batch_support[c(parts, "all")])))
  .batch_session_info(progs_all, pkg_check)
  .batch_inputs(result$program)
  result <- cbind(result[1:2], output_id = oid, result[-(1:2)],
                  stringsAsFactors = FALSE)
  result$empty <- empty
  utils::write.csv(result, "run.csv", row.names = FALSE)
  utils::write.csv(issues, "issues.csv", row.names = FALSE)
  # the end record, written last
  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  writeLines(c(
    paste("Batch    :", basename(getwd())),
    paste("Kind     :", .batch_kind),
    paste("Study    :", .batch_study),
    paste("Spec     :", spec_md5),
    paste("Runs     :", paste(parts, collapse = ", "),
          if (length(only)) paste0("(", paste(only, collapse = ", "), ")")),
    paste("Batch set :", if (is.null(set)) "none" else set),
    paste("Started  :", format(started, "%Y-%m-%d %H:%M:%S")),
    paste("Finished :", now),
    paste("User     :", Sys.info()[["user"]]),
    paste("Machine  :", Sys.info()[["nodename"]]),
    paste("R        :", R.version.string),
    paste("Logs     :", if (engine == "logrx") "logrx" else "R CMD BATCH"),
    paste("Data     :", if (!is.null(man)) sprintf(
      "kept (data/, %d file(s), %.1f MB; data_manifest.csv)", nrow(man),
      sum(man$size) / 1024^2) else "not kept"),
    paste("Session  :", if (file.exists("renv.lock"))
      "session_info.txt and renv.lock" else "session_info.txt"),
    paste("Packages :", if (!nrow(pkg_check)) "study.yml names none" else
      if (nzchar(pkg_differ)) paste("not study.yml's:", pkg_differ) else "as study.yml"),
    paste("Excluded :", if (length(excluded))
      paste(excluded, collapse = ", ") else "none"),
    paste("Result   :", sum(result$status == "OK"), "of", nrow(result),
          "program(s) without error"),
    paste("Errors   :", n_err),
    paste("Warnings :", n_warn),
    paste("Data root :", root),
    if (rerun) c(old_rerun, paste("Re-run   :", now)),
    if (!rerun && identical(.batch_kind, "run")) "Verified : yes"),
    "batch.txt")
  cat(sprintf("\n%d of %d program(s) ran without error.  %s\n",
              sum(result$status == "OK"), nrow(result), getwd()))
  if (any(result$status != "OK")) {
    print(result[result$status != "OK", c("program", "note")],
          right = FALSE, row.names = FALSE)
    if (!interactive()) .batch_quit(1L)
  }
  invisible(result)
}

# The call an entry file makes: the first run (from the study folder) is made
# by the stage; a batch folder's own entry file runs again.
run_batch <- function(parts, args = character()) {
  staged <- isTRUE(get0(".batch_staged", envir = .batch_env(), inherits = FALSE))
  # (snapshot.csv alone is the sign of a batch folder)
  in_batch <- file.exists("snapshot.csv")
  if (!staged && !in_batch) return(invisible(.batch_stage(parts, args)))
  invisible(.batch_execute(parts, args))
}

