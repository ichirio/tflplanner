# Packages only some readers, ARD functions or templates use stay in
# Suggests.  When one is needed and not installed, tflplanner stops and
# names the package to install -- never skips silently (#682).  Every
# place asks .need_pkg(), so the message is the same everywhere.

# Whether a package can be loaded here (one place, so the tests can say a
# package is missing)
.pkg_installed <- function(pkg) {
  vapply(pkg, function(p) requireNamespace(p, quietly = TRUE), NA, USE.NAMES = FALSE)
}

# Whether each package is in the library, without loading it: what a list
# offers (loading each package a list names took a second at the app's
# start); a run still asks .pkg_installed()
.pkg_found <- function(pkg) {
  vapply(pkg, function(p) nzchar(system.file(package = p)), NA, USE.NAMES = FALSE)
}

# The packages only the app (run_app(), its UI and server) uses.  They are
# in Suggests, so the functions without the app work without them;
# run_app() checks them first.  DESCRIPTION's Suggests names the same
# (a test keeps the two together).
.gui_pkgs <- c("bslib", "DT", "htmltools", "later", "rhandsontable", "shiny",
               "sortable")
# The app's packages it starts without: installed with it all the same
# (inst/launcher/update.R's `app_pkgs`; a test keeps the lists together),
# their screen saying what is missing and how to install it.  keyring: the
# AI settings screen keeps the API keys in the OS keyring (#1182); httr2:
# the AI API sends (R/ai_api_transport.R).
.gui_soft_pkgs <- c("keyring", "httr2")

# The message: what needs them, then which to install and how
.need_pkg_message <- function(pkg, what = NULL, lang = tflplanner_language()) {
  pkg <- unique(pkg)
  q <- encodeString(pkg, quote = "\"")
  call <- if (length(pkg) == 1L) q else paste0("c(", paste(q, collapse = ", "), ")")
  names <- if (length(pkg) == 1L) pkg else
    paste(paste(pkg[-length(pkg)], collapse = ", "), pkg[length(pkg)], sep = " & ")
  install <- sprintf(tr(if (length(pkg) == 1L) "Install the %s package: install.packages(%s)" else
    "Install the %s packages: install.packages(%s)", lang), names, call)
  if (is.null(what) || !nzchar(what)) return(install)
  paste(sprintf(tr("%s needs a package that is not installed.", lang), what), install)
}

#' Stop when a package is not installed, naming it
#'
#' @param pkg The packages needed.
#' @param what What needs them ("Reading .xpt files", "The template km"),
#'   in the app's language; `NULL` for none.
#' @return `TRUE`, invisibly, when every one is installed; otherwise an
#'   error of class `tflplanner_need_pkg` (its `packages` the missing ones).
#' @noRd
.need_pkg <- function(pkg, what = NULL) {
  pkg <- unique(as.character(pkg[!is.na(pkg) & nzchar(pkg)]))
  miss <- pkg[!.pkg_installed(pkg)]
  if (!length(miss)) return(invisible(TRUE))
  stop(structure(class = c("tflplanner_need_pkg", "error", "condition"),
                 list(message = .need_pkg_message(miss, what), call = NULL,
                      packages = miss)))
}

# ---- what needs which package ------------------------------------------------

# R's own packages: always there, never asked for
.base_pkgs <- c("base", "compiler", "datasets", "grDevices", "graphics", "grid",
                "methods", "parallel", "splines", "stats", "stats4", "tcltk",
                "tools", "utils")

# The packages a piece of R code names: `pkg::fn`, library(pkg),
# requireNamespace("pkg"), a model's `package = "pkg"` and the packages a
# cardx function checks for before it runs (broom.helpers for
# cardx::ard_regression(), which the call does not name).  Comment lines
# are left out.  Code is not run, only read: nothing of it is a list kept
# by hand.
.pkgs_in_code <- function(code) {
  code <- as.character(unlist(code))
  code <- paste(code[!grepl("^\\s*#", code)], collapse = "\n")
  if (!nzchar(code)) return(character())
  find <- function(re) regmatches(code, gregexpr(re, code, perl = TRUE))[[1L]]
  nm <- "[A-Za-z][A-Za-z0-9.]*"
  direct <- find(paste0("(?<![A-Za-z0-9._])", nm, "(?=:::?[A-Za-z._])"))
  attach <- sub(paste0("^.*?\\(\\s*[\"']?(", nm, ").*$"), "\\1",
                find(paste0("(?<![A-Za-z0-9._])(?:library|require|requireNamespace)\\(\\s*[\"']?", nm)),
                perl = TRUE)
  model <- sub(paste0("^.*[\"'](", nm, ")[\"']$"), "\\1",
               find(paste0("(?<![A-Za-z0-9._])package\\s*=\\s*[\"']", nm, "[\"']")))
  fns <- sub("^cardx::", "", find("(?<![A-Za-z0-9._])cardx::[A-Za-z0-9_.]+"))
  setdiff(unique(c(direct, attach, model, unlist(lapply(unique(fns), .cardx_fn_needs)))),
          c(.base_pkgs, "pkg"))
}

# What a cardx function (and its methods, a generic checking nothing) checks
# for before it runs, read from cardx itself: its own `check_pkg_installed()`
# calls (kept: reading them takes a moment).
.cardx_checks <- new.env(parent = emptyenv())
.cardx_fn_needs <- function(fn) {
  if (!is.null(hit <- .cardx_checks[[fn]])) return(hit)
  # (cardx not there: nothing to read, and nothing kept)
  if (!.pkg_found("cardx")) return(character())
  ns <- asNamespace("cardx")
  all <- grep(paste0("^", gsub(".", "[.]", fn, fixed = TRUE), "([.]|$)"),
              ls(ns, all.names = TRUE), value = TRUE)
  b <- unlist(lapply(all, function(f) {
    x <- get0(f, envir = ns, mode = "function")
    if (is.null(x)) character() else paste(deparse(x), collapse = " ")
  }))
  call <- unlist(regmatches(b, gregexpr(
    "check_pkg_installed\\(\\s*(?:pkg\\s*=\\s*)?(?:c\\()?[^)]*\\)", b, perl = TRUE)))
  out <- unique(unlist(lapply(call, function(h)
    regmatches(h, gregexpr("(?<=\")[A-Za-z][A-Za-z0-9.]*(?=\")", h, perl = TRUE))[[1L]])))
  .cardx_checks[[fn]] <- out
  out
}

# The packages an ARD function needs: its own (cards, cardx) and the ones it
# checks for or calls
.ard_fn_needs <- function(fn) {
  own <- if (grepl("::", fn, fixed = TRUE)) sub("::.*$", "", fn) else character()
  unique(c(own, .pkgs_in_code(fn)))
}

# The packages a figure's code calls without `pkg::` (programs/tfl/fig_setup.R
# attaches them): a content of cards (its own or its template's: f_km) or of
# the report's own code -- its program's text says whether it calls
# ggsurvfit's KM functions
.fig_survfit_calls <- "(?<![:.\\w])(ggsurvfit|ggcuminc|survfit2)[(]"
.fig_libs <- function(p, output_id) {
  if (!identical(report_info(p, output_id)$type, "figure")) return(character())
  # (recorded beside the program's checksum, by the same inputs: a new
  # session's first save makes no program to ask it, R/program_hashes.R.  Not
  # recorded: the study's own program says it, when it is the definition's)
  .program_cache_fresh()
  prog <- paste0(output_id, " libs")
  rec <- .code_hash_key("report", output_id, .program_key(p, output_id))
  libs <- .code_hash_get(prog, rec)
  if (is.null(libs)) {
    # (not recorded what a file says: it may be of another build than the record's)
    file <- .program_code_saved(p, output_id)
    code <- file %||% tryCatch(.program_code_last(p, output_id), error = function(e) NULL)
    if (is.null(code)) return(character())
    libs <- if (any(grepl(.fig_survfit_calls, code, perl = TRUE))) "ggsurvfit" else ""
    if (is.null(file)) .code_hash_put(prog, .code_hash_key("report", output_id, .program_key(p, output_id)), libs)
  }
  libs[nzchar(libs)]
}

# The cardx functions the study helpers call (tflspec's tfl_helpers_code(),
# which every program carries), by helper: the program names the helper
# (ard_hr(), ard_risk_diff()), and the helper the cardx function whose own
# checks (broom.helpers for cardx::ard_regression()) the program does not
# show.  Parsed once.
.helper_cardx <- new.env(parent = emptyenv())
.helper_cardx_calls <- function() {
  if (is.null(.helper_cardx$calls)) {
    ex <- tryCatch(parse(text = tflspec::tfl_helpers_code(), keep.source = FALSE),
                   error = function(e) expression())
    fn <- Filter(function(e) is.call(e) && identical(e[[1L]], as.name("<-")) && is.name(e[[2L]]) &&
                   is.call(e[[3L]]) && identical(e[[3L]][[1L]], as.name("function")), as.list(ex))
    body <- function(e) paste(deparse(e[[3L]]), collapse = "\n")
    .helper_cardx$calls <- stats::setNames(
      lapply(fn, function(e) {
        txt <- body(e)
        list(names = unique(all.names(e[[3L]])),
             cardx = unique(sub("^cardx::", "", regmatches(
               txt, gregexpr("(?<![A-Za-z0-9._])cardx::[A-Za-z0-9_.]+", txt, perl = TRUE))[[1L]])),
             # (a package the helper asks for by its name: ratesci for the risk difference;
             # not one it picks by a choice of its own, mmrm for a model)
             asks = unique(sub("^.*\"", "", regmatches(
               txt, gregexpr("(?<=requireNamespace\\(\")[A-Za-z][A-Za-z0-9.]*", txt, perl = TRUE))[[1L]])))
      }),
      vapply(fn, function(e) as.character(e[[2L]]), ""))
  }
  .helper_cardx$calls
}

# The packages the study helpers a piece of code calls, and the helpers
# those call in turn, ask for: by name, or through a cardx function
.helper_pkgs <- function(code) {
  defs <- .helper_cardx_calls()
  if (!length(defs)) return(character())
  ex <- tryCatch(parse(text = as.character(unlist(code)), keep.source = FALSE), error = function(e) NULL)
  used <- character()
  todo <- intersect(unique(all.names(ex)), names(defs))
  while (length(todo)) {
    used <- c(used, todo)
    todo <- setdiff(intersect(unique(unlist(lapply(defs[todo], `[[`, "names"))), names(defs)), used)
  }
  fns <- unique(unlist(lapply(defs[used], `[[`, "cardx")))
  unique(c(unlist(lapply(defs[used], `[[`, "asks")), if (length(fns)) "cardx",
           unlist(lapply(fns, .cardx_fn_needs))))
}
# What the reports of a planner share when their needs are read, each
# made when a report asks: the ARD definition, the reports that make an ARD,
# the figure setup's packages
.needs_context <- function(p, study = NULL) {
  once <- function(f) { done <- FALSE; val <- NULL; function() { if (!done) { val <<- f(); done <<- TRUE }; val } }
  spec <- once(function() {
    a <- p$ard
    if (!is.null(a) && NROW(a$analyses)) tryCatch(.with_figures(.ard_spec(a), p), error = function(e) NULL)
  })
  list(study = study,
       spec = spec,
       ard_ids = once(function() if (is.null(spec())) character() else
         tryCatch(.ard_report_ids(p), error = function(e) character())),
       codelists = once(function() tryCatch(.study_codelists(p), error = function(e) NULL)),
       figure_libs = once(function() tryCatch(.fig_setup_libs(p), error = function(e) character())))
}

# A program as the study has it on file (what a run runs), NULL when there is none
.program_on_file <- function(study, kind, file) {
  if (is.null(study) || is.na(file)) return(NULL)
  f <- file.path(study$path, study_layout()[[kind]], file)
  if (file.exists(f)) readLines(f, warn = FALSE)
}

# A report's packages beyond R's own: what its program and its ARD program
# say, and for a figure the packages its setup attaches.  With the `study`,
# the programs on file, which are what a run runs (read, not made: a report
# of a saved study costs a read); else made from the report as it stands
# now.  `ard = FALSE`: the program alone (a preview runs the report's data
# step, never its ARD program).
.report_needs <- function(p, output_id, shared = .needs_context(p), ard = TRUE) {
  st <- shared$study
  tfl_file <- tryCatch(report_info(p, output_id)$program, error = function(e) NA_character_)
  prog <- .program_on_file(st, "programs_tfl", tfl_file)
  from_file <- !is.null(prog)
  if (!from_file) prog <- tryCatch(.program_code_last(p, output_id), error = function(e) NULL)
  code <- prog
  if (ard) {
    ard_code <- .program_on_file(st, "programs_ard", .ard_prog_name(output_id))
    if (is.null(ard_code) && !from_file && output_id %in% shared$ard_ids()) {
      ard_code <- tryCatch(ard_program_code(shared$spec(), output_id, codelists = shared$codelists()),
                           error = function(e) NULL)
    }
    code <- c(code, ard_code)
  }
  fig <- if (identical(tryCatch(report_info(p, output_id)$type, error = function(e) NA), "figure")) {
    setup <- .program_on_file(st, "programs_tfl", .fig_setup_file)
    if (is.null(setup)) shared$figure_libs() else .pkgs_in_code(setup)
  }
  unique(c(.pkgs_in_code(code), .helper_pkgs(code), fig))
}

# Before reports run: stop when one needs a package not installed, naming
# each package with the reports that need it
.need_report_pkgs <- function(p, output_ids, lang = tflplanner_language(), ard = TRUE,
                              study = NULL) {
  if (!length(output_ids)) return(invisible(TRUE))
  shared <- .needs_context(p, study)
  needs <- lapply(stats::setNames(output_ids, output_ids), function(id)
    tryCatch(.report_needs(p, id, shared, ard = ard), error = function(e) character()))
  all <- unique(unlist(needs))
  miss <- all[!.pkg_installed(all)]
  if (!length(miss)) return(invisible(TRUE))
  says <- vapply(miss, function(pk) {
    ids <- names(needs)[vapply(needs, function(n) pk %in% n, NA)]
    sprintf(tr(if (length(ids) == 1L) "The report %s needs the %s package, which is not installed." else
      "The reports %s need the %s package, which is not installed.", lang), paste(ids, collapse = ", "), pk)
  }, "")
  stop(structure(class = c("tflplanner_need_pkg", "error", "condition"),
                 list(message = paste(paste(says, collapse = " "), .need_pkg_message(miss, lang = lang)),
                      call = NULL, packages = miss)))
}

# ---- the ARD tab's functions -------------------------------------------------

# The functions the analyses grid's `method` column offers: cards' and
# cardx's ard_*().  A package not installed: its functions from tflspec's
# catalog, still listed -- choosing one says what to install.
.ard_function_choices <- function(catalog = NULL) {
  fs <- character()
  for (pkg in c("cards", "cardx")) {
    if (.pkg_installed(pkg)) {
      e <- getNamespaceExports(pkg)
      fs <- c(fs, paste0(pkg, "::", sort(e[startsWith(e, "ard_")])))
    } else {
      catalog <- catalog %||% tryCatch(tflspec::tfl_ard_functions(installed = FALSE),
                                       error = function(e) NULL)
      cl <- as.character(catalog$call)
      fs <- c(fs, sort(cl[startsWith(cl, paste0(pkg, "::"))]))
    }
  }
  fs
}

# tflspec's ARD functions as the analysis form lists them: the ones that can
# be called, and those whose package -- or the package they call -- is not
# installed, with `needs` (the missing packages, comma-separated; "" none)
.ard_functions_offered <- function(f = tflspec::tfl_ard_functions(installed = FALSE)) {
  needs <- lapply(f$call, .ard_fn_needs)
  pk <- unique(unlist(needs))
  have <- stats::setNames(.pkg_found(pk), pk)
  f$needs <- vapply(needs, function(n) paste(n[!have[n]], collapse = ","), "")
  # (one the installed version lacks, its package there: not listed, as before)
  f <- f[f$installed | nzchar(f$needs), , drop = FALSE]
  # (callable once its package is installed: the form offers it)
  f$installed <- TRUE
  rownames(f) <- NULL
  f
}

# Stop when an analysis method -- a function, or a company keyword's
# function -- needs a package that is not installed
.need_ard_methods <- function(methods) {
  methods <- unique(as.character(methods[!is.na(methods) & nzchar(methods)]))
  if (!length(methods)) return(invisible(TRUE))
  keys <- tryCatch(.std_ard_methods(), error = function(e) NULL)
  call <- if (is.null(keys)) methods else
    ifelse(methods %in% keys$method, as.character(keys$call[match(methods, keys$method)]), methods)
  for (i in seq_along(methods)) {
    if (is.na(call[i])) next
    .need_pkg(.ard_fn_needs(call[i]), call[i])
  }
  invisible(TRUE)
}

# The reports a run_batch() call runs: every one, or those `only` names
# (by output id or program), less `exclude`, within the named `batch`
.batch_report_ids <- function(x, only = NULL, exclude = NULL, batch = NULL) {
  ids <- output_ids(x)
  prog <- vapply(ids, function(id) tryCatch(as.character(report_info(x, id)$program),
                                            error = function(e) NA_character_), "",
                 USE.NAMES = FALSE)
  on <- function(v) ids %in% v | (!is.na(prog) & prog %in% v)
  keep <- if (length(only)) on(only) else rep(TRUE, length(ids))
  if (length(exclude)) keep <- keep & !on(exclude)
  if (length(batch)) keep <- keep & ids %in% unlist(batch_sets(x)[batch])
  ids[keep]
}
