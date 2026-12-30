# Input assistance: what a report's ARD says, turned into rows and choices.
#
# The ARD is the report's own data, so it knows the answers to most of what
# the definition sheets ask -- which variables there are, their levels, the
# column and hierarchy keys, the statistics a template may name.
# fetch_ard() runs the report's data part (from the study folder, in its
# own R process) and keeps what ard_meta() reads from the result -- after
# the report's normalization and rework, since that is what the table is
# built from.  The rest fills sheets from it and offers it as choices.

# the columns normalize_ard() adds or keeps that are not keys
.ard_fixed <- c("variable", "variable_level", "context", "stat_name",
                "stat_label", "stat", "stat_fmt", "fmt_fun", "warning",
                "error")

.flat <- function(x) {
  if (!is.list(x)) return(as.character(x))
  vapply(x, function(e) {
    if (is.null(e) || !length(e)) NA_character_ else as.character(e[[1L]])
  }, "")
}

.levels_of <- function(x) {
  if (is.factor(x)) return(levels(x))
  x <- .flat(x)
  unique(x[!is.na(x) & nzchar(x)])
}

#' What an ARD holds
#'
#' Reads the keys (the column and hierarchy variables) with their levels,
#' the analysis variables with their kind, levels, statistics and labels,
#' and the contexts and statistic names, from a normalized ARD (`data`,
#' what [rtfreporter::table_plan()] is given) or, failing that, from the raw
#' cards ARD.
#'
#' @param ard A cards ARD, or `NULL`.
#' @param data The normalized (and reworked) ARD, or `NULL`.
#' @return A list: `keys` (named list of levels), `by` (the column keys),
#'   `hierarchy` (the hierarchy keys, outermost first), `variables` (a data
#'   frame: `variable`, `kind`, `levels`, `n_levels`, `stats`, `label`),
#'   `contexts`, `stats`, `columns`; from a normalized ARD also `overall`
#'   (rows over all subjects, which a Total column reads), `factor_vars`
#'   (the variables whose levels keep a factor's order), `factor_keys`
#'   (the key columns that are factors: their levels' order) and
#'   `comparisons` (the comparison records -- tests, differences -- by
#'   context: their statistics).
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' if (requireNamespace("cards", quietly = TRUE)) {
#'   # a cards ARD: age groups by treatment arm
#'   ard <- cards::ard_categorical(cards::ADSL, by = "ARM", variables = "AGEGR1")
#'   m <- ard_meta(ard)
#'   m$by
#'   m$variables[c("variable", "kind", "levels")]
#' }
#' }
#' options(old)
#' @export
ard_meta <- function(ard = NULL, data = NULL) {
  out <- list(keys = list(), by = character(), hierarchy = character(),
              variables = data.frame(variable = character(),
                                     kind = character(), levels = character(),
                                     n_levels = integer(), stats = character(),
                                     label = character(),
                                     stringsAsFactors = FALSE),
              contexts = character(), stats = character(),
              columns = character())
  d <- data
  if (is.null(d) && is.data.frame(ard)) {
    d <- tryCatch(rtfreporter::normalize_ard(ard), error = function(e) NULL)
  }
  labels <- .ard_labels(ard)
  if (is.data.frame(d) && "variable" %in% names(d)) {
    cn <- names(d)
    meta_col <- cn %in% .ard_fixed | startsWith(cn, ".") |
      grepl("^group[0-9]+(_level)?$", cn)
    keys <- cn[!meta_col]
    # the overall ("Any TEAE") row names itself in a key column; it is not
    # a level of that key
    ovr <- if (".overall" %in% cn) d$.overall %in% TRUE else
      rep(FALSE, nrow(d))
    out$keys <- stats::setNames(lapply(keys, function(k)
      .levels_of(d[[k]][!ovr])), keys)
    v <- .flat(d$variable)
    own <- if (".key_own" %in% cn) d$.key_own %in% TRUE else
      rep(FALSE, nrow(d))
    sentinel <- !is.na(v) & startsWith(v, "..")
    by <- unique(v[own & v %in% keys])
    hier <- unique(v[!own & !sentinel & v %in% keys])
    if (".depth" %in% cn && length(hier)) {
      depth <- tapply(suppressWarnings(as.numeric(d$.depth)), v,
                      function(z) min(z, na.rm = TRUE))
      hier <- hier[order(depth[hier])]
    }
    if (!length(by)) by <- setdiff(keys, hier)
    out$by <- by
    out$hierarchy <- hier
    ana <- unique(v[!is.na(v) & !own & !sentinel & !v %in% keys])
    kind <- if (".kind" %in% cn) .flat(d$.kind) else
      ifelse(is.na(.flat(d$variable_level)), "continuous", "categorical")
    lvl <- .flat(d$variable_level)
    sn <- .flat(d$stat_name)
    out$variables <- do.call(rbind, c(list(out$variables), lapply(ana,
      function(a) {
        i <- !is.na(v) & v == a
        k <- kind[i][1L]
        l <- if (identical(k, "categorical")) .levels_of(lvl[i]) else
          character()
        data.frame(variable = a, kind = k,
                   levels = paste(l, collapse = " | "),
                   n_levels = length(l),
                   stats = paste(unique(sn[i]), collapse = " | "),
                   label = labels[a] %||% NA_character_,
                   stringsAsFactors = FALSE)
      })))
    out$contexts <- unique(stats::na.omit(.flat(d$context)))
    out$stats <- unique(stats::na.omit(sn))
    out$columns <- cn
    # the analyses' rows over all subjects (no column key: a Total column
    # reads them), the variables whose levels keep a factor's order and
    # the key columns that are factors (TRT01A in its arms' order)
    out$overall <- .ard_has_overall(d, by)
    out$factor_vars <- if (".label_order" %in% cn) {
      unique(v[!is.na(v) & v %in% ana & !is.na(d$.label_order)])
    } else character()
    out$factor_keys <- keys[vapply(keys, function(k) is.factor(d[[k]]), NA)]
    out$comparisons <- .ard_comparisons(d, by)
  } else if (is.data.frame(ard)) {
    # a raw ARD: keys are the groupN columns, their levels groupN_level
    g <- grep("^group[0-9]+$", names(ard), value = TRUE)
    for (gc in g) {
      nm <- unique(stats::na.omit(.flat(ard[[gc]])))
      for (k in nm) {
        i <- .flat(ard[[gc]]) %in% k
        out$keys[[k]] <- unique(c(out$keys[[k]],
                                  .levels_of(ard[[paste0(gc, "_level")]][i])))
      }
    }
    out$by <- names(out$keys)
    v <- .flat(ard$variable)
    ana <- unique(v[!is.na(v) & !startsWith(v, "..")])
    lvl <- .flat(ard$variable_level)
    sn <- .flat(ard$stat_name)
    out$variables <- do.call(rbind, c(list(out$variables), lapply(ana,
      function(a) {
        i <- v == a
        l <- .levels_of(lvl[i])
        data.frame(variable = a,
                   kind = if (length(l)) "categorical" else "continuous",
                   levels = paste(l, collapse = " | "), n_levels = length(l),
                   stats = paste(unique(sn[i]), collapse = " | "),
                   label = labels[a] %||% NA_character_,
                   stringsAsFactors = FALSE)
      })))
    out$contexts <- unique(stats::na.omit(.flat(ard$context)))
    out$stats <- unique(stats::na.omit(sn))
    out$columns <- names(ard)
  }
  rownames(out$variables) <- NULL
  out
}

# The comparison records of a normalized ARD (the tests, differences
# plan_compare() reads): the analyses whose rows never have a column key
# (`by` all NA in every row of the context; the overall rows share their
# context with the arms' rows), the attributes and the total N left out.
# A named list: context -> its statistics that are numbers, in order.
.ard_comparisons <- function(d, by) {
  if (!is.data.frame(d) || !nrow(d) || !length(by) || !all(by %in% names(d)) ||
      !all(c("context", "stat_name") %in% names(d))) return(list())
  ctx <- .flat(d$context)
  none <- Reduce(`&`, lapply(by, function(k) is.na(.flat(d[[k]]))))
  cmp <- setdiff(unique(ctx[none & !is.na(ctx)]), c(unique(ctx[!none]), "attributes", "total_n"))
  if (!length(cmp)) return(list())
  sn <- .flat(d$stat_name)
  # (a statistic that is a number: the normalized ARD's stat is NA for a
  # text, as a test's method)
  num <- if (!"stat" %in% names(d)) rep(TRUE, nrow(d)) else if (is.list(d$stat)) {
    vapply(d$stat, function(e) is.numeric(e) && length(e) == 1L && !is.na(e), NA)
  } else !is.na(suppressWarnings(as.numeric(d$stat)))
  out <- lapply(cmp, function(k) unique(sn[ctx == k & none & num & !is.na(sn)]))
  stats::setNames(out, cmp)
}

# Has a normalized ARD rows over all subjects -- an analysis's rows with no
# column key (`by` all NA), as ard_stack(.overall = TRUE) makes them?
# plan_total() reads those; without them it stops.
.ard_has_overall <- function(d, by) {
  if (!is.data.frame(d) || !nrow(d) || !length(by) || !all(by %in% names(d))) return(FALSE)
  v <- .flat(d$variable)
  own <- if (".key_own" %in% names(d)) d$.key_own %in% TRUE else rep(FALSE, nrow(d))
  ana <- !is.na(v) & !startsWith(v, "..") & !own & !v %in% by
  none <- Reduce(`&`, lapply(by, function(k) is.na(.flat(d[[k]]))))
  # (an overall row shares its context with the arms' rows; a comparison
  # -- a test, a difference -- has no arm row at all, so it is not one)
  if ("context" %in% names(d)) {
    ctx <- .flat(d$context)
    none <- none & ctx %in% unique(ctx[!none])
  }
  any(ana & none)
}

# variable labels a cards ARD carries (ard_stack(.attributes = TRUE))
.ard_labels <- function(ard) {
  if (!is.data.frame(ard) ||
      !all(c("context", "stat_name", "variable", "stat") %in% names(ard))) {
    return(character())
  }
  i <- .flat(ard$context) %in% "attributes" & .flat(ard$stat_name) %in% "label"
  if (!any(i)) return(character())
  stats::setNames(.flat(ard$stat[i]), .flat(ard$variable[i]))
}

# ------------------------------------------------------------ fetching

.meta_file <- function(study, output_id, home = tflplanner_home()) {
  .stop_part(output_id)
  file.path(.store_dir(study$meta$study_id, home), "ard",
            paste0(output_id, ".rds"))
}

#' Run a report's data part and keep what its ARD holds
#'
#' Runs the study's setup (`programs/study_setup.R`), the report's ARD code and its
#' normalization and rework (`data_lines()`) in a fresh R process, from the
#' study folder, and reads [ard_meta()] from the result: the normalized
#' `data` when the rework ran, the raw `ard` otherwise.  A report whose ARD
#' its ARD definition makes reads its rows of the study ARD when they are
#' made from the definition as it is now ([ard_status()]: built); else its
#' ARD is made here, in a folder of its own, and the report's ARD file
#' (`output/ard/report/<id>.rds`) is not written -- making it is
#' [update_study_ard()]'s, and the official run's.  The data frames the
#' code loaded (`adsl`, ...) add what the ARD lacks: each variable's label,
#' and the order of its values (a factor's levels, or the order of a
#' numeric companion `<name>N`: `TRT01A` by `TRT01AN`).  The result is kept
#' in tflplanner's home, so it is there the next time the study is opened.
#'
#' @param study An `rtfstudy`.
#' @param output_id The report.
#' @param timeout Seconds to allow.
#' @param home tflplanner's home.
#' `ard_info()` returns the metadata kept, `ard_data()` the normalized data
#' kept with it (what the builder's preview is planned from), `ard_raw()`
#' the ARD before its normalization (`rows = TRUE`: the report's rows as the
#' study ARD has them, with their ids), and `ard_preview_state()` whether
#' what is kept is still the report's ARD: `"missing"`, `"outdated"` (its
#' definition, its code, the study's setup or the data have changed since)
#' or `"current"`.
#'
#' @return The metadata ([ard_meta()]) with `fetched` (the time), `source`
#'   (`"data"` or `"ard"`), `error` (the rework's error, if it failed),
#'   `made` (`"here"`: made for the report; `"study"`: read from the study
#'   ARD), `print` (what it was made from, `ard_preview_state()`) and `log`,
#'   invisibly.
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (about 15 seconds: it runs the report's ARD code in another R process)
#' s <- create_sample_study(run = FALSE)
#' m <- fetch_ard(s, "14.1.1")
#' m$by          # the column variables of its ARD
#' m$variables[c("variable", "kind", "n_levels")]
#' }
#' options(old)
#' @export
fetch_ard <- function(study, output_id, timeout = 300,
                      home = tflplanner_home()) {
  job <- .fetch_ard_start(study, output_id, timeout, home)
  # (left before its result is read, an interrupt: nothing stays behind)
  on.exit(.fetch_ard_drop(job), add = TRUE)
  job$w$p$wait(as.integer(timeout * 1000))
  .fetch_ard_finish(job)
}

# Is a report's ARD its ARD definition's (its part of the study ARD)?  Not
# when its data step is its own code, nor when it takes in an ARD made
# elsewhere.
.ard_from_definition <- function(x, output_id) {
  !.is_code_step(x, output_id, "data") && is.null(.ard_import_of(x, output_id)) &&
    any(x$ard$analyses$output_id %in% output_id)
}

# What a report's ARD is made from, as one fingerprint: its ARD
# definition's (tflspec's hash: the analyses, their data, populations and
# datasets, the study's settings and own functions, the code lists), its
# data code (the report's own, or the code that reads its ARD), its
# rework, the study's setup, and the data files' sizes and times; after a
# "|" the program and the setup the SPEC gives now (R/ard_made_from.R).
# Kept with the ARD read (fetch_ard()); another now: the ARD is outdated.
# `was`: the one to compare with; the program is not worked out when the
# part before the "|" is another one already (an edit just made).  `own`:
# of an ARD made by the SPEC's own program (a preview's, run_ard()'s), where
# a run would use one edited by hand.
.ard_print <- function(study, output_id, was = NULL, own = FALSE) {
  p <- study$planner
  o <- p$outputs[p$outputs$output_id == output_id, , drop = FALSE]
  code <- tryCatch(if (.is_code_step(p, output_id, "data")) {
    paste(c(.code_inputs(p, output_id), step_code(p, output_id, "data")), collapse = "\n")
  } else .ard_code_of(p, output_id), error = function(e) NA_character_)
  # (with the study's rounding and its adam_meta, .ard_fp_spec())
  defn <- if (.ard_from_definition(p, output_id)) {
    # (one that cannot be worked out is not the same as any)
    tryCatch(.ard_hash_now(study, output_id), error = function(e) basename(tempfile("untold")))
  }
  # (a table's normalization the app makes again itself: not part of it)
  proc <- if (nrow(o) && !.table_norm_builtin(p, output_id)) o$process_code[1L]
  ds <- p$ard$datasets$path
  imp <- .ard_import_of(p, output_id)
  files <- c(character(), if (length(ds)) .data_file(study$path, ds[!is.na(ds) & nzchar(ds)]),
             if (!is.null(imp)) file.path(.import_dir(study), imp))
  info <- file.info(files)
  data <- paste(basename(files), info$size, as.numeric(info$mtime), as.numeric(info$ctime), collapse = ";")
  # (the setup files and the R files of the series they source; the packages)
  txt <- c(defn, code, proc %||% "", if (!is.na(p$setup)) p$setup, .setup_code_print(study$path),
           .sourced_print(study$path, unname(.study_setup_present(study$path)), c(code, proc %||% "")),
           data, .ard_packages_print(study, c(code, proc %||% "")))
  txt <- .md5_lines(txt)
  if (!is.null(was) && !startsWith(was, txt)) return(txt)
  paste(txt, .ard_made_print(.ard_made_now(study, output_id), output_id, own), sep = "|")
}

# What a figure's or a listing's preview is made from, to say when it has
# changed since (a table's: .ard_print()): the report's definition and its
# line of the report list, the study's (the analysis sets, the options and
# styles, the code lists), its setup, templates and copies of series, the data files, and the analyses of the
# table whose ARD the figure reads.  Not the time the study was saved, nor
# the levels noted from the data files (those are looked at themselves)
.preview_print <- function(study, id) {
  p <- study$planner
  sp <- .code_spec(p)
  st <- unclass(sp$study)
  toc <- Filter(function(o) identical(as.character(o$id %||% ""), id), st$toc$outputs %||% list())
  st <- st[setdiff(names(st), c("dir", "toc", "adam_meta"))]
  st$study <- st$study[setdiff(names(st$study), c("updated", "created"))]
  ds <- p$ard$datasets$path
  info <- file.info(.data_file(study$path, ds[!is.na(ds) & nzchar(ds)]), extra_cols = FALSE)
  src <- .fig_ard_source(p, id)
  list(sp$outputs[[id]], toc, st, p$setup, .report_setup_hash(study$path), .study_series_md5(study$path), info$size, as.numeric(info$mtime),
       if (identical(src$kind, "table")) .ard_print(study, src$id))
}

# What the source data know and the ARD does not: a variable's label, and
# the order of its values.  The ARD lists values as it met them.
.with_source <- function(m, labels, orders) {
  put_in_order <- function(l, o) {
    if (is.null(o)) return(l)
    c(intersect(o, l), setdiff(l, o))
  }
  for (k in names(m$keys)) m$keys[[k]] <- put_in_order(m$keys[[k]],
                                                       orders[[k]])
  v <- m$variables
  for (i in seq_len(nrow(v))) {
    o <- orders[[v$variable[i]]]
    if (!is.null(o) && v$n_levels[i] > 0) {
      l <- strsplit(v$levels[i], " | ", fixed = TRUE)[[1L]]
      v$levels[i] <- paste(put_in_order(l, o), collapse = " | ")
    }
    if (is.na(v$label[i]) && !is.null(labels) &&
        v$variable[i] %in% names(labels)) {
      v$label[i] <- labels[[v$variable[i]]]
    }
  }
  m$variables <- v
  m$labels <- labels
  m
}

# The hierarchy of a report's hierarchical analysis (its terms, outermost
# first; none: character()) -- the ARD analysis's, step 1's
.analysis_hierarchy <- function(x, output_id) {
  a <- tryCatch(ard_rows(x, "analyses", output_id), error = function(e) NULL)
  if (is.null(a) || !nrow(a)) return(character())
  kw <- .method_kw(a$method)
  at <- which(kw %in% c("hierarchical", "cards::ard_stack_hierarchical"))
  if (!length(at)) return(character())
  v <- .split_bar(a$variables[at[1L]])
  v[!is.na(v) & nzchar(v)]
}

# What the ARD says, with the hierarchy its analysis has when the reading
# did not see one (an ARD read before its normalization knew the terms:
# the innermost term an analysis variable, the outer ones column keys)
.meta_with_hierarchy <- function(m, x, output_id) {
  if (is.null(m) || length(m$hierarchy)) return(m)
  hier <- .analysis_hierarchy(x, output_id)
  if (length(hier) < 2L) return(m)
  v <- m$variables
  for (h in setdiff(hier, names(m$keys))) {
    i <- match(h, v$variable)
    m$keys[[h]] <- if (!is.na(i)) .split_list(v$levels[i]) else character()
  }
  m$by <- setdiff(m$by, hier)
  m$hierarchy <- hier
  if (!is.null(v)) m$variables <- v[!v$variable %in% hier, , drop = FALSE]
  m
}

# Why a report's data step left no data, as the last fetch_ard() read it
# (NULL: no error kept)
ard_data_error <- function(study, output_id, home = tflplanner_home()) {
  why <- tryCatch(ard_info(study, output_id, home)$error, error = function(e) NULL)
  if (length(why) && !is.na(why[1L]) && nzchar(why[1L])) why[1L]
}

#' @rdname fetch_ard
#' @noRd
ard_info <- function(study, output_id, home = tflplanner_home()) {
  f <- .meta_file(study, output_id, home)
  if (file.exists(f)) readRDS(f)
}

#' @rdname fetch_ard
#' @noRd
ard_data <- function(study, output_id, home = tflplanner_home()) {
  f <- sub("[.]rds$", "_data.rds", .meta_file(study, output_id, home))
  if (file.exists(f)) readRDS(f)
}

#' @rdname fetch_ard
#' @param rows `TRUE`: the report's rows with their ids, as the study ARD
#'   has them (the ARD definition's reports; `NULL` for the others).
#' @noRd
ard_raw <- function(study, output_id, rows = FALSE, home = tflplanner_home()) {
  f <- sub("[.]rds$", if (isTRUE(rows)) "_rows.rds" else "_ard.rds",
           .meta_file(study, output_id, home))
  if (file.exists(f)) readRDS(f)
}

#' @rdname fetch_ard
#' @param meta What was kept (`ard_info()`); by default, read.
#' @noRd
ard_preview_state <- function(study, output_id, meta = ard_info(study, output_id, home),
                              home = tflplanner_home()) {
  if (is.null(meta)) return("missing")
  if (!is.null(meta$print) && .ard_print_current(study, output_id, meta$print)) "current" else "outdated"
}

# ----------------------------------------------------------- filling

.join <- function(x) paste(x, collapse = " | ")

#' Fill a report's definition from its ARD
#'
#' `fill_variables()` gives every column key and analysis variable of the ARD a
#' `variables` row: its levels in the ARD's order (for a categorical
#' variable, and a key with no more than `max_levels` levels), its label
#' when the ARD carries one, and a running `order` for the analysis
#' variables.  Rows already there are kept; only their blank `levels` and
#' `label` are filled.  `fill_tables()` fills the blank cells of the
#' report's `tables` row: the column key, and the hierarchy (`rows`,
#' `label`, `sort`) or `group = variable`.
#'
#' @param x An `tflplanner`.
#' @param output_id The report.
#' @param meta Its [ard_meta()].
#' @param max_levels Keys with more levels than this (a preferred term) get
#'   no `levels`.
#' @return The `tflplanner`, with attribute `changed` (rows added or
#'   filled).
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' if (requireNamespace("cards", quietly = TRUE)) {
#'   ard <- cards::ard_categorical(cards::ADSL, by = "ARM", variables = "AGEGR1")
#'   x <- add_output(new_planner(series = "tflspec_v1"), "T-14-1-1", type = "table")
#'   x <- fill_variables(x, "T-14-1-1", ard_meta(ard))
#'   x$sheets$variables[c("variable", "levels")]  # the levels, in the ARD's order
#' }
#' }
#' options(old)
#' @export
fill_variables <- function(x, output_id, meta,
                           max_levels = as.integer(.std_setting("max_levels", "30"))) {
  .stop_part(output_id)
  its <- builder_items(x, output_id, meta)
  lv <- .builder_args(its, "plan_levels") %||% list()
  lb <- .builder_args(its, "plan_labels") %||% list()
  heads <- as.list(lb[["variable"]] %||% list())
  # (a heading written as an argument of its own, plan_labels(AGE = ), is given too)
  said <- names(Filter(.label_is_heading, lb))
  ord <- unlist(lv[["variable"]])
  lv[["variable"]] <- NULL
  was <- list(lv = lv, heads = heads, ord = ord)
  changed <- 0L
  # the column keys and the analysis variables; a hierarchy key (SOC, PT)
  # is ordered by the table's sort, not by a list of levels
  by <- meta$keys[intersect(meta$by, names(meta$keys))]
  want <- rbind(
    data.frame(variable = names(by),
               levels = vapply(by, function(l)
                 if (length(l) <= max_levels) .join(l) else NA_character_,
                 ""),
               label = NA_character_, analysis = FALSE,
               stringsAsFactors = FALSE),
    if (nrow(meta$variables)) data.frame(
      variable = meta$variables$variable,
      levels = ifelse(meta$variables$n_levels > 0 &
                        meta$variables$n_levels <= max_levels,
                      meta$variables$levels, NA_character_),
      label = meta$variables$label, analysis = TRUE,
      stringsAsFactors = FALSE))
  for (i in seq_len(nrow(want))) {
    w <- want[i, ]
    v <- w$variable
    given <- v %in% c(names(lv), names(heads), said, as.character(ord))
    hit <- !given
    if (is.null(lv[[v]]) && !is.na(w$levels)) {
      lv[[v]] <- as.list(.split_bar(w$levels))
      hit <- TRUE
    }
    if (!v %in% c(names(heads), said) && !is.na(w$label)) {
      heads[[v]] <- w$label
      hit <- TRUE
    }
    if (!given && w$analysis) ord <- c(ord, v)
    changed <- changed + hit
  }
  set <- list()
  if (!identical(lv, was$lv) || !identical(ord, was$ord)) {
    lv <- c(if (length(ord)) list(variable = as.list(ord)), lv)
    set[[length(set) + 1L]] <- list(fn = "plan_levels", args = lv)
  }
  if (!identical(heads, was$heads)) {
    lb[["variable"]] <- heads
    set[[length(set) + 1L]] <- list(fn = "plan_labels", args = lb)
  }
  if (length(set)) x <- .spec_set_items(x, output_id, set, changes_only = TRUE)
  attr(x, "changed") <- changed
  x
}

#' @rdname fill_variables
#' @noRd
fill_tables <- function(x, output_id, meta) {
  .stop_part(output_id)
  its <- builder_items(x, output_id, meta)
  tp <- .builder_args(its, "table_plan") %||% list()
  as_args <- function(v) if (length(v) == 1L) v else as.list(v)
  h <- meta$hierarchy
  sug <- list(cols = if (length(meta$by)) as_args(meta$by))
  sort <- NULL
  if (length(h)) {
    outer <- h[-length(h)]
    sug$rows <- if (length(outer)) as.list(stats::setNames(outer, paste0("group", seq_along(outer))))
    sug$label <- list(label = h[length(h)])
    sort <- c(".overall", "group1", ".depth", "-n", "label")
  } else {
    sug$rows <- list(group = "variable")
  }
  changed <- 0L
  for (k in names(sug)) {
    if (!is.null(sug[[k]]) && is.null(tp[[k]])) {
      tp[[k]] <- sug[[k]]
      changed <- changed + 1L
    }
  }
  set <- if (changed) list(list(fn = "table_plan", args = tp))
  if (!is.null(sort) && is.null(.builder_args(its, "plan_sort"))) {
    set <- c(set, list(list(fn = "plan_sort", args = list(keys = as.list(sort)))))
    changed <- changed + 1L
  }
  if (length(set)) x <- .spec_set_items(x, output_id, set, changes_only = TRUE)
  attr(x, "changed") <- changed
  x
}

# ------------------------------------------------------------- presets

#' Presets for cells and column headers
#'
#' Ready-made rows to start from and adjust: the cell templates and the
#' column headers of the company standards ([company_standards()]).
#'
#' @return `cell_presets()` and `header_presets()` return a named list of
#'   data frames in the columns of their sheet.
#' @noRd
cell_presets <- function() {
  d <- company_standards()$cell_presets
  lapply(split(d[c("variable", "row", "template", "digits")],
               factor(d$preset, levels = unique(d$preset))), function(x) {
    rownames(x) <- NULL
    x
  })
}

#' @rdname cell_presets
#' @noRd
header_presets <- function() {
  d <- company_standards()$header_presets
  lapply(split(d[c("line", "cols", "span", "text")],
               factor(d$preset, levels = unique(d$preset))), function(x) {
    rownames(x) <- NULL
    x
  })
}

# The column header presets that fit a table, as choices: a preset for a
# nested (SOC / PT) table only for one with a hierarchy, the others only
# for one without; each named after the table's column variable instead of
# the preset's "Arm" (`key`, e.g. its label "Actual Treatment").
.header_preset_choices <- function(hierarchy = FALSE, key = NULL,
                                   presets = header_presets()) {
  nested <- vapply(presets, function(d)
    any(grepl("System Organ Class|Preferred Term", d$text)), NA) |
    grepl("SOC / PT", names(presets), fixed = TRUE)
  keep <- names(presets)[nested == isTRUE(hierarchy)]
  shown <- if (length(key) == 1L && !is.na(key) && nzchar(key))
    sub("^Arm\\b", key, keep) else keep
  stats::setNames(keep, shown)
}

# A column variable as a person reads it: its label in the source data
# (meta$labels, .with_source()), else its name.
.key_label <- function(m, key) {
  if (length(key) != 1L || is.na(key)) return(NULL)
  # (labels a named character vector: a key it has no label for is the key)
  l <- if (key %in% names(m$labels)) m$labels[[key]]
  if (length(l) == 1L && !is.na(l) && nzchar(l)) l else key
}

# the cells' templates a table prints by its variables' kinds: a continuous
# one's rows, a categorical one's -- each only when it has a variable of that
# kind without cells of its own (`own`: those that have, plan_cells(OS_HR = )).
# (cards' own variables -- "..ard_survival_survfit..": a model's facts -- are
# no rows of a kind)
.kind_templates <- function(st, own = character()) {
  v <- st$variables$variable
  kinds <- st$variables$kind[!v %in% own & !grepl("[.]{2}ard_[a-z_]+[.]{2}$", v)]
  c(if (any(kinds %in% "continuous")) unlist(st$templates),
    if (any(kinds %in% "categorical")) .cat_template(st$cat_format, st$pct_decimals))
}

# tokens a template names that the ARD lacks
.missing_stats <- function(templates, stats) {
  tok <- unlist(regmatches(templates, gregexpr("[{][^{}:]+", templates)))
  tok <- unique(substring(tok, 2L))
  setdiff(tok, c(stats, "col", "col1", "col2", "n:sum"))
}

#' Add a preset's rows to a report
#'
#' @param x An `tflplanner`.
#' @param output_id The report (`NA` for the study defaults).
#' @param preset A name of `cell_presets()` or `header_presets()`.
#' @param variable For a cell preset: the variable its rows are for,
#'   instead of the kind (`continuous` / `categorical`) that serves every
#'   variable of that kind.
#' @return The `tflplanner`.  A report's own column header replaces the
#'   default one whole, so a header preset replaces the report's header
#'   rows.
#' @noRd
add_preset <- function(x, output_id, preset, variable = NULL) {
  .stop_part(output_id)
  if (preset %in% names(cell_presets())) {
    new <- cell_presets()[[preset]]
    if (!is.null(variable) && nzchar(variable)) new$variable <- variable
    pc <- .builder_args(builder_items(x, output_id), "plan_cells") %||% list()
    for (v in unique(new$variable)) {
      r <- new[new$variable %in% v, , drop = FALSE]
      rows <- lapply(seq_len(nrow(r)), function(i)
        .with_digits(r$template[i], .row_digits(r$template[i], r$digits[i])))
      # (no row names: the variable's one template)
      if (all(is.na(r$row))) {
        pc[[v]] <- rows[[1L]]
        next
      }
      names(rows) <- r$row
      # (rows with conditions are cell_rows(): its rows are its arguments)
      call <- inherits(pc[[v]], "tfl_call")
      old <- if (call) pc[[v]]$args else pc[[v]]
      keep <- if (is.list(old) && !is.null(names(old)) && all(nzchar(names(old)))) old else list()
      rows <- c(keep[!names(keep) %in% names(rows)], rows)
      if (call) pc[[v]]$args <- rows else pc[[v]] <- rows
    }
    return(.spec_set_item(x, output_id, "plan_cells", pc, changes_only = TRUE))
  }
  if (preset %in% names(header_presets())) {
    # (the report's header lines replaced whole, the card's other arguments kept)
    w <- .builder_header_write(builder_items(x, output_id), list(header = preset))
    return(if (is.null(w)) x else .spec_set_items(x, output_id, list(w), changes_only = TRUE))
  }
  stop("No preset '", preset, "'.", call. = FALSE)
}

# -------------------------------------------------------------- choices

# What a sheet's columns may offer as a dropdown, from an ARD's metadata.
# Typing anything else stays allowed.
grid_choices <- function(sheet, meta) {
  keys <- names(meta$keys)
  vars <- meta$variables$variable
  if (is.null(meta)) keys <- vars <- character()
  stats <- meta$stats
  cp <- cell_presets()
  switch(sheet,
    tables = list(
      cols = keys,
      rows = c("group = variable", paste0("group1 = ", keys)),
      label = c(paste0("label = ", keys), "label = .label"),
      sort = c(".overall | group1 | .depth | -n | label", "FALSE"),
      stats = c("cells", "rows"), value = c("stat", "stat_fmt")),
    variables = list(variable = unique(c(keys, vars))),
    cells = list(
      variable = unique(c("continuous", "categorical", vars)),
      context = meta$contexts,
      row = unique(unlist(lapply(cp, `[[`, "row"))),
      template = {
        t <- unique(unlist(lapply(cp, `[[`, "template")))
        if (length(stats)) t[!vapply(t, function(z)
          length(.missing_stats(z, stats)) > 0L, NA)] else t
      },
      digits = NULL),
    columns = list(column = unique(c("row_label", ".values", keys))),
    col_header = list(
      cols = c("row_label", ".values", "row_label | .values", "3:last"),
      span = c("each", keys),
      text = NULL),
    list())
}

# ------------------------------------------------------------ defaults

# A report's rows of a sheet replace the study defaults by key; these are
# the default rows a report still inherits.
.default_keys <- list(tables = NULL, layout = NULL, style = NULL,
                      report = NULL, page = NULL,
                      variables = "variable",
                      cells = c("variable", "context", "row"),
                      columns = "column", cell_styles = NA,
                      col_header = NA,
                      header = "line", footer = "line", titles = "line",
                      footnotes = "line")

#' The study default rows a report inherits
#'
#' @param x An `tflplanner`.
#' @param sheet A sheet.
#' @param output_id The report.
#' @return The default rows (blank `output_id`) that still apply to the
#'   report: those it has no row of its own for.  On a sheet with one row
#'   per report (`tables`, `layout`, ...) that is the default row, whose
#'   cells the report's own non-blank cells override.
#' @noRd
inherited_rows <- function(x, sheet, output_id) {
  d <- x$sheets[[sheet]]
  # (a builder part has no layers under it: none of the defaults' rows)
  if (!is.null(.part_of(output_id))) return(d[0L, , drop = FALSE])
  def <- d[is.na(d$output_id), , drop = FALSE]
  # (a band's study lines: its copy of its series' standard page -- the
  # sheets hold reports only, tflspec#1078; .study_band_rows())
  if (!nrow(def) && sheet %in% .study_bands) {
    s <- .study_band_rows(x, sheet)
    if (nrow(s) && all(names(d) %in% names(s))) def <- s[names(d)]
  }
  own <- d[!is.na(d$output_id) & d$output_id == output_id, , drop = FALSE]
  k <- .default_keys[[sheet]]
  if (is.null(k) || !nrow(own)) return(def)
  if (identical(k, NA)) return(def[0, , drop = FALSE])
  key <- function(z) do.call(paste, c(lapply(k, function(c) z[[c]]),
                                      sep = "\r"))
  def[!key(def) %in% key(own), , drop = FALSE]
}
