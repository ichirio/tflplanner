# ============================================================================
#  The review of a study's definition (#288)
# ----------------------------------------------------------------------------
#  tflspec::tfl_review_spec() reviews what each report's sheets and the
#  catalogs say; what needs the study's data, its ARD run (R/review_data.R),
#  its report list, its folder or the home is reviewed here: a report with
#  no title or analysis set, two
#  reports writing one file, analyses of no report, a dataset with no file,
#  the deep check (the definition read back as the programs read it).  The
#  facts of the data (tfl_data_facts()) are kept in the store, one
#  file a dataset, made again only for a dataset whose file or definition
#  changed.  Each row's message is built from its rule's template in the
#  app's language; tflspec's English is kept as `message_en`.
# ============================================================================

#' Review a study's definition
#'
#' `study_review()` lists, for the whole study or some reports, what is
#' wrong with the definition (`error`), what is valid but probably wrong
#' (`check`) and what is missing and has to be set by hand (`hand`): the
#' rules of [tflspec::tfl_review_rules()] and this package's own (the report
#' list, the study folder, the data and the ARD run).  `data = "cached"` checks against the facts of
#' the data kept from the last read and reads no file; `"read"` reads the
#' datasets whose file or definition changed since; `"none"` reviews the
#' definition alone.  `review_problems()` reviews a definition with no study
#' (the planner alone: what an import's draft and the tests call).
#' `review_facts()` gives the facts the review checks against.
#'
#' @param study An `rtfstudy` ([open_study()]).
#' @param output_id Only these reports; `NULL` reviews them all and the
#'   study-wide rows.
#' @param data `"cached"`, `"read"` or `"none"`: see above.
#' @param ard `TRUE` also checks each report's table against what the
#'   study ARD holds, and lists what went wrong while it was made.
#' @param deep `TRUE` also reads each saved report back as the report
#'   programs will (tflspec's readers): slow, one read a report.
#' @param home The tflplanner home.
#' @param lang The language of the messages (the app's by default).
#' @param progress A function called with each dataset's name before its
#'   file is read (`data = "read"`), or `NULL`.
#' @return A `tflspec::tfl_review`, its `message` in the app's language and
#'   `message_en` in English; `attr(, "facts_made")`: when the facts of the
#'   data were made (`NA`: none were used); `attr(, "off")`: the rules the
#'   company standards leave out (their settings' `review_off`, `A12 | C02`),
#'   whose rows are not there.
#' @seealso [tflspec::tfl_review_spec()], [tflspec::tfl_review_rules()]
#' @examples
#' # a home in the temporary folder: used in this R session only, nothing
#' # is written to your settings
#' old <- options(tflplanner.home = NULL)
#' setup_tflplanner(home = tempfile("tflplanner-home"))
#' \donttest{
#' # (a few seconds: it writes the study's spec files)
#' s <- create_sample_study(run = FALSE)
#' # the definition alone, no data read
#' study_review(s, data = "none")
#' }
#' options(old)
#' @export
study_review <- function(study, output_id = NULL, data = c("cached", "read", "none"),
                         ard = TRUE, deep = FALSE, home = tflplanner_home(),
                         lang = tflplanner_language(), progress = NULL) {
  data <- match.arg(data)
  facts <- if (!identical(data, "none")) {
    review_facts(study, read = identical(data, "read"), home = home,
                 progress = progress)
  }
  if (isTRUE(ard)) {
    a <- tryCatch(.review_ard_facts(study, home), error = function(e) NULL)
    if (length(a)) {
      if (is.null(facts)) facts <- list()
      facts$ard <- a
    }
  }
  # (all that follows reads one definition: the view with its spec in step)
  p <- study$planner <- .review_in_step(study$planner)
  # (the same definition, facts and files as last time -- a save, its status
  # refreshed -- the same rows, #417)
  key <- .review_key(p, facts, study$path)
  r <- if (!is.null(key) && identical(.review_memo$planner_key, key)) .review_memo$planner_r else {
    r0 <- .review_planner(p, facts)
    .review_memo$planner_key <- key
    .review_memo$planner_r <- r0
    r0
  }
  # (a study whose files did not read is open as last saved, its planner
  # without a spec: a figure's template and content are in the spec alone,
  # so "nothing makes it" is not said from files that were not read)
  if (identical(study$spec$status, "invalid") && is.null(p$spec)) {
    r <- r[!(r$rule %in% "R06" & r$sheet %in% "design"), , drop = FALSE]
  }
  more <- list(.rule_d01(study), .rules_fig_ard(study), .rule_p02(study), .rule_p03(study),
               .rules_step_code(study$planner))
  if (inherits(facts, "tfl_data_facts")) {
    more <- c(more, list(.rule_d02(study, attr(facts, "not_read")),
                         .rule_d03(facts)))
  }
  if (isTRUE(deep)) more <- c(more, list(.rule_p01(study$path)))
  r <- .review_bind(c(list(r), more))
  r <- .review_narrow(r, output_id)
  r <- .review_off(r)
  r <- .review_language(r, lang)
  attr(r, "facts_made") <- if (inherits(facts, "tfl_data_facts")) facts$made else NA
  attr(r, "facts_of") <- if (inherits(facts, "tfl_data_facts")) names(facts$datasets) else character()
  r
}

# The planner with its view's edits in its spec, as a save takes them in: the
# definition reviewed is the same before the save and after it.  A view the
# bridge cannot write (an edit half made) is reviewed as it is: the rules say
# what is wrong with it.  A planner with no study spec, or none to compare its
# view with, too
.review_in_step <- function(p) {
  if (!inherits(p$spec$study, "tfl_study_spec") || is.null(p$spec$base)) return(p)
  tryCatch(.spec_in_step(p), error = function(e) p)
}

# All .review_planner() reads, what its kept rows are compared by:
#   the view: its sheets (the reports, the sets, the datasets, the code lists,
#     the ARD's, the listings') and the study's settings
#   the spec: the reports' files and the study's (study.yml, data.yml,
#     defaults.yml, options.yml, toc.yml) and an edit of the series not saved.
#     In step with the view, so without what a save alone changes: its stamps,
#     the files' text, the base, the names before.  Of the study's fields and
#     tokens only whether they have a value: a title of nothing else is none (R01)
#   the facts: of the data files and of the reports' ARDs
#   the files: the study's own templates and its copy of its series (templates,
#     styles, methods, statistics, R/)
#   the rest (.code_hash_env()): the packages, the company's inputs, the home's
#     series, tflspec's options; and the language
# NULL: these are not known (no study open): nothing is kept
.review_key <- function(p, facts, root) {
  env <- .code_hash_env()
  if (is.null(env)) return(NULL)
  sp <- p$spec
  body <- .planner_body(p)
  if (!is.null(sp$base) && identical(body, sp$base)) {
    fields <- sp$study$study[intersect(.study_fields(), names(sp$study$study))]
    sp <- list(study = .program_key_spec_study(sp$study, with_dir = TRUE),
               fields = .program_key_tokens(fields), outputs = sp$outputs,
               series = sp$text[vapply(names(sp$text), function(r) identical(.spec_part(r)$kind, "series"), NA)])
  }
  list(body, sp, facts, .study_series_md5(root), getOption("tflplanner.series"), env, tflplanner_language())
}

# The rules the company standards leave out (settings `review_off`:
# `A12 | C02`): their rows dropped, said in attr(, "off")
.review_off <- function(r) {
  off <- toupper(.split_bar(.std_setting("review_off", "")))
  if (length(off)) {
    keep <- attributes(r)
    keep <- keep[intersect(names(keep), c("facts_made", "facts_of"))]
    r <- .review_dedupe_sort(r[!toupper(r$rule) %in% off, , drop = FALSE])
    for (k in names(keep)) attr(r, k) <- keep[[k]]
  }
  attr(r, "off") <- off
  r
}

#' @rdname study_review
#' @param x A planner ([new_planner()], a study's `$planner`).
#' @param facts The facts of the data (`review_facts()`), or `NULL`.
#' @noRd
review_problems <- function(x, output_id = NULL, facts = NULL,
                            lang = tflplanner_language()) {
  r <- .review_narrow(.review_planner(x, facts), output_id)
  .review_language(.review_off(r), lang)
}

# The template of each report the planner holds (`output_id`, `template`), as
# tflspec's review reads it beside the sheets; NULL when none names one.  A
# report of its own code, which names its kind's styles, has none.
.review_templates <- function(p) {
  outs <- p$spec$outputs
  if (!length(outs)) return(NULL)
  dir <- p$spec$study$dir
  nm <- vapply(outs, function(o) {
    if (isTRUE(tryCatch(.names_template(o, dir), error = function(e) FALSE)) && is.list(o$template)) {
      as.character(o$template$name)[1L]
    } else NA_character_
  }, "")
  ids <- vapply(outs, function(o) as.character(o$id)[1L], "")
  k <- !is.na(nm) & nzchar(nm) & !is.na(ids)
  if (!any(k)) return(NULL)
  structure(data.frame(output_id = unname(ids[k]), template = unname(nm[k]),
                       stringsAsFactors = FALSE), study_dir = dir)
}

# The review of a planner: tflspec's rules on its sheets, and the report
# list's own
.review_planner <- function(p, facts = NULL) {
  # (by the ARD methods of the study's copy of its series)
  dir <- p$spec$study$dir
  if (is.null(dir) || .spec_is_view_dir(dir)) dir <- .code_context$root
  .with_study_catalogs(dir, .review_planner_rules(p, facts))
}
.review_planner_rules <- function(p, facts) {
  st <- p$study[!is.na(p$study)]
  # the app's own settings are not study-sheet keys: tflspec reads only
  # adam_levels of them, so the rest never reach its review
  st <- st[!names(st) %in% .study_app_only_settings]
  spec <- c(.review_page_unset(p$sheets), list(study = if (length(st)) st))
  spec$study <- spec$study %||% NULL
  # the template of each report, for tflspec's table rules: a row its
  # template writes itself is not spoken of (SR1510); an older tflspec ignores it
  spec[["_templates"]] <- .review_templates(p)
  r <- tflspec::tfl_review_spec(spec = spec, ard = p$ard, listings = p$lf)
  r <- .review_with_data(r, .review_data_rows(spec, p$ard, p$lf, facts, .review_coded(p)),
                         facts)
  r <- .review_no_false_rows(r, .review_figure_ids(p), .cells_study(p))
  .review_bind(list(r, .rules_report_list(p), .rules_ard_list(p), .rules_study_codes(p)))
}

# The reports whose own code may make columns their definition does not say:
# `step` a data or content step of their own code, `rework` a Rework
.review_coded <- function(p) {
  ids <- p$outputs$output_id %||% character()
  proc <- p$outputs$process_code %||% rep(NA_character_, length(ids))
  list(step = ids[vapply(ids, function(id)
         .is_code_step(p, id, "data") || .is_code_step(p, id, "content"), NA)],
       rework = ids[!is.na(proc)])
}

# C04: a report's own code list with a code the study's list of the same
# name (spec/defaults.yml `codelists:`) does not have.  A variable the study
# has no list of, and a list that is the study's ({list: ...}, its `list`
# cell), have nothing to differ from
.rules_study_codes <- function(p) {
  cl <- .codelists_of_reports(p$sheets$codelists)
  study <- p$spec$study$codelists
  if (is.null(cl) || !nrow(cl) || !length(study)) return(NULL)
  ref <- cl$list %||% rep(NA_character_, nrow(cl))
  cl <- cl[!is.na(cl$variable) & !is.na(cl$value) & (is.na(ref) | !nzchar(trimws(ref))) &
             cl$output_id %in% p$outputs$output_id, , drop = FALSE]
  out <- list()
  for (i in which(!duplicated(cl[c("output_id", "variable")]))) {
    o <- cl$output_id[i]
    v <- cl$variable[i]
    s <- study[[v]]
    # (codes with labels: the codes are the names)
    codes <- as.character(names(s) %||% unname(s))
    if (!length(codes)) next
    if (length(setdiff(cl$value[cl$output_id == o & cl$variable == v], codes))) {
      out[[length(out) + 1L]] <- .rv_row("C04", o, "codelists", v, "value", args = c(v, o))
    }
  }
  .review_bind(out)
}

# The study's figures, by their report rows' type
.review_figure_ids <- function(p) {
  ids <- p$outputs$output_id %||% character()
  ids[vapply(ids, function(id) identical(tryCatch(report_info(p, id)$type, error = function(e) NA),
                                         "figure"), NA)]
}

# tflspec's rows without those the sheets alone get wrong: the one place for
# the Check screen and the AI review (.ai_review_book()), so that both say
# the same (#1404).
#   figures   the ids of the study's figures: tflspec's table rules (the
#             catalog's area "table": T09 the column key ...) take every
#             report with analyses for a table, and a figure is none
#   cells     the plan_cells card of the study's copy of its series'
#             style_table (.cells_study()): no sheet row (tflspec#1078), so
#             T10 "analyses but no cells row" does not see it; with that
#             card every table has cells.  Read only when there is a T10
.review_no_false_rows <- function(r, figures, cells) {
  if (!is.data.frame(r) || !nrow(r)) return(r)
  rules <- tflspec::tfl_review_rules()
  no <- r$rule %in% rules$rule[rules$area %in% "table"] & r$output_id %in% figures
  t10 <- r$rule %in% "T10" & !no
  if (any(t10) && length(tryCatch(cells, error = function(e) NULL))) no <- no | t10
  r[!no, , drop = FALSE]
}

# The page sheet's "(none)" (a value left out here, `!unset` in the YAML; the
# sheets' view writes the word, a person may type it in either language) is
# no value to check: tflspec's check of the cell types would read it as a
# number, TRUE / FALSE ... and say it is not one
.review_page_unset <- function(sheets) {
  d <- sheets$page
  if (!is.data.frame(d) || !nrow(d)) return(sheets)
  for (cn in setdiff(names(d), "output_id")) {
    if (!is.character(d[[cn]])) next
    none <- !is.na(d[[cn]]) & trimws(d[[cn]]) %in% .none_texts()
    d[[cn]][none] <- NA_character_
  }
  sheets$page <- d
  sheets
}

# rows of the review (tflspec's .rv() shape), with the catalog's level,
# area and hint
.rv_row <- function(rule, output_id = NA_character_, sheet = "", row = "",
                    field = "", args = character(), level = NULL, template = NULL) {
  cat <- .review_catalog()
  k <- match(rule, cat$rule)
  args <- as.character(args)
  template <- template %||% cat$message[k]
  msg <- tryCatch(do.call(sprintf, c(list(template), as.list(args))),
                  error = function(e) paste(args, collapse = " "))
  out <- data.frame(output_id = as.character(output_id),
                    level = level %||% cat$level[k], area = cat$area[k],
                    sheet = sheet, row = row, field = field, message = msg,
                    template = template, hint = cat$hint[k], rule = rule,
                    draft = FALSE, stringsAsFactors = FALSE)
  out$args <- list(args)
  out$fix <- list(NULL)
  out
}

# the catalog: tflspec's rules (each report's definition) and this
# package's (the study review: the report list, the files, the data, the
# ARD run; inst/review/rules.csv)
.review_catalog <- function() {
  if (is.null(.review_memo$cat)) {
    own <- tflspec::.csv_read(system.file("review", "rules.csv", package = "tflplanner"),
                              stringsAsFactors = FALSE, na.strings = character())
    own$hint[is.na(own$hint)] <- ""
    .review_memo$cat <- rbind(tflspec::tfl_review_rules(), own)
  }
  .review_memo$cat
}
.review_memo <- new.env(parent = emptyenv())

.review_bind <- function(parts) {
  parts <- Filter(function(d) is.data.frame(d) && nrow(d), parts)
  if (!length(parts)) {
    return(.review_dedupe_sort(.rv_row("R01")[0, , drop = FALSE]))
  }
  # every part's columns (tflspec's rows may have one this package's do
  # not, or not yet): a column a part lacks is blank in it
  cols <- unique(unlist(lapply(parts, names)))
  .review_dedupe_sort(do.call(rbind, lapply(parts, function(d) {
    class(d) <- "data.frame"
    for (cn in setdiff(cols, names(d))) {
      d[[cn]] <- if (cn %in% c("args", "fix")) rep(list(NULL), nrow(d)) else
        rep(NA_character_, nrow(d))
    }
    d[cols]
  })))
}

# the rows without repeats, sorted: errors, checks, what to set by hand;
# the study's rows, then each report's (tflspec's .review_finish() also
# sorts by sheet)
.review_dedupe_sort <- function(r) {
  key <- paste(r$output_id, r$level, r$sheet, r$row, r$field, r$message, sep = "\r")
  r <- r[!duplicated(key), , drop = FALSE]
  o <- order(match(r$level, c("error", "check", "hand")), !is.na(r$output_id),
             r$output_id, method = "radix")
  r <- r[o, , drop = FALSE]
  rownames(r) <- NULL
  class(r) <- c("tfl_review", "data.frame")
  r
}

.review_narrow <- function(r, output_id) {
  if (is.null(output_id)) return(r)
  .review_dedupe_sort(r[!is.na(r$output_id) & r$output_id %in% output_id, , drop = FALSE])
}

# Each row's message from its rule's template in `lang` (the English
# template is the key of inst/i18n/strings/); the English kept as message_en
.review_language <- function(r, lang) {
  r$message_en <- r$message
  if (!nrow(r) || identical(lang, "en")) return(r)
  cat <- .review_catalog()
  k <- match(r$rule, cat$rule)
  # the row's own sentence (tflspec 0.0.24.9078 and the app's rows carry
  # it), else its rule's
  own <- if ("template" %in% names(r)) r$template else rep(NA_character_, nrow(r))
  for (i in seq_len(nrow(r))) {
    tpl <- if (!is.na(own[i])) own[i] else cat$message[k[i]]
    if (is.na(tpl)) next
    # a rule whose message is another's words (a figure's advice, the
    # constructors' problems): those words, where the app has them
    if (identical(tpl, "%s")) {
      loc <- tr(r$message[i], lang)
      if (identical(loc, r$message[i])) {
        loc <- .error_by_template(loc, .codelist_display_texts, function(x) tr(x, lang)) %||% loc
      }
      if (!identical(loc, r$message[i])) r$message[i] <- loc
      h <- cat$hint[k[i]]
      if (!is.na(h) && nzchar(h)) r$hint[i] <- tr(h, lang)
      next
    }
    loc <- tr(tpl, lang)
    a <- r$args[[i]]
    # (the names of the checks that did not run, and the reason in tflspec's words)
    if (r$rule[i] %in% c("K42", "K44")) a <- .not_checked_words(a, lang)
    if (!identical(loc, tpl)) {
      m <- tryCatch(do.call(sprintf, c(list(loc), as.list(a))), error = function(e) NA)
      if (!is.na(m)) r$message[i] <- m
    }
    h <- cat$hint[k[i]]
    if (!is.na(h) && nzchar(h)) r$hint[i] <- tr(h, lang)
  }
  r
}

# ---- a figure that prints a table's numbers (F04) ----------------------

# Each figure's ARD problems (.fig_ard_problems()): its source on the
# report row (step 2 of the figure: F04)
.rules_fig_ard <- function(study) {
  x <- study$planner
  o <- x$outputs
  if (is.null(o) || !nrow(o)) return(NULL)
  out <- list()
  for (id in o$output_id) {
    if (!identical(report_info(x, id)$type, "figure")) next
    pr <- tryCatch(.fig_ard_problems(study, id), error = function(e) NULL)
    for (i in seq_len(NROW(pr))) {
      src <- identical(pr$part[i], "ard")
      out[[length(out) + 1L]] <- .rv_row(
        pr$rule[i], id, if (src) "report" else "design",
        if (src) "" else pr$part[i], pr$field[i],
        args = pr$args[[i]], template = pr$template[i])
    }
  }
  .review_bind(out)
}

# ---- the report list (R01-R08) ----------------------------------------------

.rules_report_list <- function(p) {
  o <- p$outputs
  if (is.null(o) || !nrow(o)) return(NULL)
  out <- list()
  add <- function(...) out[[length(out) + 1L]] <<- .rv_row(...)
  ids <- o$output_id
  # R02: an id twice; R03: an id a file name cannot hold
  for (id in unique(ids[duplicated(ids)])) {
    add("R02", id, "_tflplanner", id, "output_id", args = id)
  }
  for (i in seq_along(ids)) {
    ok <- tryCatch({
      .check_id(ids[i])
      TRUE
    }, error = function(e) FALSE)
    if (!ok) add("R03", ids[i], "_tflplanner", ids[i] %|% "", "output_id",
                 args = ids[i] %|% "")
  }
  ids <- unique(ids[!is.na(ids) & nzchar(trimws(ids))])
  pops <- p$ard$populations$population_id
  a <- p$ard$analyses
  ad_all <- .adata_rows(p)
  tok <- p$sheets$tokens
  files <- character()
  # (R01: whether the study's header prints a report's title, read once;
  # the reports' tokens worked out from one spec object, when it does)
  title_tok <- .title_token_reader(p)
  for (id in ids) {
    info <- tryCatch(report_info(p, id), error = function(e) NULL)
    type <- info$type %||% "table"
    files[id] <- info$file %||% NA
    # R01: no title -- no line of the titles (its own, the defaults), no
    # OUTPUT_TITLE of its own, and no header or title line that prints its
    # title ({OUTPUT_TITLE}, the report's label) with a value (#1186)
    own_title <- tok$value[!is.na(tok$output_id) & tok$output_id == id &
                             tok$name %in% "OUTPUT_TITLE"]
    if (!length(.title_lines(p, id)) && !any(nzchar(trimws(own_title %|% ""))) &&
        !title_tok(id)) {
      add("R01", id, "titles", "", "", args = id)
    }
    pop <- report_population(p, id)
    ao <- a[!is.na(a$output_id) & a$output_id == id, , drop = FALSE]
    # R05: an analysis set the populations do not have
    if (!is.na(pop) && !pop %in% pops) {
      add("R05", id, "_tflplanner", id, "population", args = c(pop, id))
    }
    if (identical(type, "table")) {
      # R04: a table with no analysis set, and analyses that name none (own
      # code chooses its data itself)
      own_code <- nrow(ao) && all(ao$method %in% "custom")
      if (is.na(pop) && nrow(ao) && !own_code && !length(.review_pops_of(ad_all, ao))) {
        add("R04", id, "_tflplanner", id, "population", args = id)
      }
      # R06: nothing makes its ARD
      if (!nrow(ao) && !.is_code_step(p, id, "data") && !.is_code_step(p, id, "content") &&
          is.null(.ard_import_of(p, id))) {
        add("R06", id, "analyses", "", "", args = c(id, "no analyses and no code of its own"))
      }
    } else if (identical(type, "listing")) {
      cl <- p$lf$listing_cols
      if (!any(cl$output_id %in% id) && !.is_code_step(p, id, "content")) {
        add("R06", id, "listing_cols", "", "", args = c(id, "no listing columns"))
      }
    } else if (identical(type, "figure")) {
      if (is.null(.tpl_of(p, id)) && !length(p$spec$outputs[[id]]$content) &&
          !.is_code_step(p, id, "content")) {
        add("R06", id, "design", "", "", args = c(id, "no template and no processing of its own"))
      }
    }
    # R08: a dataset the report list names that the catalog does not have
    lst <- .split_bar(o$datasets[match(id, o$output_id)] %||% NA)
    for (d in setdiff(toupper(lst), toupper(p$ard$datasets$dataset))) {
      add("R08", id, "_tflplanner", id, "datasets", args = c(id, d))
    }
  }
  # R07: two reports writing one file or one program
  v <- files[!is.na(files)]
  for (x in unique(v[duplicated(v)])) {
    who <- names(v)[v == x]
    add("R07", who[2L], "report", who[2L], "file", args = c(who[1L], who[2L], "file", x))
  }
  # ... and a program: the same file in lower case too, or a file tflplanner
  # writes itself (the save stops on these: .program_name_problems())
  for (x in .program_name_problems(p)) {
    add("R07", x$id, x$sheet, x$id, x$field, args = x$args, level = "error",
        template = .program_name_templates[[x$kind]])
  }
  .review_bind(out)
}

`%|%` <- function(a, b) ifelse(is.na(a), b, a)

# The analysis sets a report's analyses read: their own, or their analysis
# data's
.review_pops_of <- function(ad_all, ao) {
  ad <- ad_all[!is.na(ad_all$output_id) & ad_all$output_id %in% unique(ao$output_id), ,
               drop = FALSE]
  v <- ao$population_id[!is.na(ao$population_id)]
  d <- if (!is.null(ao$data)) ao$data[!is.na(ao$data)] else character()
  v <- c(v, vapply(d[d %in% ad$data_id], function(i) .adata_pop(ad, i), ""))
  unique(v[!is.na(v) & nzchar(v)])
}

# ---- the analyses (A11-A13, A18) ---------------------------------------------------

.rules_ard_list <- function(p) {
  a <- p$ard$analyses
  if (is.null(a) || !nrow(a)) return(NULL)
  out <- list()
  add <- function(...) out[[length(out) + 1L]] <<- .rv_row(...)
  ids <- p$outputs$output_id
  ad_all <- .adata_rows(p)
  # A11: analyses of a report the list does not have
  for (id in setdiff(unique(stats::na.omit(a$output_id)), ids)) {
    first <- a$analysis_id[which(a$output_id %in% id)[1L]]
    add("A11", id, "analyses", first %|% "", "output_id", args = id)
  }
  for (id in intersect(unique(stats::na.omit(a$output_id)), ids)) {
    ao <- a[!is.na(a$output_id) & a$output_id == id, , drop = FALSE]
    pop <- report_population(p, id)
    # A12: an analysis reading another analysis set than the report's
    if (!is.na(pop)) {
      ad <- ad_all[!is.na(ad_all$output_id) & ad_all$output_id == id, , drop = FALSE]
      for (i in seq_len(nrow(ao))) {
        own <- ao$population_id[i]
        dat <- if (!is.null(ao$data)) ao$data[i] else NA
        if (is.na(own) && !is.na(dat) && dat %in% ad$data_id) own <- .adata_pop(ad, dat)
        if (!is.na(own) && nzchar(own) && !identical(own, pop)) {
          add("A12", id, "analyses", ao$analysis_id[i] %|% "",
              if (!is.na(ao$population_id[i])) "population_id" else "data",
              args = c(ao$analysis_id[i] %|% "", own, pop))
        }
      }
    }
    # A13: the subjects per group counted twice
    tw <- tryCatch(stack_n_twice(ao), error = function(e) NULL)
    for (i in seq_len(NROW(tw))) {
      add("A13", id, "analyses", tw$analysis_id[i], "", args = tw$analysis_id[i])
    }
    # A18: an analysis inside another with a key the one call leaves out
    for (i in which(ao$parent %in% ao$analysis_id[ao$method %in% .stack_wrappers])) {
      for (k in setdiff(.stack_alone(ao[i, ]), "args")) {
        add("A18", id, "analyses", ao$analysis_id[i], k, args = c(ao$analysis_id[i], ao$parent[i], k))
      }
    }
  }
  .review_bind(out)
}

# ---- the study folder (D01, D02, P01) ----------------------------------------

# D01: a catalog dataset whose file is not there (nor the same name with
# another extension, as the study reads it: .dataset_delivered()) -- once
# for the study, and under each report that reads it
.rule_d01 <- function(study) {
  p <- study$planner
  d <- p$ard$datasets
  if (is.null(d) || !nrow(d)) return(NULL)
  gone <- d$dataset[!is.na(d$path) & nzchar(d$path) &
                      !.dataset_file_there(study$path, d$path)]
  if (!length(gone)) return(NULL)
  out <- lapply(gone, function(g) .rv_row("D01", NA_character_, "datasets", g, "path",
                                          args = g))
  for (id in p$outputs$output_id) {
    used <- tryCatch(toupper(.report_datasets(p, id)), error = function(e) character())
    for (g in intersect(toupper(gone), used)) {
      out[[length(out) + 1L]] <- .rv_row("D01", id, "datasets", g, "path", args = g)
    }
  }
  .review_bind(out)
}

# D02: a dataset whose facts were not made yet (data = "cached")
.rule_d02 <- function(study, not_read) {
  if (!length(not_read)) return(NULL)
  .review_bind(lapply(not_read, function(g)
    .rv_row("D02", NA_character_, "datasets", g, "", args = g)))
}

# D03: a dataset column named like a constant of the programs (the days in
# a week, a month, a year: days_per_month ...).  The programs say the
# constant's name as it is (AVAL / days_per_month); a column of that name
# would be read instead -- the naming rule: no program name is a column's
.rule_d03 <- function(facts) {
  ds <- facts$datasets
  if (!length(ds)) return(NULL)
  const <- .program_constants()
  .review_bind(unlist(lapply(names(ds), function(g) {
    cols <- ds[[g]]$columns$name %||% character()
    lapply(intersect(cols, const), function(cn)
      .rv_row("D03", NA_character_, "datasets", g, "", args = c(g, cn)))
  }), recursive = FALSE))
}

# P02: a study program that calls one of the six functions tflspec no
# longer has (0.0.24.9066's set_levels() ...: the study's
# programs/study_helpers.R has them) -- as tflspec::, or after
# library(tflspec) with no study_helpers.R sourced on the way.  An error
# when the program would stop; to check when another program sources it
# (the helpers may come from that one).  The study folder's programs/,
# not its copies (programs/.edited/)
.rule_p02 <- function(study) {
  root <- study$path
  dir <- file.path(root, "programs")
  if (is.null(root) || !dir.exists(dir)) return(NULL)
  files <- list.files(dir, pattern = "[.][Rr]$", recursive = TRUE)
  files <- files[!grepl("(^|/)[.]", files)]
  if (!length(files)) return(NULL)
  rel <- file.path("programs", files)
  # (one file.info() of them all: one call a file is slow on Windows)
  full <- file.path(root, rel)
  fi <- file.info(full)
  info <- Map(.p02_file, full, fi$mtime, fi$size)
  names(info) <- rel
  helpers <- file.path("programs", .study_helpers_file)
  # the files each one sources, on and on (paths from the study folder)
  reach <- function(f, seen = character()) {
    for (s in setdiff(info[[f]]$sources, seen)) {
      seen <- c(seen, s)
      if (s %in% names(info)) seen <- reach(s, seen)
    }
    seen
  }
  sourced_by <- unique(unlist(lapply(names(info), function(f) info[[f]]$sources)))
  p_ids <- study$planner$outputs$output_id
  out <- list()
  for (f in names(info)) {
    x <- info[[f]]
    if (!length(x$ns) && !length(x$bare)) next
    up <- reach(f)
    with_helpers <- helpers %in% up
    attaches <- x$attaches || any(vapply(intersect(up, names(info)),
                                         function(s) info[[s]]$attaches, NA))
    bad <- x$ns
    if (attaches && !with_helpers) bad <- union(bad, x$bare)
    if (!length(bad)) next
    id <- sub("[.][Rr]$", "", basename(f))
    out[[length(out) + 1L]] <- .rv_row(
      "P02", if (id %in% p_ids) id else NA_character_, "programs", f, "",
      args = c(f, paste0(bad, "()", collapse = ", ")),
      level = if (f %in% sourced_by && !length(x$ns)) "check" else "error")
  }
  .review_bind(out)
}

# P03: a report no program can be written for from its definition: a save leaves
# its program as it was, a run leaves it out.  Looked at are those the last save could not
# write (`refused`), alone: another edited since is told by its save, one that a
# newer package cannot write by the next save or run.  To make every report's
# program here took 100 s for 200 of them
.rule_p03 <- function(study) {
  root <- study$path
  if (is.null(root) || !dir.exists(root) || !length(study$refused)) return(NULL)
  why <- .code_hash_pass(.programs_refused(study$planner, root, study$refused))
  .review_bind(unname(Map(function(id, e) {
    .rv_row("P03", id, "programs", report_info(study$planner, id)$program, "", args = conditionMessage(e))
  }, names(why), why)))
}

# the six tflspec gave up to 0.0.24.9066
.p02_removed <- c("set_levels", "tag_ard", "fmt_ard", "keep_stats", "fmt_pvalue",
                  "save_ard")

# What a program file says of them: the ones called as tflspec:: (`ns`)
# and bare (`bare`, less the ones it defines), whether it attaches
# tflspec, the files it sources (literal paths); kept by the file's time
# and size
.p02_file <- function(path, mtime = NULL, size = NULL) {
  if (is.null(mtime)) {
    fi <- file.info(path)
    mtime <- fi$mtime
    size <- fi$size
  }
  # (the time as a number: printing a time is slow, done for every file)
  key <- paste(path, as.numeric(mtime), size)
  hit <- .review_memo$p02[[key]]
  if (!is.null(hit)) return(hit)
  none <- list(ns = character(), bare = character(), attaches = FALSE,
               sources = character())
  pd <- tryCatch(utils::getParseData(parse(path, keep.source = TRUE, encoding = "UTF-8")),
                 error = function(e) NULL)
  out <- none
  if (!is.null(pd) && nrow(pd)) {
    pd <- pd[pd$terminal, , drop = FALSE]
    pd <- pd[order(pd$line1, pd$col1), , drop = FALSE]
    tok <- pd$token
    txt <- pd$text
    n <- length(tok)
    prev <- function(i, k) if (i - k >= 1L) txt[i - k] else ""
    nxt <- function(i, k) if (i + k <= n) txt[i + k] else ""
    calls <- which(tok == "SYMBOL_FUNCTION_CALL")
    six <- calls[txt[calls] %in% .p02_removed]
    is_ns <- vapply(six, function(i) prev(i, 1L) %in% c("::", ":::") &&
                      prev(i, 2L) == "tflspec", NA)
    defined <- unique(txt[which(tok == "FUNCTION")[
      vapply(which(tok == "FUNCTION"), function(i) i > 2L && tok[i - 1L] %in% c("LEFT_ASSIGN", "EQ_ASSIGN"), NA)
    ] - 2L])
    lib <- calls[txt[calls] %in% c("library", "require", "requireNamespace")]
    attaches <- any(vapply(lib, function(i) {
      a <- gsub("^[\"']|[\"']$", "", nxt(i, 2L))
      identical(a, "tflspec") && txt[i] != "requireNamespace"
    }, NA))
    src <- calls[txt[calls] %in% c("source", "sys.source")]
    sources <- vapply(src, function(i) {
      if (tok[min(i + 2L, n)] == "STR_CONST") gsub("^[\"']|[\"']$", "", nxt(i, 2L)) else NA_character_
    }, "")
    out <- list(ns = unique(txt[six[is_ns]]),
                bare = setdiff(unique(txt[six[!is_ns]]), defined),
                attaches = attaches,
                sources = unique(stats::na.omit(sources)))
  }
  if (is.null(.review_memo$p02) || length(.review_memo$p02) > 2000L) .review_memo$p02 <- list()
  .review_memo$p02[[key]] <- out
  out
}

# P01: the deep check, the definition read back as the programs read it:
# each saved report (spec/outputs/, its folders too) read and resolved
# against the study by tflspec's readers; a report that does not read is a
# row (under its id, else its file's name) with what tflspec said, and so is
# an id two files give
.rule_p01 <- function(dir) {
  if (is.null(dir)) return(NULL)
  r <- .spec_read_back(dir)
  if (!is.null(attr(r, "error"))) {
    return(.rv_row("P01", NA_character_, "", "", "", args = attr(r, "error")))
  }
  bad <- r[!r$ok, , drop = FALSE]
  rows <- lapply(seq_len(nrow(bad)), function(i) .rv_row("P01", bad$output_id[i], "", "", "", args = bad$error[i]))
  twice <- unique(r$output_id[duplicated(r$output_id)])
  rows <- c(rows, lapply(twice, function(id) .rv_row("P01", id, "", "", "", args = sprintf(
    "%s: the id of more than one file in %s", id, tflspec::.study_path("outputs")))))
  .review_bind(rows)
}

# Each report of a study folder (its spec/outputs/, folders too) read back
# as the programs read it: tfl_read_output(), then tfl_resolve_output()
# against tfl_read_study_spec().  One row a file: `output_id` (the report's
# id, else the file's name), `ok`, `message` (what tflspec said: its
# messages and warnings, then the error) and `error` (the error, NA when it
# read).  When the study itself does not read: no rows, and its error in
# the attribute "error".  P01 and check_planner() read through this.
.spec_read_back <- function(dir) {
  row <- function(id = character(), ok = logical(), message = character(), error = character()) {
    data.frame(output_id = id, ok = ok, message = message, error = error, stringsAsFactors = FALSE)
  }
  st <- tryCatch(tflspec::tfl_read_study_spec(dir), error = function(e) e)
  if (inherits(st, "error")) return(structure(row(), error = conditionMessage(st)))
  files <- sort(list.files(tflspec::.outputs_dir(dir), "[.]ya?ml$", full.names = TRUE,
                           recursive = TRUE))
  rows <- lapply(files, function(f) {
    id <- tools::file_path_sans_ext(basename(f))
    said <- character()
    err <- withCallingHandlers(
      tryCatch({
        o <- tflspec::tfl_read_output(f)
        id <- o$id %||% id
        tflspec::tfl_resolve_output(o, st)
        NA_character_
      }, error = conditionMessage),
      message = function(m) {
        said <<- c(said, trimws(conditionMessage(m)))
        invokeRestart("muffleMessage")
      },
      warning = function(w) {
        said <<- c(said, conditionMessage(w))
        invokeRestart("muffleWarning")
      })
    row(id, is.na(err), paste(c(said, stats::na.omit(err)), collapse = "\n"), err)
  })
  out <- do.call(rbind, c(list(row()), rows))
  rownames(out) <- NULL
  out
}

# ---- the facts of the data, kept in the store --------------------------------

#' @rdname study_review
#' @param refresh `TRUE` makes the facts again whatever is kept.
#' @param read `FALSE` reads no file: the facts kept, the datasets with none
#'   listed in `attr(, "not_read")`.
#' @noRd
review_facts <- function(study, refresh = FALSE, read = TRUE,
                         home = tflplanner_home(), progress = NULL) {
  p <- study$planner
  dir <- file.path(.store_dir(study$meta$study_id, home), "facts")
  if (isTRUE(refresh)) unlink(dir, recursive = TRUE)
  ds <- p$ard$datasets
  ds <- ds[!is.na(ds$dataset) & !is.na(ds$path), , drop = FALSE]
  path_of <- function(d) {
    k <- match(toupper(d), toupper(ds$dataset))
    if (is.na(k)) NA_character_ else .data_file(study$path, ds$path[k])
  }
  sig <- function(f) {
    if (is.na(f) || !file.exists(f)) return(NULL)
    i <- file.info(f)
    list(path = normalizePath(f, "/"), mtime = as.numeric(i$mtime), size = i$size)
  }
  pops <- p$ard$populations
  pop_ds <- unique(toupper(stats::na.omit(pops$dataset)))
  units <- list()
  not_read <- character()
  for (d in ds$dataset) {
    f <- path_of(d)
    s <- sig(f)
    if (is.null(s)) next
    key <- list(file = s, pop_files = lapply(stats::setNames(pop_ds, pop_ds),
                                             function(x) sig(path_of(x))),
                populations = pops, datasets = ds, rows = .facts_rows_of(p, d),
                tflspec = as.character(utils::packageVersion("tflspec")))
    cf <- file.path(dir, paste0(.r_file_name(d), ".rds"))
    hit <- if (file.exists(cf)) tryCatch(readRDS(cf), error = function(e) NULL)
    if (!is.null(hit) && identical(hit$key, key)) {
      units[[d]] <- hit$facts
      next
    }
    if (!isTRUE(read)) {
      not_read <- c(not_read, d)
      next
    }
    if (is.function(progress)) progress(d)
    u <- .facts_unit(p, d, path_of, pop_ds)
    if (is.null(u)) next
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    saveRDS(list(key = key, facts = u), cf)
    units[[d]] <- u
  }
  .facts_assemble(units, not_read)
}

# a dataset's name as a file name
.r_file_name <- function(x) gsub("[^A-Za-z0-9_.-]", "_", x)

# The facts of one dataset: its columns, the analysis sets made of it, and
# the conditions on it (the analysis sets' datasets read too, for their
# subjects)
.facts_unit <- function(p, d, path_of, pop_ds) {
  need <- unique(c(toupper(d), pop_ds))
  data <- list()
  for (x in need) {
    f <- path_of(x)
    if (is.na(f) || !file.exists(f)) next
    v <- tryCatch(as.data.frame(read_data_head(f, n = .Machine$integer.max)),
                  error = function(e) NULL)
    if (!is.null(v)) data[[x]] <- v
  }
  if (is.null(data[[toupper(d)]])) return(NULL)
  f <- tfl_data_facts(data, populations = p$ard,
                               listings = tryCatch(tflspec::tfl_listing_spec(p$lf, check = FALSE),
                                                   error = function(e) NULL))
  po <- p$ard$populations
  mine <- po$population_id[toupper(po$dataset) %in% toupper(d)]
  cd <- f$conditions
  list(dataset = f$datasets[[toupper(d)]],
       populations = f$populations[intersect(names(f$populations), mine)],
       conditions = cd[toupper(cd$dataset) %in% toupper(d), , drop = FALSE],
       max_levels = f$max_levels, id = f$id, made = f$made)
}

# The definition rows that read dataset `d`: its analysis data (and those
# made from them), the analyses reading it or them, a listing of it -- a
# change elsewhere does not make its facts again
.facts_rows_of <- function(p, d) {
  a <- p$ard$analyses
  ad <- .adata_rows(p)
  D <- toupper(d)
  mine <- toupper(ad$from) %in% D
  repeat {
    more <- !mine & paste(ad$output_id, ad$from) %in%
      paste(ad$output_id[mine], ad$data_id[mine])
    if (!any(more)) break
    mine <- mine | more
  }
  ids <- paste(ad$output_id[mine], ad$data_id[mine])
  po <- p$ard$populations
  pop_d <- po$population_id[toupper(po$dataset) %in% D]
  dat <- if (!is.null(a$data)) a$data else rep(NA_character_, nrow(a))
  ar <- toupper(a$dataset) %in% D | paste(a$output_id, dat) %in% ids |
    (is.na(a$dataset) & is.na(dat) & a$population_id %in% pop_d)
  # those inside a parent that reads it
  par <- a$parent %||% rep(NA_character_, nrow(a))
  ar <- ar | paste(a$output_id, par) %in% paste(a$output_id[ar], a$analysis_id[ar])
  l <- p$lf$listings
  list(analysis_data = ad[mine, , drop = FALSE], analyses = a[ar, , drop = FALSE],
       listings = if (!is.null(l)) l[toupper(l$dataset) %in% D, , drop = FALSE])
}

.facts_assemble <- function(units, not_read) {
  cond <- do.call(rbind, c(list(NULL), lapply(units, `[[`, "conditions")))
  if (is.null(cond)) {
    cond <- data.frame(dataset = character(), population_id = character(),
                       where = character(), n_rows = integer(), n_subjects = integer(),
                       error = character(), stringsAsFactors = FALSE)
    cond$values <- list()
  }
  rownames(cond) <- NULL
  made <- if (length(units)) max(do.call(c, lapply(units, `[[`, "made"))) else NA
  f <- structure(list(datasets = lapply(units, `[[`, "dataset"),
                      populations = do.call(c, c(list(list()), unname(lapply(units, `[[`, "populations")))),
                      conditions = cond, ard = list(),
                      id = if (length(units)) units[[1L]]$id else .adata_subject_key(),
                      max_levels = if (length(units)) units[[1L]]$max_levels else 200L,
                      made = made),
                 class = "tfl_data_facts")
  names(f$datasets) <- toupper(names(f$datasets))
  attr(f, "not_read") <- not_read
  f
}

# What each report's ARD holds (its own ARD file, an ARD taken in), kept in
# the store while the files do not change
.review_ard_facts <- function(study, home = tflplanner_home()) {
  p <- study$planner
  f <- .report_ard_files(study)
  if (!length(f)) return(list())
  i <- file.info(f)
  key <- list(path = normalizePath(f, "/"), mtime = as.numeric(i$mtime), size = i$size,
              tflspec = as.character(utils::packageVersion("tflspec")))
  cf <- file.path(.store_dir(study$meta$study_id, home), "facts", "_ard.rds")
  hit <- if (file.exists(cf)) tryCatch(readRDS(cf), error = function(e) NULL)
  if (!is.null(hit) && identical(hit$key, key)) return(hit$facts)
  a <- .bind_ard_parts(lapply(f, function(x) tryCatch(readRDS(x), error = function(e) NULL)))
  if (is.null(a) || !"output_id" %in% names(a)) return(list())
  ids <- unique(stats::na.omit(as.character(unlist(a$output_id))))
  oid <- as.character(unlist(lapply(a$output_id, function(x) x[1L])))
  facts <- lapply(stats::setNames(ids, ids), function(id)
    tfl_ard_facts(a[oid %in% id, , drop = FALSE]))
  dir.create(dirname(cf), recursive = TRUE, showWarnings = FALSE)
  saveRDS(list(key = key, facts = facts), cf)
  facts
}

# A reader of whether a report's page prints a title of its own.  The report
# is read resolved, with its template and the study's page, as its program
# is: its tokens then have OUTPUT_TITLE when a line of the page prints it,
# and its titles are the ones the program writes.  The sheets hold neither
# for a study whose header is its series' page.  A report with no label
# prints its template's ("Standard table look"): no title of its own.
.title_token_reader <- function(p) {
  from_sheets <- .title_token_sheets(p)
  sp <- tryCatch(.code_spec(p), error = function(e) NULL)
  title <- function(o, labelled) {
    r <- .resolved_last(o, sp$study)
    lines <- as.character(unlist(lapply(unclass(r$page$titles), unlist)))
    if (any(!is.na(lines) & nzchar(trimws(lines)) & !grepl("{OUTPUT_TITLE}", lines, fixed = TRUE))) {
      return(TRUE)
    }
    if (!labelled) return(FALSE)
    v <- tflspec::tfl_report_tokens(r, study = sp$study)["OUTPUT_TITLE"]
    !is.na(v) && nzchar(trimws(v))
  }
  # (resolving takes most of the time: the reports of one template, page and
  # tokens print a title or not together -- one of them is resolved)
  seen <- list()
  function(id) {
    o <- sp$outputs[[id]]
    if (is.null(o)) return(from_sheets(id))
    labelled <- is.character(o$label) && any(!is.na(o$label) & nzchar(trimws(o$label)))
    like <- list(labelled, o$kind, o$template$name, o$page, o$tokens)
    for (k in seen) if (identical(k$like, like)) return(k$title)
    v <- tryCatch(title(o, labelled), error = function(e) NULL)
    if (is.null(v)) return(from_sheets(id))
    seen[[length(seen) + 1L]] <<- list(like = like, title = v)
    v
  }
}

# The same from the sheets alone, for a planner with no spec: the study's
# header or titles band prints {OUTPUT_TITLE} and the report has one.  The
# bands are read once and the spec object made once (at most), not per
# report: a review reads every report.  ({OUTPUT_LABEL} is the report's
# number, made from its id when blank: not a title.)
.title_token_sheets <- function(p) {
  says <- any(vapply(c("header", "titles"), function(band) {
    d <- .study_band(p, band)
    !is.null(d) && nrow(d) > 0L &&
      any(grepl("{OUTPUT_TITLE}", unlist(d[intersect(.toc_cells, names(d))]), fixed = TRUE))
  }, NA))
  if (!says) return(function(id) FALSE)
  spec <- NULL
  function(id) {
    if (is.null(spec)) {
      spec <<- tryCatch(.spec_object_last(p, c(table_sheets(), report_sheets()),
                                          unique(c(.study_keys$table, .study_keys$report))),
                        error = function(e) NA)
    }
    if (identical(spec, NA)) return(FALSE)
    tk <- tryCatch(tflspec::tfl_report_tokens(
      spec, id, study = if (inherits(p$spec$study, "tfl_study_spec")) p$spec$study),
      error = function(e) character())
    v <- tk["OUTPUT_TITLE"]
    !is.na(v) && nzchar(trimws(v))
  }
}
