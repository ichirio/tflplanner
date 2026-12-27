# ============================================================================
#  tfl_adam_metadata() -- the ADaM metadata an assistant may name
# ============================================================================
#
#  An assistant writing specs from a TOC and shells has to name datasets,
#  variables and their levels, and without being told it guesses them from
#  the ADaM IG -- plausibly, and without saying so.  The fix is the study's
#  own metadata, and never the data: a define.xml or an ADaM spec says it
#  outright, and failing both the datasets' column information does.  One
#  frame, one row a variable, so the chat kit, tfl_ai_context() and
#  tflplanner's bulk import read the same names.

#' The ADaM metadata to give an AI assistant
#'
#' One data frame, one row a variable, of what an assistant may name when it
#' writes specs: the datasets, their variables, labels and kinds, and each
#' variable's levels (its code list's values).  It is what
#' [tflplanner_ai_manual()] writes as `08_adam_metadata.csv`, what
#' [tfl_ai_context()] takes as `datasets`, and what [tfl_ai_review()] checks
#' a spec's names against.
#'
#' Give **one** source.  When several are given, the first of this order is
#' used, and a message says which:
#'
#' 1. `define`: the study's `define.xml` ([tfl_read_define()]), the delivered
#'    datasets as described for submission;
#' 2. `adam_spec`: the ADaM specification workbook
#'    ([tfl_read_define_spec()]), for when the define is older than the data
#'    or not written yet;
#' 3. `datasets`: the datasets themselves, of which only the column
#'    information is taken: the names, the labels (the `label` attribute),
#'    the kinds, the levels of a factor, and the distinct values of a short
#'    coded character column (at most `max_levels` of them).  A subject's
#'    values never are: identifiers (`...ID`), dates and times (`...DTC`,
#'    `...DT`, `...DTM`, `...TM`) and free text (a value longer than 40
#'    characters, or a label that says so) are left without levels, and a
#'    value one subject alone has is counted, not listed, unless the column
#'    has a code list (value labels, or its code beside it).
#'
#' Two sources that disagree (a variable renamed in the spec but not yet in
#' the define) would leave the assistant to choose, which is why one is used.
#'
#' @param define A `define.xml`, or a [tfl_read_define()] result.
#' @param adam_spec An ADaM spec workbook (`.xlsx`, read by
#'   [tfl_read_define_spec()] with its default profile), or a
#'   [tfl_read_define_spec()] result.
#' @param datasets The ADaM datasets: a named list of data frames
#'   (`list(ADSL = adsl, ADAE = adae)`), or a metadata frame of this form
#'   already.
#' @param max_levels For `datasets`: the most distinct values a character
#'   column may have for them to be listed as its levels.
#' @return A data frame: `dataset`, `dataset_label`, `variable`, `label`,
#'   `kind` (`character`, `numeric`, `date`, `factor`, `logical`), `levels`
#'   (the values, `" | "` between them; `NA` for none), `codelist` (the code
#'   list's name or OID; `NA` for none) and `source` (`"define.xml"`,
#'   `"ADaM spec"` or `"datasets"`), with `attr(, "source")`.
#' @examples
#' if (requireNamespace("xml2", quietly = TRUE)) {
#'   md <- tfl_adam_metadata(define = system.file("extdata", "define",
#'                                                "define.xml",
#'                                                package = "tflspec"))
#'   md[md$variable %in% c("SEX", "AGEGR1"), c("dataset", "variable", "levels")]
#' }
#' # from the data: names, labels, kinds and short code lists only
#' adsl <- data.frame(USUBJID = c("01-001", "01-002"), SEX = c("F", "M"),
#'                    AGE = c(63, 71))
#' tfl_adam_metadata(datasets = list(ADSL = adsl))
#' @seealso [tflplanner_ai_manual()] for the kit it goes into.
#' @export
tfl_adam_metadata <- function(define = NULL, adam_spec = NULL, datasets = NULL,
                              max_levels = 30L) {
  fn <- "tfl_adam_metadata()"
  given <- c(define = !is.null(define), adam_spec = !is.null(adam_spec),
             datasets = !is.null(datasets))
  if (!any(given)) {
    tflspec::.ard_stop(sprintf(
      "%s: give one of `define`, `adam_spec` or `datasets`.", fn))
  }
  use <- names(given)[given][1L]
  if (sum(given) > 1L) {
    message(sprintf(
      "%s: using `%s`; %s not used (one source, so the names cannot disagree).",
      fn, use, paste(sprintf("`%s`", setdiff(names(given)[given], use)),
                     collapse = " and ")))
  }
  out <- switch(use,
    define = .ai_md_define(.ai_md_read(define, "define", fn), "define.xml"),
    adam_spec = .ai_md_define(.ai_md_read(adam_spec, "adam_spec", fn),
                              "ADaM spec"),
    datasets = .ai_md_data(datasets, max_levels, fn))
  # (whichever source: a define's code list of the sites, a metadata frame's
  # own values)
  out$levels[.ai_identifies(out$variable, out$label) | .ai_free_label(out$label)] <- NA_character_
  attr(out, "source") <- unique(out$source)
  out
}

# Does a variable tell who a record is about or who made it -- a subject, a
# site, an investigator -- or when (a date, a time)?  Its values are never
# listed for the AI, nor its codes' (`<X>N` and `<X>CD` go with `<X>`): by
# its name, its label, the define's role, the study's subject key.  One in
# doubt counts: the AI then has the variable without its values
.ai_identifies <- function(variable, label = NA, role = NA) {
  nm <- toupper(as.character(variable))
  is_id <- function(x) {
    grepl("ID[0-9]*$|SUBJ|^SITE|^INV|INIT(S|IALS)?$|^(PAT|PT|SUB|RAND|SCR|SCRN|SCREEN)(NO|NUM|NAM)", x) |
      grepl("(DTC|DT|DTM|TM)$", x) | x %in% toupper(tflspec::.subject_key())
  }
  who <- "(subject|patient|participant|investigator|screening|randomi[sz]ation|site)s?'?s? *"
  is_id(nm) | is_id(sub("(N|C|CD)$", "", nm)) |
    grepl(paste0("identifier|initials|", who, "(id|no|num|number|name|code)\\b|^(principal )?investigator$"),
          as.character(label), ignore.case = TRUE) |
    grepl("identifier", as.character(role), ignore.case = TRUE)
}

# ... and by its values: ten subjects or more, each with a value of its own
# (`id`: the records' subjects)
.ai_identifies_values <- function(v, id) {
  if (is.null(id) || length(id) != length(v)) return(FALSE)
  # (most columns go on the counts alone, before the values are made text)
  u <- unique(v)
  blank <- u[!nzchar(trimws(as.character(u)))]
  ok <- !is.na(v) & !v %in% blank & !is.na(id)
  n <- length(unique(v[ok]))
  if (n < 10L || n != length(unique(id[ok]))) return(FALSE)
  v <- as.character(v)
  m <- unique(data.frame(v = v[ok], id = as.character(id[ok]), stringsAsFactors = FALSE))
  nrow(m) >= 10L && !anyDuplicated(m$v) && !anyDuplicated(m$id)
}

.ai_md_cols <- c("dataset", "dataset_label", "variable", "label", "kind",
                 "levels", "codelist", "source")

.ai_md_read <- function(x, what, fn) {
  if (inherits(x, "tfl_define")) return(x)
  if (!is.character(x) || length(x) != 1L || !file.exists(x)) {
    tflspec::.ard_stop(sprintf(
      "%s: `%s` is a file that exists, or what tfl_read_define%s() returns.",
      fn, what, if (what == "define") "" else "_spec"))
  }
  if (what == "define") tflspec::tfl_read_define(x) else tflspec::tfl_read_define_spec(x)
}

# A define (from the XML or from a spec) as the metadata frame.
.ai_md_define <- function(def, source) {
  v <- def$variables
  ds <- def$datasets
  cl <- def$codelists
  kind <- tolower(as.character(v$type))
  kind <- ifelse(kind %in% c("text", "string"), "character",
          ifelse(kind %in% c("integer", "float", "double", "decimal"), "numeric",
          ifelse(grepl("date|time", kind), "date",
          ifelse(is.na(kind) | !nzchar(kind), NA_character_, kind))))
  lv <- vapply(as.character(v$codelist), function(id) {
    if (is.na(id) || !nzchar(id) || is.null(cl)) return(NA_character_)
    x <- cl[cl$codelist %in% id, , drop = FALSE]
    if (!nrow(x)) return(NA_character_)
    if ("order" %in% names(x) && !all(is.na(x$order))) {
      x <- x[order(suppressWarnings(as.numeric(x$order))), , drop = FALSE]
    }
    paste(unique(as.character(x$value)), collapse = " | ")
  }, "", USE.NAMES = FALSE)
  cl_name <- vapply(as.character(v$codelist), function(id) {
    if (is.na(id) || !nzchar(id)) return(NA_character_)
    nm <- if (!is.null(cl)) unique(cl$name[cl$codelist %in% id]) else character()
    nm <- nm[!is.na(nm) & nzchar(nm)]
    if (length(nm)) nm[1L] else id
  }, "", USE.NAMES = FALSE)
  out <- data.frame(
    dataset = toupper(as.character(v$dataset)),
    dataset_label = if (!is.null(ds)) {
      as.character(ds$label[match(toupper(v$dataset), toupper(ds$dataset))])
    } else NA_character_,
    variable = as.character(v$variable),
    label = as.character(v$label),
    kind = kind, levels = lv, codelist = cl_name, source = source,
    stringsAsFactors = FALSE)
  .ai_md_tidy(out)
}

# The datasets themselves: their column information, never a subject's values.
.ai_md_data <- function(x, max_levels, fn) {
  if (is.data.frame(x)) {
    d <- x
    for (cn in setdiff(.ai_md_cols, names(d))) d[[cn]] <- NA_character_
    base <- .ai_ctx_datasets(d[c("dataset", "dataset_label", "variable",
                                 "label", "kind", "levels")], fn)
    base$codelist <- as.character(d$codelist)
    base$source <- ifelse(is.na(d$source), "datasets", as.character(d$source))
    return(.ai_md_tidy(base))
  }
  if (!.ai_is_data_list(x)) {
    tflspec::.ard_stop(sprintf(paste0(
      "%s: `datasets` is a named list of data frames (the datasets), or a ",
      "metadata frame (one row a variable)."), fn))
  }
  base <- .ai_ctx_from_data(x)
  base$levels <- unlist(lapply(names(x), function(nm) {
    d <- x[[nm]]
    vapply(names(d), function(v) .ai_md_levels(d[[v]], max_levels, key = d[[tflspec::.subject_key()]],
                                              coded = .ai_has_twin(d, v)), "", USE.NAMES = FALSE)
  }), use.names = FALSE)
  # identifiers, dates and times carry a subject's values: never listed
  # (by name and label for every source: tfl_adam_metadata())
  for (i in which(!is.na(base$levels))) {
    d <- x[[base$dataset[i]]]
    if (.ai_identifies_values(d[[base$variable[i]]], d[[tflspec::.subject_key()]])) {
      base$levels[i] <- NA_character_
    }
  }
  base$codelist <- NA_character_
  base$source <- "datasets"
  .ai_md_tidy(base)
}

# The values of a column the AI may be told (R/ai_facts_rule.R): a text or a
# factor, as many as `max_levels` of them, each of at least two subjects
# (`key`: the records' subjects) unless the column has value labels
.ai_md_levels <- function(v, max_levels, key = NULL, coded = FALSE) {
  if (!is.factor(v) && !is.character(v)) return(NA_character_)
  .ai_values_shown(v, key, coded = coded || length(attr(v, "labels", exact = TRUE)) > 0L,
                   max = max_levels)$text
}

.ai_md_tidy <- function(d) {
  for (cn in setdiff(.ai_md_cols, names(d))) d[[cn]] <- NA_character_
  d <- d[.ai_md_cols]
  d[] <- lapply(d, function(v) {
    v <- trimws(as.character(v))
    v[!is.na(v) & !nzchar(v)] <- NA_character_
    v
  })
  d$dataset <- toupper(d$dataset)
  rownames(d) <- NULL
  d
}
