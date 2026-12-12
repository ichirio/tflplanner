# The study's code lists (spec/defaults.yml `codelists:`, study$codelists;
# #706, #933; canon 11-28, 11-29): the lists every report may refer to by
# name (`{list: SEX}`, `{list: SEX, codes: [M, F]}`).  Code lists flow one
# way: company standards -> study -> report.  Here: what [Study] -> Study
# code lists reads and changes.  The screen is R/srv_study_codelists.R.
#
# A list here is as tflspec reads it (study$codelists): its codes in their
# order, named by the code when the list has labels (c(F = "Female")), else
# the codes alone.  The block in defaults.yml is written by tflspec's writer
# (tfl_yaml_from_sheets(), the study_codelists sheet) and read back by
# tflspec's reader (tfl_read_study_spec()): tflplanner writes no YAML of
# its own for it.  Every change is an edit of the study: on disk at the
# next save, as [Data] -> ADaM pre-processing.

# The study's lists (NULL: none, or a planner with no spec)
.scl_lists <- function(p) p$spec$study$codelists

# A list's codes and labels as rows: value, label (NA: none), order
.scl_list_rows <- function(x) {
  d <- .study_codelists_sheet(list(x = x))
  d$name <- NULL
  d
}

# A list name the screen takes: a letter, then letters, digits, "_" or "."
# (a reference's cell is "<name>: <codes>", so no ":" or "|")
.scl_name_ok <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && grepl("^[A-Za-z][A-Za-z0-9_.]*$", x)
}

# The study_codelists rows (name, value, label, order) as the lines of
# defaults.yml's `codelists:` block, as tflspec's writer writes them
# (tfl_yaml_from_sheets() with that sheet alone).  No rows: no lines.
.scl_block <- function(rows) {
  rows <- rows[!is.na(rows$name) & !is.na(rows$value) & nzchar(trimws(rows$value)), , drop = FALSE]
  if (!nrow(rows)) return(character())
  d <- tempfile("tflplanner-scl")
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  tflspec::tfl_yaml_from_sheets(list(study_codelists = rows), d)
  lines <- readLines(file.path(d, "spec", "defaults.yml"), encoding = "UTF-8", warn = FALSE)
  r <- .study_block_range(lines, "codelists")
  if (!length(r)) return(character())
  # (the comment lines above the key are the writer's own, if any: kept)
  lines[r]
}

# The planner with the study's lists `cl` (by name, as study$codelists):
# defaults.yml's `codelists:` block written by tflspec (.scl_block()), the
# spec's study$codelists read back from it by tflspec, and every report's
# reference rows made again from them (.spec_codelist_refs()).  `cl` empty:
# the block taken out.
.scl_set <- function(p, cl, t = identity) {
  sp <- p$spec
  if (is.null(sp)) stop(t("This study has no YAML spec: save it once, then its code lists can be changed here."), call. = FALSE)
  extra <- .scl_block_extra(p)
  if (length(extra)) {
    stop(sprintf(t("The study's code lists are not changed here: spec/defaults.yml codelists: has keys this screen does not keep (%s). Change them in the file."),
                 paste(extra, collapse = ", ")), call. = FALSE)
  }
  rows <- .study_codelists_sheet(cl %||% list())
  block <- .scl_block(rows)
  dflt <- file.path(study_layout()[["spec"]], "defaults.yml")
  old <- sp$text[[dflt]]
  # (the comment line the study had above the block stays)
  r <- .study_block_range(old, "codelists")
  if (length(r) && length(block)) {
    lead <- old[r[seq_len(which(grepl("^codelists:", old[r]))[1L] - 1L)]]
    block <- c(lead, block)
  }
  sp$text[[dflt]] <- .set_study_block(old, "codelists", if (length(block)) block)
  sp$text <- sp$text[sort(names(sp$text), method = "radix")]
  sp$study$codelists <- if (length(block)) .defaults_block_read(block)$codelists else list()
  p$spec <- sp
  .spec_codelist_refs(p)
}

# The keys of the spec's `codelists:` block that a list read as the study
# reads it (codes and labels) does not hold: a code's row's keys other than
# value and label (color, fill ... written by hand).  The block written
# again from the lists would lose them, so the screen does not write it
# while there are any.  None: character(0).
.scl_block_extra <- function(p) {
  lines <- p$spec$text[[file.path(study_layout()[["spec"]], "defaults.yml")]]
  r <- .study_block_range(lines, "codelists")
  if (!length(r)) return(character())
  y <- tryCatch(yaml::yaml.load(paste(lines[r], collapse = "\n"))$codelists, error = function(e) NULL)
  keys <- unlist(lapply(y, function(l) {
    if (!is.list(l)) return(NULL)
    unlist(lapply(l, function(e) if (is.list(e)) names(e)))
  }))
  sort(unique(setdiff(keys, c("value", "label", ""))))
}

# The reports' references to the study's lists: a report's variable whose
# rows on the codelists sheet have a `list` cell.  output_id, variable,
# list (the study's list), codes (the codes picked, "M | F"; NA: all).
.scl_refs <- function(p) {
  d <- p$sheets$codelists
  none <- data.frame(output_id = character(), variable = character(), list = character(),
                     codes = character(), stringsAsFactors = FALSE)
  if (is.null(d) || !nrow(d) || !"list" %in% names(d)) return(none)
  lc <- trimws(as.character(d$list))
  k <- !is.na(lc) & nzchar(lc) & !is.na(d$output_id)
  if (!any(k)) return(none)
  d <- d[k, , drop = FALSE]
  lc <- lc[k]
  key <- paste(d$output_id, d$variable, lc, sep = "\r")
  first <- !duplicated(key)
  out <- lapply(which(first), function(i) {
    ref <- .cl_ref_parse(lc[i])
    data.frame(output_id = d$output_id[i], variable = d$variable[i], list = ref$list,
               codes = if (length(ref$codes)) paste(ref$codes, collapse = " | ") else NA_character_,
               stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

# The reports with their own list (no `list` cell) of a variable named as
# the study's list `name`: their own replaces the study's for that variable
.scl_own_reports <- function(p, name) {
  d <- p$sheets$codelists
  if (is.null(d) || !nrow(d)) return(character())
  lc <- if ("list" %in% names(d)) trimws(as.character(d$list)) else rep(NA_character_, nrow(d))
  own <- (is.na(lc) | !nzchar(lc)) & d$variable %in% name & !is.na(d$output_id)
  unique(d$output_id[own])
}

# What a change of the study's lists from `old` to `new` would break: a
# report that refers to a list that is gone, or picks a code (`codes:`)
# that is gone.  The messages (none: the change can be made).
.scl_guard <- function(p, new, old = .scl_lists(p), t = identity) {
  refs <- .scl_refs(p)
  if (!nrow(refs)) return(character())
  codes_of <- function(x) as.character(names(x) %||% unname(x))
  msgs <- character()
  for (nm in unique(refs$list)) {
    if (is.null(old[[nm]])) next
    r <- refs[refs$list == nm, , drop = FALSE]
    who <- paste(unique(r$output_id), collapse = ", ")
    if (is.null(new[[nm]])) {
      msgs <- c(msgs, sprintf(t("The list %s is kept: reports refer to it (%s)."), nm, who))
      next
    }
    picked <- unique(unlist(lapply(r$codes[!is.na(r$codes)], .split_bar)))
    gone <- setdiff(intersect(picked, codes_of(old[[nm]])), codes_of(new[[nm]]))
    if (length(gone)) {
      users <- r$output_id[vapply(r$codes, function(cs) !is.na(cs) && any(.split_bar(cs) %in% gone), NA)]
      msgs <- c(msgs, sprintf(t("The values %s of %s are kept: reports pick them (%s)."),
                              paste(gone, collapse = ", "), nm, paste(unique(users), collapse = ", ")))
    }
  }
  msgs
}

# A grid's rows of one list (value, label, order) as the list: rows with no
# value dropped, in their `order` (else as typed).  A value twice: an error
# naming it.
.scl_rows_list <- function(d, name, t = identity) {
  d <- as.data.frame(d, stringsAsFactors = FALSE)
  for (cn in c("value", "label", "order")) {
    if (is.null(d[[cn]])) d[[cn]] <- rep(NA_character_, nrow(d))
    v <- trimws(as.character(d[[cn]]))
    v[!is.na(v) & !nzchar(v)] <- NA_character_
    d[[cn]] <- v
  }
  d <- d[!is.na(d$value), , drop = FALSE]
  twice <- unique(d$value[duplicated(d$value)])
  if (length(twice)) {
    stop(sprintf(t("A value is in %s twice: %s."), name, paste(twice, collapse = ", ")), call. = FALSE)
  }
  o <- suppressWarnings(as.numeric(d$order))
  d <- d[order(is.na(o), o, seq_len(nrow(d))), , drop = FALSE]
  if (!nrow(d)) return(character())
  if (all(is.na(d$label))) return(d$value)
  lab <- ifelse(is.na(d$label), d$value, d$label)
  stats::setNames(lab, d$value)
}

# The study's lists with one list (`name`) set to `x` (NULL: taken out),
# in their order (a new one last)
.scl_put <- function(cl, name, x) {
  cl <- cl %||% list()
  if (is.null(x)) {
    cl[[name]] <- NULL
  } else {
    cl[name] <- list(x)
  }
  cl
}

# One line a list for the screen's table: name, how many values, the first
# values (3), the reports that refer to it
.scl_summary <- function(p) {
  cl <- .scl_lists(p) %||% list()
  refs <- .scl_refs(p)
  if (!length(cl)) {
    return(data.frame(name = character(), n = integer(), first = character(), reports = character(),
                      stringsAsFactors = FALSE))
  }
  data.frame(
    name = names(cl),
    n = vapply(cl, length, 1L, USE.NAMES = FALSE),
    first = vapply(cl, function(x) {
      codes <- as.character(names(x) %||% unname(x))
      s <- paste(utils::head(codes, 3L), collapse = ", ")
      if (length(codes) > 3L) paste0(s, ", ...") else s
    }, "", USE.NAMES = FALSE),
    reports = vapply(names(cl), function(nm) {
      paste(unique(refs$output_id[refs$list == nm]), collapse = ", ")
    }, "", USE.NAMES = FALSE),
    stringsAsFactors = FALSE)
}

# The company standards' lists (standard_codelists(): a row a value, by
# set) as study lists, by set: what the study would hold, read back by
# tflspec from tflspec's writing
.scl_company <- function(std_rows) {
  if (is.null(std_rows) || !nrow(std_rows)) return(list())
  rows <- std_rows[!is.na(std_rows$set) & !is.na(std_rows$value), , drop = FALSE]
  if (!nrow(rows)) return(list())
  rows <- data.frame(name = rows$set, value = rows$value, label = rows$label,
                     order = rows$order %||% NA_character_, stringsAsFactors = FALSE)
  block <- .scl_block(rows)
  if (!length(block)) return(list())
  .defaults_block_read(block)$codelists
}

# One list against another (the study's `a`, the company's `b`): "same",
# "differs", or "new" (the study has none).  attr "rows" for "differs": a
# row a value that is not the same -- value, study (its label, or "-": the
# study has not got it), company (the same), and whether the place differs.
.scl_compare <- function(a, b) {
  if (is.null(a)) return("new")
  if (identical(unclass(a), unclass(b))) return("same")
  ra <- .scl_list_rows(a)
  rb <- .scl_list_rows(b)
  vals <- unique(c(ra$value, rb$value))
  lab <- function(r, v) {
    i <- match(v, r$value)
    ifelse(is.na(i), "-", ifelse(is.na(r$label[i]), r$value[i], r$label[i]))
  }
  rows <- data.frame(value = vals, study = lab(ra, vals), company = lab(rb, vals),
                     study_order = ra$order[match(vals, ra$value)],
                     company_order = rb$order[match(vals, rb$value)],
                     stringsAsFactors = FALSE)
  moved <- !is.na(rows$study_order) & !is.na(rows$company_order) &
    rows$study_order != rows$company_order
  rows <- rows[rows$study != rows$company | moved, , drop = FALSE]
  rownames(rows) <- NULL
  structure("differs", rows = rows)
}

# The company's lists `sets` taken into the study: a new one is added, one
# the study has the same is left, one that differs is not taken in (the
# study's stays: it is shown, not written over).  attr "taken" (the names
# added), "same", "differs" (the names left as the study has them).
.scl_take_company <- function(p, company, sets, t = identity) {
  cl <- .scl_lists(p) %||% list()
  st <- vapply(sets, function(s) as.character(.scl_compare(cl[[s]], company[[s]])), "")
  for (s in sets[st == "new"]) cl[s] <- list(company[[s]])
  out <- if (any(st == "new")) .scl_set(p, cl, t = t) else p
  attr(out, "taken") <- sets[st == "new"]
  attr(out, "same") <- sets[st == "same"]
  attr(out, "differs") <- sets[st == "differs"]
  out
}
