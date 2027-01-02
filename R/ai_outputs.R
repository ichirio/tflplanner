# ============================================================================
#  The AI's reports, listed for the person to check
# ----------------------------------------------------------------------------
#  tfl_ai_outputs() is one row a report the AI's drafts make: its shell
#  sheet, its TOC item, its title, analysis set and how its TOC row is split
#  for it, its status, its RTF, whether it is adopted.  A screen groups it
#  by sheet and by TOC item.
# ============================================================================

.ai_csv_read <- function(f) {
  if (!file.exists(f)) return(NULL)
  x <- tryCatch(tflspec::.csv_read(f, stringsAsFactors = FALSE, colClasses = "character", na.strings = character(),
                                check.names = FALSE),
                error = function(e) NULL)
  if (is.null(x)) return(NULL)
  x[] <- lapply(x, function(v) {
    v <- trimws(v)
    v[!nzchar(v)] <- NA_character_
    v
  })
  x
}

# The reports' rows of the study's draft report files (ai/spec/outputs/,
# or spec/outputs/ in a study of the form before): id, title, analysis set
.ai_draft_rows <- function(study_dir) {
  area <- .ai_area(study_dir) %||% tflspec::.study_path("outputs")
  fs <- list.files(file.path(study_dir, area), pattern = "\\.ya?ml$", full.names = TRUE)
  fs <- fs[!startsWith(basename(fs), "_")]
  rows <- lapply(fs, function(f) {
    o <- tryCatch(tflspec::tfl_read_output(f), error = function(e) NULL)
    if (is.null(o) || is.null(o$id)) return(NULL)
    data.frame(output_id = o$id, draft_title = tflspec::.na_scalar(o$label),
               population = tflspec::.report_set(o),
               file = gsub("\\\\", "/", file.path(area, basename(f))),
               stringsAsFactors = FALSE)
  })
  do.call(rbind, c(list(data.frame(output_id = character(), draft_title = character(),
                                   population = character(), file = character(),
                                   stringsAsFactors = FALSE)), rows))
}

#' The AI's reports, one row a report
#'
#' The list a person checks the AI's work by: every report the answers make
#' ([tfl_ai_collect_answers()]'s manifest, `ai/manifest.csv`) and every
#' draft report file there, with where it is from and how far it got.  A
#' screen shows it in three levels -- the shell sheets, the TOC items, the
#' reports -- by its `sheet` and `toc_id`.
#'
#' @param study_dir The study folder.
#' @return A data frame, one row a report: `sheet` (its request's shell
#'   sheets, ` | ` between them), `shell_code` (the id written at the top
#'   of its shell, the TOC entry's), `toc_id` (its TOC row's number, as
#'   the answer lists it; else its TOC entry's id -- a part's, its
#'   number's),
#'   `output_id`, `title` (as the answer lists it, else its report file's
#'   label), `population` (its analysis set), `split` (how its TOC row is
#'   split for it), `request`, `status` (`ok`, `warning`, `error`, `no
#'   answer`, `not answered`; `draft` for a report file no answer lists).
#'   A report a request asked for ([tfl_ai_requests()]) that has no
#'   manifest row and no draft is a row all the same, `not answered`
#'   (it has no draft to adopt),
#'   `rtf` (its RTF, `NA` when none), `problem` (why it has none),
#'   `adopted` (`no`; `yes`; `yes, draft newer` -- the draft was written
#'   anew since; `yes, changed in the study` -- the study's file was edited
#'   since, whatever became of the draft: adopting it again drops the edits)
#'   and `file` (its draft report file).
#' @seealso [tfl_ai_adopt()].
#' @export
tfl_ai_outputs <- function(study_dir = ".") {
  ai <- file.path(study_dir, "ai")
  man <- .ai_csv_read(file.path(ai, "manifest.csv"))
  if (is.null(man)) {
    man <- data.frame(request = character(), toc = character(), output_id = character(),
                      title = character(), split = character(), status = character(),
                      stringsAsFactors = FALSE)
  }
  man <- man[!is.na(man$output_id), , drop = FALSE]
  man <- man[!duplicated(man$output_id), , drop = FALSE]
  dr <- .ai_draft_rows(study_dir)
  ids <- unique(c(man$output_id, dr$output_id))
  # every report a request asked for has a row (as the requests list, which
  # step 3 counts): one with no manifest row and no draft is `not answered`
  asked <- .ai_asked_ids(study_dir)
  asked_key <- function(id) tryCatch(tflspec::.ai_id_key(id), error = function(e) NA_character_)
  have_k <- vapply(ids, asked_key, "", USE.NAMES = FALSE)
  lost <- asked[!vapply(asked, function(id) {
    id %in% ids || (!is.na(asked_key(id)) &&
                      any(vapply(have_k[!is.na(have_k)], .ai_id_same, NA, b = asked_key(id))))
  }, NA)]
  ids <- c(ids, lost)
  m <- match(ids, man$output_id)
  d <- match(ids, dr$output_id)
  pick <- function(x, i) if (is.null(x)) rep(NA_character_, length(i)) else x[i]
  req <- pick(man$request, m)
  # the request's shell sheets
  rq <- tfl_ai_requests(study_dir)
  sheet <- rq$sheets[match(req, rq$request)]
  # the shell's code: the TOC entry's (toc.yml), a part's its number's
  tf <- tflspec::.study_path("toc", study_dir)
  toc <- if (file.exists(tf)) tryCatch(tflspec::.yaml_read(tf)$outputs, error = function(e) NULL)
  toc <- toc %||% list()
  tk <- vapply(toc, function(e) {
    tryCatch(tflspec::.ai_id_key(e$id %||% ""), error = function(err) NA_character_)
  }, "")
  sc <- vapply(toc, function(e) as.character(e$shell_code %||% NA_character_), "")
  te <- vapply(toc, function(e) as.character(e$id %||% NA_character_), "")
  entry_of <- function(id) {
    k <- tryCatch(tflspec::.ai_id_key(id), error = function(e) NA_character_)
    if (is.na(k)) return(NA_integer_)
    j <- match(k, tk)
    if (is.na(j) && grepl("[0-9][A-Z]$", k)) j <- match(sub("[A-Z]$", "", k), tk)
    j
  }
  ei <- vapply(ids, entry_of, 0L, USE.NAMES = FALSE)
  # its RTF, or why none (the last run's, ai/built.csv)
  b <- .ai_built_read(study_dir)
  bi <- match(ids, b$output_id)
  out <- data.frame(
    sheet = sheet,
    shell_code = sc[ei],
    # (the answer's TOC row, else the TOC entry it is, or its number's)
    toc_id = ifelse(is.na(pick(man$toc, m)), te[ei], pick(man$toc, m)),
    output_id = ids,
    title = ifelse(is.na(pick(man$title, m)), pick(dr$draft_title, d), pick(man$title, m)),
    population = pick(dr$population, d),
    split = pick(man$split, m),
    request = req,
    status = ifelse(is.na(m), ifelse(ids %in% lost, "not answered", "draft"),
                    pick(man$status, m)),
    rtf = pick(b$rtf, bi),
    problem = pick(b$problem, bi),
    adopted = .ai_adopted_state(study_dir, ids, pick(dr$file, d)),
    file = pick(dr$file, d),
    stringsAsFactors = FALSE)
  rownames(out) <- NULL
  out
}

# The report ids the study's requests asked for (tfl_ai_requests()'s
# `outputs`, which the requests step counts)
.ai_asked_ids <- function(study_dir) {
  rq <- tryCatch(tfl_ai_requests(study_dir), error = function(e) NULL)
  if (is.null(rq) || !nrow(rq)) return(character())
  x <- trimws(unlist(strsplit(rq$outputs[!is.na(rq$outputs)], ",", fixed = TRUE)))
  unique(.ai_file_id(x[nzchar(x)]))
}

# Each report's adoption: `no`; `yes` (its study file adopted from the
# draft as it is); `yes, draft newer` (the AI redrafted it since); `yes,
# changed in the study` (its study file is no longer what was copied, nor what
# the draft is now)
.ai_adopted_state <- function(study_dir, ids, drafts) {
  ad <- .ai_adopted_read(study_dir)
  vapply(seq_along(ids), function(i) {
    j <- match(ids[i], ad$output_id)
    if (is.na(j)) return("no")
    f <- drafts[i]
    if (is.na(f) || !file.exists(file.path(study_dir, f))) return("yes")
    now <- unname(tools::md5sum(file.path(study_dir, f)))
    own <- unname(tools::md5sum(file.path(tflspec::.spec_dir(study_dir), "outputs", paste0(ids[i], ".yml"))))
    if (is.na(ad$md5[j]) || (!is.na(own) && identical(own, now))) return("yes")
    if (!is.na(own) && !identical(own, ad$md5[j])) return("yes, changed in the study")
    if (!identical(now, ad$md5[j])) "yes, draft newer" else "yes"
  }, "")
}
