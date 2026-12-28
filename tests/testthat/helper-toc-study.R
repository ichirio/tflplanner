# A study whose header says no report's own tokens ({OUTPUT_LABEL},
# {OUTPUT_TITLE}, <{OUTPUT_POPULATION}>), so a TOC's titles stay title
# lines.  A study's header is its copy of its series' standard page
# (tflspec#1078); the test series' says them: its lines that do are taken
# out of the copy.  `titles`: the study's own title lines (the first lines of
# its page).
toc_study <- function(study_id, titles = character()) {
  s <- new_study(study_id, planner = new_planner())
  pg <- .style_page_get(s$path, test_series, "page_standard")
  own <- function(l) any(grepl("{OUTPUT_", unlist(l), fixed = TRUE))
  pg$header$first <- Filter(Negate(own), pg$header$first)
  if (length(titles)) {
    pg$titles$first <- stats::setNames(lapply(titles, function(v) list(center = v)), seq_along(titles))
  }
  .style_page_set(s$path, test_series, "page_standard", pg)
  invisible(s)
}

# ... its planner (the home is the test's own)
toc_planner <- function(titles = character(), env = parent.frame()) {
  local_home(env)
  toc_study(basename(tempfile("TP-")), titles)$planner
}
