# The environment of an R process started beside this session (an official
# run, the programs' states, a preview's rows, a ZIP): this session's, with
# its library paths.
#
# R_LIBS alone does not hand them on: a site profile that calls .libPaths()
# -- a company's Rprofile.site, or the one callr gives an R it starts -- runs
# after R_LIBS was read and puts its own libraries in their place.  The
# process then ran with other packages than the session, and what it wrote
# (a run's ARD, the programs' record) was not taken as made with these.
# So its site profile is inst/child_r/Rprofile.site: the site's own first, as
# without it, then this session's libraries: only these, as the session has
# them (the programs' record is kept by the libraries), or, `site_libs`, with
# the others the process has by itself after them (an official run, a
# preview: a package only the site's library has is still found).  A process that one starts (a
# run's programs) inherits both.
.child_r_env <- function(libs = .libPaths(), site_libs = FALSE) {
  ours <- system.file("child_r", "Rprofile.site", package = "tflplanner")
  site <- Sys.getenv("R_PROFILE", NA_character_)
  # (this session was started that way itself: the site's own profile is the
  # one it was told)
  if (!is.na(site) && identical(normalizePath(site, "/", FALSE), normalizePath(ours, "/", FALSE))) {
    site <- Sys.getenv("TFLPLANNER_SITE_PROFILE", NA_character_)
  }
  if (is.na(site)) site <- file.path(R.home("etc"), "Rprofile.site")
  libs <- paste(libs, collapse = .Platform$path.sep)
  c("current", R_LIBS = libs,
    if (nzchar(ours)) c(R_PROFILE = ours, TFLPLANNER_SITE_PROFILE = site, TFLPLANNER_LIBS = libs,
                       TFLPLANNER_SITE_LIBS = if (site_libs) "true" else "false"))
}
