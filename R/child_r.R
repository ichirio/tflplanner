# The environment of an R process started beside this session (an official
# run, the programs' states, a preview, a ZIP): this session's, with its
# library paths.
#
# R_LIBS alone does not hand them on: a profile that calls .libPaths() -- a
# company's Rprofile.site, or the one callr gives an R it starts -- runs after
# R_LIBS was read and puts its own libraries in their place.  The process then
# ran with other packages than the session, and what it wrote (a run's ARD,
# the programs' record) was not taken as made with these.
# So its site profile is inst/child_r/Rprofile.R: the site's own first, as
# without it, then this session's libraries: only these, as the session has
# them (the programs' record is kept by the libraries), or, `site_libs`, with
# the others the process has by itself after them (an official run, a
# preview: a package only the site's library has is still found).  A process
# that one starts (a run's programs) inherits both.
# No process reads the user's .Rprofile (--no-init-file, as an official run): a
# preview shows what the run prints.
.child_r_env <- function(libs = .libPaths(), site_libs = FALSE) {
  ours <- system.file("child_r", "Rprofile.R", package = "tflplanner")
  libs <- paste(libs, collapse = .Platform$path.sep)
  env <- c("current", R_LIBS = libs)
  if (!nzchar(ours)) return(env)
  c(env, R_PROFILE = ours, TFLPLANNER_LIBS = libs,
    TFLPLANNER_SITE_LIBS = if (site_libs) "true" else "false",
    TFLPLANNER_SITE_PROFILE = {
      # (this session was started that way itself: the one it was told)
      f <- Sys.getenv("R_PROFILE", NA_character_)
      if (!is.na(f) && identical(normalizePath(f, "/", FALSE), normalizePath(ours, "/", FALSE))) {
        f <- Sys.getenv("TFLPLANNER_SITE_PROFILE", NA_character_)
      }
      if (is.na(f)) file.path(R.home("etc"), "Rprofile.site") else f
    })
}
