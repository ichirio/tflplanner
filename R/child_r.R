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
# `wd`: for a process that reads the user's .Rprofile too (a preview's), the
# folder it is started in; the libraries are then set after that one as well.
.child_r_env <- function(libs = .libPaths(), site_libs = FALSE, wd = NULL) {
  ours <- system.file("child_r", "Rprofile.R", package = "tflplanner")
  # the profile R would read there: `var` names it, else the first of `files`
  # that exists.  (This session was started that way itself: the one it was told)
  own <- function(var, told, files) {
    f <- Sys.getenv(var, NA_character_)
    if (!is.na(f) && identical(normalizePath(f, "/", FALSE), normalizePath(ours, "/", FALSE))) {
      f <- Sys.getenv(told, NA_character_)
    }
    if (is.na(f)) f <- c(files[file.exists(files)], "")[[1L]]
    f
  }
  libs <- paste(libs, collapse = .Platform$path.sep)
  env <- c("current", R_LIBS = libs)
  if (!nzchar(ours)) return(env)
  env <- c(env, R_PROFILE = ours, TFLPLANNER_LIBS = libs,
           TFLPLANNER_SITE_LIBS = if (site_libs) "true" else "false",
           TFLPLANNER_SITE_PROFILE = own("R_PROFILE", "TFLPLANNER_SITE_PROFILE",
                                         file.path(R.home("etc"), "Rprofile.site")))
  if (is.null(wd)) return(env)
  c(env, R_PROFILE_USER = ours,
    TFLPLANNER_USER_PROFILE = own("R_PROFILE_USER", "TFLPLANNER_USER_PROFILE",
                                  path.expand(c(file.path(wd, ".Rprofile"), "~/.Rprofile"))))
}
