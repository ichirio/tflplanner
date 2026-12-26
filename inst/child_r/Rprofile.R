# The profile of an R process tflplanner starts (.child_r_env()), read in the
# place of the site's profile and, where the process reads one, of the user's:
# that profile itself, then the library paths of the session that started it
local({
  # (read a second time in a process: in the place of the user's)
  user <- isTRUE(getOption("tflplanner.child_site_read"))
  options(tflplanner.child_site_read = TRUE)
  file <- Sys.getenv(if (user) "TFLPLANNER_USER_PROFILE" else "TFLPLANNER_SITE_PROFILE")
  if (nzchar(file) && file.exists(file)) {
    # (one expression after the other, where R evaluates this file, as R reads
    # it; but an error is said and the process goes on: the session was started
    # with this profile, so what fails is only this way of reading it)
    env <- parent.env(environment())
    said <- function(e) {
      message("The R profile ", file, ": ", conditionMessage(e))
      NULL
    }
    con <- file(file, "r")
    on.exit(close(con))
    while (length(e <- tryCatch(parse(con, n = 1L, keep.source = FALSE), error = said))) {
      v <- tryCatch(withVisible(eval(e, env)), error = said)
      if (isTRUE(v$visible)) print(v$value)
    }
  }
  libs <- strsplit(Sys.getenv("TFLPLANNER_LIBS"), .Platform$path.sep, fixed = TRUE)[[1L]]
  if (length(libs)) {
    if (identical(Sys.getenv("TFLPLANNER_SITE_LIBS"), "true")) libs <- c(libs, .libPaths())
    .libPaths(libs, include.site = FALSE)
  }
})
