# probe-libs-site.R -- the recorder of probe-libs.R, used as an R site profile (R_PROFILE).
# Writes one line per event into the file PROBE_OUT: label, pid, what the R runs, event, value.
#   start    the library paths when the profile ran
#   <pkg>    the folder tflplanner / tflspec / rtfreporter were loaded from (when they are loaded at all)
# PROBE_CASE=site: it also does what a company's site profile does: .libPaths(PROBE_OLD_LIBS).
# case site2: as ?.libPaths recommends, the site's own library list is emptied first
if (identical(Sys.getenv("PROBE_CASE"), "site2")) .Library.site <- character()
local({
  out <- Sys.getenv("PROBE_OUT"); label <- Sys.getenv("PROBE_LABEL")
  if (Sys.getenv("PROBE_CASE") %in% c("site", "site2")) {
    .libPaths(strsplit(Sys.getenv("PROBE_OLD_LIBS"), .Platform$path.sep, fixed = TRUE)[[1L]])
  }
  pid <- Sys.getpid()
  a <- commandArgs(FALSE)
  f <- sub("^--file=", "", a[grepl("^--file=", a)])
  who <- if (length(f)) basename(f[1L]) else if ("-e" %in% a) "-e" else "interactive"
  w <- function(ev, val) if (nzchar(out)) cat(sprintf("%s\t%s\t%s\t%s\t%s\n", label, pid, who, ev, val), file = out, append = TRUE)
  w("start", paste(.libPaths(), collapse = "|"))
  for (p in c("tflplanner", "tflspec", "rtfreporter")) local({
    pp <- p
    setHook(packageEvent(pp, "onLoad"), function(pkgname, pkgpath) w(pp, pkgpath))
  })
})
