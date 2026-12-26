# probe-libs.R -- from inside every R the app starts: which library did tflplanner, tflspec and
# rtfreporter come from?  (Monday's version, with the other version's libraries beside it.)
#
# The app's real functions start their real R processes; nothing of the app is changed.  A
# recorder (probe-libs-site.R, set as R_PROFILE) writes, per process, its library paths and the
# folder each of the three packages was loaded from.  A package an R never loads is
# "not loaded", which is not "right".
#
# One case per run (the install is the folder TALK_BASE with talk-config.R, talk-start.R, library/):
#   case none      no profile at all (the recorder only records)
#   case site      a site profile that calls .libPaths(PROBE_OLD_LIBS)   (PROBE_CASE=site)
#   case personal  a made-up personal profile (R_PROFILE_USER, in the throw-away HOME) that
#                  calls .libPaths(PROBE_OLD_LIBS)
#
#   PROBE_CASE=none|site|personal PROBE_OLD_LIBS=<the other version's libraries, ':'-separated> \
#   HOME=<throw-away home> TALK_BASE=<install folder> R_LIBS=<the other version's libraries> \
#   Rscript ~/work/gt/probe-libs.R
#
# Fictional example study only; no key is read; nothing is sent.
case <- Sys.getenv("PROBE_CASE", "none")
old_libs <- Sys.getenv("PROBE_OLD_LIBS")
talk_lib <- Sys.getenv("PROBE_NEW_LIB")
if (!nzchar(talk_lib) || !nzchar(old_libs)) stop("Set PROBE_NEW_LIB and PROBE_OLD_LIBS.")
probe_dir <- Sys.getenv("PROBE_DIR", "/home/tfl/scratch")
out <- tempfile("probe-out", fileext = ".tsv"); file.create(out)
Sys.setenv(PROBE_OUT = out, PROBE_LABEL = "session")
user <- file.path(tempdir(), "personal-Rprofile.R")
writeLines(c("options(probe.user.read = TRUE)",
             sprintf("cat(sprintf('%%s\\t%%s\\t%%s\\tpersonal profile read\\t%%s\\n', Sys.getenv('PROBE_LABEL'), Sys.getpid(), 'user', 'yes'), file = Sys.getenv('PROBE_OUT'), append = TRUE)"),
             ".libPaths(strsplit(Sys.getenv('PROBE_OLD_LIBS'), .Platform$path.sep, fixed = TRUE)[[1L]])"), user)
if (case == "personal") Sys.setenv(R_PROFILE_USER = user)
if (case %in% c("none", "personal", "renviron")) Sys.setenv(PROBE_CASE = case)
Sys.setenv(R_PROFILE = file.path(probe_dir, "probe-libs-site.R"))
# the session as a person runs it: the new libraries first, the other version's behind; R_LIBS is not set by us
.libPaths(c(talk_lib, strsplit(old_libs, .Platform$path.sep, fixed = TRUE)[[1L]]))
suppressMessages(library(tflplanner))
cat("\n=== SESSION  case:", case, "\n")
cat("libPaths:", paste(.libPaths(), collapse = " | "), "\n")
cat("R_LIBS  :", Sys.getenv("R_LIBS"), "\n")
cat("tflplanner", format(utils::packageVersion("tflplanner")), find.package("tflplanner"), "\n")
home <- tempfile("probe-home"); dir.create(home)
options(tflplanner.home = home, tflplanner.check_updates = FALSE)
suppressMessages(setup_tflplanner(studies_root = file.path(home, "studies")))
s <- suppressMessages(create_sample_study(run = FALSE, home = home))
copy <- s$path
oid <- s$planner$outputs$output_id[1]
tfl <- asNamespace("tflplanner")
trig <- function(label, expr) {
  Sys.setenv(PROBE_LABEL = label)
  r <- tryCatch({ force(expr); "started" }, error = function(e) paste("not started:", conditionMessage(e)))
  if (!identical(r, "started")) cat(sprintf("%-24s %s\n", label, r))
}
trig("official run + programs", tflplanner::run_batch(s, "ard", only = oid, wait = FALSE))
trig("run_study",               tflplanner::run_study(s, output_id = oid, wait = FALSE))
trig("background review",       { w <- tfl$.review_bg_new(); tfl$.review_bg_start(w) })
trig("kit refresh",             tfl$.ai_kit_refresh_bg(s$path))
trig("programs' state",         tfl$.runs_state_bg_start(s))
trig("ZIP",                     tfl$.batch_zip_bg(file.path(s$path, "output")))
trig("check",                   tfl$.ai_api_check(s$path, "x"))
trig("send job",                { d <- tempfile("probe-send"); dir.create(d)
                                  saveRDS(list(options = list(), dev = NULL), file.path(d, "send-in.rds"))
                                  tfl$.ai_api_spawn(d, "send", "main", s$path) })
trig("preview: ready R",        { options(tflplanner.warm_r = TRUE); tfl$.pv_worker_start(s$path) })
trig("preview: script",         tfl$.run_rscript("library(rtfreporter); library(tflspec)", s$path, 60))
Sys.setenv(PROBE_LABEL = "waiting")
# (not started from here: combine_batch_reports() needs a batch; launcher.R and update.R are the update's: read, not run)

t0 <- Sys.time(); last <- 0L; still <- t0
repeat {
  n <- length(readLines(out, warn = FALSE))
  if (n != last) { last <- n; still <- Sys.time() }
  if ((n > 0L && difftime(Sys.time(), t0, units = "secs") > 30 && difftime(Sys.time(), still, units = "secs") > 25) ||
      difftime(Sys.time(), t0, units = "secs") > 300) break
  Sys.sleep(1)
}
d <- utils::read.delim(out, header = FALSE, sep = "\t", quote = "", stringsAsFactors = FALSE,
                       col.names = c("label", "pid", "who", "event", "value"))
mine <- normalizePath(talk_lib, "/")
olds <- normalizePath(strsplit(old_libs, .Platform$path.sep, fixed = TRUE)[[1L]], "/", FALSE)
where <- function(p) {
  if (is.na(p)) return("not loaded")
  p <- normalizePath(p, "/", FALSE)
  if (startsWith(p, paste0(mine, "/"))) "NEW"
  else if (any(startsWith(p, paste0(olds, "/")))) ".5 (WRONG)"
  else paste("other:", p)
}
if (nzchar(Sys.getenv("PROBE_RAW"))) file.copy(out, Sys.getenv("PROBE_RAW"), overwrite = TRUE)
cat("\n=== PROCESSES  (NEW = the install's library, .5 = the other version's)  case:", case, "\n")
cat(sprintf("%-24s %-14s %-12s %-12s %-12s %s\n", "started by", "runs", "tflplanner", "tflspec", "rtfreporter", "libPaths at start / personal profile"))
d <- d[d$label != "session" | d$event != "start" | TRUE, ]
for (key in unique(paste(d$label, d$pid, sep = "|"))) {
  r <- d[paste(d$label, d$pid, sep = "|") == key, , drop = FALSE]
  if (all(r$who == "user")) next
  get <- function(p) { v <- r$value[r$event == p]; if (length(v)) v[1L] else NA_character_ }
  lp <- r$value[r$event == "start"]
  pr <- any(r$event == "personal profile read") || any(d$pid == r$pid[1L] & d$event == "personal profile read")
  cat(sprintf("%-24s %-14s %-12s %-12s %-12s %s%s\n", r$label[1L], r$who[1L],
              where(get("tflplanner")), where(get("tflspec")), where(get("rtfreporter")),
              if (length(lp)) sub(paste0(mine, "/?"), "<new>/", gsub(paste0("(", paste(olds, collapse = "|"), ")"), ".5:\\1", lp[1L])) else "-",
              if (pr) "  [personal profile read]" else ""))
}
if (!nzchar(Sys.getenv("PROBE_KEEP"))) try(unlink(copy, recursive = TRUE), silent = TRUE)
