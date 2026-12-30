# Hand check of step 7's save on Windows. Fictional study only.
W <- normalizePath(Sys.getenv("HAND_W"), "/", mustWork = TRUE); dir.create(file.path(W, "home"), FALSE)
options(tflplanner.home = file.path(W, "home/h"), warn = 1)
ns <- asNamespace("tflplanner"); g <- function(n) get(n, ns)
cat(find.package("tflplanner"), "\n")
say <- function(...) cat(format(Sys.time(), "%H:%M:%S"), ..., "\n")
ok <- function(what, x) say(if (isTRUE(x)) "OK  " else "FAIL", what)
suppressMessages(tflplanner::setup_tflplanner(home = file.path(W, "home/h")))
root <- file.path(W, "home", "\u8a66\u9a13 \u30d5\u30a9\u30eb\u30c0")   # Japanese letters and a space
dir.create(root, showWarnings = FALSE)
s <- suppressMessages(tflplanner::create_sample_study(root = root, run = FALSE)); id0 <- s$meta$study_id
say("study at", enc2utf8(s$path))
op <- function() suppressMessages(tflplanner::open_study(s$path))
sums <- function() { f <- file.path(s$path, g(".save_files_now")(s$path)); tools::md5sum(f) }
sv <- function(x) { t <- system.time(r <- tryCatch(suppressMessages(g(".save_study")(x, tflplanner::tflplanner_home(), hold = TRUE)), error = function(e) e))[[3]]; say(sprintf("save %.2f s", t)); r }
x <- op(); invisible(sv(x)); a <- sums()
r <- sv(op()); ok("a save without an edit rewrites nothing", identical(a, sums()))
id <- grep("14-1-3|14[.]1[.]3", s$planner$outputs$output_id, value = TRUE)[1]; if (is.na(id)) id <- s$planner$outputs$output_id[1]
yml <- file.path(s$path, "spec", "outputs", paste0(id, ".yml")); prog <- file.path(s$path, g("study_layout")()[["programs_tfl"]], g("report_info")(s$planner, id)$program)
stopifnot(file.exists(yml), file.exists(prog)); say("report", id)
edit <- function(x, txt) { o <- g(".spec_now")(x$planner)$outputs[[id]]; o$note <- txt; x$planner <- g(".spec_set_output")(x$planner, id, o); x }
back <- function() g(".spec_now")(op()$planner)$outputs[[id]]$note
r <- sv(edit(op(), "\u6ce8\u8a18 1")); ok("an edit is saved and read back (path with Japanese and a space)", !inherits(r, "error") && identical(back(), "\u6ce8\u8a18 1"))
b <- sums(); ok("only few files changed", { ch <- names(b)[!names(b) %in% names(a) | b != a[names(b)]]; cat(paste0("   ", basename(ch), "\n"), sep = ""); length(ch) < 6 })
# a handle as another program holds it: share = Read (Word, Excel) or None
hold <- function(f, share) {
  flag <- tempfile(); go <- tempfile()
  p <- processx::process$new("pwsh", c("-NoProfile", "-File", file.path(W, "hold.ps1"), normalizePath(f, "\\"), share, flag, go), cleanup = TRUE)
  t0 <- Sys.time(); while (!file.exists(flag)) { if (Sys.time() - t0 > 40) stop("no lock: ", p$get_exit_status()); Sys.sleep(0.2) }
  list(end = function() { file.create(go); p$wait(15000); if (p$is_alive()) p$kill() })
}
`%||%` <- function(a, b) if (is.null(a)) b else a
rtf <- file.path(s$path, g("study_layout")()[["output"]] %||% "output", "hand.rtf")
rtfs <- list.files(s$path, "[.]rtf$", recursive = TRUE, full.names = TRUE)
if (!length(rtfs)) { dir.create(dirname(rtf), FALSE, TRUE); writeLines("{\\rtf1 x}", rtf); rtfs <- rtf }
h <- hold(rtfs[1], "Read"); r <- sv(edit(op(), "n2")); h$end()
ok("an RTF held as Word holds it: the save goes through", !inherits(r, "error") && identical(back(), "n2"))
for (f in c(yml, prog, file.path(s$path, "study.yml"))) for (share in c("Read", "None")) {
  b <- sums(); was <- back(); txt <- paste("n", basename(f), share)
  y <- edit(op(), txt); h <- hold(f, share); r <- sv(y); h$end()
  if (inherits(r, "error")) {
    cat("   said:", conditionMessage(r), "\n")
    ok(paste(basename(f), share, "refused: every file as before"), identical(b, sums()))
    r <- sv(y); ok("   let go: the same edit is saved", !inherits(r, "error") && identical(back(), txt))
  } else {
    if (length(r$held$why)) cat("   held:", unlist(r$held$why), "\n")
    now <- back()
    ok(paste(basename(f), share, "went through: saved, or said as held"), identical(now, txt) || (length(r$held$why) && identical(now, was)))
    if (!identical(now, txt)) { r <- sv(y); ok("   let go: the same edit is saved", identical(back(), txt)) }
  }
}
z <- sums(); r <- sv(op()); ok("at the end a save without an edit rewrites nothing", identical(z, sums())); say("done")
