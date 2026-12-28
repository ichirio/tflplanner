# The example study with the demographics request's draft, its AGE analysis
# given a condition that reads the environment
ra_study <- function(root, where = 'nchar(Sys.getenv(\"HOME\")) > 0') {
  ad <- file.path(root, "adam")
  dir.create(ad, recursive = TRUE)
  for (x in c("adsl", "adae", "adrs", "adlb", "adtte")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)), file.path(ad, paste0(x, ".xpt")))
  }
  d <- file.path(root, "study")
  copy_init_series(d)
  tfl_ai_prepare(unit = "toc", d, system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner"),
                 adam = normalizePath(ad, winslash = "/"), quiet = TRUE, size = 3L)
  invisible(tfl_ai_migrate(d))
  ai_drafts_from_fixtures(d, only = "demographics-1")
  f <- file.path(d, "ai", "spec", "outputs", "T-14-1-1.yml")
  y <- paste(readLines(f, encoding = "UTF-8"), collapse = "\n")
  y2 <- sub("  - id: AGE\n    method: continuous\n",
            sprintf("  - id: AGE\n    method: continuous\n    where: !r '%s'\n", where),
            y, fixed = TRUE)
  stopifnot(!identical(y, y2))
  writeLines(y2, f, useBytes = TRUE)
  d
}
