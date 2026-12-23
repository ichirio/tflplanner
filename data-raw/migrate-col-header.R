# Converts a study's reports from the old column-header keys to `col_header`.
#   Rscript data-raw/migrate-col-header.R <study folder>
# or, from R, source() it and call migrate_col_header(<study folder>).
# For each report whose template block still writes heading / value_header / post_header / group_header:
# the header tfl_col_header_auto() gives is taken, the old texts are put into its cells, and it is written as
# `col_header:` (nothing when it equals the automatic header); the old keys are removed.
migrate_col_header <- function(study) {
study <- normalizePath(study)
old_keys <- c("heading", "value_header", "post_header", "group_header")
strip <- function(lines) {
  out <- character(); skip <- FALSE
  for (l in lines) {
    if (grepl(paste0("^  (", paste(old_keys, collapse = "|"), "):"), l)) { skip <- TRUE; next }
    if (skip && grepl("^(    |\\t)", l)) next
    skip <- FALSE; out <- c(out, l)
  }
  out
}
qs <- function(x) paste0("\"", gsub("\n", "\\\\n", gsub("\"", "\\\\\"", gsub("\\\\", "\\\\\\\\", x))), "\"")
cell_yaml <- function(r) {
  f <- c("line", "cols", "span", "text", "align", "bold", "border_top", "border_bottom")
  parts <- character()
  for (k in f) if (!is.na(r[[k]])) parts <- c(parts, paste0(k, ": ", qs(r[[k]])))
  paste0("    - {", paste(parts, collapse = ", "), "}")
}
norm <- function(d) { d <- d[order(as.integer(d$line), seq_len(nrow(d))), , drop = FALSE]; d$line <- as.character(as.integer(d$line)); rownames(d) <- NULL; d }
changed <- character()
for (f in list.files(file.path(study, "spec/outputs"), pattern = "\\.yml$", full.names = TRUE)) {
  lines <- readLines(f, warn = FALSE)
  tb <- yaml::yaml.load(paste(lines, collapse = "\n"))$template
  if (!is.list(tb) || !any(old_keys %in% names(tb))) next
  rest <- strip(lines)
  tmp <- tempfile(fileext = ".yml"); writeLines(rest, tmp)
  auto <- as.data.frame(tflspec::tfl_col_header_auto(tmp, study = study), stringsAsFactors = FALSE)
  attributes(auto)[c("lines", "keys")] <- NULL
  new <- auto
  rl <- which(new$cols == "row_label" & as.integer(new$line) == max(as.integer(new$line[new$cols == "row_label"])))
  if (!is.null(tb$heading)) new$text[rl[1]] <- paste(unlist(tb$heading), collapse = "\n")
  vals_each <- which(new$cols == ".values" & !is.na(new$span) & new$span == "each")
  for (k in c("value_header", "post_header")) if (!is.null(tb[[k]])) new$text[vals_each] <- as.character(tb[[k]])
  if (!is.null(tb$group_header)) {
    g <- which(new$cols == ".values" & !is.na(new$span) & new$span != "each")
    if (length(g)) new$text[g[1]] <- as.character(tb$group_header)
  }
  same <- identical(norm(new), norm(auto))
  top <- grep("^[a-z_]+:", rest)
  ins <- top[top > grep("^template:", rest)[1]][1]
  block <- if (same) character() else c("  col_header:", vapply(seq_len(nrow(new)), function(i) cell_yaml(new[i, ]), ""))
  out <- if (length(block)) append(rest, block, after = ins - 1L) else rest
  writeLines(out, f)
  cat(basename(f), if (same) ": old texts = the automatic header, nothing written\n" else ": col_header written\n")
  changed <- c(changed, sub("\\.yml$", "", basename(f)))
}
invisible(changed)
}
if (sys.nframe() == 0L) {
  suppressMessages(library(tflspec))
  migrate_col_header(commandArgs(TRUE)[1])
}
