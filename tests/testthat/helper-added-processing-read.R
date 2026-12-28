# The readers of tflspec's helper-added-processing.R, word for word: what a case's
# `plain` and `read` are worked out with.

# an RTF's rows of cells, as text (the page's lines with the run's time or the program left out)
ap_rows <- function(f) {
  if (!file.exists(f)) return(NULL)
  s <- paste(readLines(f, warn = FALSE), collapse = "\n")
  rows <- regmatches(s, gregexpr("\\\\trowd[\\s\\S]*?\\\\row\\b", s, perl = TRUE))[[1L]]
  x <- lapply(rows, function(r) {
    x <- strsplit(r, "\\\\cell(?![a-z])", perl = TRUE)[[1L]]
    x <- gsub("\\\\line|\\\\u-?[0-9]+ ?\\??", " ", x)
    x <- trimws(gsub("\\s+", " ", gsub("[{}]", " ", gsub("\\\\'[0-9a-f]{2}|\\\\~|\\\\[a-z]+-?[0-9]* ?", " ", x))))
    x[-length(x)]
  })
  Filter(function(r) !any(grepl("Generated on|programs/", r)), x)
}

# what a case's `read` finds the numbers with, in the result `r`
ap_reader <- function(r) {
  chr <- function(v) vapply(v, function(y) paste(unlist(y), collapse = "/"), "")
  rows <- function(id, stat, variable = NULL) {
    a <- as.data.frame(r$ard)
    a[(if (is.null(id)) !a$analysis_id %in% "BIGN" else a$analysis_id %in% id) & a$stat_name %in% stat &
        (if (is.null(variable)) TRUE else chr(a$variable) %in% variable), , drop = FALSE]
  }
  e <- new.env(parent = globalenv())
  e$arms <- c("Drug X", "Control")
  # an analysis's statistic, named by its groups (the arm) and the variable's level
  e$ard <- function(id, stat, variable = NULL) {
    a <- rows(id, stat, variable)
    n <- identical(id, "BIGN")
    arm <- if (n || !"group1_level" %in% names(a)) "" else chr(a$group1_level)
    lv <- chr(a$variable_level)
    one <- length(unique(lv)) == 1L && !n
    stats::setNames(suppressWarnings(as.numeric(unlist(a$stat))), trimws(paste(arm, if (one) "" else lv)))
  }
  e$arm_of <- function(id, stat, variable = NULL) unname(chr(rows(id, stat, variable)$group1_level))
  e$level_of <- function(id, stat, variable = NULL, group = FALSE) {
    a <- rows(id, stat, variable)
    unname(if (group) chr(a$group3_level %||% a$group2_level) else chr(a$variable_level))
  }
  # (the Total's rows have no arm)
  e$nona <- function(x) ifelse(is.na(x) | x %in% c("NA", "NULL"), "", x)
  e$nonzero <- function(x) x[x != 0]
  e$by_arm <- function(x) x[grepl("^(Drug X|Control)( |$)", names(x))]
  # the printed table: the cells of the row of a label; the N of the columns' heads
  e$cells <- function(label) {
    hit <- Filter(function(x) length(x) > 1L && identical(x[1L], label), r$rows)
    if (length(hit)) hit[[1L]][-1L] else NA_character_
  }
  e$heads <- function() {
    h <- unlist(Filter(function(x) any(grepl("N ?=", x)), r$rows)[1L])
    sub("^.*N ?= ?([0-9]+).*$", "\\1", h[grepl("N ?=", h)])
  }
  e$pct <- function(x) sub("%", "", gsub("\\( +", "(", x), fixed = TRUE)
  # the listing's lines of a subject
  e$lines <- function() {
    x <- Filter(function(x) grepl("^XYZ|^DMY|-[0-9]{3,}$", x[1L]), r$rows)
    vapply(x, function(v) trimws(gsub(" +", " ", paste(v, collapse = " "))), "")
  }
  # the data a layer of the figure draws (a number, or the PARAMCD of its records)
  e$drawn <- function(i) {
    p <- r$content
    if (is.null(p)) stop("no figure")
    ds <- lapply(p$layers, function(l) if (is.data.frame(l$data)) l$data else p$data)
    if (is.character(i)) i <- which(vapply(ds, function(x) is.data.frame(x) && all(x[["PARAMCD"]] %in% i) && length(x[["PARAMCD"]]) > 0L, NA))[1L]
    as.data.frame(ds[[i]])
  }
  e$km <- function() {
    f <- r$content$data
    at0 <- f[f$time == 0, ]
    c(stats::setNames(as.numeric(sub("^.*N ?= ?([0-9]+).*$", "\\1", r$legend)), paste("N", names(r$legend))),
      stats::setNames(at0$n.risk, paste("risk", at0$strata)), surv = sum(f$estimate[f$time > 0]))
  }
  e
}

ap_plain <- function(case, adam) {
  e <- list2env(adam, parent = asNamespace("dplyr"))
  e$kv <- function(k, v) stats::setNames(v, trimws(k))
  e$sd <- stats::sd; e$median <- stats::median; e$IQR <- stats::IQR; e$setNames <- stats::setNames
  eval(parse(text = case$plain), e)
}

# the numbers of a result, or why there are none
ap_read <- function(case, r) {
  if (!is.null(r$error)) return(paste("stops:", r$error))
  tryCatch(eval(parse(text = case$read), new.env(parent = ap_reader(r))), error = function(e) paste("not read:", conditionMessage(e)))
}

ap_say <- function(x) paste(utils::head(paste(names(x), unlist(x), sep = " = "), 12L), collapse = "; ")

ap_same <- function(x, y) {
  if (!is.null(names(x)) && !is.null(names(y))) {
    x <- x[order(names(x), method = "radix")]
    y <- y[order(names(y), method = "radix")]
  }
  num <- function(v) if (is.character(v) && !anyNA(suppressWarnings(as.numeric(v)))) stats::setNames(as.numeric(v), names(v)) else v
  isTRUE(all.equal(num(x), num(y), tolerance = 1e-6))
}

# the names of a figure's legend, as its colour scale writes them
ap_legend <- function(p) {
  s <- Filter(function(s) "colour" %in% s$aesthetics, p$scales$scales)
  x <- c("Drug X", "Control")
  if (length(s) && is.function(s[[1L]]$labels)) stats::setNames(s[[1L]]$labels(x), x)
}
