# ============================================================================
#  The decimals of each parameter (PARAMCD), for the ADaM summary
# ----------------------------------------------------------------------------
#  Counts and digits only: no record, no value goes into the summary.
#  Where a parameter's digits come from, in this order, and each one says so:
#    1. the define's value-level digits (`define`); a format `4.` without
#       digits is 0
#    2. a character result column (AVALC), when it holds numbers: the digits
#       as collected (`collected`)
#    3. the values of AVAL: `estimated`, with the share of the values that
#       this number of digits covers
#    4. else `not settled` (long decimals: a unit conversion or a mean; too
#       few values; none): never a number
# ============================================================================

# The decimals a number needs, 0 to `cap`; NA for more (a long decimal) and
# for what is no number.  The noise of floating point (0.1 + 0.2, 5.6 kept
# as 5.6000000000000005) is no decimal.
.ai_digits_of <- function(v, cap = 6L) {
  v <- suppressWarnings(as.numeric(v))
  out <- rep(NA_integer_, length(v))
  ok <- is.finite(v)
  tol <- 1e-10 * pmax(1, abs(v))
  for (d in 0:cap) {
    hit <- ok & is.na(out) & abs(v - round(v, d)) <= tol
    out[hit] <- d
  }
  out
}

# The decimals a character result shows, as it was written ("5.10" is 2);
# NA for what is not a plain number ("<0.5", "ND", "1E3")
.ai_digits_of_text <- function(x) {
  x <- trimws(as.character(x))
  num <- grepl("^[-+]?([0-9]+[.]?[0-9]*|[.][0-9]+)$", x)
  out <- rep(NA_integer_, length(x))
  out[num] <- ifelse(grepl("[.]", x[num]), nchar(sub("^[^.]*[.]", "", x[num])), 0L)
  out
}

# The least number of digits that cover `cover` of the values: list(digits,
# share, n).  `di` the decimals each value needs (NA: more than the cap);
# digits NA when no number up to the cap covers that many.
.ai_digits_pick <- function(di, cover = 0.95) {
  n <- length(di)
  if (!n) return(list(digits = NA_integer_, share = NA_real_, n = 0L))
  share <- 0
  for (d in 0:6) {
    share <- sum(!is.na(di) & di <= d) / n
    if (share >= cover) return(list(digits = d, share = share, n = n))
  }
  list(digits = NA_integer_, share = share, n = n)
}

# The parameters a define's where clause names, when it is only that:
# `PARAMCD == "BILI"`, `PARAMCD EQ 'BILI'`, `PARAMCD IN ("A", "B")`; NULL
# for anything else
.ai_digits_where <- function(w) {
  if (is.na(w) || !nzchar(w)) return(NULL)
  one <- regmatches(w, regexec("^\\s*PARAMCD\\s*(?:==|EQ)\\s*[\"']([^\"']+)[\"']\\s*$", w, perl = TRUE,
                               ignore.case = TRUE))[[1L]]
  if (length(one)) return(one[2L])
  many <- regmatches(w, regexec("^\\s*PARAMCD\\s*(?:IN|%in%)\\s*(?:c)?\\(([^)]*)\\)\\s*$", w, perl = TRUE,
                                ignore.case = TRUE))[[1L]]
  if (!length(many)) return(NULL)
  val <- trimws(strsplit(many[2L], ",", fixed = TRUE)[[1L]])
  val <- sub("^[\"'](.*)[\"']$", "\\1", val)
  val[nzchar(val)]
}

# The digits a define's entry gives: its `digits`, else the decimals of a
# numeric display format (`4.` is 0, `5.1` is 1); NA for neither (BEST12.,
# DATE9. say nothing).  The second is its text for the summary.
.ai_digits_define <- function(digits, format) {
  fmt <- if (is.na(format) || !nzchar(format)) NA_character_ else trimws(format)
  if (!is.na(digits)) return(list(digits = as.integer(digits), format = NA_character_))
  if (!is.na(fmt)) {
    m <- regmatches(fmt, regexec("^(?:F)?[0-9]+[.]([0-9]*)$", fmt, perl = TRUE, ignore.case = TRUE))[[1L]]
    if (length(m)) return(list(digits = if (nzchar(m[2L])) as.integer(m[2L]) else 0L, format = fmt))
  }
  list(digits = NA_integer_, format = NA_character_)
}

# The variable that tells a parameter's unit, when a PARAMCD has two: the
# first of these the dataset has with two values for it, else the PARAM text
.ai_digits_unit_vars <- c("AVALU", "PARAMU", "UNIT", "PARAM")

# The digits of each parameter of ONE data frame: its parameter column and the
# define's value-level entries in, a small table out -- one row a parameter
# (and unit): parameter, unit, digits (NA: not settled), source (define,
# collected, estimated, not settled), share (of the values the digits cover;
# estimated only), n (values), note (the define's format).  Nothing but
# counts and digits.  `vl`: the define's value-level entries of this
# dataset's value variable (tfl_ai_adam_summary()'s `value_level`).
.ai_param_digits <- function(d, vl = NULL, param = "PARAMCD", value = "AVAL", text = "AVALC") {
  empty <- data.frame(parameter = character(), unit = character(), digits = integer(),
                      source = character(), share = numeric(), n = integer(), note = character(),
                      stringsAsFactors = FALSE)
  if (!all(c(param, value) %in% names(d)) || !is.numeric(d[[value]])) return(empty)
  pc <- as.character(d[[param]])
  keep <- !is.na(pc) & nzchar(pc)
  pcs <- sort(unique(pc[keep]), method = "radix")
  avalc <- if (text %in% names(d)) as.character(d[[text]])
  def <- list()
  if (!is.null(vl) && nrow(vl)) {
    for (i in seq_len(nrow(vl))) {
      got <- .ai_digits_define(vl$digits[i], vl$format[i])
      if (is.na(got$digits)) next
      for (p in .ai_digits_where(vl$where[i])) if (is.null(def[[p]])) def[[p]] <- got
    }
  }
  out <- lapply(pcs, function(p) {
    i <- which(keep & pc == p)
    # (the same parameter in two units: each its own digits)
    unit <- rep(NA_character_, length(i))
    for (u in intersect(.ai_digits_unit_vars, names(d))) {
      val <- as.character(d[[u]][i])
      if (length(unique(val[!is.na(val)])) > 1L) { unit <- val; break }
    }
    do.call(rbind, lapply(sort(unique(unit), method = "radix", na.last = TRUE), function(u) {
      j <- i[if (is.na(u)) is.na(unit) else !is.na(unit) & unit == u]
      v <- d[[value]][j]
      v <- v[is.finite(v)]
      row <- list(parameter = p, unit = u, digits = NA_integer_, source = "not settled",
                  share = NA_real_, n = length(v), note = NA_character_)
      if (!is.null(def[[p]])) {
        row$digits <- def[[p]]$digits
        row$source <- "define"
        row$note <- def[[p]]$format
        return(as.data.frame(row, stringsAsFactors = FALSE))
      }
      if (!is.null(avalc)) {
        ch <- trimws(avalc[j])
        ch <- ch[!is.na(ch) & nzchar(ch)]
        di <- .ai_digits_of_text(ch)
        # (it holds numbers: nine in ten of what it says are plain numbers)
        if (length(ch) && sum(!is.na(di)) / length(ch) >= 0.9) {
          pick <- .ai_digits_pick(di[!is.na(di)])
          if (!is.na(pick$digits)) {
            row$digits <- pick$digits
            row$source <- "collected"
            return(as.data.frame(row, stringsAsFactors = FALSE))
          }
        }
      }
      # (a parameter with a handful of values says too little)
      if (length(v) >= 5L) {
        pick <- .ai_digits_pick(.ai_digits_of(v))
        row$share <- pick$share
        if (!is.na(pick$digits)) {
          row$digits <- pick$digits
          row$source <- "estimated"
        }
      }
      as.data.frame(row, stringsAsFactors = FALSE)
    }))
  })
  out <- do.call(rbind, out)
  if (is.null(out)) return(empty)
  rownames(out) <- NULL
  out
}

# The summary's digits: every dataset with PARAMCD and a numeric AVAL, the
# datasets' tables one under the other (dataset, variable first)
.ai_adam_digits <- function(x, vl = NULL) {
  rows <- lapply(names(x), function(ds) {
    vd <- if (!is.null(vl) && nrow(vl)) vl[toupper(vl$dataset) == ds & toupper(vl$variable) == "AVAL", , drop = FALSE]
    r <- .ai_param_digits(x[[ds]], vd)
    if (!nrow(r)) return(NULL)
    cbind(dataset = ds, variable = "AVAL", r, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) {
    out <- cbind(dataset = character(), variable = character(), .ai_param_digits(data.frame()),
                 stringsAsFactors = FALSE)
  }
  rownames(out) <- NULL
  out
}

# The text of one parameter: `HGB 0 (estimated, 98%)`, `BILI 1 (define)`,
# `ALT 0 (define, format 4.)`, `CHOL not settled (long decimals)`
.ai_digits_item <- function(r, define = "define") {
  name <- if (is.na(r$unit)) r$parameter else sprintf("%s [%s]", r$parameter, r$unit)
  if (identical(r$source, "define")) {
    return(sprintf("%s %d (%s%s)", name, r$digits, define,
                   if (!is.na(r$note)) paste0(", format ", r$note) else ""))
  }
  if (identical(r$source, "collected")) return(sprintf("%s %d (collected, AVALC)", name, r$digits))
  if (identical(r$source, "estimated")) {
    return(sprintf("%s %d (estimated, %d%%)", name, r$digits, floor(100 * r$share + 1e-9)))
  }
  why <- if (r$n == 0L) "no values" else if (r$n < 5L) "few values" else "long decimals"
  sprintf("%s not settled (%s)", name, why)
}

# The summary's section: one line a dataset; none when no dataset has
# parameters
.ai_digits_text <- function(dg, define = NULL) {
  if (is.null(dg) || !nrow(dg)) return(NULL)
  src <- define %||% "define"
  lines <- vapply(unique(dg$dataset), function(ds) {
    r <- dg[dg$dataset == ds, , drop = FALSE]
    paste0("- ", ds, " AVAL: ",
           paste(vapply(seq_len(nrow(r)), function(i) .ai_digits_item(r[i, , drop = FALSE], src), ""),
                 collapse = ", "))
  }, "")
  c("## Digits by parameter (AVAL)",
    "",
    paste0("The decimals each parameter shows, and where they come from: `", src, "` is the study's own ",
           "(a format `4.` without digits means 0); `collected` is the character result column as it ",
           "was written; `estimated` is a guess from the values, with the share of them that this number ",
           "of digits covers (confirm it); `not settled` has no number to give (long decimals, as of a ",
           "unit conversion or a mean, or too few values): ask."),
    "",
    lines,
    "")
}
