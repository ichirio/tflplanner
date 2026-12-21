# ============================================================================
#  The TOC / SHELL workbook as text for an AI chat
# ----------------------------------------------------------------------------
#  A company's TOC and shells come in its own layout: a TOC sheet, a sheet a
#  shell (or several shells in one sheet), titles in merged cells, the stub
#  indented by the cell's alignment.  Nothing here knows that layout.  The
#  workbook is read as what it is -- an .xlsx is a zip of XML -- and every
#  non-empty cell is written in reading order with its place (`B3`, a merged
#  range `A1:E1`), the sheet's name kept, so the assistant sees the shell as
#  a person does.  Only base R (utils::unzip, regular expressions): the
#  XML of an .xlsx is machine-written and regular, and openxlsx / readxl
#  neither keep a cell's place nor its indent.
#
#    tfl_ai_read_shell()   the workbook as text, all of it or some outputs
#    tfl_ai_batches()      its tables in batches of one family each
# ============================================================================

# The characters the text holds at most, by default (about 10k tokens).
.ai_shell_max_chars <- 40000L

# The longest cell text written (the rest is cut, with an ellipsis).
.ai_shell_max_cell <- 300L

#' A TOC / SHELL workbook as text for an AI chat
#'
#' Reads a company's TOC and shells from one Excel workbook without knowing
#' its layout and writes them as compact text an AI chat reads: every sheet
#' (its name kept), its non-empty cells in reading order -- row by row, left
#' to right -- each with its column letter, a merged cell once with its range
#' (`A1:E1=...`), a cell's indent (the alignment's indent level) as two
#' spaces a level, a line break inside a cell as `\n`.  Nothing is sent
#' anywhere: paste the text into the chat, or attach the workbook itself
#' when the chat reads Excel.
#'
#' The report numbers are found as they are written -- `T-14-1-1`,
#' `Table 14.1.1`, `14.1.1`, `F14.2.1` -- and matched whatever the
#' punctuation (`T-14-1-1` is `Table 14.1.1`; full-width digits too).  The
#' TOC is the sheet named like one (TOC, contents, index, list, the Japanese
#' words for them ...) that lists report numbers, or else the sheet listing
#' the most report numbers; a header cell saying title (Title, Output
#' Title, or the Japanese words for it) above the first report names the
#' title column.  A shell is a sheet named by its report's number, or
#' the rows of a sheet from the row that names its number to the row before
#' the next number.
#'
#' * `outputs`: only these reports -- the TOC's header rows and the reports'
#'   rows, and each report's shell.
#' * `sheets`: only these sheets, whole.
#'
#' @param path The workbook (`.xlsx` or `.xlsm`).
#' @param outputs Report numbers to keep (as the workbook or your TOC writes
#'   them); `NULL` for all.
#' @param sheets Sheet names (or positions) to keep whole; `NULL` for all.
#'   With `outputs` too, the sheets are added to the reports' parts.
#' @param toc_sheet The TOC sheet's name, when the guess is wrong; `NA` for
#'   none.
#' @param max_chars The text's length at most; the rest is cut and the text
#'   says so (pick fewer `outputs`).
#' @param file A file to write the text to (UTF-8), or `NULL`.
#' @param toc_cols The TOC's columns by their role, when its headers do not
#'   say them: a named character vector (or list) of a header's text or a
#'   column's letter -- `output_id` (the report's number), `shell` (its
#'   shell's number: the sheet's name), `title` (one column or more, joined
#'   with " / "), `population`, `program`, `file`.  `NULL` (default): the
#'   headers' words say them (Output No, Shell, Title, Population ...);
#'   with none, of two columns of report numbers the shell's is the one
#'   whose numbers name sheets.
#' @param shells Workbooks of shells apart from the TOC's (`path`): their
#'   sheets join the TOC workbook's -- a sheet named as one already there
#'   becomes `"<sheet> [<workbook>]"` -- and each report's shell is looked
#'   for in all of them.  The TOC is `path`'s.  The text has a part a
#'   workbook.
#' @param sheet_roles Sheets' roles over the guess: a named character
#'   vector, a sheet's role each -- `"toc"`, `"shell"`, `"other"`
#'   (`c("Topline TOC" = "other")`).  The guess: every sheet named like a
#'   TOC (TOC, contents, index, list, the Japanese words; Topline_TOC too)
#'   a TOC; a sheet of content (5 cells or more, or one that names a report
#'   number) a shell; the rest other.
#' @return A `tfl_ai_shell`: a list with `text` (one string), `toc` (a data
#'   frame, one row a TOC item -- of every TOC sheet, an item once:
#'   `output_id` (its number as written), `key`, `type`, `title`, `text` --
#'   the row's text -- `sheet`, `row`, `toc_sheets` (the TOC sheets listing
#'   it), `batches` (the named batches the item is in, ` | ` between them,
#'   `NA` for none: a second TOC sheet named for a batch -- `TOC_topline`
#'   lists the topline reports -- or a TOC column of marks under the
#'   batch's name -- `Topline` with an `x` on each; written to
#'   `spec/toc.yml` as the item's `sets`), `shell_id` and `shell_key` -- its shell's number as the TOC writes
#'   it, the item's own when the TOC names none -- `population`, `program`,
#'   `file`, `info` -- the row's other cells, "header: value; ..." --,
#'   `sheets` (the shell sheets it is a candidate of, the best first; `NA`:
#'   no shell found) and `shell` (the best)), `shells` (a row a shell
#'   sheet: `sheet`, `numbers_in_sheet`, `title_in_sheet`, `candidates` --
#'   its TOC items, "id (clues)" -- and `guessed`: no number and no
#'   candidate, a shell by its content alone), `roles` (each sheet's),
#'   `sheets` (`sheet`,
#'   `role` -- `toc`, `shell` or `other` -- `rows`, `cells`, `hidden`),
#'   `cells` (every non-empty cell: `sheet`, `row`, `col`, `ref`, `text`),
#'   `outputs` (the reports kept), `truncated`, `path` and `args` (the
#'   `toc_sheet` and `sheets` given: [tfl_ai_context()] reads each request's
#'   reports with them again).  `format()` gives the text; `print()` a
#'   summary, and what to pass when no TOC or a report's shell was found.
#' @seealso [tfl_ai_batches()] to split the TOC into requests,
#'   [tfl_ai_adam_summary()], [tfl_ai_context()] (`shell =`).
#' @examples
#' f <- system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner")
#' x <- tfl_ai_read_shell(f)
#' x
#' x$toc[c("output_id", "title", "shell")]
#' cat(substr(format(tfl_ai_read_shell(f, outputs = "T-14-1-1")), 1, 900))
#' @export
tfl_ai_read_shell <- function(path, outputs = NULL, sheets = NULL,
                              toc_sheet = NULL, max_chars = .ai_shell_max_chars,
                              file = NULL, shells = NULL, toc_cols = NULL,
                              sheet_roles = NULL) {
  fn <- "tfl_ai_read_shell()"
  if (!is.character(path) || length(path) != 1L || !file.exists(path)) {
    tflspec::.ard_stop(sprintf(paste0("%s: no file %s in %s; give the workbook's path from that ",
                             "folder, or its full path."), fn, sQuote(path, FALSE),
                      sQuote(getwd(), FALSE)))
  }
  wb <- .xl_read(path, fn)
  cells <- wb$cells
  info <- wb$sheets
  info$book <- basename(path)
  info$book_path <- normalizePath(path, winslash = "/")
  info$name <- info$sheet
  # the shells in workbooks of their own: their sheets join the TOC's (a
  # sheet's name another has already: "<sheet> [<book>]")
  for (f in shells %||% character()) {
    if (!is.character(f) || length(f) != 1L || !file.exists(f)) {
      tflspec::.ard_stop(sprintf("%s: `shells`: no file %s.", fn, sQuote(f, FALSE)))
    }
    w <- .xl_read(f, fn)
    s <- w$sheets
    s$name <- s$sheet
    new <- ifelse(s$sheet %in% info$sheet, sprintf("%s [%s]", s$sheet, basename(f)), s$sheet)
    w$cells$sheet <- new[match(w$cells$sheet, s$sheet)]
    s$sheet <- new
    s$book <- basename(f)
    s$book_path <- normalizePath(f, winslash = "/")
    info <- rbind(info, s)
    cells <- rbind(cells, w$cells)
  }
  # each sheet's role: the TOC sheets (every one named so), the shells
  # (the sheets of content), the rest; sheet_roles over them
  roles <- .ai_sheet_roles(info, cells, toc_sheet, sheet_roles, fn)
  toc_name <- names(roles)[roles == "toc"]
  sheet_keys <- vapply(.ai_ids_in(setdiff(info$sheet, toc_name)),
                       function(z) if (nrow(z)) z$key[1L] else NA_character_, "")
  # the TOC items, of every TOC an item once; each shell sheet's
  # candidates among them, and each item's sheets (none: no shell found)
  toc <- .ai_toc_items(cells, toc_name, toc_cols, sheet_keys[!is.na(sheet_keys)])
  ss <- .ai_shell_sheets(info, cells, roles, toc)
  toc <- ss$toc
  toc$shell <- sub(" [|] .*$", "", toc$sheets)
  info$role <- unname(roles[info$sheet])
  # the workbook each report's shell is in (its TOC's when none was found)
  toc$book <- info$book[match(toc$shell, info$sheet)]
  toc$book[is.na(toc$book)] <- info$book[1L]
  keep <- .ai_shell_keep(cells, info, toc, toc_name, outputs, sheets, fn)
  books <- unique(info$book_path)
  text <- .ai_shell_join(info, keep)
  truncated <- FALSE
  if (is.numeric(max_chars) && length(max_chars) == 1L && nchar(text) > max_chars) {
    cut <- max(which(cumsum(nchar(strsplit(text, "\n", fixed = TRUE)[[1L]]) + 1L) <= max_chars),
               1L)
    lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
    text <- paste(c(lines[seq_len(cut)], "", sprintf(paste0(
      "[... cut at %d characters of %d: pick fewer reports ",
      "(tfl_ai_read_shell(outputs = ...)) or sheets]"), max_chars, nchar(text))),
      collapse = "\n")
    truncated <- TRUE
  }
  out <- structure(list(
    text = text, toc = toc, shells = ss$shells, cand = ss$cand, roles = roles,
    info = info, first_rows = attr(toc, "first_rows"),
    sheets = info[intersect(c("sheet", "role", "rows", "cells", "hidden", "book", "name", "widths"),
                         names(info))],
    cells = cells, outputs = keep$outputs, truncated = truncated,
    path = normalizePath(path, winslash = "/"),
    books = data.frame(book = unique(info$book), path = books,
                       role = c("toc", rep("shells", length(books) - 1L)),
                       stringsAsFactors = FALSE),
    # what a request's own read of the workbook passes again
    args = list(toc_sheet = toc_sheet, sheets = sheets, shells = shells, toc_cols = toc_cols,
                sheet_roles = sheet_roles)
  ), class = "tfl_ai_shell")
  if (!is.null(file)) tflspec::.write_text_utf8(text, file)
  out
}

#' @export
format.tfl_ai_shell <- function(x, ...) x$text

#' @export
print.tfl_ai_shell <- function(x, ...) {
  cat(sprintf("<tfl_ai_shell: %s>\n", basename(x$path)))
  s <- x$sheets
  if (length(x$books$book) > 1L) {
    cat(sprintf("%d workbooks: %s (the TOC), %s\n", nrow(x$books), x$books$book[1L],
                paste(x$books$book[-1L], collapse = ", ")))
  }
  cat(sprintf("%d sheet(s): %s\n", nrow(s),
              paste(sprintf("%s (%s)", s$sheet, s$role), collapse = ", ")))
  cat(sprintf("%d report(s) in the TOC, %d with a shell found\n",
              nrow(x$toc), sum(!is.na(x$toc$shell))))
  if (length(x$outputs)) {
    cat(sprintf("kept: %s\n", paste(x$outputs, collapse = ", ")))
  }
  cat(sprintf("text: %d characters%s; format(x) gives it\n", nchar(x$text),
              if (isTRUE(x$truncated)) " (cut)" else ""))
  hint <- .ai_shell_hint(x)
  if (length(hint)) cat(paste0("Next: ", hint, "\n"), sep = "")
  invisible(x)
}

# What to pass when the guess missed: no TOC, or reports with no shell.
.ai_shell_hint <- function(x) {
  file <- basename(x$path)
  others <- x$sheets$sheet[x$sheets$role != "toc"]
  q <- function(v) paste0("\"", v, "\"")
  if (!nrow(x$toc)) {
    return(sprintf(paste0("no TOC found: name the TOC sheet, ",
                          "tfl_ai_read_shell(\"%s\", toc_sheet = %s) (the sheets: %s)."),
                   file, q(x$sheets$sheet[1L]), paste(q(x$sheets$sheet), collapse = ", ")))
  }
  miss <- x$toc$output_id[is.na(x$toc$shell)]
  if (!length(miss)) return(character())
  # (the shell sheets first: the TOC items no sheet chose have a request of
  # their own; a sheet's role a person changes with sheet_roles)
  if (!is.null(x$shells)) {
    return(sprintf(paste0("%d TOC item(s) with no shell found (%s): they are asked for in one ",
                          "request of their own; a sheet the guess missed: ",
                          "tfl_ai_read_shell(\"%s\", sheet_roles = c(\"<sheet>\" = \"shell\"))."),
                   length(miss), paste(utils::head(miss, 8L), collapse = ", "), file))
  }
  cand <- setdiff(others, x$toc$shell)
  sprintf(paste0("no shell found for %d report(s) (%s): add the sheets that hold them, ",
                 "tfl_ai_read_shell(\"%s\", sheets = c(%s)); their requests then ",
                 "carry those sheets whole."),
          length(miss), paste(utils::head(miss, 8L), collapse = ", "), file,
          paste(q(utils::head(if (length(cand)) cand else others, 5L)), collapse = ", "))
}

# ---- the workbook's XML ------------------------------------------------------
#  Every pattern that spans text is `(?s)`: a cell's text may hold a line
#  break ("Placebo\n(N=xx)", Alt+Enter in Excel), and without it the string
#  item is missed and every later shared string shifts by one.

# A member of the zip as one UTF-8 string ("" when it is not there).
.xl_member <- function(path, member, members) {
  if (!member %in% members) return("")
  con <- unz(path, member, open = "rb")
  on.exit(close(con), add = TRUE)
  raw <- readBin(con, "raw", n = 1e9)
  x <- rawToChar(raw)
  Encoding(x) <- "UTF-8"
  x
}

# The attribute `name` of each tag in `tags` (NA when absent).
.xl_attr <- function(tags, name) {
  re <- sprintf("\\s%s=\"([^\"]*)\"", name)
  m <- regmatches(tags, regexec(re, tags))
  v <- vapply(m, function(z) if (length(z) == 2L) z[2L] else NA_character_, "")
  ok <- !is.na(v)
  v[ok] <- .xl_unescape(v[ok])
  v
}

.xl_unescape <- function(x) {
  if (!length(x)) return(x)
  esc <- grepl("&", x, fixed = TRUE) | grepl("_x000", x, fixed = TRUE)
  if (!any(esc, na.rm = TRUE)) return(x)
  if (!all(esc, na.rm = TRUE)) {
    w <- which(esc)
    x[w] <- .xl_unescape(x[w])
    return(x)
  }
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  x <- gsub("&apos;", "'", x, fixed = TRUE)
  num <- function(x, re, base) {
    while (any(grepl(re, x, perl = TRUE))) {
      m <- regmatches(x, regexpr(re, x, perl = TRUE))
      for (e in unique(m)) {
        code <- strtoi(sub(re, "\\1", e, perl = TRUE), base)
        x <- gsub(e, if (is.na(code)) "" else intToUtf8(code), x, fixed = TRUE)
      }
    }
    x
  }
  x <- num(x, "&#([0-9]+);", 10L)
  x <- num(x, "&#[xX]([0-9a-fA-F]+);", 16L)
  x <- gsub("_x000[dD]_", "", x)
  gsub("&amp;", "&", x, fixed = TRUE)
}

# The text of a string item (<si> or <is>): its <t> runs, without the
# phonetic runs (<rPh>) Japanese Excel keeps beside the text.
.xl_si_text <- function(x) {
  x <- gsub("(?s)<rPh\\b.*?</rPh>", "", x, perl = TRUE)
  t <- regmatches(x, gregexpr("(?s)<t(\\s[^>]*)?>.*?</t>", x, perl = TRUE))
  vapply(t, function(z) {
    .xl_unescape(paste(sub("(?s)^<t(\\s[^>]*)?>(.*)</t>$", "\\2", z, perl = TRUE),
                       collapse = ""))
  }, "")
}

# The column number of a letter (A = 1, AA = 27).
.xl_col_num <- function(letters) {
  vapply(toupper(letters), function(l) {
    d <- utf8ToInt(l) - 64L
    as.integer(sum(d * 26L^rev(seq_along(d) - 1L)))
  }, 1L, USE.NAMES = FALSE)
}

.xl_col_letter <- function(n) {
  vapply(n, function(k) {
    s <- ""
    while (k > 0L) {
      r <- (k - 1L) %% 26L
      s <- paste0(LETTERS[r + 1L], s)
      k <- (k - 1L) %/% 26L
    }
    s
  }, "")
}

# The workbook: its sheets (sheet, hidden, member) and every non-empty cell
# (sheet, row, col, ref, text: a merged cell once, with its range).
.xl_read <- function(path, fn) {
  members <- tryCatch(utils::unzip(path, list = TRUE)$Name, error = function(e) NULL)
  if (is.null(members) || !"xl/workbook.xml" %in% members) {
    tflspec::.ard_stop(sprintf(paste0(
      "%s: %s is not an .xlsx workbook (an old .xls: save it as .xlsx in ",
      "Excel first)."), fn, sQuote(basename(path), FALSE)))
  }
  wbx <- .xl_member(path, "xl/workbook.xml", members)
  st <- regmatches(wbx, gregexpr("<sheet\\s[^>]*>", wbx, perl = TRUE))[[1L]]
  rels <- .xl_member(path, "xl/_rels/workbook.xml.rels", members)
  rl <- regmatches(rels, gregexpr("<Relationship\\s[^>]*>", rels, perl = TRUE))[[1L]]
  target <- stats::setNames(.xl_attr(rl, "Target"), .xl_attr(rl, "Id"))
  rid <- .xl_attr(st, "r:id")
  member <- unname(target[rid])
  member <- ifelse(startsWith(member, "/"), substring(member, 2L), paste0("xl/", member))
  info <- data.frame(sheet = .xl_attr(st, "name"),
                     hidden = !is.na(.xl_attr(st, "state")) & .xl_attr(st, "state") != "visible",
                     member = member, stringsAsFactors = FALSE)
  info <- info[grepl("worksheets/", info$member, fixed = TRUE) & info$member %in% members, ,
               drop = FALSE]
  sst <- .xl_member(path, "xl/sharedStrings.xml", members)
  shared <- .xl_si_text(regmatches(sst, gregexpr("(?s)<si>.*?</si>|<si/>", sst, perl = TRUE))[[1L]])
  indent <- .xl_indents(.xl_member(path, "xl/styles.xml", members))
  xml <- lapply(info$member, function(m) .xl_member(path, m, members))
  cells <- lapply(seq_len(nrow(info)), function(i) {
    .xl_sheet_cells(xml[[i]], info$sheet[i], shared, indent)
  })
  cells <- do.call(rbind, c(list(.xl_no_cells()), cells))
  # each sheet's column widths, as Excel keeps them (characters)
  info$widths <- I(lapply(seq_len(nrow(info)), function(i) {
    .xl_col_widths(xml[[i]], max(c(0L, cells$col[cells$sheet == info$sheet[i]])))
  }))
  info$rows <- vapply(info$sheet, function(s) length(unique(cells$row[cells$sheet == s])), 1L)
  info$cells <- vapply(info$sheet, function(s) sum(cells$sheet == s), 1L)
  rownames(info) <- NULL
  list(sheets = info, cells = cells)
}

# A sheet's column widths (Excel's, in characters of its default font),
# columns 1 to n: its <col> entry's width or the sheet's default (Excel's
# own 8.43 when the sheet says none); a hidden column 0
.xl_col_widths <- function(x, n) {
  fmt <- regmatches(x, regexpr("<sheetFormatPr\\b[^>]*>", x, perl = TRUE))
  def <- if (length(fmt)) suppressWarnings(as.numeric(.xl_attr(fmt, "defaultColWidth"))) else NA
  if (is.na(def)) def <- 8.43
  cols <- regmatches(x, gregexpr("<col\\s[^>]*>", x, perl = TRUE))[[1L]]
  lo <- suppressWarnings(as.integer(.xl_attr(cols, "min")))
  hi <- suppressWarnings(as.integer(.xl_attr(cols, "max")))
  w <- suppressWarnings(as.numeric(.xl_attr(cols, "width")))
  hid <- .xl_attr(cols, "hidden") %in% c("1", "true")
  vapply(seq_len(n), function(k) {
    j <- which(!is.na(lo) & !is.na(hi) & lo <= k & hi >= k)
    if (!length(j)) return(def)
    j <- j[1L]
    if (hid[j]) 0 else if (is.na(w[j])) def else w[j]
  }, 1)
}

.xl_no_cells <- function() {
  data.frame(sheet = character(), row = integer(), col = integer(), ref = character(),
             text = character(), stringsAsFactors = FALSE)
}

# The indent level of each cell style (cellXfs, by position from 0).
.xl_indents <- function(styles) {
  xfs <- regmatches(styles, regexpr("(?s)<cellXfs\\b.*?</cellXfs>", styles, perl = TRUE))
  if (!length(xfs)) return(integer())
  xf <- regmatches(xfs, gregexpr("(?s)<xf\\b[^>]*/>|<xf\\b.*?</xf>", xfs, perl = TRUE))[[1L]]
  vapply(seq_along(xf), function(i) {
    a <- regmatches(xf[i], regexpr("<alignment\\b[^>]*>", xf[i], perl = TRUE))
    if (!length(a)) return(0L)
    v <- suppressWarnings(as.integer(.xl_attr(a, "indent")))
    if (is.na(v)) 0L else v
  }, 1L)
}

# One sheet's non-empty cells, a merged range once (its top-left cell's text
# with the range as the ref).
.xl_sheet_cells <- function(x, sheet, shared, indent) {
  if (!nzchar(x)) return(.xl_no_cells())
  # (every cell says its place, as Excel writes it: the cells at once)
  cs <- regmatches(x, gregexpr("(?s)<c\\b[^>]*?(/>|>.*?</c>)", x, perl = TRUE))[[1L]]
  ctag <- regmatches(cs, regexpr("<c\\b[^>]*>", cs, perl = TRUE))
  ref <- if (length(cs)) .xl_attr(ctag, "r") else character()
  if (length(cs) && length(ctag) == length(cs) && !anyNA(ref)) {
    return(.xl_sheet_cells_all(x, cs, ctag, ref, sheet, shared, indent))
  }
  .xl_sheet_cells_rows(x, sheet, shared, indent)
}

# The cells of a sheet whose cells each say their place: their text, at
# once (as .xl_sheet_cells_rows() reads them row by row)
.xl_sheet_cells_all <- function(x, cs, ctag, ref, sheet, shared, indent) {
  letters <- sub("[0-9]+$", "", ref)
  ul <- unique(letters)
  col <- .xl_col_num(ul)[match(letters, ul)]
  row <- as.integer(sub("^[A-Za-z]+", "", ref))
  type <- .xl_attr(ctag, "t")
  style <- suppressWarnings(as.integer(.xl_attr(ctag, "s")))
  v <- regmatches(cs, regexec("(?s)<v>(.*?)</v>", cs, perl = TRUE))
  v <- vapply(v, function(z) if (length(z) == 2L) z[2L] else NA_character_, "")
  ok <- !is.na(v)
  v[ok] <- .xl_unescape(v[ok])
  txt <- character(length(cs))
  tp <- ifelse(is.na(type), "", type)
  s <- tp == "s"
  k <- suppressWarnings(as.integer(v[s]))
  txt[s] <- ifelse(!is.na(k) & k + 1L <= length(shared), shared[pmin(k + 1L, length(shared))], "")
  inl <- which(tp == "inlineStr")
  for (j in inl) txt[j] <- .xl_si_text(cs[j])
  b <- tp == "b"
  txt[b] <- ifelse(is.na(v[b]), "", ifelse(v[b] == "1", "TRUE", "FALSE"))
  se <- tp %in% c("str", "e")
  txt[se] <- ifelse(is.na(v[se]), "", v[se])
  nm <- !(s | b | se | tp == "inlineStr")
  num <- suppressWarnings(as.numeric(v[nm]))
  txt[nm] <- ifelse(is.na(v[nm]), "", ifelse(is.na(num), v[nm],
                                              format(num, digits = 15L, trim = TRUE)))
  # (numbers one at a time: format() of a vector pads them alike)
  w <- which(nm)[!is.na(num)]
  if (length(w)) txt[w] <- vapply(num[!is.na(num)], format, "", digits = 15L, trim = TRUE)
  lev <- ifelse(!is.na(style) & style + 1L <= length(indent), indent[pmin(style + 1L, length(indent))], 0L)
  ind <- lev > 0L & nzchar(trimws(txt))
  txt[ind] <- paste0(strrep("  ", lev[ind]), txt[ind])
  keep <- nzchar(trimws(txt))
  d <- data.frame(sheet = rep(sheet, sum(keep)), row = row[keep], col = col[keep],
                  ref = paste0(.xl_col_letter(col[keep]), row[keep]),
                  text = txt[keep], stringsAsFactors = FALSE)
  mc <- regmatches(x, gregexpr("<mergeCell\\s[^>]*>", x, perl = TRUE))[[1L]]
  for (rg in .xl_attr(mc, "ref")) {
    if (is.na(rg) || !grepl(":", rg, fixed = TRUE)) next
    tl <- strsplit(rg, ":", fixed = TRUE)[[1L]][1L]
    d$ref[d$ref == tl] <- rg
  }
  d <- d[order(d$row, d$col), , drop = FALSE]
  rownames(d) <- NULL
  d
}

# The cells of a sheet row by row (a cell that does not say its place
# follows the one before it)
.xl_sheet_cells_rows <- function(x, sheet, shared, indent) {
  rows <- regmatches(x, gregexpr("(?s)<row\\b[^>]*?(/>|>.*?</row>)", x, perl = TRUE))[[1L]]
  out <- vector("list", length(rows))
  last_row <- 0L
  for (i in seq_along(rows)) {
    rtag <- regmatches(rows[i], regexpr("<row\\b[^>]*>", rows[i], perl = TRUE))
    r <- suppressWarnings(as.integer(.xl_attr(rtag, "r")))
    if (is.na(r)) r <- last_row + 1L
    last_row <- r
    cs <- regmatches(rows[i], gregexpr("(?s)<c\\b[^>]*?(/>|>.*?</c>)", rows[i], perl = TRUE))[[1L]]
    if (!length(cs)) next
    ctag <- regmatches(cs, regexpr("<c\\b[^>]*>", cs, perl = TRUE))
    ref <- .xl_attr(ctag, "r")
    col <- integer(length(cs))
    prev <- 0L
    for (j in seq_along(cs)) {
      col[j] <- if (is.na(ref[j])) prev + 1L else .xl_col_num(sub("[0-9]+$", "", ref[j]))
      prev <- col[j]
    }
    type <- .xl_attr(ctag, "t")
    style <- suppressWarnings(as.integer(.xl_attr(ctag, "s")))
    v <- regmatches(cs, regexec("(?s)<v>(.*?)</v>", cs, perl = TRUE))
    v <- vapply(v, function(z) if (length(z) == 2L) .xl_unescape(z[2L]) else NA_character_, "")
    txt <- character(length(cs))
    for (j in seq_along(cs)) {
      tp <- type[j]
      txt[j] <- if (identical(tp, "s")) {
        k <- suppressWarnings(as.integer(v[j]))
        if (!is.na(k) && k + 1L <= length(shared)) shared[k + 1L] else ""
      } else if (identical(tp, "inlineStr")) {
        .xl_si_text(cs[j])
      } else if (identical(tp, "b")) {
        if (identical(v[j], "1")) "TRUE" else if (is.na(v[j])) "" else "FALSE"
      } else if (is.na(v[j])) {
        ""
      } else if (identical(tp, "str") || identical(tp, "e")) {
        v[j]
      } else {
        num <- suppressWarnings(as.numeric(v[j]))
        if (is.na(num)) v[j] else format(num, digits = 15L, trim = TRUE)
      }
      lev <- if (!is.na(style[j]) && style[j] + 1L <= length(indent)) indent[style[j] + 1L] else 0L
      if (lev > 0L && nzchar(trimws(txt[j]))) {
        txt[j] <- paste0(strrep("  ", lev), txt[j])
      }
    }
    keep <- nzchar(trimws(txt))
    if (!any(keep)) next
    out[[i]] <- data.frame(sheet = sheet, row = r, col = col[keep],
                           ref = paste0(.xl_col_letter(col[keep]), r),
                           text = txt[keep], stringsAsFactors = FALSE)
  }
  d <- do.call(rbind, c(list(.xl_no_cells()), out))
  mc <- regmatches(x, gregexpr("<mergeCell\\s[^>]*>", x, perl = TRUE))[[1L]]
  for (rg in .xl_attr(mc, "ref")) {
    if (is.na(rg) || !grepl(":", rg, fixed = TRUE)) next
    tl <- strsplit(rg, ":", fixed = TRUE)[[1L]][1L]
    d$ref[d$ref == tl] <- rg
  }
  d <- d[order(d$row, d$col), , drop = FALSE]
  rownames(d) <- NULL
  d
}

# ---- report numbers ---------------------------------------------------------

# The report numbers a text names: the text as written, their key and kind.
.ai_ids_in <- function(text) {
  if (!length(text)) return(list())
  # (the same cells are read for their numbers several times -- the roles,
  # the TOC, each sheet: each text once)
  text <- as.character(text)
  # (an empty text has no name in the memo: a space, which reads the same)
  text[is.na(text) | !nzchar(text)] <- " "
  u <- unique(text)
  todo <- u[!u %in% names(.ai_ids_memo)]
  if (length(todo)) {
    if (length(.ai_ids_memo) > 50000L) rm(list = ls(.ai_ids_memo), envir = .ai_ids_memo)
    tw <- tflspec::.half_width(todo)
    hits <- regmatches(tw, gregexpr(tflspec::.output_id_regex, tw, perl = TRUE))
    for (j in seq_along(todo)) {
      h <- hits[[j]]
      assign(todo[j], if (!length(h)) .ai_ids_none else
        data.frame(id = trimws(h), key = tflspec::.output_id_key(h), type = tflspec::.output_id_type(h),
                   stringsAsFactors = FALSE), envir = .ai_ids_memo)
    }
  }
  unname(mget(text, envir = .ai_ids_memo))
}
.ai_ids_memo <- new.env(hash = TRUE, parent = emptyenv())
.ai_ids_none <- data.frame(id = character(), key = character(), type = character(),
                           stringsAsFactors = FALSE)

# Do two keys name one report?  The same key; or the same numbers when
# one of them does not say its kind.
.ai_id_same <- function(a, b) {
  if (is.na(a) || is.na(b)) return(FALSE)
  if (identical(a, b)) return(TRUE)
  na <- sub("^[TFL]", "", a)
  nb <- sub("^[TFL]", "", b)
  identical(na, nb) && (!grepl("^[TFL]", a) || !grepl("^[TFL]", b))
}

.ai_id_match <- function(key, keys) {
  which(vapply(keys, function(k) .ai_id_same(key, k), NA))
}

# ---- the TOC ----------------------------------------------------------------

.ai_shell_toc_sheet <- function(info, cells, toc_sheet, fn) {
  if (!is.null(toc_sheet)) {
    if (length(toc_sheet) == 1L && is.na(toc_sheet)) return(character())
    if (!toc_sheet %in% info$sheet) {
      tflspec::.ard_stop(sprintf("%s: no sheet %s; the sheets are %s.", fn, sQuote(toc_sheet, FALSE),
                        paste(sQuote(info$sheet, FALSE), collapse = ", ")))
    }
    return(toc_sheet)
  }
  # the rows of each sheet naming a report number
  n <- vapply(info$sheet, function(s) {
    d <- cells[cells$sheet == s, , drop = FALSE]
    hit <- vapply(.ai_ids_in(d$text), nrow, 1L) > 0L
    length(unique(d$row[hit]))
  }, 1L)
  # a sheet named like a TOC (not one named by a report number: "L-16-2-1
  # \u4e00\u89a7" is a shell) that lists report numbers; the one listing most
  named <- grepl(paste0(
    "(?i)^(toc|contents?|index|list|outputs?|tfl|tlf)\\b|table of contents|",
    "\u76ee\u6b21|\u4e00\u89a7|\u5e33\u7968|\u30ea\u30b9\u30c8"), info$sheet, perl = TRUE) &
    vapply(.ai_ids_in(info$sheet), nrow, 1L) == 0L & n > 0L
  if (any(named)) return(info$sheet[named][which.max(n[named])])
  # else: the sheet with the most rows naming a report number (three at least)
  if (!length(n) || max(n) < 3L) return(character())
  info$sheet[which.max(n)]
}

# The TOC's reports: one row a row of the TOC sheet naming a report number
# -- every row, a shell it shares with others or none -- else one a sheet
# named by a number.  The columns' roles (.ai_toc_roles_of()): the report's
# number, its shell's number, its title(s), its population, its program and
# file names; the row's other cells are its `info` ("header: value").
.ai_shell_toc <- function(cells, toc_name, toc_cols = NULL, sheet_keys = character()) {
  empty <- data.frame(output_id = character(), key = character(), type = character(),
                      title = character(), text = character(), sheet = character(),
                      row = integer(), shell_id = character(), shell_key = character(),
                      population = character(), program = character(), file = character(),
                      info = character(), batches = character(), stringsAsFactors = FALSE)
  if (!length(toc_name)) {
    sh <- unique(cells$sheet)
    ids <- .ai_ids_in(sh)
    rows <- lapply(seq_along(sh), function(i) {
      if (!nrow(ids[[i]])) return(NULL)
      d <- cells[cells$sheet == sh[i], , drop = FALSE]
      txt <- d$text[d$row %in% utils::head(unique(d$row), 3L)]
      data.frame(output_id = ids[[i]]$id[1L], key = ids[[i]]$key[1L], type = ids[[i]]$type[1L],
                 title = .ai_title_of(txt, ids[[i]]$id[1L]), text = paste(txt, collapse = " | "),
                 sheet = sh[i], row = NA_integer_, shell_id = ids[[i]]$id[1L],
                 shell_key = ids[[i]]$key[1L], population = NA_character_,
                 program = NA_character_, file = NA_character_, info = NA_character_,
                 batches = NA_character_, stringsAsFactors = FALSE)
    })
    return(do.call(rbind, c(list(empty), rows)))
  }
  d <- cells[cells$sheet == toc_name, , drop = FALSE]
  cols <- .ai_toc_roles_of(d, toc_cols, sheet_keys)
  if (is.null(cols)) return(empty)
  role_cols <- c(cols$output_id, cols$shell, cols$title, cols$population, cols$program,
                 cols$file)
  # a column of marks (x, Y, 1, a tick) under a header: the batch its
  # header names, the rows marked its members (a "Topline" column)
  item_rows <- sort(unique(d$row[d$row > cols$header_row]))
  mark_cols <- .ai_toc_mark_cols(d, item_rows, role_cols, cols$header_of)
  one <- function(x, col) {
    if (is.na(col) || !any(x$col == col)) return(NA_character_)
    v <- trimws(gsub("\\s+", " ", x$text[x$col == col][1L]))
    if (nzchar(v)) v else NA_character_
  }
  id_of <- function(txt) {
    if (is.na(txt)) return(NULL)
    h <- .ai_ids_in(txt)[[1L]]
    if (!nrow(h) || nchar(trimws(txt)) > nchar(h$id[1L]) + 10L) NULL else h[1L, ]
  }
  out <- list()
  for (r in sort(unique(d$row[d$row > cols$header_row]))) {
    x <- d[d$row == r, , drop = FALSE]
    o_txt <- one(x, cols$output_id)
    s_txt <- one(x, cols$shell)
    oid <- id_of(o_txt)
    sid <- id_of(s_txt)
    if (is.null(oid) && is.null(sid)) next
    main <- if (!is.null(oid)) oid else sid
    shown <- trimws(tflspec::.half_width(if (!is.null(oid)) o_txt else s_txt))
    tp <- main$type
    if (is.na(tp)) tp <- .ai_type_word(paste(x$text, collapse = " "))
    tt <- vapply(cols$title, function(cl) one(x, cl), "")
    tt <- tt[!is.na(tt)]
    ttl <- if (length(tt)) paste(tt, collapse = " / ") else
      .ai_title_of(x$text[!x$col %in% c(cols$output_id, cols$shell)], main$id)
    rest <- x[!x$col %in% c(role_cols, mark_cols) & nzchar(trimws(x$text)), , drop = FALSE]
    info <- if (nrow(rest)) paste(sprintf("%s: %s", cols$header_of(rest$col),
                                          trimws(gsub("\\s+", " ", rest$text))),
                                  collapse = "; ") else NA_character_
    marked <- mark_cols[vapply(mark_cols, function(cl) {
      any(x$col == cl & .ai_is_mark(x$text))
    }, NA)]
    out[[length(out) + 1L]] <- data.frame(
      output_id = shown, key = main$key, type = tp, title = ttl,
      text = paste(trimws(x$text), collapse = " | "), sheet = toc_name, row = r,
      shell_id = if (!is.null(sid)) trimws(tflspec::.half_width(s_txt)) else shown,
      shell_key = if (!is.null(sid)) sid$key else main$key,
      population = one(x, cols$population), program = one(x, cols$program),
      file = one(x, cols$file), info = info,
      batches = if (length(marked)) paste(cols$header_of(marked), collapse = " | ")
                else NA_character_,
      stringsAsFactors = FALSE)
  }
  toc <- do.call(rbind, c(list(empty), out))
  # a number the TOC has twice: its first row kept, the number marked
  # (same_number) and said -- two reports the reader cannot tell apart
  dup <- !is.na(toc$key) & duplicated(toc$key)
  if (any(dup)) {
    warning(sprintf(paste("tfl_ai_read_shell(): the TOC names %s more than once; its first row is",
                          "kept. Give each report a number of its own (a part: t15.1.5.1.a, .b)."),
                    paste(unique(toc$output_id[dup]), collapse = ", ")), call. = FALSE)
  }
  same <- toc$key %in% toc$key[dup]
  toc <- toc[!dup, , drop = FALSE]
  attr(toc, "same_number") <- same[!dup]
  toc
}

# A cell that is a mark: x, o, y, yes, 1, an asterisk, a tick, a circle
.ai_mark_re <- paste0("(?i)^(x|o|y|yes|1|[*]|\u2713|\u2714|\u25cb|\u25cf|\u25ef|\u25ce|",
                      "\u25a0|\u2611)$")
.ai_is_mark <- function(x) {
  x <- trimws(as.character(x))
  !is.na(x) & grepl(.ai_mark_re, x, perl = TRUE)
}

# The TOC's columns of marks: not a role's column, under a header of its
# own (not a bare column letter), and every value it has in the item rows
# a mark (one at least).  Each names a batch (its header): the rows marked
# are the batch's reports.
.ai_toc_mark_cols <- function(d, rows, role_cols, header_of) {
  cl <- setdiff(sort(unique(d$col[d$row %in% rows])), role_cols)
  keep <- vapply(cl, function(k) {
    v <- trimws(d$text[d$row %in% rows & d$col == k])
    v <- v[!is.na(v) & nzchar(v)]
    h <- header_of(k)
    length(v) > 0L && all(.ai_is_mark(v)) && nzchar(h) && !grepl("^[A-Z]{1,3}$", h) &&
      .ai_batch_name_ok(h)
  }, NA)
  cl[keep]
}

# A batch's name as a batch folder can carry it (tflplanner's rule):
# letters, digits, spaces, . _ - only
.ai_batch_name_ok <- function(x) {
  grepl("^[A-Za-z0-9][A-Za-z0-9 ._-]*$", x) && !grepl("|", x, fixed = TRUE)
}

# The batch a second TOC sheet names: its name without the TOC word
# ("TOC_topline" -> "topline", "Topline TOC" -> "Topline"); "" when
# nothing is left or the name is not one a batch can carry
.ai_batch_name_of <- function(sheet) {
  vapply(sheet, function(s) {
    n <- gsub(.ai_toc_name_re, " ", s, perl = TRUE)
    n <- gsub("^[ _-]+|[ _-]+$", "", gsub("\\s+", " ", n))
    if (nzchar(n) && .ai_batch_name_ok(n)) n else ""
  }, "", USE.NAMES = FALSE)
}

# The words of a TOC header cell naming each column's role, tried in this
# order (a "Shell No." column is the shell's, not the report's number)
.ai_toc_role_words <- c(
  shell = "(?i)shell|mock|template sheet|\u30b7\u30a7\u30eb|\u96db\u5f62|\u30e2\u30c3\u30af",
  program = "(?i)program|\\bpgm\\b|\u30d7\u30ed\u30b0\u30e9\u30e0",
  file = "(?i)file|\\brtf\\b|\u30d5\u30a1\u30a4\u30eb",
  population = paste0("(?i)population|analysis set|\\bpop\\b|\u96c6\u56e3|\u89e3\u6790\u5bfe\u8c61|",
                      "\u89e3\u6790\u96c6\u56e3"),
  title = "(?i)title|heading|\u30bf\u30a4\u30c8\u30eb|\u8868\u984c|\u6a19\u984c|\u5e33\u7968\u540d|\u540d\u79f0",
  output_id = paste0("(?i)^\\s*((output|table|tlf|tfl|report|display|figure|listing|t/f/l)s?\\s*)?",
                     "(no\\.?|number|num|#|id)\\s*$|\u5e33\u7968\u756a\u53f7|\u8868\u756a\u53f7|",
                     "\u56f3\u8868\u756a\u53f7|^\\s*\u756a\u53f7\\s*$"))

# The TOC's columns: the row of headers (the row above the first report
# naming the most roles), and the column of each role -- the report's
# number (output_id), its shell's (shell), its title(s), population,
# program, file -- from `toc_cols` (a header's text or a column's letter),
# else the headers' words, else the cells: of the columns of report
# numbers, the shell's is the one whose numbers name sheets.  NULL when the
# sheet names no report.
.ai_toc_roles_of <- function(d, toc_cols = NULL, sheet_keys = character()) {
  ids <- .ai_ids_in(d$text)
  is_id <- vapply(seq_along(ids), function(i) {
    nrow(ids[[i]]) > 0L && nchar(trimws(d$text[i])) <= nchar(ids[[i]]$id[1L]) + 10L
  }, NA)
  if (!any(is_id)) return(NULL)
  per_col <- table(d$col[is_id])
  id_cols <- as.integer(names(per_col)[per_col >= max(2L, 0.3 * max(per_col))])
  if (!length(id_cols)) id_cols <- as.integer(names(which.max(per_col)))
  first <- min(d$row[is_id & d$col %in% id_cols])
  # the header row: above the first report, the one naming the most roles
  h <- d[d$row < first, , drop = FALSE]
  role_of <- function(txt) {
    for (nm in names(.ai_toc_role_words)) {
      if (grepl(.ai_toc_role_words[[nm]], txt, perl = TRUE)) return(nm)
    }
    NA_character_
  }
  h$role <- vapply(h$text, role_of, "", USE.NAMES = FALSE)
  header_row <- 0L
  if (nrow(h) && any(!is.na(h$role))) {
    n <- tapply(!is.na(h$role), h$row, sum)
    header_row <- max(as.integer(names(n)[n == max(n)]))
  }
  # the header: its row and the two above it (a header of two or three
  # rows, "Title" over "1" and "2"), a merged cell over every column it
  # covers; a column's role its lowest header cell naming one
  hd <- h[h$row >= header_row - 2L, , drop = FALSE]
  if (nrow(hd)) {
    wide <- grepl(":", hd$ref, fixed = TRUE)
    more <- lapply(which(wide), function(i) {
      ends <- strsplit(hd$ref[i], ":", fixed = TRUE)[[1L]]
      cc <- .xl_col_num(sub("[0-9]+$", "", ends))
      if (length(cc) != 2L || cc[2L] <= cc[1L]) return(NULL)
      z <- hd[rep(i, cc[2L] - cc[1L]), , drop = FALSE]
      z$col <- seq(cc[1L] + 1L, cc[2L])
      z
    })
    hd <- do.call(rbind, c(list(hd), more))
    hd <- hd[order(hd$col, hd$row), , drop = FALSE]
    per_col <- lapply(split(hd, hd$col), function(z) {
      r <- z$role[!is.na(z$role)]
      z$role <- if (length(r)) r[length(r)] else NA_character_
      z
    })
    hd <- do.call(rbind, per_col)
  }
  header_of <- function(cl) {
    vapply(cl, function(k) {
      t <- unique(trimws(gsub("\\s+", " ", hd$text[hd$col == k])))
      t <- t[!is.na(t) & nzchar(t)]
      if (length(t)) paste(t, collapse = " ") else .xl_col_letter(k)
    }, "", USE.NAMES = FALSE)
  }
  # a role given: a header's text, or a column's letter
  col_of <- function(v) {
    v <- v[!is.na(v)]
    out <- integer()
    for (x in v) {
      hit <- hd$col[tolower(trimws(hd$text)) == tolower(trimws(x))]
      if (!length(hit) && grepl("^[A-Za-z]{1,3}$", x)) hit <- .xl_col_num(toupper(x))
      if (!length(hit)) {
        tflspec::.ard_stop(sprintf(paste("tfl_ai_read_shell(): `toc_cols`: no TOC column %s; its headers",
                                "are %s (or give a column's letter)."), sQuote(x, FALSE),
                          paste(sQuote(hd$text, FALSE), collapse = ", ")))
      }
      out <- c(out, hit[1L])
    }
    out
  }
  roles <- c("output_id", "shell", "title", "population", "program", "file")
  if (!is.null(toc_cols) && (!is.list(toc_cols) && !is.character(toc_cols) ||
                             is.null(names(toc_cols)) || !all(names(toc_cols) %in% roles))) {
    tflspec::.ard_stop(sprintf("tfl_ai_read_shell(): `toc_cols` names the columns of %s: c(output_id = \"Output\", shell = \"Shell\", title = c(\"Title 1\", \"Title 2\")).",
                      paste(roles, collapse = ", ")))
  }
  given <- lapply(stats::setNames(roles, roles), function(r) {
    v <- if (is.list(toc_cols)) toc_cols[[r]] else toc_cols[names(toc_cols) == r]
    if (length(v)) col_of(unname(unlist(v))) else NULL
  })
  by_head <- lapply(stats::setNames(roles, roles), function(r) sort(unique(hd$col[hd$role %in% r])))
  # (several headers saying a number's role -- "No." and "Output No.": the
  # one whose cells are report numbers)
  pick <- function(r) {
    if (!is.null(given[[r]])) return(given[[r]])
    h <- by_head[[r]]
    if (r %in% c("output_id", "shell") && length(h) > 1L && any(h %in% id_cols)) {
      h <- h[h %in% id_cols]
    }
    if (length(h)) h
  }
  out_col <- pick("output_id")[1L]
  shell_col <- pick("shell")[1L]
  # the cells: the columns of numbers, the shell's naming sheets
  key_cols <- lapply(stats::setNames(id_cols, id_cols), function(k) {
    w <- which(is_id & d$col == k & d$row > header_row)
    unlist(lapply(ids[w], function(z) z$key[1L]))
  })
  names_sheets <- vapply(key_cols, function(k) {
    if (!length(k) || !length(sheet_keys)) return(0)
    mean(vapply(k, function(z) length(.ai_id_match(z, sheet_keys)) > 0L, NA))
  }, 0)
  if (is.null(shell_col) || is.na(shell_col)) {
    cand <- setdiff(id_cols, out_col %||% integer())
    if (length(cand) && length(id_cols) > 1L) {
      s <- names_sheets[as.character(cand)]
      if (max(s) >= 0.5) shell_col <- cand[which.max(s)]
    }
  }
  if (is.null(out_col) || is.na(out_col)) {
    cand <- setdiff(id_cols, shell_col %||% integer())
    if (!length(cand)) cand <- id_cols
    nk <- vapply(as.character(cand), function(k) length(unique(key_cols[[k]])), 1L)
    out_col <- cand[which.max(nk)]
  }
  if (is.null(shell_col)) shell_col <- NA_integer_
  if (is.null(pick("title")) && header_row == 0L) {
    tc <- .ai_toc_title_col(d, first)
    title <- if (!is.na(tc)) tc else integer()
  } else title <- pick("title") %||% integer()
  one_or_na <- function(v) if (length(v)) v[1L] else NA_integer_
  list(header_row = header_row, output_id = out_col, shell = shell_col,
       title = setdiff(title, c(out_col, shell_col)),
       population = one_or_na(pick("population")), program = one_or_na(pick("program")),
       file = one_or_na(pick("file")), header_of = header_of)
}

# The TOC's title column: the cell of a header row above the first report
# (the last such row) that says title -- Title, Output Title, \u30bf\u30a4\u30c8\u30eb,
# \u8868\u984c, \u5e33\u7968\u540d ...; NA when no header says so.
.ai_toc_title_col <- function(d, first_row) {
  h <- d[d$row < first_row, , drop = FALSE]
  re <- paste0("(?i)^\\s*((output|table|report)\\s+)?(title|name)s?\\s*$|",
               "^\\s*(\u30bf\u30a4\u30c8\u30eb|\u8868\u984c|\u6a19\u984c|",
               "\u5e33\u7968\u540d|\u5e33\u7968\u30bf\u30a4\u30c8\u30eb|",
               "\u540d\u79f0)\\s*$")
  hit <- h[grepl(re, h$text, perl = TRUE), , drop = FALSE]
  if (!nrow(hit)) return(NA_integer_)
  hit$col[hit$row == max(hit$row)][1L]
}

# The title of a TOC row: its longest text that is not a number, a kind or a
# short code.
.ai_title_of <- function(txt, id) {
  txt <- trimws(gsub("\\s+", " ", gsub("\n", " ", txt, fixed = TRUE)))
  txt <- txt[nzchar(txt) & txt != id]
  txt <- txt[!grepl("^(table|figure|listing|t|f|l)$", txt, ignore.case = TRUE)]
  txt <- txt[nchar(txt) > 3L]
  if (!length(txt)) return(NA_character_)
  txt[which.max(nchar(txt))]
}

.ai_type_word <- function(x) {
  if (grepl("(?i)\\btable\\b|\u8868", x, perl = TRUE)) return("table")
  if (grepl("(?i)\\bfigure\\b|\\bplot\\b|\u56f3", x, perl = TRUE)) return("figure")
  if (grepl("(?i)\\blisting\\b|\u4e00\u89a7", x, perl = TRUE)) return("listing")
  NA_character_
}

# ---- what is kept ------------------------------------------------------------

# The TOC rows of report numbers, as the workbook or a TOC writes them
# (T-14-1-1, Table 14.1.1, 14.1.1): a number that is none, or that the TOC
# does not have, stops
.ai_toc_rows <- function(toc, outputs, fn) {
  keys <- tflspec::.output_id_key(outputs)
  if (anyNA(keys)) {
    tflspec::.ard_stop(sprintf("%s: %s is not a report number (T-14-1-1, Table 14.1.1, 14.1.1).",
                      fn, paste(sQuote(outputs[is.na(keys)], FALSE), collapse = ", ")))
  }
  at <- lapply(keys, function(k) .ai_id_match(k, toc$key))
  miss <- outputs[!lengths(at)]
  if (length(miss)) {
    tflspec::.ard_stop(sprintf("%s: the TOC has no report %s; it has %s.", fn,
                      paste(sQuote(miss, FALSE), collapse = ", "),
                      if (nrow(toc)) paste(utils::head(toc$output_id, 30L), collapse = ", ")
                      else "none (give `toc_sheet`)"))
  }
  unique(unlist(lapply(at, `[`, 1L)))
}

.ai_shell_keep <- function(cells, info, toc, toc_name, outputs, sheets, fn) {
  if (!is.null(sheets)) {
    if (is.numeric(sheets)) sheets <- info$sheet[sheets[sheets <= nrow(info)]]
    bad <- setdiff(sheets, info$sheet)
    if (length(bad)) {
      tflspec::.ard_stop(sprintf("%s: no sheet %s; the sheets are %s.", fn,
                        paste(sQuote(bad, FALSE), collapse = ", "),
                        paste(sQuote(info$sheet, FALSE), collapse = ", ")))
    }
  }
  if (is.null(outputs)) {
    keep <- if (is.null(sheets)) cells else cells[cells$sheet %in% sheets, , drop = FALSE]
    return(list(cells = keep, outputs = character()))
  }
  rows <- toc[.ai_toc_rows(toc, outputs, fn), , drop = FALSE]
  parts <- list()
  if (length(toc_name)) {
    d <- cells[cells$sheet %in% toc_name, , drop = FALSE]
    first <- if (nrow(toc)) min(toc$row, na.rm = TRUE) else Inf
    parts[[1L]] <- d[d$row < first | d$row %in% rows$row, , drop = FALSE]
  }
  for (i in seq_len(nrow(rows))) {
    s <- rows$shell[i]
    if (is.na(s)) next
    d <- cells[cells$sheet == s, , drop = FALSE]
    # (a part on its parent's sheet: the whole sheet, the parts not cut)
    parts[[length(parts) + 1L]] <- if (!is.na(rows$part_of[i] %||% NA)) d else
      .ai_shell_block(d, rows$shell_key[i], unique(c(toc$shell_key, toc$key)))
  }
  if (!is.null(sheets)) parts[[length(parts) + 1L]] <- cells[cells$sheet %in% sheets, , drop = FALSE]
  keep <- do.call(rbind, c(list(.xl_no_cells()), parts))
  keep <- keep[!duplicated(keep[c("sheet", "ref")]), , drop = FALSE]
  ord <- match(keep$sheet, info$sheet)
  keep <- keep[order(ord, keep$row, keep$col), , drop = FALSE]
  list(cells = keep, outputs = rows$output_id)
}

# A report's rows of a sheet: the whole sheet when no other report is named
# in it; else from the row naming it to the row before the next number.
.ai_shell_block <- function(d, key, all_keys) {
  ids <- .ai_ids_in(d$text)
  row_keys <- lapply(split(ids, d$row), function(z) unique(unlist(lapply(z, `[[`, "key"))))
  rows <- as.integer(names(row_keys))
  is_me <- vapply(row_keys, function(k) any(vapply(k, .ai_id_same, NA, b = key)), NA)
  is_other <- vapply(row_keys, function(k) {
    any(vapply(k, function(z) !.ai_id_same(z, key) && length(.ai_id_match(z, all_keys)) > 0L, NA))
  }, NA)
  if (!any(is_other & !is_me)) return(d)
  start <- rows[is_me][1L]
  if (is.na(start)) return(d[0L, , drop = FALSE])
  nxt <- rows[is_other & !is_me & rows > start]
  end <- if (length(nxt)) min(nxt) - 1L else max(d$row)
  d[d$row >= start & d$row <= end, , drop = FALSE]
}

# ---- the text -----------------------------------------------------------------

.ai_shell_text <- function(file, info, cells, outputs) {
  sh <- info$sheet[info$sheet %in% cells$sheet]
  head <- c(
    sprintf("# Workbook %s: %d sheet(s)%s", file, length(sh),
            if (length(outputs)) sprintf(", the parts of %s", paste(outputs, collapse = ", "))
            else ""),
    "",
    paste("Each line is one row of a sheet: `<row>: <column>=<text> | ...`, the",
          "non-empty cells left to right. A merged cell is written once with its",
          "range (`A1:E1=`). Leading spaces are the cell's indent; `\\n` is a line",
          "break inside a cell."),
    "")
  body <- unlist(lapply(sh, function(s) {
    d <- cells[cells$sheet == s, , drop = FALSE]
    i <- info[info$sheet == s, , drop = FALSE]
    rows <- unique(d$row)
    lines <- vapply(rows, function(r) {
      x <- d[d$row == r, , drop = FALSE]
      ref <- ifelse(grepl(":", x$ref, fixed = TRUE), x$ref, sub("[0-9]+$", "", x$ref))
      paste0(r, ": ", paste0(ref, "=", .ai_shell_cell(x$text), collapse = " | "))
    }, "")
    c(sprintf("## Sheet \"%s\"%s%s", s,
              if (identical(i$role, "toc")) " (the TOC)" else "",
              if (isTRUE(i$hidden)) " (hidden)" else ""),
      if (!identical(i$role, "toc")) .ai_shell_widths_line(i$widths[[1L]], d),
      lines, "")
  }), use.names = FALSE)
  paste(c(head, body), collapse = "\n")
}

# A shell sheet's column widths, written only where the sheet's columns
# are plainly its table's: the rows from the column header (the first row
# with a cell right of the first column) to the table's last row of two
# cells or more, every column there
# holding a cell (no empty spacer column), no cell there merged across
# columns, and no text there wider than its column with the cell to its
# right empty (a text that spills over).  Excel's widths (characters), and
# as parts of the narrowest -- what plan_columns(widths) is written from.
# A wrong width misleads more than none: in doubt, nothing.
.ai_shell_widths_line <- function(w, d) {
  if (is.null(w) || !length(w) || is.null(d) || !nrow(d)) return(NULL)
  per_row <- table(d$row)
  multi <- as.integer(names(per_row)[per_row >= 2L])
  if (!length(multi)) return(NULL)
  # (from the first row with a cell right of the first column -- a header
  # cell over the arms, merged or not; a title is in the first column)
  first <- min(c(d$row[d$col > min(d$col)], min(multi)))
  t <- d[d$row >= first & d$row <= max(multi), , drop = FALSE]
  span <- grepl(":", t$ref, fixed = TRUE)
  if (any(span)) {
    rg <- strsplit(t$ref[span], ":", fixed = TRUE)
    across <- vapply(rg, function(z) !identical(sub("[0-9]+$", "", z[1L]),
                                                sub("[0-9]+$", "", z[2L])), NA)
    if (any(across)) return(NULL)
  }
  k <- seq(min(t$col), max(t$col))
  if (length(k) < 2L || any(k > length(w)) || !all(k %in% t$col) || any(w[k] <= 0)) return(NULL)
  # (a text wider than its column, nothing to its right: it spills over)
  tm <- t[t$row %in% multi, , drop = FALSE]
  wide <- nchar(trimws(tm$text), type = "width") > 1.1 * w[tm$col] + 1
  if (any(wide)) {
    right_empty <- vapply(which(wide), function(r) {
      !any(tm$row == tm$row[r] & tm$col == tm$col[r] + 1L)
    }, NA)
    if (any(right_empty)) return(NULL)
  }
  # (all alike, Excel's default most likely: nothing to copy)
  if (length(unique(round(w[k], 1L))) == 1L) return(NULL)
  rel <- w[k] / min(w[k])
  sprintf("Column widths (Excel, characters): %s; as parts: %s",
          paste0(.xl_col_letter(k), "=", as.character(round(w[k], 1L)), collapse = " "),
          paste(as.character(round(rel, 1L)), collapse = " : "))
}

.ai_shell_cell <- function(x) {
  x <- gsub("\r\n?", "\n", x)
  x <- sub("\\s+$", "", x)
  x <- gsub("\n", "\\n", x, fixed = TRUE)
  long <- nchar(x) > .ai_shell_max_cell
  x[long] <- paste0(substr(x[long], 1L, .ai_shell_max_cell), "...")
  x
}

# ---- batches -------------------------------------------------------------------

# The families a table's title says, in the order they are tried
# (demographics before disposition: a shell's title lines name the
# analysis set, which is disposition's word too).
.ai_families <- c(
  demographics = paste0("(?i)demograph|baseline characteristic|characteristics|medical history|",
                        "prior|concomitant|\u80cc\u666f|\u4f75\u7528"),
  disposition = paste0("(?i)dispos|discontinu|withdr[ae]w|enrol|screen|analysis sets?\\b|",
                       "populations?\\b|protocol deviation|\u4e2d\u6b62|\u5185\u8a33|",
                       "\u89e3\u6790\u5bfe\u8c61"),
  exposure = "(?i)exposure|dose|dosing|treatment duration|compliance|\u66dd\u9732|\u6295\u4e0e",
  ae = paste0("(?i)adverse|teae|\\bt?ae\\b|\\bsaes?\\b|death|\u6709\u5bb3\u4e8b\u8c61|",
              "\u526f\u4f5c\u7528|\u6b7b\u4ea1"),
  labs = paste0("(?i)laborator|\\blab\\b|chemistry|ha?ematology|urinalysis|shift|",
                "\u81e8\u5e8a\u691c\u67fb"),
  vitals = paste0("(?i)vital|ecg|electrocardio|blood pressure|pulse|weight|temperature|",
                  "\u30d0\u30a4\u30bf\u30eb|\u5fc3\u96fb\u56f3"),
  efficacy = paste0("(?i)response|\\borr\\b|\\bdcr\\b|survival|progression|\\bpfs\\b|\\bos\\b|",
                    "efficacy|tumou?r|duration of|endpoint|time to|\u6709\u52b9\u6027|",
                    "\u594f\u52b9|\u751f\u5b58|\u5fdc\u7b54"),
  pk = "(?i)pharmacokinetic|\\bpk\\b|concentration|\u85ac\u7269\u52d5\u614b"
)

#' The TOC's tables in batches, one family each
#'
#' A chat drafts a few reports well and many badly: the `table` prompt
#' ([tfl_ai_prompt()]) is made for 5 to 10 reports a request.  This splits
#' the TOC's tables into batches of one family each -- disposition,
#' demographics, exposure, adverse events, laboratory, vital signs,
#' efficacy, PK, other, by the words of the title (English or Japanese) --
#' so that one request holds tables that look alike, and a reviewed table of
#' a family can be the example for the rest of it ([tfl_ai_context()]'s
#' `examples`).
#'
#' @param x A [tfl_ai_read_shell()] result (its `toc`), or a data frame with
#'   `output_id` and `title` (and optionally `type`, `family`).
#' @param size The reports a batch holds at most.
#' @param types The kinds of report kept (`type`; a listing's family is
#'   `listing`, its batches of listings alone; a report whose kind is not
#'   known is kept); `NULL` for all.
#' @param families Your own families: a named character vector of regular
#'   expressions (Perl) tried on the title before the built-in ones.
#'   The reports of one shell (TOC rows sharing a shell sheet) go in one
#'   batch, whatever `size`: `size` counts shells -- a request writes a
#'   shell's reports together, their layout one.
#' @return A data frame: `output_id`, `title`, `family`, `batch` (`ae-1`,
#'   `ae-2` ...), `shell_id` (the shell's number; the report's own when the
#'   TOC names none), in the TOC's order within a batch;
#'   `split(x$output_id, x$batch)` gives the requests.
#' @examples
#' f <- system.file("ai", "example", "onco_toc_shell.xlsx", package = "tflplanner")
#' b <- tfl_ai_batches(tfl_ai_read_shell(f), size = 2)
#' b
#' split(b$output_id, b$batch)
#' @export
tfl_ai_batches <- function(x, size = 8L, types = "table", families = NULL) {
  fn <- "tfl_ai_batches()"
  toc <- if (inherits(x, "tfl_ai_shell")) x$toc else x
  if (!is.data.frame(toc) || !all(c("output_id", "title") %in% names(toc))) {
    tflspec::.ard_stop(sprintf(paste0("%s: `x` is a tfl_ai_read_shell() result, or a data frame with ",
                             "`output_id` and `title`."), fn))
  }
  if (!is.numeric(size) || length(size) != 1L || is.na(size) || size < 1) {
    tflspec::.ard_stop(sprintf("%s: `size` is one number, 1 or more.", fn))
  }
  if (!is.null(families) && (!is.character(families) || is.null(names(families)))) {
    tflspec::.ard_stop(sprintf("%s: `families` is a named character vector of regular expressions.", fn))
  }
  if (!"type" %in% names(toc)) toc$type <- rep(NA_character_, nrow(toc))
  if (!is.null(types)) toc <- toc[is.na(toc$type) | toc$type %in% types, , drop = FALSE]
  # (none of these types -- a TOC of figures only, asked for tables: none)
  if (!nrow(toc)) {
    return(data.frame(output_id = character(), title = character(), family = character(),
                      batch = character(), shell_id = character(), stringsAsFactors = FALSE))
  }
  fam <- c(families, .ai_families)
  text <- if ("text" %in% names(toc)) ifelse(is.na(toc$title), toc$text, toc$title) else toc$title
  text[is.na(text)] <- ""
  family <- if ("family" %in% names(toc)) as.character(toc$family) else rep(NA_character_, nrow(toc))
  # (a listing: its own family, its requests of listings alone)
  family[is.na(family) & toc$type %in% "listing"] <- "listing"
  for (i in which(is.na(family))) {
    hit <- names(fam)[vapply(fam, function(re) grepl(re, text[i], perl = TRUE), NA)]
    family[i] <- if (length(hit)) hit[1L] else "other"
  }
  # the reports of one shell together: its first report's family, one unit
  # of `size`
  shell_id <- if ("shell_id" %in% names(toc)) toc$shell_id else toc$output_id
  shell_id[is.na(shell_id)] <- toc$output_id[is.na(shell_id)]
  unit <- if ("shell_key" %in% names(toc)) toc$shell_key else rep(NA_character_, nrow(toc))
  unit <- ifelse(is.na(unit), paste0("\r", seq_len(nrow(toc))), unit)
  family <- family[match(unit, unit)]
  out <- data.frame(output_id = toc$output_id, title = toc$title, family = family,
                    batch = NA_character_, shell_id = shell_id, stringsAsFactors = FALSE)
  for (f in unique(family)) {
    i <- which(family == f)
    u <- match(unit[i], unique(unit[i]))
    out$batch[i] <- paste0(f, "-", (u - 1L) %/% as.integer(size) + 1L)
  }
  ord <- order(match(out$family, unique(c(names(fam), "other", "listing"))), seq_len(nrow(out)))
  out <- out[ord, , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Where each report's shell is in the workbook -- its sheet and cells (a
# sheet holding several reports: the report's rows, as .ai_shell_block()
# cuts them) and its TOC row -- what a request says when the workbook is
# attached (tfl_ai_write_requests(workbook = )).  One line a report.
.ai_shell_where <- function(x, ids) {
  toc <- x$toc
  vapply(ids, function(id) {
    i <- .ai_id_match(tflspec::.output_id_key(id), toc$key)
    if (!length(i)) return(sprintf("- %s: not in the TOC; look for it in the workbook.", id))
    r <- toc[i[1L], , drop = FALSE]
    several <- !is.null(x$sheets$book) && length(unique(x$sheets$book)) > 1L
    at_toc <- if (!is.na(r$sheet) && !is.na(r$row)) {
      sprintf(" (its TOC row: %ssheet '%s', row %d)",
              if (several) sprintf("workbook `%s`, ", x$sheets$book[1L]) else "",
              r$sheet, as.integer(r$row))
    } else ""
    if (is.na(r$shell)) {
      return(sprintf("- %s: no shell was found by its number; look for it in the workbook%s.",
                     id, at_toc))
    }
    d <- x$cells[x$cells$sheet == r$shell, , drop = FALSE]
    b <- if (!is.na(r$part_of %||% NA)) d else
      .ai_shell_block(d, r$shell_key %||% r$key, unique(c(toc$shell_key, toc$key)))
    where <- if (!nrow(b) || nrow(b) == nrow(d)) "the whole sheet" else
      sprintf("cells %s%d:%s%d", .xl_col_letter(min(b$col)), as.integer(min(b$row)),
              .xl_col_letter(max(b$col)), as.integer(max(b$row)))
    sh <- x$sheets
    if (several) {
      # several workbooks: which, and the sheet's own name in it
      k <- match(r$shell, sh$sheet)
      return(sprintf("- %s: workbook `%s`, sheet '%s', %s%s.", id, sh$book[k], sh$name[k],
                     where, at_toc))
    }
    sprintf("- %s: sheet '%s', %s%s.", id, r$shell, where, at_toc)
  }, "", USE.NAMES = FALSE)
}

# A report's id for its file, from its number as a TOC writes it: letters,
# digits, '.', '_' and '-' only ("Table 15.3.1.a" -> "Table-15.3.1.a");
# an id that is one already stays as it is
.ai_file_id <- function(x) {
  x <- trimws(tflspec::.half_width(as.character(x)))
  ok <- grepl("^[A-Za-z0-9._-]+$", x)
  y <- gsub("^-+|-+$", "", gsub("[^A-Za-z0-9._-]+", "-", x))
  ifelse(ok | is.na(x), x, y)
}

# The text of the kept cells: one part a workbook (the TOC's first)
.ai_shell_join <- function(info, keep) {
  books <- unique(info$book_path)
  paste(unlist(lapply(books, function(b) {
    bi <- info[info$book_path == b, , drop = FALSE]
    bc <- keep$cells[keep$cells$sheet %in% bi$sheet, , drop = FALSE]
    if (!nrow(bc) && !identical(b, books[1L])) return(NULL)
    .ai_shell_text(bi$book[1L], bi, bc, keep$outputs)
  })), collapse = "\n\n")
}

# A read workbook's text for some of its reports, from what was read (its
# cells, sheets and TOC) -- not the file again: a request's shell, never
# cut.  As tfl_ai_read_shell(path, outputs = , max_chars = Inf) gives it.
.ai_shell_for <- function(sh, outputs, fn = "tfl_ai_read_shell()") {
  info <- sh$sheets
  info$book_path <- sh$books$path[match(info$book, sh$books$book)]
  toc_name <- info$sheet[info$role %in% "toc"]
  keep <- .ai_shell_keep(sh$cells, info, sh$toc, toc_name, outputs, sh$args$sheets, fn)
  sh$text <- .ai_shell_join(info, keep)
  sh$outputs <- keep$outputs
  sh$truncated <- FALSE
  sh
}

# A request's lines for its reports' TOC rows, when the TOC says more than a
# number and a title, or reports share a shell, or one has none: a line a
# report -- its shell (or that there is none), its title, population and
# the row's other columns as the TOC writes them (a flag of parts: p1 / p2
# / both) -- and, for reports sharing a shell, that each is a report file
# of its own with the layout in common.
.ai_toc_row_lines <- function(x, ids) {
  toc <- x$toc
  if (is.null(toc$shell_id)) return(character())
  i <- vapply(ids, function(id) {
    k <- .ai_id_match(tflspec::.output_id_key(id), toc$key)
    if (length(k)) k[1L] else NA_integer_
  }, 1L)
  r <- toc[i[!is.na(i)], , drop = FALSE]
  if (!nrow(r)) return(character())
  shared <- duplicated(r$shell_key) | duplicated(r$shell_key, fromLast = TRUE)
  rich <- any(!is.na(r$info) | !is.na(r$population) | is.na(r$shell) | shared |
                r$shell_id != r$output_id)
  if (!rich) return(character())
  lines <- vapply(seq_len(nrow(r)), function(k) {
    paste0("- ", r$output_id[k], ": ",
           if (is.na(r$shell[k])) sprintf("no shell (the TOC names %s; no sheet of it was found)",
                                          r$shell_id[k])
           else sprintf("shell %s (sheet '%s')", r$shell_id[k], r$shell[k]),
           if (!is.na(r$title[k])) paste0("; title: ", r$title[k]),
           if (!is.na(r$population[k])) paste0("; population: ", r$population[k]),
           if (!is.na(r$program[k])) paste0("; program: ", r$program[k]),
           if (!is.na(r$file[k])) paste0("; file: ", r$file[k]),
           if (!is.na(r$info[k])) paste0("; ", r$info[k]))
  }, "")
  head <- "The reports of this request, as their TOC rows say them:"
  tail <- c(
    if (any(shared)) paste(
      "Reports sharing a shell are each a report file of their own (its id the TOC's number),",
      "the layout the shell's; what differs is in their TOC row (the title, the population,",
      "a subgroup, a flag)."),
    if (any(is.na(r$shell))) paste(
      "A report with no shell: write it from its TOC row and the shells of reports like it,",
      "and say what you took as assumptions."),
    paste(
      "A TOC row can be several reports (parts, phases, subgroups, a parameter or a visit",
      "each): read the split from its columns above and the shell's text, and write a report",
      "file for each, as the instructions say."))
  c(head, lines, "", tail, if (length(tail)) "")
}
