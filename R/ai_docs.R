# ============================================================================
#  A document as text the agent can read: a Word file (.docx), a PDF, a
#  workbook (.xlsx), slides (.pptx), a .csv / .tsv, an .rtf, an .html page
#  as Markdown -- the headings kept, the tables as Markdown
#  tables, a PDF's pages marked.  tfl_ai_prepare(docs = ) writes it beside
#  the document in ai/docs/, and AGENTS.md names the text.
# ============================================================================

#' A document as Markdown text for the agent
#'
#' An agent in the editor reads text; a SAP in Word or PDF, or a workbook,
#' reaches it as nothing.  This turns one into Markdown: a `.docx`'s
#' paragraphs with its heading styles as `#` headings, its list paragraphs
#' as `-` items and its tables as Markdown tables (needs the officer
#' package); a `.pdf`'s text page by page, each page marked `<!-- page n
#' -->` (needs pdftools); a `.xlsx` / `.xls` sheet by sheet, each sheet a
#' heading and a Markdown table of its cells (readxl); a `.pptx` slide by
#' slide, each slide a heading, its text and its tables (officer); a
#' `.csv` / `.tsv` as one Markdown table; an `.rtf` (a TLF or a shell) as
#' its paragraphs and its table rows as Markdown tables; an `.html` /
#' `.htm` page as its headings, tables and text.  A `.md`, `.txt`, `.xml`,
#' `.json`, `.yaml` or `.yml` is its own text.  An old binary `.doc` /
#' `.ppt` is not read: save it as `.docx` / `.pptx`.  [tfl_ai_prepare()] calls it for `docs = ` and for the
#' TOC / SHELL workbook the agent may open, and names the text files in
#' `AGENTS.md`.
#'
#' @param path The document.
#' @param file A file to write the text to (UTF-8), or `NULL`.
#' @return The text, one string (Markdown), invisibly when written to
#'   `file`.
#' @examples
#' if (requireNamespace("openxlsx", quietly = TRUE)) {
#'   xl <- tempfile(fileext = ".xlsx")
#'   openxlsx::write.xlsx(list(Sets = data.frame(Set = c("SAF", "FAS"),
#'                                               Definition = c("treated", "randomized"))), xl)
#'   cat(tfl_ai_doc_text(xl))
#' }
#' @export
tfl_ai_doc_text <- function(path, file = NULL) {
  fn <- "tfl_ai_doc_text()"
  if (!is.character(path) || length(path) != 1L || !file.exists(path)) {
    tflspec::.ard_stop(sprintf("%s: no file '%s'.", fn, path))
  }
  ext <- tolower(tools::file_ext(path))
  if (ext %in% c("doc", "ppt")) {
    tflspec::.ard_stop(sprintf(paste0(
      "%s: '%s' is an old binary Office file, which this does not read: save it as .%sx ",
      "and give that."), fn, basename(path), ext))
  }
  formats <- .ai_doc_formats()
  if (!ext %in% names(formats)) {
    tflspec::.ard_stop(sprintf("%s: '%s' is not a document this reads (%s).", fn, basename(path),
                               .ai_doc_format_list()))
  }
  text <- formats[[ext]]$read(path, fn)
  if (!is.null(file)) {
    tflspec::.ai_write_text(text, file)
    return(invisible(text))
  }
  text
}

# The formats tfl_ai_doc_text() reads, the one list of them: each its
# reader and whether tfl_ai_prepare() writes a Markdown copy of it in
# ai/docs/ (`copy`; a .md / .txt, .xml, .json or .yaml is text already).
# The stop for another format and the AI tab's help name these.
.ai_doc_formats <- function() {
  as_is <- list(read = function(path, fn) .ai_doc_lines(path), copy = FALSE)
  conv <- function(f) list(read = f, copy = TRUE)
  list(
    docx = conv(.ai_doc_docx),
    pptx = conv(.ai_doc_pptx),
    pdf = conv(.ai_doc_pdf),
    xlsx = conv(.ai_doc_xlsx), xlsm = conv(.ai_doc_xlsx), xls = conv(.ai_doc_xlsx),
    csv = conv(function(path, fn) .ai_doc_csv(path, ",")),
    tsv = conv(function(path, fn) .ai_doc_csv(path, "\t")),
    rtf = conv(function(path, fn) .ai_doc_rtf(path)),
    html = conv(function(path, fn) .ai_doc_html(path)), htm = conv(function(path, fn) .ai_doc_html(path)),
    md = as_is, markdown = as_is, txt = as_is, xml = as_is, json = as_is, yaml = as_is, yml = as_is)
}

# the formats as ".docx, .pptx, ...": all, or only those with a Markdown copy
.ai_doc_format_list <- function(copy = NULL) {
  f <- .ai_doc_formats()
  if (!is.null(copy)) f <- Filter(function(x) identical(x$copy, copy), f)
  paste0(".", names(f), collapse = ", ")
}

# the formats tfl_ai_prepare() writes a Markdown copy of
.ai_doc_exts <- function() names(Filter(function(x) x$copy, .ai_doc_formats()))

# a text file as it is
.ai_doc_lines <- function(path) {
  paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

.ai_doc_need <- function(pkg, ext, fn) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    tflspec::.ard_stop(sprintf("%s: reading .%s files needs the %s package: install.packages(\"%s\").",
                      fn, ext, pkg, pkg))
  }
}

# a cell's text in a Markdown table: one line, | escaped
.ai_doc_cell <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("\\s*\n\\s*", " ", x)
  gsub("|", "\\|", trimws(x), fixed = TRUE)
}

# rows (a list of character vectors, the first the header) as a Markdown table
.ai_doc_table <- function(rows) {
  if (!length(rows)) return(character())
  n <- max(lengths(rows))
  rows <- lapply(rows, function(r) c(.ai_doc_cell(r), rep("", n - length(r))))
  line <- function(r) paste0("| ", paste(r, collapse = " | "), " |")
  c(line(rows[[1L]]), paste0("|", paste(rep(" --- |", n), collapse = "")),
    vapply(rows[-1L], line, ""), "")
}

# A Word file: its paragraphs and tables in order (officer::docx_summary()),
# a heading style as a Markdown heading, a list paragraph as an item
.ai_doc_docx <- function(path, fn) {
  .ai_doc_need("officer", "docx", fn)
  s <- officer::docx_summary(officer::read_docx(path))
  s <- s[order(s$doc_index), , drop = FALSE]
  out <- character()
  i <- 1L
  n <- nrow(s)
  while (i <= n) {
    if (identical(s$content_type[i], "table cell")) {
      # a table: its cells until the next paragraph (a new table starts
      # when the row numbering starts again)
      j <- i
      while (j + 1L <= n && identical(s$content_type[j + 1L], "table cell") &&
             !(s$row_id[j + 1L] == 1L && s$cell_id[j + 1L] == 1L && s$row_id[j] >= 1L &&
               j > i)) {
        j <- j + 1L
      }
      cells <- s[i:j, , drop = FALSE]
      rows <- lapply(split(cells, cells$row_id), function(r) r$text[order(r$cell_id)])
      out <- c(out, .ai_doc_table(unname(rows)))
      i <- j + 1L
      next
    }
    txt <- trimws(s$text[i] %||% "")
    style <- tolower(s$style_name[i] %||% "")
    if (is.na(style)) style <- ""
    lvl <- regmatches(style, regexpr("[0-9]+$", style))
    if (grepl("^(heading|title|\u898b\u51fa\u3057)", style)) {
      k <- if (grepl("^title", style)) 1L else if (length(lvl)) as.integer(lvl) else 1L
      if (nzchar(txt)) out <- c(out, "", paste(strrep("#", min(k, 6L)), txt), "")
    } else if (nzchar(txt)) {
      is_list <- grepl("list", style, fixed = TRUE) || !is.na(s$num_id[i] %||% NA)
      out <- c(out, if (is_list) paste("-", txt) else c(txt, ""))
    }
    i <- i + 1L
  }
  .ai_doc_tidy(out)
}

# A PowerPoint file: slide by slide (officer::pptx_summary()), each slide a
# heading, its paragraphs as text and each table as a Markdown table
.ai_doc_pptx <- function(path, fn) {
  .ai_doc_need("officer", "pptx", fn)
  s <- officer::pptx_summary(officer::read_pptx(path))
  out <- character()
  for (k in sort(unique(s$slide_id))) {
    sl <- s[s$slide_id == k, , drop = FALSE]
    out <- c(out, "", paste("## Slide", k), "")
    done <- character()
    for (i in seq_len(nrow(sl))) {
      if (identical(sl$content_type[i], "table cell")) {
        if (sl$id[i] %in% done) next
        done <- c(done, sl$id[i])
        cells <- sl[sl$content_type == "table cell" & sl$id == sl$id[i], , drop = FALSE]
        rows <- lapply(split(cells, cells$row_id), function(r) r$text[order(r$cell_id)])
        out <- c(out, "", .ai_doc_table(unname(rows)))
      } else if (nzchar(txt <- trimws(sl$text[i] %||% ""))) {
        out <- c(out, txt, "")
      }
    }
  }
  .ai_doc_tidy(out)
}

# A .csv / .tsv file: one Markdown table, the first row its header
.ai_doc_csv <- function(path, sep) {
  d <- tryCatch(utils::read.table(path, sep = sep, header = FALSE, colClasses = "character",
                                  quote = "\"", na.strings = character(), fill = TRUE,
                                  comment.char = "", fileEncoding = "UTF-8-BOM",
                                  blank.lines.skip = TRUE, strip.white = TRUE),
                error = function(e) NULL)
  if (is.null(d) || !nrow(d)) return("(empty)")
  .ai_doc_tidy(.ai_doc_table(lapply(seq_len(nrow(d)), function(i) unlist(d[i, ], use.names = FALSE))))
}

# An RTF file (a TLF or a shell): its paragraphs as text and its table rows
# (\cell ... \row) as Markdown tables; the font, colour and style tables,
# pictures and the {\* } destinations dropped.  A run of one-cell rows (a
# title or a footnote in a table) is text.
.ai_doc_rtf <- function(path) {
  x <- paste(readLines(path, warn = FALSE), collapse = "\n")
  x <- gsub("(\\\\[a-zA-Z]+-?[0-9]*)\r?\n", "\\1 ", x, perl = TRUE)
  x <- gsub("\r?\n", "", x, perl = TRUE)
  x <- .rtf_drop_groups(x, c("fonttbl", "colortbl", "stylesheet", "info", "pict", "listtable",
                             "listoverridetable", "generator", "\\*"))
  at <- gregexpr("\\\\(par|cell|row)(?![a-zA-Z])", x, perl = TRUE)[[1L]]
  if (at[1L] < 0L) return(.ai_doc_tidy(.rtf_plain(x)))
  len <- attr(at, "match.length")
  starts <- c(1L, at + len)
  pieces <- substring(x, starts[-length(starts)], at - 1L)
  ends <- substring(x, at + 1L, at + len - 1L)
  out <- character()
  rows <- list()
  cells <- character()
  cur <- character()
  flush <- function() {
    if (!length(rows)) return(character())
    rows <<- Filter(function(r) any(nzchar(r)), rows)
    res <- if (!length(rows)) character() else if (max(lengths(rows)) == 1L) {
      c(unlist(rows), "")
    } else {
      c("", .ai_doc_table(rows))
    }
    rows <<- list()
    res
  }
  for (i in seq_along(pieces)) {
    txt <- .rtf_plain(pieces[i])
    if (ends[i] == "par") {
      if (length(cells) || grepl("\\\\intbl(?![a-z])", pieces[i], perl = TRUE)) {
        cur <- c(cur, txt)
      } else {
        out <- c(out, flush(), if (nzchar(txt)) c(txt, ""))
      }
    } else if (ends[i] == "cell") {
      cells <- c(cells, trimws(paste(c(cur[nzchar(cur)], txt), collapse = " ")))
      cur <- character()
    } else {
      rows[[length(rows) + 1L]] <- cells
      cells <- character()
      cur <- character()
    }
  }
  tail_txt <- .rtf_plain(substring(x, starts[length(starts)]))
  .ai_doc_tidy(c(out, flush(), if (nzchar(tail_txt)) tail_txt))
}

# An HTML page: its headings as Markdown headings, its tables as Markdown
# tables, the rest as text (no scripts or styles)
.ai_doc_html <- function(path) {
  x <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  x <- gsub("(?is)<!--.*?-->|<(script|style|head)\\b.*?</\\1\\s*>", " ", x, perl = TRUE)
  inner <- function(h) .ai_html_decode(gsub("\\s+", " ", gsub("<[^>]*>", " ", h, perl = TRUE), perl = TRUE))
  tables <- regmatches(x, gregexpr("(?is)<table\\b.*?</table\\s*>", x, perl = TRUE))[[1L]]
  md <- lapply(tables, function(tb) {
    trs <- regmatches(tb, gregexpr("(?is)<tr\\b.*?</tr\\s*>", tb, perl = TRUE))[[1L]]
    rows <- lapply(trs, function(tr) {
      vapply(regmatches(tr, gregexpr("(?is)<t[hd]\\b.*?</t[hd]\\s*>", tr, perl = TRUE))[[1L]],
             function(td) trimws(inner(td)), "", USE.NAMES = FALSE)
    })
    paste(.ai_doc_table(Filter(length, rows)), collapse = "\n")
  })
  for (k in seq_along(tables)) {
    x <- sub("(?is)<table\\b.*?</table\\s*>", sprintf("\n\001T%d\001\n", k), x, perl = TRUE)
  }
  hs <- gregexpr("(?is)<h([1-6])\\b[^>]*>(.*?)</h\\1\\s*>", x, perl = TRUE)
  regmatches(x, hs) <- lapply(regmatches(x, hs), function(m) {
    vapply(m, function(h) {
      n <- as.integer(sub("(?is)^<h([1-6]).*", "\\1", h, perl = TRUE))
      paste0("\n\n", strrep("#", n), " ", trimws(inner(h)), "\n\n")
    }, "", USE.NAMES = FALSE)
  })
  x <- gsub("(?i)<br\\s*/?>", "\n", x, perl = TRUE)
  x <- gsub("(?i)<li\\b[^>]*>", "\n- ", x, perl = TRUE)
  x <- gsub("(?i)</li\\s*>", "", x, perl = TRUE)
  x <- gsub("(?i)</?(p|div|ul|ol|section|article|blockquote|pre)\\b[^>]*>", "\n\n", x, perl = TRUE)
  x <- gsub("<[^>]*>", " ", x, perl = TRUE)
  lines <- strsplit(x, "\n", fixed = TRUE)[[1L]]
  lines <- trimws(gsub("[ \t]+", " ", .ai_html_decode(lines), perl = TRUE))
  lines <- unlist(lapply(lines, function(l) {
    k <- regmatches(l, regexec("^\001T([0-9]+)\001$", l))[[1L]]
    if (length(k)) c("", md[[as.integer(k[2L])]], "") else l
  }), use.names = FALSE)
  .ai_doc_tidy(lines)
}

# HTML character references as text
.ai_html_decode <- function(x) {
  num <- gregexpr("&#([0-9]+|[xX][0-9a-fA-F]+);", x, perl = TRUE)
  regmatches(x, num) <- lapply(regmatches(x, num), function(m) {
    v <- sub("^&#", "", sub(";$", "", m))
    hex <- grepl("^[xX]", v)
    n <- ifelse(hex, strtoi(substring(v, 2L), 16L), suppressWarnings(as.integer(v)))
    vapply(n, function(i) if (is.na(i)) "" else intToUtf8(i), "")
  })
  ents <- c(nbsp = " ", lt = "<", gt = ">", quot = "\"", apos = "'", amp = "&")
  for (e in names(ents)) x <- gsub(sprintf("&%s;", e), ents[[e]], x, fixed = TRUE)
  x
}

# A PDF: its text page by page (pdftools::pdf_text()), each page marked
.ai_doc_pdf <- function(path, fn) {
  .ai_doc_need("pdftools", "pdf", fn)
  pages <- pdftools::pdf_text(path)
  out <- unlist(lapply(seq_along(pages), function(k) {
    lines <- strsplit(pages[k], "\n", fixed = TRUE)[[1L]]
    lines <- sub("\\s+$", "", lines)
    c(sprintf("<!-- page %d -->", k), "", lines, "")
  }), use.names = FALSE)
  .ai_doc_tidy(out)
}

# A workbook: each sheet a heading and a table of its cells, as text
.ai_doc_xlsx <- function(path, fn) {
  out <- character()
  for (sh in readxl::excel_sheets(path)) {
    d <- tryCatch(suppressMessages(readxl::read_excel(path, sh, col_names = FALSE,
                                                      col_types = "text",
                                                      .name_repair = "minimal")),
                  error = function(e) NULL)
    out <- c(out, "", paste("##", sh), "")
    if (is.null(d) || !nrow(d)) {
      out <- c(out, "(empty)", "")
      next
    }
    d <- as.data.frame(d, stringsAsFactors = FALSE)
    keep <- rowSums(!is.na(d) & nzchar(trimws(as.matrix(d)))) > 0L
    d <- d[keep, , drop = FALSE]
    rows <- lapply(seq_len(nrow(d)), function(i) unlist(d[i, ], use.names = FALSE))
    out <- c(out, .ai_doc_table(rows))
  }
  .ai_doc_tidy(out)
}

# one blank line at most between blocks, none at the ends
.ai_doc_tidy <- function(lines) {
  lines <- sub("\\s+$", "", lines)
  blank <- !nzchar(lines)
  lines <- lines[!(blank & c(TRUE, blank[-length(blank)]))]
  while (length(lines) && !nzchar(lines[length(lines)])) lines <- lines[-length(lines)]
  paste(lines, collapse = "\n")
}

# file.copy() that leaves a file alone when it is copied onto itself: on
# Windows, copying a file onto its own path truncates it to nothing (a
# document the person had put into ai/docs/ already and then named).  `to`
# is a file path each, or one folder.
.file_copy_safe <- function(from, to, overwrite = TRUE) {
  if (!length(from)) return(invisible(logical()))
  dest <- if (length(to) == 1L && dir.exists(to)) file.path(to, basename(from)) else to
  norm <- function(p) normalizePath(p, winslash = "/", mustWork = FALSE)
  same <- file.exists(dest) & tolower(norm(from)) == tolower(norm(dest))
  ok <- same
  if (any(!same)) ok[!same] <- file.copy(from[!same], dest[!same], overwrite = overwrite)
  invisible(ok)
}

# The documents the person gave (6-2-3-4-4).  Every one stands in the study's
# docs/: one inside the study stays where it is, one from outside is copied
# there (another file of that name in docs/ stops, .ai_book_into_docs()).
# ai/docs/ holds only what the agent and the send read: the text made of a
# .docx / .pdf / workbook ... (ai/docs/<name>.md), the copy of a .md / .txt
# or other text file.  A document an earlier version put into ai/docs/ and
# named from there stays there, nothing moved, its text beside it as before.
# The paths the agent reads (from the study folder) are those texts; `from`:
# the document in docs/ a text stands for (study-relative; NA for an earlier
# study's text file).
.ai_docs_place <- function(dir, docs) {
  if (!length(docs)) return(list(refs = character(), files = character(), from = character()))
  rd_ <- file.path(dir, "ai", "docs")
  norm <- function(p) normalizePath(p, winslash = "/", mustWork = FALSE)
  under <- function(p, d) startsWith(tolower(norm(p)), tolower(paste0(norm(d), "/")))
  earlier <- vapply(docs, under, NA, d = rd_, USE.NAMES = FALSE)
  text_kind <- tolower(tools::file_ext(docs)) %in% .ai_doc_exts()
  # (the text file each one gives in ai/docs/: two of one name would write over each other)
  name <- ifelse(text_kind, paste0(tools::file_path_sans_ext(basename(docs)), ".md"), basename(docs))
  if (anyDuplicated(tolower(name))) {
    stop(sprintf("Two documents give the same file %s in ai/docs/: rename one.",
                 name[duplicated(tolower(name))][1L]), call. = FALSE)
  }
  dir.create(rd_, recursive = TRUE, showWarnings = FALSE)
  refs <- character(length(docs))
  from <- rep(NA_character_, length(docs))
  files <- character()
  for (i in seq_along(docs)) {
    orig <- if (earlier[i]) norm(docs[i]) else .ai_book_into_docs(docs[i], dir)
    to <- file.path(rd_, name[i])
    if (text_kind[i]) {
      tfl_ai_doc_text(orig, file = to)
    } else if (!earlier[i]) {
      .file_copy_safe(orig, to)
    }
    refs[i] <- file.path("ai", "docs", name[i])
    files <- c(files, to)
    from[i] <- if (earlier[i]) {
      if (text_kind[i]) file.path("ai", "docs", basename(docs[i])) else NA_character_
    } else substring(norm(orig), nchar(norm(dir)) + 2L)
  }
  list(refs = gsub("\\\\", "/", refs), files = files, from = gsub("\\\\", "/", from))
}

# The text of a document made anew when the document is newer (a new version
# of the SAP put over docs/sap.docx): each kept doc whose original in docs/
# is newer than its text in ai/docs/.  Gives the texts rewritten.  An earlier
# study's text file (no original named) and a document gone are left alone.
.ai_docs_refresh <- function(dir) {
  x <- .ai_agent_inputs_read(dir)
  if (is.null(x) || !length(x$docs)) return(invisible(character()))
  done <- character()
  for (i in seq_along(x$docs)) {
    from <- x$docs_from[i]
    if (is.na(from) || !nzchar(from) || startsWith(from, "ai/")) next
    orig <- file.path(dir, from)
    txt <- file.path(dir, x$docs[i])
    if (!file.exists(orig) || !file.exists(txt) || !isTRUE(file.mtime(orig) > file.mtime(txt))) next
    if (tolower(tools::file_ext(orig)) %in% .ai_doc_exts()) tfl_ai_doc_text(orig, file = txt) else
      .file_copy_safe(orig, txt)
    # (said once: the next send finds the text as new as the document)
    message(sprintf("%s is newer than its text: %s was made again.", from, x$docs[i]))
    done <- c(done, x$docs[i])
  }
  invisible(done)
}
