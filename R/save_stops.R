# The guard of a save: a program that had no stop of its own as it is on
# disk, and that the save would write with one (a definition the code cannot
# be written from: "{COMPANY} has no value ..."), is said before the save is
# done.  The save then writes nothing, and the app asks (do_save()).

# The programs of a save (`files`, .save_study()'s: file, status) that newly
# stop: data.frame(id, program, reason), one row a program.  `snap` is the
# folder as it was (.save_snapshot()); `ids` the output IDs by the reports'
# program (an ARD program is named by its own).  A program new in the study
# never ran, and one that stopped already is not said again
.newly_stopping <- function(root, files, snap, ids = character()) {
  out <- data.frame(id = character(), program = character(), reason = character(),
                    stringsAsFactors = FALSE)
  for (f in files$file[files$status %in% c("written", "rewritten")]) {
    if (!grepl("[.]R$", f) || !file.exists(f)) next
    rel <- substring(f, nchar(root) + 2L)
    was <- snap[[rel]]
    if (is.null(was)) next
    why <- .program_stop(readLines(f, warn = FALSE, encoding = "UTF-8"))
    if (is.na(why)) next
    was <- strsplit(rawToChar(was[was != as.raw(0L)]), "\r?\n", useBytes = TRUE)[[1L]]
    if (!is.na(.program_stop(was))) next
    id <- names(ids)[match(basename(f), ids)]
    if (is.na(id)) id <- tools::file_path_sans_ext(basename(f))
    out[nrow(out) + 1L, ] <- list(id, rel, .stop_reason(why, id))
  }
  out
}

# The message of the stop() a program runs into whatever its data: one at
# the start of a line, outside any `if`; NA when it has none
.program_stop <- function(code) {
  i <- which(startsWith(code, "stop("))
  if (!length(i)) return(NA_character_)
  # (its message may take more than one line)
  for (n in 0:5) {
    e <- tryCatch(parse(text = code[i[1L]:min(length(code), i[1L] + n)], encoding = "UTF-8")[[1L]],
                  error = function(e) NULL)
    if (is.call(e)) return(if (length(e) > 1L && is.character(e[[2L]])) e[[2L]] else "")
  }
  ""
}

# A stop's message without the report it names, so that the reports with one
# reason are said together
.stop_reason <- function(why, id) {
  for (x in c(sprintf("tflplanner: the definition of %s does not hold: ", id), sprintf("report %s: ", id),
              sprintf(" of report %s", id))) {
    why <- sub(x, "", why, fixed = TRUE)
  }
  why
}

# ... in the screen's language, line by line; not the whole of a long one
.stop_reason_view <- function(why, t = identity, lines = 3L) {
  x <- strsplit(why, "\n", fixed = TRUE)[[1L]]
  x[x == "a key it does not take:"] <- t("a key it does not take:")
  x <- vapply(x, .error_view, "", t, USE.NAMES = FALSE)
  paste(c(utils::head(x, lines), if (length(x) > lines) "..."), collapse = "\n")
}

# What stops a save that would newly stop programs: its `stops`, the rows
.save_stops_condition <- function(stops) {
  structure(class = c("tflplanner_save_stops", "error", "condition"),
            list(message = sprintf("The save would make %d programs stop when they are run.", nrow(stops)),
                 call = NULL, stops = stops))
}

# The question's dialog: the reports by their reason, the longest list first
.save_stops_modal <- function(stops, t = identity, shown = 8L) {
  # (a report's program and its ARD program with the same reason: once)
  by <- lapply(split(stops$id, factor(stops$reason, unique(stops$reason))), unique)
  by <- by[order(-lengths(by))]
  one <- function(ids, why) {
    more <- length(ids) - shown
    shiny::tags$li(class = "mb-2",
                   shiny::strong(style = "overflow-wrap: anywhere;",
                                 shiny::HTML(paste(sprintf('<span class="text-nowrap">%s</span>',
                                                           htmltools::htmlEscape(utils::head(ids, shown))), collapse = ", "))),
                   if (more > 0L) sprintf(t("and %d more"), more),
                   shiny::div(class = "small text-muted", style = "white-space: pre-line;", .stop_reason_view(why, t)))
  }
  n <- length(unique(stops$id))
  shiny::modalDialog(
    title = t("This save would make reports fail"),
    shiny::p(sprintf(if (n == 1L) {
      t("If you save now, %d report that ran until now will fail at its next run. Nothing is saved yet.")
    } else t("If you save now, %d reports that ran until now will fail at their next run. Nothing is saved yet."), n)),
    shiny::tags$ul(style = "max-height: 45vh; overflow-y: auto;", unname(Map(one, by, names(by)))),
    footer = shiny::tagList(
      .btn("save_stops_ok", t("Save as it is"), class = "btn-outline-danger"),
      shiny::tagAppendAttributes(shiny::modalButton(t("Do not save")), class = "btn-primary")),
    easyClose = TRUE)
}

# Asked when a save was made for something else -- another study or report opened,
# tflplanner closed -- and was refused, or held reports back (.hold_back()).
# `refused`: the texts of it (.save_refused_text()); `leaves`: what goes on, "close"
# (tflplanner) or "open" (another study or report).
.save_held_modal <- function(refused, t = identity, leaves = c("open", "close")) {
  go <- switch(match.arg(leaves), close = t("Close anyway"), open = t("Open anyway"))
  shiny::modalDialog(
    title = t("Not everything was saved"),
    shiny::tags$ul(class = "ps-3", style = "max-height: 45vh; overflow-y: auto;",
                   lapply(unname(refused), function(x) shiny::tags$li(style = "white-space: pre-line;", x))),
    shiny::p(t("What is not saved can be brought back the next time you open this study.")),
    footer = shiny::tagList(
      .btn("held_go", go, class = "btn-outline-secondary"),
      .btn("held_back", t("Go back"), class = "btn-primary"),
      # (a dialog takes the focus itself as it opens: then the button)
      shiny::tags$script(shiny::HTML("$('#shiny-modal').one('shown.bs.modal', function() { $('#held_back').trigger('focus'); });"))),
    easyClose = FALSE)
}

# What there is to say of do_save()'s answer `ok` when all but some reports were saved, or NULL
.saved_but <- function(ok, t = identity) {
  held <- attr(ok, "held")
  if (length(held)) sprintf(t("The study was saved, but not report %s: its change is still unsaved."), paste(held, collapse = ", "))
}
