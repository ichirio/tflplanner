# An official run that ends before its run folder exists says why (5-2-9,
# 5-6-1-2).  Its output is a file the process writes (`out`, kept in the
# home beside the run's record, so an app opened again while the run goes
# on finds it); this reads the end of it: the runner's refusals in the app's
# words, the guard's sentence (status 97, R/child_guard.R), an error of R's
# own with the file and line where it names them, and else "ended before it
# began" with the last lines.  Nothing but what the output says: no file of
# the person's is read.

# The output file of the study's official run, in the home
.run_out_file <- function(study_id, home = tflplanner_home()) {
  file.path(.live_dir(home), paste0(tflspec::.file_safe(study_id), ".run-output.txt"))
}

# `lines`: the run's output; list(kind, title, detail, hint): `title` and
# `hint` in the app's language, `detail` the lines of the output the reason
# names (a file, a report, the error), as the output has them
.run_ended_why <- function(lines, t = tr) {
  lines <- sub("\r$", "", as.character(lines))
  lines <- lines[!is.na(lines)]
  after <- function(i, n = 8L) {
    j <- i + seq_len(n)
    j <- j[j <= length(lines)]
    d <- character()
    for (k in j) { if (!grepl("^  \\S", lines[k])) break; d <- c(d, trimws(lines[k])) }
    substr(d, 1L, 300L)
  }
  out <- function(kind, title, hint, detail = character()) {
    list(kind = kind, title = title, hint = hint, detail = detail)
  }
  g <- .guard_from_output(lines)
  if (length(g)) {
    return(out("guard", g[[1L]], if (length(g) > 1L) paste(g[-1L], collapse = " ") else "", character()))
  }
  i <- grep("^The run was not started: it would read or write outside its batch folder", lines)[1L]
  if (!is.na(i)) {
    return(out("paths", t("The run was not started: a program reads or writes a file outside the study folder."),
               t("Copy the file under the study's data/ folder (ADaM: data/adam/), write its path on the Datasets screen as data/adam/<file name>, save, then start again."),
               .run_paths_detail(after(i, 400L), t)))
  }
  i <- grep("^The run was not started: a selected report reads the ARD", lines)[1L]
  if (!is.na(i)) {
    return(out("ard_reads", t("The run was not started: a selected report reads the ARD of a report the run does not select."),
               t("Select the reports it reads too, or leave this report out, then start again."), after(i)))
  }
  i <- grep("^The copy does not match the study", lines)[1L]
  if (!is.na(i)) {
    return(out("changed", t("The run was not started: a file was saved while the run folder was being made."),
               t("Wait until saving is done, then start again."), substr(sub("^[^:]*: ", "", lines[i]), 1L, 300L)))
  }
  i <- grep("^(The batch folder could not be made|Cannot make a batch folder)", lines)[1L]
  if (!is.na(i)) {
    return(out("folder", t("The run folder could not be made."),
               t("Check that the study's runs folder can be written to, then start again."), substr(lines[i], 1L, 300L)))
  }
  i <- grep("^Nothing to run[.]", lines)[1L]
  if (!is.na(i)) {
    return(out("nothing", t("The run was not started: no report is selected."),
               t("Select at least one report, then start again.")))
  }
  e <- grep("^(Error|.* \u3067\u30a8\u30e9\u30fc|\u30a8\u30e9\u30fc)", lines)[1L]
  if (!is.na(e)) {
    msg <- lines[e]
    # (a call that is too long puts the message on the next line)
    if (nchar(trimws(sub("^[^:]*:", "", msg))) == 0L && e < length(lines)) msg <- paste(msg, trimws(lines[e + 1L]))
    at <- regmatches(msg, regexpr("[A-Za-z0-9_./\\\\:-]+[.][Rr][:#][0-9]+", msg))
    return(out("error", t("The run stopped before it began: R reported an error."),
               t("Look at the file and line it names, save the study, then start again."),
               c(substr(msg, 1L, 400L), if (length(at)) paste0(t("Where:"), " ", at))))
  }
  last <- utils::tail(lines[nzchar(trimws(lines))], 8L)
  out("unknown", t("The run was not started: it stopped before its run folder was made."),
      t("If it happens again, tell the person in charge and give these lines."), substr(last, 1L, 300L))
}

# The lines of a refusal for paths: a data path the study cannot run with said once
# for the file, with the reports whose programs read it (the runner says it once
# for each program), each reason a sentence of its own for t(); any other line (a
# study source file, a string of the study's code with its file and line) as the
# output has it
.run_paths_detail <- function(d, t = tr) {
  out_re <- "^Data path '(.*?)' \\((.*?)\\) (.*?), outside the study folder: "
  map_re <- "^Data path '(.*?)' \\((.*?)\\) is not mapped to a data-folder variable: "
  m1 <- regmatches(d, regexec(out_re, d))
  m2 <- regmatches(d, regexec(map_re, d))
  kind <- rep(NA_character_, length(d))
  file <- prog <- rep("", length(d))
  for (i in seq_along(d)) {
    if (length(m1[[i]]) == 4L) {
      kind[i] <- if (grepl("absolute", m1[[i]][4L])) "abs" else if (grepl("[.][.]", m1[[i]][4L])) "dots" else "empty"
      file[i] <- m1[[i]][2L]; prog[i] <- m1[[i]][3L]
    } else if (length(m2[[i]]) == 3L) {
      kind[i] <- "map"; file[i] <- m2[[i]][2L]; prog[i] <- m2[[i]][3L]
    }
  }
  hit <- !is.na(kind)
  rep_id <- sub("[.][Rr]$", "", basename(prog))
  key <- paste(kind, file, sep = "\r")
  first <- which(hit)[match(unique(key[hit]), key[hit])]
  fmt <- c(abs = t("%s lies outside the study folder (full path). Read by: %s"),
           dots = t("%s lies outside the study folder (a path with .. in it). Read by: %s"),
           empty = t("A data path is empty (%s). Read by: %s"),
           map = t("%s is not in a data folder of the study (data/adam, data/sdtm, data/other). Read by: %s"))
  out <- d
  for (i in first) {
    k <- key == key[i] & hit
    out[i] <- sprintf(fmt[[kind[i]]], file[i], paste(unique(rep_id[k]), collapse = ", "))
  }
  out[hit & !seq_along(d) %in% first] <- NA_character_
  unique(out[!is.na(out)])
}

# The Runs page's box for it: dismissable, with its detail lines
.run_ended_why_ui <- function(why, close_id) {
  if (is.null(why)) return(NULL)
  shiny::div(
    class = "alert alert-warning alert-dismissible py-2 small my-2 run-why",
    shiny::tags$button(type = "button", class = "btn-close", `aria-label` = "Close",
                       onclick = sprintf("Shiny.setInputValue('%s', Date.now(), {priority: 'event'})", close_id)),
    shiny::div(class = "fw-bold", why$title),
    if (length(why$detail)) shiny::tags$ul(class = "mb-1", lapply(why$detail, shiny::tags$li)),
    if (nzchar(why$hint %||% "")) shiny::div(why$hint),
    # (under the start button; scrolled into view when the person is elsewhere on the page)
    shiny::tags$script(shiny::HTML(
      "(function() { var e = document.querySelector('.run-why'); if (e) e.scrollIntoView({block: 'nearest', behavior: 'smooth'}); })();")))
}
