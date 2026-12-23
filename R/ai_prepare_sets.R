# The analysis sets the TOC gives its reports and the study does not define
# (spec: tflplanner 6-2-3-6): prepare adds each one whose flag ADSL has
# (ITT -> ITTFL) to spec/data.yml, and makes the others a question for the
# agent, in the requests of their reports.

# The TOC's analysis sets, one row a set the study does not define:
# `text` (the TOC's words), `id` (the set's id: the usual one for the words,
# or the words when they are an id; NA when neither), `flag` (ADSL's flag
# named after it, NA: none), `label`, `outputs` (the reports, " | ") and
# `action` ("added" or "ask").  `vars`: the ADaM summary's variables.
.ai_toc_sets <- function(dir, toc, vars) {
  none <- data.frame(text = character(), id = character(), flag = character(),
                     label = character(), outputs = character(), action = character(),
                     stringsAsFactors = FALSE)
  pop <- toc$population
  if (is.null(pop) || !nrow(toc)) return(none)
  st <- if (file.exists(tflspec::.study_path("data", dir))) tflspec::tfl_read_study_spec(dir)
  have <- toupper(tflspec::.study_set_ids(st$data) %||% character())
  keep <- !is.na(pop) & nzchar(trimws(pop))
  texts <- unique(trimws(pop[keep]))
  adsl <- vars[toupper(vars$dataset) == tflspec::.subject_data(), , drop = FALSE]
  rows <- lapply(texts, function(txt) {
    if (!is.null(.ai_population_of(dir, txt))) return(NULL)
    s <- .ai_toc_set_name(txt)
    if (!is.na(s$id) && toupper(s$id) %in% have) return(NULL)
    flag <- intersect(s$flags, adsl$variable)[1L]
    lab <- if (is.na(flag)) NA_character_ else adsl$label[match(flag, adsl$variable)]
    # the TOC's words as the label (the row then names the set), unless
    # they are the id alone: ADSL's label of the flag, then the usual one
    label <- if (is.na(s$id) || !identical(toupper(txt), toupper(s$id))) txt else
      c(sub("(?i)\\s+flag$", "", lab, perl = TRUE)[!is.na(lab) & nzchar(lab)], s$label, s$id)[1L]
    data.frame(text = txt, id = s$id, flag = flag, label = label,
               outputs = paste(toc$output_id[keep & trimws(pop) == txt], collapse = " | "),
               action = if (is.na(flag)) "ask" else "added", stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, c(list(none), rows))
  rownames(out) <- NULL
  out
}

# A TOC's words for a set as the set's id and the flags named after it:
# the usual words of tflspec::.population_flags() ("Intent-To-Treat
# Population" -> ITT, ITTFL), else the words when they are an id ("mITT",
# "Safety Population (SAF)"): <ID>FL.  NA id when neither.
.ai_toc_set_name <- function(txt) {
  w <- gsub("\\s+", " ", trimws(tolower(txt)))
  w2 <- sub(" (analysis )?(population|set)$", "", w)
  pf <- tflspec::.population_flags()
  k <- which(vapply(pf$toc_words,
                    function(v) any(c(w, w2) %in% v), NA))[1L]
  if (!is.na(k)) {
    id <- pf$set_id[k]
    return(list(id = id, flags = unique(c(paste0(id, "FL"), pf$flag[k])), label = pf$label[k]))
  }
  br <- regmatches(txt, regexec("\\(([A-Za-z][A-Za-z0-9]*)\\)\\s*$", txt))[[1L]]
  id <- if (length(br)) br[2L] else if (grepl("^[a-z][a-z0-9]*$", w2)) w2 else NA_character_
  if (is.na(id)) return(list(id = NA_character_, flags = character(), label = NA_character_))
  id <- toupper(id)
  list(id = id, flags = paste0(id, "FL"), label = NA_character_)
}

# The sets with a flag added to spec/data.yml (tflspec's writer); the path
# written, or NULL
.ai_toc_sets_add <- function(dir, sets) {
  add <- sets[sets$action == "added", , drop = FALSE]
  if (!nrow(add) || !file.exists(tflspec::.study_path("data", dir))) return(NULL)
  st <- tflspec::tfl_read_study_spec(dir)
  st$data$populations <- c(st$data$populations %||% list(), lapply(seq_len(nrow(add)), function(i) {
    list(id = add$id[i], dataset = tflspec::.subject_data(),
         where = tflspec::tfl_r(sprintf("%s == \"Y\"", add$flag[i])), label = add$label[i])
  }))
  f <- tflspec::tfl_write_study_part(st, "data")
  message(sprintf("spec/data.yml: the TOC's analysis set %s added (ADSL's %s).",
                  paste(add$id, collapse = ", "), paste(add$flag, collapse = ", ")))
  f
}

# A request's block for the sets of its reports the agent asks about
.ai_toc_sets_block <- function(sets, ids) {
  ask <- sets[sets$action == "ask", , drop = FALSE]
  if (!nrow(ask)) return(character())
  key <- tflspec::.output_id_key(ids)
  mine <- vapply(strsplit(ask$outputs, " | ", fixed = TRUE),
                 function(o) any(tflspec::.output_id_key(o) %in% key), NA)
  ask <- ask[mine, , drop = FALSE]
  if (!nrow(ask)) return(character())
  c("## Analysis sets to ask about", "",
    paste("The TOC gives these reports an analysis set that is not one of the study's",
          "(`study_facts.md`), and ADSL has no flag named after it. Ask the person which",
          "subjects it holds -- one of the study's analysis sets, or an ADSL flag the",
          "person then adds to the study's analysis sets -- as an open question",
          "(ai/AGENTS.md, tier (c)), and record the answer in `ai/decisions.md`:"), "",
    sprintf("- \"%s\" (%s)%s", ask$text, gsub(" | ", ", ", ask$outputs, fixed = TRUE),
            ifelse(is.na(ask$id), "", sprintf(": no `%sFL` in ADSL", ask$id))),
    "")
}
