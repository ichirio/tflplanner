# The AI drafts tab's card for the look of past reports: an agent reads
# the RTF files of a folder (their numbers only -- column widths, borders,
# fonts, alignment: tflspec::tfl_rtf_style_scan()) and says the usual
# forms in a file tflspec names (its result); the app shows the prompt to
# give it and, when the file is there, sets what it learned against the
# company standard a line at a time (tflspec::tfl_ai_style_diff()).  The
# lines a person ticks are adopted (tflspec::tfl_ai_style_adopt()) and
# written as the company's reference pack (tflspec::tfl_ai_reference_build(),
# <tflplanner home>/ai/reference), which every study's agent reads
# (tflspec::tfl_ai_prepare() copies it).  Not a study's: the survey's
# files are in <tflplanner home>/ai.  The company standards themselves
# (the workbook) are not changed here.

# The company's AI folder (the home's, not a study's): it holds the survey's
# files and the company hints file.  The app sets tflspec's option
# tflspec.ai_home to it while it runs (.app_options())
.ai_home <- function() file.path(tflplanner_home(), "ai")

# The folder the card offers for past reports
.ai_past_dir <- function() file.path(.ai_home(), "past_tfl")

# The company hints file: the agent's result
.ai_hints_file <- function() file.path(.ai_home(), "company_hints.yml")

# The company's reference pack for AI agents (the home's):
# tfl_ai_reference_build() writes it there
.ai_reference_home <- function() file.path(.ai_home(), "reference")

# ---- the company standard's conventions -------------------------------------

# The company standard (company_standards()) as tflspec sets it against
# what an agent learned: a data frame of kind, key and value, one row a
# convention of tfl_ai_style_prompt()'s that the standards hold (kind
# `all`: the standards are not by kind).  A convention the standards do
# not hold is not here: tfl_ai_style_diff() shows a learned one as new.
# The company's look (font, page, header and footer, column header,
# cells) is no standards sheet now: it is the company series (#963), not
# read here.
.std_conventions <- function(s = company_standards()) {
  out <- list()
  add <- function(key, value) {
    if (length(value) == 1L && !is.na(value) && nzchar(value)) out[[key]] <<- value
  }
  # a continuous variable's statistics: the first preset's rows
  pre <- s$cell_presets
  if (!is.null(pre) && nrow(pre)) {
    pre <- pre[pre$variable %in% "continuous", , drop = FALSE]
    if (nrow(pre)) add("continuous", paste(pre$row[pre$preset == pre$preset[1L]], collapse = " | "))
  }
  # the decimals: each statistic's, the same for every variable
  dg <- s$default_digits
  if (!is.null(dg) && nrow(dg)) {
    dg <- dg[is.na(dg$variable) | !nzchar(dg$variable), , drop = FALSE]
    dg <- dg[!is.na(dg$statistic) & !is.na(dg$digits), , drop = FALSE]
    if (nrow(dg)) add("digits", paste(sprintf("%s %s", dg$statistic, dg$digits), collapse = ", "))
  }
  if (!length(out)) {
    return(data.frame(kind = character(), key = character(), value = character(),
                      stringsAsFactors = FALSE))
  }
  data.frame(kind = "all", key = names(out), value = unname(unlist(out)), stringsAsFactors = FALSE)
}

# The prompt: its files go to <home>/ai, with the card's company standard so
# the agent leaves out what the standard already says
.ai_style_prompt <- function(rtf) {
  tflspec::tfl_ai_style_prompt(rtf_dir = rtf, dir = .ai_home(), standard = .std_conventions())
}

# The result: always the company hints file in the AI folder
.ai_style_read <- function() tflspec::tfl_ai_style_read(.ai_hints_file())

# The agent's notes (a named character vector, by kind) and the points where
# the past reports differ from the standard (a data frame): two short lists
.style_notes_ui <- function(s, t) {
  n <- attr(s, "notes")
  n <- n[!is.na(n) & nzchar(n)]
  cf <- attr(s, "conflicts")
  items <- function(x) shiny::tags$ul(class = "small mb-1", lapply(x, shiny::tags$li))
  shiny::tagList(
    if (length(n)) shiny::div(
      shiny::div(class = "small fw-semibold", t("Notes from the agent")),
      items(ifelse(nzchar(names(n)), paste0(names(n), ": ", n), n))),
    if (is.data.frame(cf) && nrow(cf)) shiny::div(
      shiny::div(class = "small fw-semibold", t("Where the past reports differ from the company standard")),
      items(sprintf(t("%s / %s: the standard says %s, the files show %s (%s of %s)"),
                    cf$kind, cf$key, cf$standard, cf$files,
                    ifelse(is.na(cf$seen), "?", cf$seen), ifelse(is.na(cf$of), "?", cf$of)))))
}

# ---- the card ---------------------------------------------------------------

# the lines ticked when the diff is shown: the proposed ones that differ
# from the standard or are new to it
.style_default_ticks <- function(diff) {
  diff$adopt %in% "proposed" & diff$status %in% c("differs", "new")
}

# The card's content: on its own, so it can move to the tool's settings
# later (the AI tab shows it as a sub-tab for now: ai_style_panel())
#' @noRd
ai_style_ui <- function(ns, t) {
  shiny::tagList(
    shiny::p(class = "small text-muted", t("Not a study's: for every study. The agent reads the numbers of the RTF files (column widths, borders, fonts, alignment), never their text, and writes the usual forms. Set against the company standard here, the lines you adopt become the company's reference pack, which every study's agent reads.")),
    .ai_path_input(ns("style_rtf"), t("Folder of past RTF reports"),
                   .ai_past_dir(),
                   ns("style_browse"), t("Browse...")),
    shiny::div(class = "d-flex flex-wrap gap-2 align-items-center my-2",
               .btn(ns("style_prompt"), t("Write the prompt"), class = "btn-sm btn-primary"),
               .btn(ns("style_read"), t("Read the result")),
               .btn(ns("style_open"), t("Open the folder"))),
    shiny::uiOutput(ns("style_out")),
    shiny::uiOutput(ns("style_diff")))
}

#' @noRd
ai_style_panel <- function(ns, t) {
  bslib::nav_panel(t("Past reports' look"), value = "style",
                   ai_style_ui(ns, t))
}

# The diff's table: a row a convention, a tick box for the learned ones
# (`gen` keeps a new reading's boxes apart from the last one's)
.style_diff_table <- function(diff, ns, gen, ticks, t) {
  status <- c(same = t("Same as the standard"), differs = t("Differs from the standard"),
              new = t("Not in the standard"), `not learned` = t("Not learned"))
  tint <- c(same = "", differs = "background:#fff3cd;", new = "background:#cfe2ff;",
            `not learned` = "")
  tint[] <- paste0(tint, "white-space:nowrap")
  cell <- function(v) if (is.na(v)) shiny::span(class = "text-muted", "-") else v
  rows <- lapply(seq_len(nrow(diff)), function(i) {
    d <- diff[i, ]
    box <- if (is.na(d$learned)) shiny::span(class = "text-muted", "-") else
      shiny::checkboxInput(ns(sprintf("style_adopt_%d_%d", gen, i)), NULL, value = ticks[i],
                           width = "auto")
    seen <- if (is.na(d$seen) && is.na(d$of)) NA_character_ else
      sprintf("%s / %s", ifelse(is.na(d$seen), "?", d$seen), ifelse(is.na(d$of), "?", d$of))
    shiny::tags$tr(
      shiny::tags$td(box),
      shiny::tags$td(shiny::code(d$kind)),
      shiny::tags$td(shiny::code(d$key)),
      shiny::tags$td(cell(d$learned)),
      shiny::tags$td(cell(seen),
                     if (identical(d$adopt, "by hand")) shiny::span(class = "badge text-bg-secondary ms-1", t("by hand"))),
      shiny::tags$td(cell(d$standard)),
      shiny::tags$td(style = tint[[d$status]], status[[d$status]] %||% d$status))
  })
  shiny::tags$table(
    class = "table table-sm small align-middle style-diff",
    shiny::tags$thead(shiny::tags$tr(
      shiny::tags$th(t("Adopt")), shiny::tags$th(t("Kind")), shiny::tags$th(t("Key")),
      shiny::tags$th(t("Learned value")), shiny::tags$th(t("Seen in (files)")),
      shiny::tags$th(t("Company standard's value")), shiny::tags$th(t("Status")))),
    shiny::tags$tbody(rows))
}

# its server part: the same module's input, output and session, wherever
# the card is drawn
#' @noRd
ai_style_server <- function(input, output, session, notify, guarded, t) {
  ns <- session$ns
  state <- shiny::reactiveValues(prompt = NULL, files = NULL, summary = NULL, diff = NULL,
                                 standard = NULL, gen = 0L, built = NULL)
  shiny::observeEvent(input$style_browse, {
    d <- tryCatch(.ai_choose_dir(input$style_rtf %||% ""), error = function(e) {
      notify(conditionMessage(e), "warning")
      NULL
    })
    session$sendCustomMessage("ai-browse-done", TRUE)
    if (length(d) && !is.na(d) && nzchar(d)) shiny::updateTextInput(session, "style_rtf", value = d)
  })
  shiny::observeEvent(input$style_prompt, {
    rtf <- trimws(gsub("^\"|\"$", "", input$style_rtf %||% ""))
    # a blank field is the AI folder's past_tfl
    if (!nzchar(rtf)) rtf <- .ai_past_dir()
    if (!nzchar(rtf) || !dir.exists(rtf)) return(notify(t("Choose the folder of past RTF reports."), "warning"))
    out <- guarded(.ai_style_prompt(rtf))
    if (is.null(out)) return()
    state$prompt <- paste(as.character(out), collapse = "\n")
    state$files <- unlist(attr(out, "files"))
    state$summary <- NULL
    state$diff <- NULL
    state$built <- NULL
  })
  shiny::observeEvent(input$style_read, {
    if (!file.exists(.ai_hints_file())) {
      return(notify(sprintf(t("No result yet: the agent writes it in %s."), .ai_home()), "warning"))
    }
    s <- guarded(.ai_style_read())
    if (is.null(s)) return()
    std <- guarded(.std_conventions())
    if (is.null(std)) return()
    d <- guarded(tflspec::tfl_ai_style_diff(s, std))
    if (is.null(d)) return()
    state$summary <- s
    state$standard <- std
    state$diff <- d
    state$gen <- state$gen + 1L
    state$built <- NULL
  })
  shiny::observeEvent(input$style_open, .open_folder(.ai_home()))
  # the rows ticked now: a box's value, else its first one
  ticked <- shiny::reactive({
    d <- state$diff
    if (is.null(d) || !nrow(d)) return(logical())
    first <- .style_default_ticks(d)
    vapply(seq_len(nrow(d)), function(i) {
      if (is.na(d$learned[i])) return(FALSE)
      v <- input[[sprintf("style_adopt_%d_%d", state$gen, i)]]
      if (is.null(v)) first[i] else isTRUE(v)
    }, NA)
  })
  shiny::observeEvent(input$style_build, {
    d <- state$diff
    if (is.null(d)) return()
    rows <- which(ticked())
    conv <- guarded(tflspec::tfl_ai_style_adopt(d, rows, state$standard))
    if (is.null(conv)) return()
    files <- guarded(tflspec::tfl_ai_reference_build(conv, dir = .ai_reference_home()))
    if (is.null(files)) return()
    state$built <- list(files = files, n = length(rows))
    notify(sprintf(t("The pack is built: %d line(s) adopted."), length(rows)))
  })
  shiny::observeEvent(input$style_pack_open, .open_folder(.ai_reference_home()))
  output$style_out <- shiny::renderUI({
    f <- state$files
    prompt <- if (!is.null(state$prompt)) {
      shiny::tagList(
        if (length(f)) shiny::div(class = "small", t("Written:"), " ", shiny::code(paste(f, collapse = ", "))),
        shiny::div(class = "small mt-1",
                   t("Give the agent this prompt (it reads the numbers and writes the company hints file):")),
        shiny::tags$textarea(class = "form-control small", rows = 8, readonly = NA, state$prompt))
    }
    if (is.null(prompt) && is.null(state$diff)) {
      return(shiny::p(class = "small text-muted", sprintf(t("The files go to %s."), .ai_home())))
    }
    prompt
  })
  output$style_diff <- shiny::renderUI({
    d <- state$diff
    if (is.null(d)) return(NULL)
    s <- state$summary
    head <- sprintf(t("Learned from %s file(s), %s table(s)."), attr(s, "files") %||% "?",
                    attr(s, "tables") %||% "?")
    gen <- state$gen
    built <- state$built
    shiny::tagList(
      shiny::h6(class = "mt-3", t("Set against the company standard")),
      shiny::div(class = "small text-muted", head),
      .style_notes_ui(s, t),
      shiny::p(class = "small text-muted mb-1",
               t("Ticked: the lines most files show that differ from the company standard or are not in it. A line marked by hand is yours to decide. The company standards themselves are not changed.")),
      if (!nrow(d)) shiny::p(class = "small", t("Nothing learned yet.")) else
        .style_diff_table(d, ns, gen, shiny::isolate(.style_default_ticks(d)), t),
      shiny::div(class = "d-flex flex-wrap gap-2 align-items-center my-2",
                 .btn(ns("style_build"), t("Adopt the ticked lines and build the pack"),
                      class = "btn-sm btn-primary")),
      if (!is.null(built)) shiny::div(
        class = "small alert alert-success py-2",
        sprintf(t("%d line(s) adopted. Every study's agent reads the pack from its next preparation (tfl_ai_prepare):"),
                built$n), " ",
        shiny::code(built$files[["conventions"]]), " ",
        shiny::actionLink(ns("style_pack_open"), t("Open the folder"))))
  })
}
