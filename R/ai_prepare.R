# The AI table guide's step 3 in one call: the study folder, the ADaM
# summary, the TOC / SHELL workbook read, the requests.

#' Prepare a study's AI table requests in one call
#'
#' The steps before the first request, one after the other:
#' [tfl_ai_study_init()] (only when the study has no `study.yml` yet -- one
#' that is there is kept, so the call can be run again),
#' [tfl_ai_adam_summary()] (to `ai/adam_summary.md`),
#' [tfl_ai_read_shell()] (to `ai/toc_shell.md`; what it could not find is
#' the result's `hint`), `spec/toc.yml` (the TOC's reports in order, with
#' their section and analysis set, as tflplanner reads it; when the study
#' has none) and [tfl_ai_write_requests()].  Nothing is sent anywhere.
#' An analysis set the TOC gives a report and the study does not define is
#' added to `spec/data.yml` when ADSL has the flag named after it (`ITT` ->
#' `ITTFL`); else the requests of its reports ask the person about it.
#'
#' @section The agent's work:
#' The requests are for a coding agent (GitHub Copilot's agent in VS Code,
#' and the like) that **asks the person in the chat** what defines each
#' report and is not settled -- the analysis set, a parameter, the
#' treatment variable, a denominator -- waits for the answers, keeps them
#' in `ai/decisions.md` ([tfl_ai_decisions_read()]) and applies them to
#' the reports after, then writes each report's **skeleton** as a draft,
#' `ai/spec/outputs/<id>.yml`: its data, its analyses, the items that make
#' its rows (or a template), its titles and footnotes -- nothing of the
#' look.  What it could not settle it marks under the draft's `ai:
#' confirm` ([tfl_ai_confirm()]).  The person checks the drafts
#' (tflplanner's "Check", [tfl_ai_collect_answers()]), finishes them in the
#' builder and adopts them ([tfl_ai_adopt()]).
#'
#' Besides the requests (each starting with the agent's steps and the
#' decisions that apply to its reports), and what every request would
#' repeat written once for the agent to read -- `ai/instructions-table.md`
#' and `ai/instructions-figure.md` (the instructions, the schema, what a
#' draft holds), `ai/templates.md` (with `templates = TRUE`: every
#' template, each request naming the ones likely for its reports),
#' `ai/adam_summary.md` and `spec/`, each request naming them -- the study
#' folder gets `ai/AGENTS.md` (the instructions: what the agent reads, how
#' it asks, what a draft holds), `AGENTS.md` and
#' `.github/copilot-instructions.md` (short: read `ai/AGENTS.md`), `run.R`
#' ([tfl_ai_run()]: the check from the command line, with the ARD and RTF)
#' and `ai/decisions.md`, which is never written over.  The instruction
#' files under `ai/` are the package's and are not to be edited: each call makes them
#' all again from the installed version, adding or not, the ones it
#' replaces with a different text copied to `ai/.backup/<date-time>/` and
#' named in a message (see [tfl_ai_refresh_agents()], which does the same
#' alone, `ai/.claude/settings.json` among them).  A study's own wishes go
#' in its settings (`study.yml`'s `ai:` keys, these arguments), in
#' `ai/decisions.md` or in the company's reference
#' ([tfl_ai_reference_build()]).  One message
#' (`ai/agent_prompt.md`) starts the agent: with one request, then a menu, or
#' with a batch of all the requests (`ai: run`); `ai/progress.md`, the work
#' queue (every request `todo`; never written over), says where it goes on.
#'
#' `study.yml`'s `ai:` keys set the agent's rules (the study standard's
#' `spec/defaults.yml` may say them under its own `ai:` key first):
#' `language` (the chat's: `"en"`, `"ja"` ...), `run` (`"one"`, the
#' default: the agent processes one request -- its questions in the chat, its
#' drafts, its build and check -- and stops at a menu: the next request, the
#' next N together, or all the rest; `"batch"`: all the requests at once, the
#' agent taking its default for every question, noting it in
#' `ai/questions-end.md`, and asking all of them in one message at the end,
#' with `ai/defaults.md`, the defaults it took, the most important first --
#' only the reports an answer changes are then written again),
#' `requests_per_chat` (0, no limit: after that many requests the agent stops
#' and asks for a new chat), `carry` (which decision scopes apply to a later
#' report without asking: `all`, `dataset`, `section`), `max_rounds` (how
#' many times one item is asked again, 3), `shell_footnotes` (`"footer"`, the
#' default, or `"table"`: where the shell's footnotes go), `review` (how
#' deep the agent checks each report it builds itself, by kind: `0` the
#' check, `1` and the program, `2` and the facts -- what R made, in words
#' -- `3` and the output (a figure's PNG, a table's pages); `none`: the
#' person's check; `{figure: 3, table: 2, listing: 1}` by default).
#'
#' @section Repeating a call:
#' A call that writes the requests (not `dry_run`) keeps the arguments it was
#' given in `ai/prepare.yml` of the study folder -- by name, a path inside the
#' study from its folder, the date-time and the tflspec version at its head
#' ([tfl_ai_prepare_settings()] reads it and lists what the file holds and
#' what is left out: `dir`, `overwrite`, `dry_run`, `quiet`, `progress`,
#' `add`, `adam_summary`, `numbers`).  `tfl_ai_prepare(dir)` with no `toc`
#' repeats them: the arguments given now go over the file's, so
#' `tfl_ai_prepare(dir, language = "ja")` is the last call in Japanese.  A
#' path of the file that is not there any more stops the call, naming the
#' file and the setting; with no file, `toc` is asked for as always.  With
#' `add = TRUE` the file keeps the first workbook's settings (see
#' [tfl_ai_prepare_settings()]).  The agent does not read the file.
#'
#' @param dir The study folder.
#' @param toc The TOC / SHELL workbook (`.xlsx` or `.xlsm`).  Missing: the
#'   last call's settings, `ai/prepare.yml` (see *Repeating a call*).
#' @param adam The ADaM folder, from `dir` (relative) or absolute.
#' @param study_id,title The study's id and title, for a new study folder.
#' @param toc_sheet As [tfl_ai_read_shell()]: the TOC sheet when the guess is
#'   wrong.
#' @param sheets The sheets every request gets, whole: they are written once,
#'   to `ai/general_sheets.md`, which each request names.  `NULL`, the
#'   default: the shells' general sheets -- by their names: conventions,
#'   instructions, notes, a legend, abbreviations -- that are no shells
#'   themselves; `character()` for none.
#' @param size,language,workbook,max_chars As [tfl_ai_write_requests()]:
#'   the reports a request holds (`NULL`, the default: 1), the language of
#'   the assumptions -- and of the agent's questions in the chat: it is
#'   written to `study.yml` as `ai: language` --, how the workbook reaches
#'   the agent (`"text"`,
#'   `"file"`; with `"workbook"` in `agent_reads`, `"text"` is `"file"`:
#'   the text and each shell's place in the workbook file), a request's
#'   length at most.
#' @param overwrite `TRUE` to start the study folder again
#'   ([tfl_ai_study_init()] over its `study.yml` and `spec/`).  The requests
#'   are written again on every call (the drafts are kept).
#' @param dry_run `TRUE` to read the workbook and the ADaM and write
#'   nothing: the same result, to look at before the requests are written
#'   (its `requests` are the TOC's batches, without `chars` and `file`;
#'   `files` is empty).  The one thing it keeps is `numbers`, the person's
#'   corrected report numbers, in `ai/sheet_numbers.csv` when the study's
#'   `ai/` folder is there already (`files` then names that file); a dry run
#'   never makes `ai/` or the study folder.
#' @param define,adam_spec The study's `define.xml`, or its ADaM spec
#'   workbook (Pinnacle 21 layout), for the ADaM summary
#'   ([tfl_ai_adam_summary()]): its code lists in their order with their
#'   decodes, and the digits and display formats, value level too (a
#'   parameter's AVAL), go into `ai/adam_summary.md` as the study's.
#'   `NULL` (default): the data alone.
#' @param adam_summary A [tfl_ai_adam_summary()] result to use instead of
#'   reading the ADaM again (a previous call's `$adam`); read again when
#'   `datasets` names others than it has.
#' @param datasets,max_levels As [tfl_ai_adam_summary()]: the ADaM datasets
#'   the requests describe (`NULL`: all), the values listed of a variable.
#'   Fewer datasets, shorter requests.
#' @param quiet `TRUE` to say nothing (the steps' messages): a screen shows
#'   the result's `hint` and `next_steps` itself.
#' @param agent_reads What the agent may open besides the requests and
#'   the files they name: `"workbook"` (the TOC / SHELL workbook: each
#'   request then says where its shells are in it) and `"adam"` (the
#'   ADaM), read only to settle what a request leaves unclear, with
#'   whatever tool the PC has (PowerShell, Python, R).  `character()`
#'   (default): neither, and `AGENTS.md` says not to open them.
#' @param docs Documents the agent may read for what a request leaves
#'   unclear (a SAP, a data guide): their paths.  Every one stands in the
#'   study's `docs/`: one inside the study folder stays where it is, one
#'   from elsewhere is copied there (another file of that name in `docs/`
#'   stops; to replace it, put the new file over it).  `ai/docs/` holds the
#'   text the agent and the send read: for a `.docx`, `.pptx`, `.pdf`,
#'   workbook, `.csv` / `.tsv`, `.rtf` or `.html`, which an agent in the
#'   editor cannot read well, the text written to `ai/docs/<name>.md`
#'   ([tfl_ai_doc_text()]: the headings and tables kept); for a `.md`,
#'   `.txt` or other text file, its copy.  A document an earlier version
#'   put into `ai/docs/` and named from there stays there, its text beside
#'   it.  `AGENTS.md` names what the agent reads and which document a text
#'   stands for; the agent reads no other document.  `NULL` (default): none.
#' @param agent_max_reads How many times for a request the agent may open
#'   a file or run a command beyond the request and the files it names;
#'   then it asks, or marks what is unclear to confirm, and goes on.
#'   Default 3.
#' @param toc_cols The TOC's columns, when its headers do not say them (as
#'   [tfl_ai_read_shell()]): `c(output_id = "Output No", shell = "Shell",
#'   title = c("Title 1", "Title 2"))`, a header's text or a column's letter.
#' @param shells Workbooks holding the shells when `toc` holds the TOC
#'   alone (as [tfl_ai_read_shell()]): each report's shell is looked for in
#'   them; the requests and the `toc` say each report's `book`.
#' @param add `TRUE` to add this workbook's reports to the study's requests
#'   and drafts already there (a TOC of listings, a book of PK figures,
#'   one at a time): the new requests are named after those there
#'   (`ae-2`), a report asked for already stops the call (`overwrite =
#'   TRUE` asks for it again), `spec/toc.yml` gets the new reports at its
#'   end, and the workbook's text is `ai/toc_shell-<workbook>.md`.  With
#'   `add`, `overwrite` is about the requests alone: the study's
#'   `study.yml`, `spec/data.yml` and `spec/defaults.yml` are kept as
#'   they are (the instruction files under `ai/` are made again, as always;
#'   `AGENTS.md`, `.github/copilot-instructions.md` and `run.R` are kept).
#' @param outputs `NULL` (default): a request for every report of the TOC;
#'   else the reports to try, by their numbers (`c("14.1.1", "14.3.1.1",
#'   "16.2.7.1")`), as [tfl_ai_write_requests()]: only theirs are asked
#'   for.  The study's TOC (`spec/toc.yml`) has every report all the same;
#'   `ai/prepare.yml` does not keep it (the call's, not the study's).
#' @param progress `NULL`, or a function(step, i, n) called as the work goes:
#'   `step` `"adam"` (the ADaM's summary), `"workbook"` (the TOC / SHELL
#'   read), then `"request"`, `i` of `n` requests written -- for a progress
#'   bar (shiny's `setProgress()`); see [tfl_ai_write_requests()].
#' @param templates `TRUE` (default): the agent writes a report with one of
#'   the study's templates where it fits (`template: {name, <argument>: <value>}`, and the
#'   report's own content items for what it does not cover), else as a code
#'   SPEC; the requests (and `AGENTS.md`) list the templates of the study's
#'   series as they are now.  `FALSE`: the code
#'   SPEC only, the requests as they were before templates.  The setting is
#'   a line near the top of each request (`templates: TRUE`) and `ai/status.md`'s.
#' @param sheet_roles As [tfl_ai_read_shell()]: sheets' roles over the guess.
#' @param unit A request's unit: `"sheet"` (default) a shell sheet -- what
#'   the sheet writes first, then its name, then its TOC candidates (the
#'   TOC and the sheet names can hold mistakes), the reports and their ids
#'   the AI's to read from it -- and one request of the TOC items no sheet
#'   chose; `"toc"` the TOC's reports, as before (a report's shell found
#'   by its number).
#' @param area Where the agent's drafts go: `TRUE` (the default), their
#'   own folder `ai/spec/outputs/` (made here), built into `ai/output/`,
#'   which the person adopts into the study's `spec/outputs/`
#'   ([tfl_ai_adopt()]); `FALSE`, the folder is not made here (a study of
#'   the form before is moved with [tfl_ai_migrate()]).
#' @param ars `TRUE` to write the ARS guide too, for an agent asked for a
#'   CDISC ARS reporting event beside its drafts: `ai/ars/README.md` (what
#'   each object carries; a simple data subset, and a compound one -- a
#'   `compoundExpression` whose `whereClauses` each carry `subClauseId`,
#'   `level` and `order` -- worked; [tfl_check_ars()] as the check) and
#'   `ai/ars/example-reporting-event.json` (a fictional reporting event
#'   that passes [tfl_check_ars()]); `ai/AGENTS.md` names them.  Written
#'   again at each call.  `FALSE` (default): no `ai/ars/` folder.
#' @param numbers The person's check of the report numbers each shell sheet
#'   writes (see the result's `numbers`), over the rule (a number written
#'   in the sheet or its name, and a TOC item's, is a report of the sheet's
#'   request): a data frame with `sheet`, `number` and `make` -- `FALSE`,
#'   the number is a reference only (the request still shows it, not as
#'   one of its reports); `TRUE`, a report of that sheet's request (a TOC
#'   item the rule left a candidate, or a number no TOC item has, which is
#'   warned of and keeps its number as the sheet writes it as its id);
#'   `NA`, back to the rule -- or a list named by sheet, each the numbers
#'   that sheet makes (its other numbers references only).  The numbers and
#'   sheets not given keep the rule.  The result's `toc` follows: a TOC
#'   item made in a sheet has that sheet as its shell (made in several,
#'   the first in the workbook's order; the others listed in `sheets`), one
#'   the rule made and no sheet makes now has none (the no-shell request's,
#'   counted in `counts`).  Saved as `ai/sheet_numbers.csv`
#'   (`sheet`, `number`, `make`, UTF-8) when the requests are written, and
#'   by a dry run when the study's `ai/` folder is there already (a dry run
#'   on a new study keeps nothing), and read by a later call; given again, it goes over the
#'   saved rows (a row of the same sheet and number replaced, `NA` taking
#'   it out) and the file keeps the result.  `NULL` (default): the saved file, if any.
#'   With `unit = "sheet"` only.
#' @return A `tfl_ai_prepared`: a list with `requests` (one row a request:
#'   `request`, `family`, `outputs` -- the TOC items it names (a sheet's:
#'   its candidates) --, `n`, `chars`, `file`, `sheets` -- as
#'   [tfl_ai_write_requests()] gives them), `toc` (one row a TOC item:
#'   `toc_id`, `title`, `type`, `toc_sheets`, `sheets` -- the shell sheets
#'   it is a candidate of --, `shell`, `shell_found`, `request` -- the
#'   requests naming it, `NA` for none --, `book`, `shell_id`,
#'   `population`, `program`, `file`, `info` as [tfl_ai_read_shell()]'s
#'   `toc` says them), `shells` (a row a shell sheet, as
#'   [tfl_ai_read_shell()]'s, with its `request`), `numbers` (a row a
#'   report number a shell sheet writes or its name has: `sheet`, `number`
#'   as the sheet writes it, `title` -- the TOC item's, else the sheet's
#'   own when it writes that number alone, else `NA` --, `toc_id` -- the
#'   TOC item it is, `NA` none --, `make` -- a report of that sheet's
#'   request --, `source` -- `"rule"`, `"guess"` (a TOC item no sheet
#'   writes or names, whose number -- a part letter taken off, `15.2.4.2.b`
#'   -- sheets write, each number (a part with its letter) on its own:
#'   made the best sheet's, its id the number the sheet
#'   writes, the other sheets' a candidate each, not made; the best: an
#'   exact number before one a part letter differs, in the sheet's title
#'   rows or name before its body only, then the sheet whose own number is
#'   nearest, then the first in the workbook), `"saved"`
#'   (`ai/sheet_numbers.csv`) or `"given"` (`numbers`) --, `reason` -- a
#'   guess's: how it matches, "not an exact match" when not, its choice
#'   among the sheets; `"set by the person"` for `"saved"` and `"given"`;
#'   `NA` the rule's --; a dry run's and the written requests' alike),
#'   `counts` (`shells`,
#'   `toc_items`, `no_shell`),
#'   `sheets` (the workbook's sheets and their roles), `adam` (the
#'   [tfl_ai_adam_summary()]: `datasets`, `variables`, `text`), `data_paths`
#'   (a study that has a `spec/data.yml` already: per dataset of it,
#'   `in_data_yml` its path, `given` the ADaM file given (`NA`: none),
#'   `exists` whether data.yml's file is there and `differs` whether the
#'   file given is another file or type; a warning names the rows that are
#'   missing or differ; its paths are not changed; `NULL` for a new study),
#'   `populations` (the analysis sets the TOC gives its reports and the
#'   study does not define: `text` (the TOC's words), `id`, `flag`
#'   (ADSL's flag named after the set, `ITT` -> `ITTFL`; `NA`: none),
#'   `label`, `outputs` and `action`: `"added"` to `spec/data.yml`, or
#'   `"ask"`, a question in the requests of its reports; `NULL` for a dry
#'   run),
#'   `files` (the
#'   files written, relative to `dir`), `hint` (what the workbook's reading
#'   could not find -- no TOC, a report with no shell -- and what to pass),
#'   `next_steps` (what to do next), `agent_prompt` (the first message to
#'   the agent, its paths from the study folder (a copy of the study says
#'   the same), also written to `ai/agent_prompt.md`) and `agent_files`
#'   (what the agent may open besides the requests and the files they
#'   name, from the study folder: the workbook and the ADaM as
#'   `agent_reads` allows, and the documents; `character()` else).
#'   Its print is the workbook's summary and the next step.  The files are
#'   UTF-8.
#' @seealso The AI table guide: `system.file("ai", "tflspec-ai-table-guide.md",
#'   package = "tflplanner")`.
#' @examples
#' \donttest{
#' # (over 5 seconds: the workbook read, five ADaM written, every request)
#' ex <- system.file("ai", "example", package = "tflplanner")
#' d <- file.path(tempdir(), "prepare-study")
#' dir.create(file.path(d, "adam"), recursive = TRUE, showWarnings = FALSE)
#' if (requireNamespace("haven", quietly = TRUE)) {
#'   for (x in c("adsl", "adae", "adrs", "adlb", "adtte")) {
#'     df <- getExportedValue("tflspec", x)
#'     for (v in names(df)) if (is.factor(df[[v]])) df[[v]] <- as.character(df[[v]])
#'     haven::write_xpt(df, file.path(d, "adam", paste0(x, ".xpt")))
#'   }
#'   r <- tfl_ai_prepare(d, file.path(ex, "onco_toc_shell.xlsx"),
#'                       study_id = "XYZ-ONC-01", overwrite = TRUE)
#'   r$requests[c("request", "outputs", "chars")]
#' }
#' }
#' @export
tfl_ai_prepare <- function(dir, toc, adam = "adam", study_id = "STUDY-01", title = NULL,
                           toc_sheet = NULL, sheets = NULL, size = NULL, language = NULL,
                           workbook = c("text", "file"), max_chars = NULL,
                           overwrite = FALSE, dry_run = FALSE, adam_summary = NULL,
                           datasets = NULL, max_levels = 15L, quiet = FALSE,
                           shells = NULL, add = FALSE,
                           templates = TRUE, progress = NULL, toc_cols = NULL,
                           sheet_roles = NULL, unit = c("sheet", "toc"), area = TRUE,
                           numbers = NULL, agent_reads = character(),
                           docs = NULL, agent_max_reads = 3L,
                           define = NULL, adam_spec = NULL, ars = FALSE, outputs = NULL) {
  if (missing(toc)) {
    return(.ai_prepare_repeat(dir, match.call(), parent.frame(), "tfl_ai_prepare()"))
  }
  unit <- match.arg(unit)
  if (isTRUE(quiet)) {
    cl <- match.call()
    cl$quiet <- FALSE
    return(suppressMessages(eval(cl, parent.frame())))
  }
  # (the arguments given, for ai/prepare.yml, before any is changed)
  call <- match.call()
  kept_args <- .ai_prepare_given(call, environment())
  fn <- "tfl_ai_prepare()"
  templates <- .ai_templates_flag(templates, fn)
  workbook <- match.arg(workbook)
  if (!is.character(toc) || length(toc) != 1L || !file.exists(toc)) {
    tflspec::.ard_stop(sprintf("%s: `toc` is the TOC / SHELL workbook's path (.xlsx).", fn))
  }
  if (!is.null(adam_summary) && !inherits(adam_summary, "tfl_ai_adam")) {
    tflspec::.ard_stop(sprintf("%s: `adam_summary` is a tfl_ai_adam_summary() result (a call's `$adam`).",
                      fn))
  }
  # the reports a request holds: one, its draft checked before the next
  size <- size %||% 1L
  # an agent allowed to open the workbook reads each shell's place in the
  # workbook file too; else the text alone
  agent_reads <- as.character(agent_reads %||% character())
  bad <- setdiff(agent_reads, c("workbook", "adam"))
  if (length(bad)) {
    tflspec::.ard_stop(sprintf("tfl_ai_prepare(agent_reads = ): %s; it takes \"workbook\" and \"adam\".",
                      paste(sprintf("\"%s\"", bad), collapse = ", ")))
  }
  if (!is.numeric(agent_max_reads) || length(agent_max_reads) != 1L || is.na(agent_max_reads) ||
      agent_max_reads < 0) {
    tflspec::.ard_stop("tfl_ai_prepare(agent_max_reads = ): one number, 0 or more.")
  }
  if (length(docs) && !all(file.exists(docs))) {
    tflspec::.ard_stop(sprintf("tfl_ai_prepare(docs = ): no file %s.",
                      paste(sprintf("'%s'", docs[!file.exists(docs)]), collapse = ", ")))
  }
  if (identical(workbook, "text") && "workbook" %in% agent_reads) workbook <- "file"
  if (!is.logical(ars) || length(ars) != 1L || is.na(ars)) {
    tflspec::.ard_stop("tfl_ai_prepare(ars = ): TRUE (the ARS guide in ai/ars/) or FALSE.")
  }
  dry <- isTRUE(dry_run)
  # (a study of several series: which one the requests are for, before
  # anything is written)
  said <- .ai_series_said(dir)
  if (!is.null(said)) message(said)
  # a study with a spec/data.yml already: its paths against the ADaM given
  # (#515); data.yml's paths are never changed here (its analysis sets:
  # .ai_toc_sets_add())
  has_data_yml <- file.exists(tflspec::.study_path("data", dir)) &&
    file.exists(tflspec::.study_path("study", dir)) && !(isTRUE(overwrite) && !isTRUE(add))
  ai <- file.path(dir, "ai")
  files <- character()
  agent_files <- character()
  if (!dry) {
    # the agent's drafts in their own folder
    if (isTRUE(area)) dir.create(file.path(ai, "spec", "outputs"), recursive = TRUE, showWarnings = FALSE)
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    # (added to a study: its study.yml and spec/ as they are, whatever
    # `overwrite`, which then says only the requests)
    if (!file.exists(tflspec::.study_path("study", dir)) || (isTRUE(overwrite) && !isTRUE(add))) {
      files <- tfl_ai_study_init(dir, adam = adam, study_id = study_id, title = title,
                                 overwrite = overwrite)
    }
    dir.create(ai, recursive = TRUE, showWarnings = FALSE)
    # the language given here is the chat's too: study.yml's ai: language
    if (!is.null(language)) .ai_study_yml_set(dir, "language", language)
  }
  adam_dir <- if (grepl("^(/|[A-Za-z]:)", adam)) adam else file.path(dir, adam)
  data_paths <- if (has_data_yml) .ai_data_paths(dir, adam_dir)
  if (length(.ai_data_paths_text(data_paths))) {
    warning("spec/data.yml and the ADaM given differ (it is not changed here):\n",
            paste0("  ", .ai_data_paths_text(data_paths), collapse = "\n"), call. = FALSE)
  }
  # (where it is: the ADaM's summary, the workbook, then a request at a time)
  step <- function(s, i = 0L, n = 1L) if (is.function(progress)) progress(s, i, n)
  step("adam")
  ad <- adam_summary
  if (is.null(ad) || (!is.null(datasets) &&
                      !setequal(toupper(datasets), toupper(ad$datasets$dataset)))) {
    ad <- tfl_ai_adam_summary(adam_dir, datasets = datasets, max_levels = max_levels,
                              define = define, adam_spec = adam_spec)
  }
  step("workbook")
  shell <- do.call(tfl_ai_read_shell, c(list(toc), Filter(Negate(is.null), list(
    toc_sheet = toc_sheet, shells = shells, toc_cols = toc_cols,
    sheet_roles = sheet_roles))))
  # the sheets for every request: the ones given, else the general ones
  if (is.null(sheets)) {
    sheets <- .ai_general_sheets(shell$sheets)
  } else {
    if (is.numeric(sheets)) sheets <- shell$sheets$sheet[sheets]
    .ai_shell_keep(shell$cells, shell$info, shell$toc, NULL, NULL, sheets, fn)
  }
  shell$args["sheets"] <- list(if (length(sheets)) sheets)
  # the report numbers each shell sheet writes, and which its request makes:
  # the person's over the rule's: the saved in the study, the given over
  # them (NA: back to the rule) -- one mapping for the numbers, the TOC
  # view, the requests and the counts
  if (!is.null(shell$shells)) {
    shells_at <- shell$shells$sheet
    rule <- .ai_sheet_numbers_rule(shell)
    given <- if (!is.null(numbers)) .ai_sheet_numbers_input(numbers, rule, shells_at, fn)
    over <- .ai_sheet_numbers_merge(.ai_sheet_numbers_read(dir, shells_at), given)
    if (identical(unit, "sheet")) {
      shell <- .ai_sheet_numbers_apply(shell, over, fn)
    }
    nums <- shell$sheet_numbers %||% rule
    # (given: saved for the next call when the requests are written, and at a
    # dry run when the study's ai/ is there already -- a dry run never makes
    # it: an ai/ made early starts the migration)
    if (!is.null(numbers) && (!dry || dir.exists(ai))) {
      files <- c(files, .ai_sheet_numbers_write(dir, over))
    }
  } else nums <- .ai_sheet_numbers_rule(shell)
  attr(nums, "guess") <- NULL
  # (what the workbook's reading could not find, as the numbers left it)
  hint <- .ai_shell_hint(shell)
  sets <- NULL
  written_kept <- NULL
  if (dry && identical(unit, "sheet") && !is.null(shell$shells)) {
    # the shell sheets' requests (as written)
    sz <- size %||% 1L
    only <- if (!is.null(outputs)) shell$toc$output_id[.ai_toc_rows(shell$toc, outputs, fn)]
    req <- .ai_sheet_plan_table(.ai_sheet_plan(shell, sz, report_types(), only = only))
    rownames(req) <- NULL
    nxt <- "look at the TOC and the requests; then run again with dry_run = FALSE to write them"
  } else if (dry) {
    # the tables and listings in batches, each figure a request of its own
    # (as written)
    b <- if (nrow(shell$toc)) tfl_ai_batches(shell, size = size, types = c("table", "listing")) else
      data.frame(output_id = character(), family = character(), batch = character())
    figs <- shell$toc$output_id[shell$toc$type %in% "figure"]
    if (!is.null(outputs)) {
      only <- shell$toc$output_id[.ai_toc_rows(shell$toc, outputs, fn)]
      b <- b[b$output_id %in% only, , drop = FALSE]
      figs <- intersect(figs, only)
    }
    if (length(figs)) {
      b <- b[!b$output_id %in% figs, , drop = FALSE]
      b <- rbind(b[c("output_id", "family", "batch")],
                 data.frame(output_id = figs, family = "figure",
                            batch = paste0("figure-", seq_along(figs)), stringsAsFactors = FALSE))
    }
    # (one report a request: named after it, as the written ones)
    if (isTRUE(as.integer(size) == 1L) && nrow(b)) {
      fg <- b$family == "figure"
      one <- !fg & !duplicated(b$batch)
      nm <- .ai_file_id((b$shell_id %||% b$output_id)[one])
      b$batch[!fg] <- unname(stats::setNames(nm, b$batch[one])[b$batch[!fg]])
      b$batch[fg] <- .ai_file_id(b$output_id[fg])
      b$batch <- make.unique(b$batch, sep = "-")[match(b$batch, b$batch)]
    }
    bt <- unique(b$batch)
    req <- data.frame(
      request = bt, type = ifelse(b$family[match(bt, b$batch)] == "figure", "figure", "table"),
      family = b$family[match(bt, b$batch)],
      outputs = vapply(bt, function(x) paste(b$output_id[b$batch == x], collapse = ", "), ""),
      n = vapply(bt, function(x) sum(b$batch == x), 0L),
      chars = rep(NA_integer_, length(bt)), file = rep(NA_character_, length(bt)),
      stringsAsFactors = FALSE)
    rownames(req) <- NULL
    nxt <- "look at the TOC and the requests; then run again with dry_run = FALSE to write them"
  } else {
    # the TOC's analysis sets the study does not define: added to
    # spec/data.yml when ADSL has their flag, else asked in their requests
    # (before the TOC and the requests, which name the study's sets)
    # 6-2-7-3 (3): instruction files of another version made again first
    # (one line names the backup); then the package-made instruction files
    # as they are, for the backup of what this call replaces
    # (the stops of the requests' writing -- a report asked for already, requests
    # there -- come before anything is replaced: the instruction files, the
    # data.yml's sets, the summary, the sheets' text)
    was <- options(tflplanner.ai_requests_check = TRUE)
    tryCatch(tfl_ai_write_requests(dir, shell, ad, size = size, language = language,
                                   max_chars = max_chars, workbook = workbook,
                                   overwrite = if (isTRUE(add)) overwrite else TRUE, add = add,
                                   templates = templates, unit = unit, outputs = outputs), finally = options(was))
    .ai_kit_remake(dir)
    kit_snap <- .ai_kit_snapshot(dir)
    sets <- .ai_toc_sets(dir, shell$toc, ad$variables)
    files <- c(files, .ai_toc_sets_add(dir, sets))
    # (the files made from the data a person edited are kept: .ai_written_keep())
    written_snap <- .ai_written_snapshot(dir)
    # (and when a later step stops)
    on.exit(if (!is.null(written_snap)) .ai_written_keep(dir, written_snap, fn), add = TRUE)
    tflspec::.ai_write_text(format(ad), file.path(ai, "adam_summary.md"))
    # a workbook added: its text beside the first's
    shell_md <- if (isTRUE(add)) {
      paste0("toc_shell-", tools::file_path_sans_ext(basename(toc)), ".md")
    } else "toc_shell.md"
    tflspec::.ai_write_text(format(shell), file.path(ai, shell_md))
    # the sheets for every request: once for all, not in each request's text
    general <- shell$args$sheets
    files <- c(files, .ai_general_write(ai, shell, add = isTRUE(add)))
    shell$args["sheets"] <- list(NULL)
    req <- tfl_ai_write_requests(dir, shell, ad, size = size, language = language,
                                 max_chars = max_chars, workbook = workbook,
                                 overwrite = if (isTRUE(add)) overwrite else TRUE, add = add,
                                 templates = templates, progress = progress, unit = unit,
                                 outputs = outputs)
    rq <- file.path(dir, "ai", "requests")
    # what a draft holds (the skeleton, the footnotes' place), after the
    # instructions every request shares
    .ai_instructions_spec(dir)
    files <- c(files, file.path(ai, c("adam_summary.md", shell_md)),
               .ai_toc_yml(dir, shell, overwrite = overwrite, add = add))
    {
      # where the ADaM and the workbook are, from the study folder
      adam_at <- .ai_from_study(dir, adam_dir)
      book_at <- .ai_from_study(dir, toc)
      # each request says the agent's steps at its head, then the decisions
      # that apply to its reports
      for (i in seq_len(nrow(req))) {
        f <- file.path(dir, req$file[i])
        ids <- strsplit(req$outputs[i], ", ", fixed = TRUE)[[1L]]
        dec <- .ai_decisions_block(dir, ids, section = .ai_request_section(shell, req$outputs[i]))
        txt <- c(.ai_agent_request_head(req$request[i], ids = ids, build = .ai_build_on(dir)),
                 .ai_general_line(general), dec,
                 .ai_toc_sets_block(sets, ids),
                 readLines(f, warn = FALSE, encoding = "UTF-8"))
        tflspec::.ai_write_text(txt, f)
        req$chars[i] <- nchar(tflspec::.ai_paths_from_ai(paste(txt, collapse = "\n")))
      }
      # the documents the person gave (a SAP, ...), copied into the study
      # folder: the agent's workspace
      refs <- character()
      docs_from <- character()
      if (length(docs)) {
        placed <- .ai_docs_place(dir, docs)
        refs <- placed$refs
        docs_from <- placed$from
        files <- c(files, placed$files)
      }
      # the ARS guide, when asked: before the instructions, which name it
      if (isTRUE(ars)) files <- c(files, .ai_ars_guide(dir))
      # (the inputs, kept for tfl_ai_refresh_agents())
      .ai_agent_inputs_write(dir, templates = templates, adam = adam_at, book = book_at,
                             reads = agent_reads, docs = refs, docs_from = docs_from,
                             max_reads = agent_max_reads, add = isTRUE(add))
      # (6-2-7-2: all of them from the installed version, adding or not)
      files <- c(files, .ai_agent_files(dir, overwrite = TRUE, root = overwrite && !isTRUE(add),
                                        templates = templates, adam = adam_at,
                                        book = book_at, reads = agent_reads,
                                        docs = refs, docs_from = docs_from,
                                        max_reads = agent_max_reads))
      # what the agent may open besides the requests and the files they name
      agent_files <- c(if ("workbook" %in% agent_reads) book_at,
                       if ("adam" %in% agent_reads) adam_at, refs)
      # what every request would repeat, written once
      files <- c(files, list.files(ai, "^(instructions-.*|templates)[.]md$", full.names = TRUE))
    }
    files <- c(files, list.files(rq, "[.](md|rds)$", full.names = TRUE))
    nxt <- c(
      paste0("the study's copy of a series (a study made in tflplanner has it; for a study made here, ",
             "copy its series with tflplanner::tfl_copy_templates()); edit the copy if the study ",
             "needs it: the page in page_standard.yml, the cards in style_table.yml"),
      sprintf("open %s in VS Code (the ai folder alone: the agent reads its AGENTS.md)",
              file.path(normalizePath(dir, winslash = "/"), "ai",
                        paste0(.ai_file_id(basename(normalizePath(dir, mustWork = FALSE))),
                               ".code-workspace"))),
      paste0("in the agent's chat, one message: ai/agent_prompt.md; answer its questions ",
             "there; at its menu: c (the next request), a number (that many together) or a (all the rest)"),
      paste0("check the drafts: tflplanner's \"Check\" (tfl_ai_collect_answers()), ",
             "finish them in the builder, adopt them (tfl_ai_adopt())"))
  }
  # each report of the TOC, its shell and the request asking for it
  t <- shell$toc
  asked <- strsplit(req$outputs, ", ", fixed = TRUE)
  who <- rep(req$request, lengths(asked))
  # a TOC item a row: its number (toc_id), the TOC sheets listing it, the
  # shell sheets it is a candidate of (NA: no shell found), the requests
  # naming it; the row's columns
  na <- rep(NA_character_, nrow(t))
  # (a request asking for a part of it, 15.2.4.2.b, names it too)
  part_keys <- lapply(asked, function(a) {
    k <- tflspec::.ai_id_key(a)
    sub("[A-Z]$", "", k[!is.na(k) & grepl("[A-Z]$", k)])
  })
  req_of <- vapply(t$output_id, function(id) {
    k <- tflspec::.ai_id_key(id)
    w <- req$request[vapply(seq_along(asked), function(j) {
      id %in% asked[[j]] || any(vapply(part_keys[[j]], .ai_id_same, NA, b = k))
    }, NA)]
    if (length(w)) paste(w, collapse = " | ") else NA_character_
  }, "", USE.NAMES = FALSE)
  tc <- data.frame(toc_id = t$output_id, title = t$title, type = t$type,
                   toc_sheets = t$toc_sheets %||% na, sheets = t$sheets %||% t$shell,
                   shell = t$shell, shell_found = !is.na(t$shell), request = req_of,
                   book = t$book %||% rep(basename(toc), nrow(t)),
                   stringsAsFactors = FALSE)
  for (k in c("shell_id", "population", "program", "file", "info")) tc[[k]] <- t[[k]] %||% na
  # a shell sheet a row: what it says of itself, its TOC candidates, its
  # request; guessed: no number and no candidate (a shell by its content)
  shl <- shell$shells
  if (!is.null(shl)) {
    shl$request <- vapply(shl$sheet, function(s) {
      w <- req$request[vapply(strsplit(req$sheets %||% rep("", nrow(req)), " | ", fixed = TRUE),
                              function(v) s %in% v, NA)]
      if (length(w)) w[1L] else NA_character_
    }, "", USE.NAMES = FALSE)
  }
  counts <- c(shells = if (is.null(shl)) NA_integer_ else nrow(shl), toc_items = nrow(tc),
              no_shell = sum(!tc$shell_found))
  # the files written, relative to the study folder
  root <- paste0(normalizePath(dir, winslash = "/"), "/")
  files <- normalizePath(files, winslash = "/")
  inside <- startsWith(files, root)
  files[inside] <- substring(files[inside], nchar(root) + 1L)
  # the agent's first message: where its instructions, requests and run.R
  # are -- from the study folder, so a study copied to another PC (or
  # another drive) says the same
  # -- and the first one or two requests only: the person asks for the rest
  agent_prompt <- tflspec::.ai_paths_from_ai(.ai_agent_prompt(
    basename(normalizePath(dir, mustWork = FALSE)), templates = templates,
    language = tflspec::.ai_spec_settings(dir)$language, run = tflspec::.ai_spec_settings(dir)$run,
    build = .ai_build_on(dir)))
  # and as a file, to copy from
  if (!dry) {
    tflspec::.ai_write_text(agent_prompt, file.path(ai, "agent_prompt.md"))
    # the work queue: every request todo (never written over)
    .ai_progress_write(dir, req)
    # the study's facts the agent read from spec/, and the workspace on ai/
    # the settings, kept for tfl_ai_prepare(dir) (a failure to write it is a warning)
    pf <- tryCatch(.ai_prepare_write(dir, kept_args, add = add), error = function(e) {
      warning(sprintf("tfl_ai_prepare(): ai/prepare.yml was not written (%s).",
                      conditionMessage(e)), call. = FALSE)
      NULL
    })
    files <- c(files, "ai/agent_prompt.md", if (!is.null(pf)) "ai/prepare.yml",
               .ai_check_rel(.ai_study_facts_write(dir), dir),
               .ai_check_rel(.ai_workspace_write(dir), dir))
    # 6-2-7-2: the instruction files replaced kept in ai/.backup/, named;
    # the versions that made them recorded
    .ai_kit_backup(dir, kit_snap, fn)
    .ai_kit_record(dir)
    written_kept <- .ai_written_keep(dir, written_snap, fn)
    .ai_written_record(dir, written_snap)
    written_snap <- NULL
  }
  structure(list(requests = req, toc = tc, shells = shl, counts = counts,
                 sheets = shell$sheets, numbers = nums, adam = ad, data_paths = data_paths,
                 populations = sets,
                 files = unique(files), hint = hint, next_steps = nxt, dry_run = dry,
                 agent_prompt = agent_prompt, agent_files = agent_files,
                 templates = templates, written_kept = written_kept,
                 workbook = basename(toc)),
            class = "tfl_ai_prepared")
}

# spec/data.yml's paths against the ADaM files given (the folder
# `adam_dir`): per dataset of data.yml its `in_data_yml` path, the `given`
# file (the one tfl_ai_adam_summary() reads: .ai_adam_dataset_files(); `NA`
# none), whether the data.yml's file `exists` and `differs` -- the given
# file is another file or type than data.yml's.  NULL when there is no
# data.yml.
.ai_data_paths <- function(dir, adam_dir) {
  f <- file.path(dir, "spec", "data.yml")
  if (!file.exists(f)) return(NULL)
  y <- tryCatch(tflspec::.yaml_read(f), error = function(e) NULL)
  ds <- if (is.list(y)) y$datasets else NULL
  if (!length(ds)) return(NULL)
  one <- function(z, k) {
    v <- if (is.list(z)) z[[k]] else NULL
    if (length(v)) as.character(v[[1L]]) else NA_character_
  }
  dataset <- vapply(ds, one, "", "dataset")
  path <- vapply(ds, one, "", "path")
  abs <- !is.na(path) & grepl("^([A-Za-z]:)?[/\\\\]", path)
  inyml <- ifelse(abs, path, file.path(dir, path))
  exists <- !is.na(path) & nzchar(path) & file.exists(inyml)
  given <- if (dir.exists(adam_dir)) .ai_adam_dataset_files(adam_dir, full = TRUE) else character()
  gname <- toupper(tools::file_path_sans_ext(basename(given)))
  g <- given[match(toupper(dataset), gname)]
  norm <- function(p) {
    ifelse(is.na(p), NA_character_, normalizePath(p, winslash = "/", mustWork = FALSE))
  }
  differs <- !is.na(g) & (is.na(path) | norm(g) != norm(inyml))
  data.frame(dataset = dataset, in_data_yml = path, given = g,
             exists = exists, differs = differs, stringsAsFactors = FALSE)
}

# The warning text for the rows of .ai_data_paths() that are missing or
# differ
.ai_data_paths_text <- function(x) {
  if (is.null(x)) return(character())
  bad <- x[!x$exists | x$differs, , drop = FALSE]
  if (!nrow(bad)) return(character())
  sprintf("%s: spec/data.yml has %s%s; the ADaM given is %s",
          bad$dataset, bad$in_data_yml, ifelse(bad$exists, "", " (no such file)"),
          ifelse(is.na(bad$given), "not there", bad$given))
}

#' @export
print.tfl_ai_prepared <- function(x, ...) {
  cat(sprintf("<tfl_ai_prepared%s: %s>\n", if (isTRUE(x$dry_run)) ", dry run" else "",
              x$workbook))
  s <- x$sheets
  cat(sprintf("%d sheet(s): %s\n", nrow(s),
              paste(sprintf("%s (%s)", s$sheet, s$role), collapse = ", ")))
  if (!is.null(x$shells)) {
    cat(sprintf("%d shell sheet(s) (%d with no number or candidate), %d TOC item(s), %d with no shell found; %d ADaM dataset(s)\n",
                nrow(x$shells), sum(x$shells$guessed), nrow(x$toc), sum(!x$toc$shell_found),
                nrow(x$adam$datasets)))
  } else {
    cat(sprintf("%d report(s) in the TOC, %d with a shell found; %d ADaM dataset(s)\n",
                nrow(x$toc), sum(x$toc$shell_found), nrow(x$adam$datasets)))
  }
  r <- x$requests
  cat(sprintf("%d request(s)%s: %s\n", nrow(r), if (isTRUE(x$dry_run)) " to write" else "",
              paste(sprintf("%s (%d)", r$request, r$n), collapse = ", ")))
  if (length(x$hint)) cat(paste0("Note: ", x$hint, "\n"), sep = "")
  if (length(.ai_data_paths_text(x$data_paths))) {
    cat(paste0("Note: ", .ai_data_paths_text(x$data_paths), "\n"), sep = "")
  }
  if (length(x$next_steps)) cat(paste0("Next: ", x$next_steps, "\n"), sep = "")
  invisible(x)
}
