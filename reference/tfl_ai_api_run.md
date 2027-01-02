# Send a study's AI requests through the API, check and repair them

Sends each request that
[`tfl_ai_prepare()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_prepare.md)
wrote to Claude through an AI API connection
([`tfl_ai_api_connection_save()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_connection_save.md)),
writes the drafts that come back, checks and builds them with
[`tfl_ai_run()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_run.md),
and sends the problems back in the same conversation until the request
passes or the study's limit is reached (spec 6-6-1). Nothing else is
needed from you but to answer the questions and adopt the drafts.

## Usage

``` r
tfl_ai_api_run(
  study_dir,
  requests = NULL,
  connection = NULL,
  dry_run = FALSE,
  effort = NULL,
  count_tokens = FALSE,
  max_tokens = 16000L,
  unread_ok = NULL
)
```

## Arguments

- study_dir:

  The study folder, prepared with
  [`tfl_ai_prepare()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_prepare.md).

- requests:

  The requests to send (`"ae-1"`); `NULL`: all of them.

- connection:

  The connection's name; `NULL`: study.yml's `ai: connection`
  ([`tfl_ai_api_study_connection()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_study_connection.md)).

- dry_run:

  `TRUE` to send nothing: the first round's bodies are written to the
  log folder and the tokens estimated from the characters (6-6-1-12).

- effort:

  The model's effort, `"low"`, `"medium"` (`NULL`), `"high"`, `"xhigh"`
  or `"max"`.

- count_tokens:

  `TRUE` to count the first round's input tokens with the Anthropic
  API's count_tokens endpoint (free, but it is sent the whole prompt),
  in a dry run too; `FALSE` (the default) estimates them from the
  characters and sends nothing for it.

- max_tokens:

  The reply's length limit (the request does not stream: a larger limit
  risks the time-out).

- unread_ok:

  The names of datasets of the study that cannot be read now and that
  the send goes without: the subjects' IDs in them are not looked for in
  what is sent. With another unreadable dataset, or none readable,
  nothing is sent. `"(no data)"`: the study's data give no subject's ID
  yet, and the send goes all the same.

## Value

A `tfl_ai_api_run` data frame, a row a request: `request`, `rounds` (the
messages sent), `status` (`"ok"`, `"warning"` – built, warnings left
after the repairs –, `"could_not_fix"`, `"stopped"`, `"dry_run"`),
`reason`, `n_questions`, `input_tokens` (all input, cached or not; a dry
run's: the estimate), `output_tokens`, `cost_usd` (of the rounds with a
price); the log folder in the attribute `log_dir`.

## Details

Each request is one conversation. Its first message holds the API notes
(the package's `ai/prompts/api-preamble.md`) and the shared files of
`ai/` (`AGENTS.md`, `study_facts.md`, `adam_summary.md`,
`general_sheets.md`, `templates.md`) with the documents
[`tfl_ai_prepare()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_prepare.md)
was given (`docs`: the SAP, as text) – cached –, the instructions of its
kind – cached –, then `agent_prompt.md`, `decisions.md`,
`questions-end.md`, `defaults.md`, `progress.md` and the request, read
just before the request is sent (so it has what the requests before it
decided). The model is asked to take its default where it would ask, and
to list the questions (spec 6-6-6).

- Only `ai/spec/outputs/<id>.yml` (the request's reports),
  `ai/decisions.md`, `ai/questions-end.md` and `ai/defaults.md` are
  written from a reply; any other path is not, and the log says
  `REFUSED` (6-6-1-10). The last three are merged, never overwritten:
  their lines are kept and the reply's new lines added (a new decision
  with the next free `D<n>`).

- The check and build run in a separate R process whose environment has
  no key or token: a draft's `!r` code runs there. That code can still
  read and write your files and reach the OS keyring, so each `!r`
  expression a reply wrote is listed in the round's `-files.txt`
  (`R CODE`): read them before adopting the drafts.

- A request whose drafts have errors or warnings, or could not be built,
  gets the repair
  [`tfl_ai_run()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_run.md)
  wrote, up to study.yml's `ai: repair_rounds` times (default 2); still
  not right, it "could not be fixed" (6-6-1-3, 6-6-1-4). A failure the
  model cannot fix (a missing package, an unreadable study, a locked
  file) stops the request instead. Call again with `requests =` to send
  it anew (6-6-1-5). A request that passes is reviewed once, at
  study.yml's `ai: review` depth (its program, its facts, a figure's
  picture), within the same limit (6-6-4-3); when no round is left the
  reason says "review not done".

- A refusal, a reply cut at the length limit, an API error after the
  retries, a time-out (the reply may have been made and billed) or any
  other error stops that request only; the next one is sent (6-6-1-11,
  6-6-1-13).

- Before sending it shows the documents sent, each with its estimated
  tokens, with a warning when they are large (6-6-1-15-1), and the input
  tokens of the first round (no cost); after each round the cost so far,
  and at the end the total (6-6-5). There is no cost limit. A round of a
  model with no price adds nothing, and the total says "at least".

- Everything is logged in `ai/api/logs/<YYYYmmdd-HHMMSS>/` (6-6-1-8):
  each round's `<request>-round<n>-request.json` (the body sent: no
  header, no key), `-reply.json`, `-reply.txt`, `-files.txt` (what was
  written or refused, and the drafts' `!r` code) and `-check.md`;
  `questions-<request>.yml` (also kept as
  `ai/api/questions-<request>.yml`); `run.csv` (a row a round, written
  when the reply comes, its check filled in after: tokens and cost);
  `versions.txt`.

- Ctrl-C stops the run; the logs written stay (6-6-1-7).

- When the study's instruction files were made by another tflplanner or
  tflspec than the installed one, they are made again before sending, as
  [`tfl_ai_refresh_agents()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_refresh_agents.md)
  does (the old ones in `ai/.backup/<stamp>/`), and one line says so (in
  [`tfl_ai_api_start()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_start.md)'s
  job: its start made them).

## See also

[`tfl_ai_api_connection_test()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_connection_test.md),
[`tfl_ai_run()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_run.md),
[`tfl_ai_adopt()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_adopt.md).

## Examples

``` r
if (FALSE) { # \dontrun{
# sends the requests (with your key; it costs)
tfl_ai_api_connection_save("claude", "anthropic", model = "claude-sonnet-5-5")
tfl_ai_api_run("study", connection = "claude", dry_run = TRUE)
res <- tfl_ai_api_run("study", connection = "claude")
res
} # }
```
