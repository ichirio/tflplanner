# Send the AI requests in the background, see the jobs, stop one

`tfl_ai_api_start()` sends a study's requests to the AI's API as
[`tfl_ai_api_run()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_run.md)
does, in an R process of its own that goes on when the app or R is
closed (spec 6-6-1-16); turning the PC off or letting it sleep stops it.
One send is one job, logged in its folder
`ai/api/logs/<YYYYmmdd-HHMMSS>/` with `job.json`, its state. A study has
one job going on at a time (6-6-1-16-3). Before sending it shows the
input tokens (no cost, 6-6-5-1); the cost so far is in the job list
while it runs, and the total at the end (6-6-5-2, 6-6-5-3). Instruction
files made by another tflplanner or tflspec are made again first, here,
as
[`tfl_ai_refresh_agents()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_refresh_agents.md)
does (the old ones in `ai/.backup/<stamp>/`), and one line says so
(6-2-7-4). On Windows the job keeps the R session's output open until it
ends, so a script that reads R's output through a pipe
(`Rscript ... | ...`) waits for the whole send; write that output to a
file instead.

## Usage

``` r
tfl_ai_api_start(
  study_dir,
  requests = NULL,
  connection = NULL,
  effort = NULL,
  rest = FALSE,
  answered = FALSE,
  max_tokens = 16000L,
  fix = NULL,
  instruction = NULL,
  findings = NULL,
  dry_run = FALSE,
  unread_ok = NULL
)

tfl_ai_api_jobs(study_dir)

tfl_ai_api_stop(study_dir)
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

- effort:

  The model's effort, `"low"`, `"medium"` (`NULL`), `"high"`, `"xhigh"`
  or `"max"`.

- rest:

  `TRUE`: send what the study's sends have left – the requests not sent,
  stopped, or ended by an error or a time-out; a request that ended with
  an ERROR left is finished (send it with `requests =`) (6-6-1-17). One
  left stays left until a later send finishes it, also when others are
  sent on their own in between; one that was written anew since is not
  left. It is sent from the start.

- answered:

  `TRUE`: send again the requests an answer changes, as
  [`tfl_ai_api_resend_answered()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_resend_answered.md)
  does (6-6-6-6), as a new job.

- max_tokens:

  The reply's length limit (the request does not stream: a larger limit
  risks the time-out).

- fix:

  One report's id (`"14.3.4.2"`): its draft, at ERROR or WARNING in the
  check, is mended (6-6-1-2-2). Its request is sent with the present
  draft and the text
  [`tfl_ai_collect_answers()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_collect_answers.md)'s
  check gives; the reply may write this draft only, the one before is
  kept in `ai/.backup/<stamp>-<request>/`, and the request's questions
  and answers stay.

- instruction:

  With `fix`: your own words to the AI. When the first reply has come
  they are written into `ai/decisions.md` for this report.

- findings:

  With `fix`: what is wrong, one text; `NULL`: what the check of the
  draft says.

- dry_run:

  With `fix`: `TRUE` sends and writes nothing and gives a list:
  `request`, `text` (what the check found), `tokens` (the input,
  estimated), `shared` (of them the shared text's) and `instruction`
  (the one of a mending of this report that was stopped last, else
  `NULL`).

- unread_ok:

  The names of datasets of the study that cannot be read now and that
  the send goes without: the subjects' IDs in them are not looked for in
  what is sent. With another unreadable dataset, or none readable,
  nothing is sent. `"(no data)"`: the study's data give no subject's ID
  yet, and the send goes all the same.

## Value

`tfl_ai_api_start()`: (invisibly) a list: `job` (its id, the log
folder's name), `log_dir`, `requests`, `input_tokens` (the estimate) and
`process` (the
[processx::process](http://processx.r-lib.org/reference/process.md)).
`tfl_ai_api_jobs()`: a data frame, a row a job: `job`, `state`
(`"running"`, `"done"`, `"cancelled"` – stopped by the user –,
`"stopped"`), `started`, `ended`, `n` (requests finished), `N`, `ok`,
`warning`, `could_not_fix`, `stopped`, `questions`, `cost_usd`, `after`
(the job it follows: the rest of it, or the requests its answers
change), `current` (the request in hand), `log_dir`, `why`
(`"waited_network"`, `"waited_keys"`: stopped after 24 hours of waiting,
6-6-1-17-5; `"expired"`: requests stopped because the AWS keys expired;
`"auth"`: the key refused; `"model"`: no such model; `"not_service"`:
the reply was not the service's, such as a proxy's page; `"busy"`: the
service busy or failing after every try; `"check"`: the R process that
checks the drafts broke off; `"other"`; else `NA`) and `reason` (that
stopped request's reason), `waiting` (`"network"` or `"keys"` while the
job waits, 6-6-1-17; else `NA`), `waiting_since` and `resent` (rounds
sent again after a wait), `fix` (the report a job was started to mend;
else `NA`). `tfl_ai_api_stop()`: (invisibly) `TRUE` when a job was
stopped.

## Details

A job that has had a reply and then finds no network, or its AWS keys
expired, waits and looks again about every minute, and sends the round
again by itself, up to 24 hours (a round sent again may be billed twice,
and is counted; the same request timing out twice in a row stops the
send); its row says what it waits for and since when (6-6-1-17). A job
that has had no reply yet fails at once.

`tfl_ai_api_jobs()` lists the study's jobs, the newest first (6-6-1-18).
A job whose process has gone without its end written (the PC turned off,
the process killed) is `"stopped"`, never `"running"`.

`tfl_ai_api_stop()` stops the job going on at once (6-6-1-7,
6-6-1-16-2): its process ends, the request in hand is `"stopped"`; a
reply already billed stays in its log.

## See also

[`tfl_ai_api_run()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_run.md),
[`tfl_ai_api_questions()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_questions.md).

## Examples

``` r
if (FALSE) { # \dontrun{
# sends the requests (with your key; it costs)
tfl_ai_api_start("study")
tfl_ai_api_jobs("study")
tfl_ai_api_stop("study")
tfl_ai_api_start("study", rest = TRUE)
tfl_ai_api_start("study", fix = "14.3.4.2", instruction = "The columns: Low, Normal, High.")
} # }
```
