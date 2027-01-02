# Send again the AI API requests whose answers changed

Sends again, with
[`tfl_ai_api_run()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_run.md),
each request with an answer
([`tfl_ai_api_answer()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_questions.md))
that differs from the default the AI took, or that answers a BLOCKER
(there was no default, so its report was not written). A request whose
answers are all the defaults it took is not sent (spec 6-6-6-7), nor one
with no answer; both are listed with why. Nothing is sent again until
you call this (6-6-6-6). The requests sent get `ai/decisions.md` with
the answers, and write their questions anew.

## Usage

``` r
tfl_ai_api_resend_answered(
  study_dir,
  connection = NULL,
  dry_run = FALSE,
  effort = NULL,
  unread_ok = NULL
)
```

## Arguments

- study_dir:

  The study folder, prepared with
  [`tfl_ai_prepare()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_prepare.md).

- connection:

  The connection's name; `NULL`: study.yml's `ai: connection`
  ([`tfl_ai_api_study_connection()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_study_connection.md)).

- dry_run:

  `TRUE` to send nothing: the first round's bodies are written to the
  log folder and the tokens estimated from the characters (6-6-1-12).

- effort:

  The model's effort, `"low"`, `"medium"` (`NULL`), `"high"`, `"xhigh"`
  or `"max"`.

- unread_ok:

  The names of datasets of the study that cannot be read now and that
  the send goes without: the subjects' IDs in them are not looked for in
  what is sent. With another unreadable dataset, or none readable,
  nothing is sent. `"(no data)"`: the study's data give no subject's ID
  yet, and the send goes all the same.

## Value

[`tfl_ai_api_run()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_run.md)'s
data frame, of the requests sent (no rows when none is), with the
requests not sent and why in the attribute `skipped` (a data frame:
`request`, `reason`).

## See also

[`tfl_ai_api_questions()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_questions.md).

## Examples

``` r
if (FALSE) { # \dontrun{
tfl_ai_api_answer("study", list(Q1 = "TRT01P"))
tfl_ai_api_resend_answered("study", dry_run = TRUE)
tfl_ai_api_resend_answered("study")
} # }
```
