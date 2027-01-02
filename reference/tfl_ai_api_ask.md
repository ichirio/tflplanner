# Ask the AI about one of its questions

A question of the AI
([`tfl_ai_api_questions()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_questions.md))
that is not clear can be asked about before it is answered (spec
6-6-6-5): `tfl_ai_api_ask()` sends the question back and returns the
AI's explanation – what is unclear, where the shell or the SAP says
what, the possible answers and what each changes in the report – and the
answer it suggests. Ask again to go on with the talk. Nothing is
answered by it: no draft and no line of `ai/decisions.md` is written;
answer with
[`tfl_ai_api_answer()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_questions.md).

## Usage

``` r
tfl_ai_api_ask(
  study_dir,
  question,
  text = NULL,
  connection = NULL,
  dry_run = FALSE,
  unread_ok = NULL
)

tfl_ai_api_asks(study_dir)
```

## Arguments

- study_dir:

  The study folder.

- question:

  The question's id, `"Q2"`, or `"<request>:Q2"` where two requests have
  a question of that number.

- text:

  Your own question to the AI; `NULL` (default) asks it to explain in
  more detail.

- connection:

  The connection's name; `NULL` (default): the study's.

- dry_run:

  `TRUE`: nothing is sent, the estimate is returned.

- unread_ok:

  The names of datasets of the study that cannot be read now and that
  the send goes without: the subjects' IDs in them are not looked for in
  what is sent. With another unreadable dataset, or none readable,
  nothing is sent. `"(no data)"`: the study's data give no subject's ID
  yet, and the send goes all the same.

## Value

`tfl_ai_api_ask()`: invisibly, a list: `reply` (the text), `answer` (the
answer suggested, `NA` when none), `input_tokens`, `output_tokens`,
`cost_usd` (`NA`: no price for the model). With `dry_run = TRUE` a list:
`tokens` (the input, estimated) and `shared` (of them the shared
text's). An error of the connection stops with its words, as
[`tfl_ai_api_connection_test()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_connection_test.md)'s;
the talk stays as it was.

`tfl_ai_api_asks()`: a data frame, a row a turn of every talk:
`request`, `id`, `current` (`FALSE`: of a question that is no longer
asked), `at`, `text` (what you asked), `reply`, `answer`,
`input_tokens`, `output_tokens`, `cost_usd`.

## Details

Sent are the study's shared text as
[`tfl_ai_api_run()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_run.md)
sends it, the request of the question, the question and the talk so far;
no draft, no data and no row of a subject. The shared text is long, so a
first question costs about as much as a request's first round; a further
one within a few minutes reads it from the provider's cache and is much
cheaper. `dry_run = TRUE` estimates it and sends nothing.

It is not a job
([`tfl_ai_api_start()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_start.md))
and works while one runs. The talk is kept in
`ai/api/ask-<request>-<question>-<hash>.yml`, the hash of the question's
text: when the request is sent again and asks something new under the
same number, the old talk is not the new question's.

## See also

[`tfl_ai_api_questions()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_questions.md),
[`tfl_ai_api_answer()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_questions.md).

## Examples

``` r
if (FALSE) { # \dontrun{
tfl_ai_api_ask("study", "Q2")
tfl_ai_api_ask("study", "Q2", "Does the SAP say anything about ties?")
tfl_ai_api_asks("study")
} # }
```
