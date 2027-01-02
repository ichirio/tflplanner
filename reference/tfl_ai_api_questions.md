# The questions of a study's AI API requests, and their answers

`tfl_ai_api_questions()` lists the questions of the requests sent with
[`tfl_ai_api_run()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_run.md)
(each kept in `ai/api/questions-<request>.yml`) and what
`ai/decisions.md` already answers. `tfl_ai_api_answer()` writes answers
into `ai/decisions.md` (spec 6-6-6-4) and sends nothing: call it at any
time, also while other requests are being sent (6-6-6-3).
[`tfl_ai_api_resend_answered()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_resend_answered.md)
sends the requests the answers change, when you call it (6-6-6-6).

## Usage

``` r
tfl_ai_api_questions(study_dir)

tfl_ai_api_answer(study_dir, answers)

tfl_ai_api_answer_withdraw(study_dir, questions)
```

## Arguments

- study_dir:

  The study folder.

- answers:

  The answers: a data frame with `id` (`"Q2"`), `answer` and, where two
  requests have a question of that number, `request`; or a named list or
  character vector, `list(Q2 = "...")` (a name may be `"<request>:Q2"`).

- questions:

  The questions whose answers are taken back: `"Q2"` or
  `"<request>:Q2"`, several in a vector, or a data frame with `id` and
  `request`. One with no answer is left as it is. An answer to a
  question not asked any more: the id of its line in `ai/decisions.md`
  (`"D3"`).

## Value

`tfl_ai_api_questions()`: a data frame, a row a question: `request`,
`id`, `text`, `blocker`, `default_taken` (the default the AI took; `NA`
for a BLOCKER), `answered`, `answer`, `answered_at` (when; `NA`, not
known: an earlier version's); `late`: answered after its request was
sent, so the drafts are written without the answer; the question taken
apart: `question` (alone), `where` (the places in the documents),
`choices` (a list of data frames: `text`, `effect`, `default`, the
default first) and, of a BLOCKER, `no_default` (why there is none) –
`NA` and no rows for a question the AI wrote in one line; and
`ask_tokens`, `ask_cost_usd`: what asking about it took so far
([`tfl_ai_api_ask()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_ask.md)).
`tfl_ai_api_answer()`: invisibly, a row a request the answers touch:
`request`, `questions` (the ids answered), `differs` (`TRUE` when an
answer differs from the default taken, or answers a BLOCKER: the request
is sent again by
[`tfl_ai_api_resend_answered()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_resend_answered.md)).
`tfl_ai_api_answer_withdraw()`: invisibly, a data frame of the answers
taken back: `request`, `id`, `default` (what holds again, `NA` for
none).

## Details

Where the AI would have asked, it took a default and recorded it in
`ai/decisions.md` as a decision from `(default, Q<n>)`. An answer
replaces that line's decision, in its place, through
[`tfl_ai_decisions_write()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_decisions_read.md);
its source becomes `(answer, Q<n>, <request>)`. A question with no such
line (a BLOCKER: there was no default) gets a new line, its scope the
question's reports and its topic the question's words. A question is its
request, its words and its reports: its answer follows it when the
request is sent again and the questions get other numbers. The file's
other lines are kept. Answering a question again replaces its answer,
also when the AI asked it anew and the answer given before was kept: the
older one stays in the file, marked `replaced`, and is not sent. Each
answer's line has its date; of two answers on one matter the AI goes by
the newest. The same text given again gets a new date where another
answer of the request has been given since: it holds from now on.
`tfl_ai_api_answer_withdraw()` takes answers back: the default the AI
took is the decision again, in its words; the line of a question with no
default goes. It sends nothing either: a draft the AI has written with
the answer stays as it is until its request is sent again.

## See also

[`tfl_ai_api_run()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_run.md),
[`tfl_ai_decisions_read()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_decisions_read.md).

## Examples

``` r
if (FALSE) { # \dontrun{
tfl_ai_api_questions("study")
tfl_ai_api_answer("study", list(Q1 = "TRT01P", Q3 = "the safety population"))
tfl_ai_api_answer_withdraw("study", "Q3")
tfl_ai_api_resend_answered("study")
} # }
```
