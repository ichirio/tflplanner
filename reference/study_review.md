# Review a study's definition

`study_review()` lists, for the whole study or some reports, what is
wrong with the definition (`error`), what is valid but probably wrong
(`check`) and what is missing and has to be set by hand (`hand`): the
rules of
[`tflspec::tfl_review_rules()`](https://ichirio.github.io/tflspec/reference/tfl_review_rules.html)
and this package's own (the report list, the study folder, the data and
the ARD run). `data = "cached"` checks against the facts of the data
kept from the last read and reads no file; `"read"` reads the datasets
whose file or definition changed since; `"none"` reviews the definition
alone. `review_problems()` reviews a definition with no study (the
planner alone: what an import's draft and the tests call).
`review_facts()` gives the facts the review checks against.

## Usage

``` r
study_review(
  study,
  output_id = NULL,
  data = c("cached", "read", "none"),
  ard = TRUE,
  deep = FALSE,
  home = tflplanner_home(),
  lang = tflplanner_language(),
  progress = NULL
)
```

## Arguments

- study:

  An `rtfstudy`
  ([`open_study()`](https://ichirio.github.io/tflplanner/reference/create_study.md)).

- output_id:

  Only these reports; `NULL` reviews them all and the study-wide rows.

- data:

  `"cached"`, `"read"` or `"none"`: see above.

- ard:

  `TRUE` also checks each report's table against what the study ARD
  holds, and lists what went wrong while it was made.

- deep:

  `TRUE` also reads each saved report back as the report programs will
  (tflspec's readers): slow, one read a report.

- home:

  The tflplanner home.

- lang:

  The language of the messages (the app's by default).

- progress:

  A function called with each dataset's name before its file is read
  (`data = "read"`), or `NULL`.

## Value

A `tflspec::tfl_review`, its `message` in the app's language and
`message_en` in English; `attr(, "facts_made")`: when the facts of the
data were made (`NA`: none were used); `attr(, "off")`: the rules the
company standards leave out (their settings' `review_off`, `A12 | C02`),
whose rows are not there.

## See also

[`tflspec::tfl_review_spec()`](https://ichirio.github.io/tflspec/reference/tfl_review_spec.html),
[`tflspec::tfl_review_rules()`](https://ichirio.github.io/tflspec/reference/tfl_review_rules.html)

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b70299c5b69 is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b70299c5b69
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b70299c5b69/studies
# \donttest{
# (a few seconds: it writes the study's spec files)
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b70299c5b69/studies/DMY-001-SAMPLE
# the definition alone, no data read
study_review(s, data = "none")
#> <tfl_review> 0 errors, 0 to check, 0 to set by hand
# }
options(old)
```
