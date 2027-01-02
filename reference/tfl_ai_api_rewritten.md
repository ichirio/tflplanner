# Changes in a draft that a send did not keep

A send writes its request's drafts anew. The present drafts go along
with it, with the changes made in them since the AI wrote them (by hand,
by a mending, in the talk with the AI), and the AI is asked to keep
these. Whether it did is not left to the AI: after the send the changes
are looked for in the new drafts, and `tfl_ai_api_rewritten()` lists
those that are not there. A change that is back, however it came back,
is not listed. `tfl_ai_api_draft_back()` puts the draft before back in
its place – the new one is kept in `ai/.backup/` – and checks it, or,
with `back = FALSE`, takes the new draft as it is.

## Usage

``` r
tfl_ai_api_rewritten(study_dir)

tfl_ai_api_draft_back(study_dir, output_id, back = TRUE)
```

## Arguments

- study_dir:

  The study folder.

- output_id:

  One report's id.

- back:

  `TRUE`: the draft before is put back; `FALSE`: the new one stays, and
  its changes are listed no more.

## Value

`tfl_ai_api_rewritten()`: a data frame, a row a place: `output_id`, `at`
(when the send ended), `request`, `where`, `change` (`"added"`,
`"removed"`, `"changed"`: what had been done there), `mine` (as it was
before the send), `now`, `kept` (the draft before, a path in the study).
`tfl_ai_api_draft_back()`: invisibly, the check's level of the report
(`"OK"`, `"WARNING"`, `"ERROR"`); `NA` with `back = FALSE`.

## Details

The draft before does not have the answers the send was made for.

## See also

[`tfl_ai_api_start()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_start.md)

## Examples

``` r
if (FALSE) { # \dontrun{
tfl_ai_api_rewritten("study")
tfl_ai_api_draft_back("study", "14.3.4.2")
} # }
```
