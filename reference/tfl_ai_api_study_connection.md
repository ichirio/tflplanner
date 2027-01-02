# The AI API connection a study uses

Reads the connection's name from the study's `study.yml`
(`ai: connection`) and finds it among your connections (spec 6-6-2-5-1).
Writing the name into `study.yml` comes with tflspec taking the key.

## Usage

``` r
tfl_ai_api_study_connection(study_dir)
```

## Arguments

- study_dir:

  The study folder.

## Value

The connection, a list (no key): `name`, `kind`, `model`, `endpoint`,
`auth`, `region`, `untested` (and `aws_service`, when set).

## Examples

``` r
old <- options(tflplanner.home = tempfile("tflplanner-home"))
tfl_ai_api_connection_save("claude", "anthropic")
d <- tempfile("study")
dir.create(d)
writeLines(c("study_id: X", "ai:", "  connection: claude"), file.path(d, "study.yml"))
tfl_ai_api_study_connection(d)$kind
#> [1] "anthropic"
options(old)
```
