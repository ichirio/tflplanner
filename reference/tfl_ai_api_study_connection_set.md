# Set the AI API connection a study uses

Writes the connection's name into the study's `study.yml` as
`ai: connection` (spec 6-6-2-5), the file's other settings kept;
[`tfl_ai_api_run()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_run.md)
then uses it when no `connection` is given. The connection must be one
of yours
([`tfl_ai_api_connections()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_connection_save.md));
its key is not written. `NULL` takes the study's connection out again: a
send then asks for one.

## Usage

``` r
tfl_ai_api_study_connection_set(study_dir, name)
```

## Arguments

- study_dir:

  The study folder.

- name:

  The connection's name; `NULL` for none.

## Value

The path of `study.yml`, invisibly.

## See also

[`tfl_ai_api_study_connection()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_study_connection.md),
[`tfl_ai_api_connection_save()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_connection_save.md).

## Examples

``` r
old <- options(tflplanner.home = tempfile("tflplanner-home"))
tfl_ai_api_connection_save("claude", "anthropic")
d <- tempfile("study")
dir.create(d)
writeLines("study_id: X", file.path(d, "study.yml"))
try(tfl_ai_api_study_connection_set(d, "claude"))
options(old)
```
