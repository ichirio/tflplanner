# Download a study, or a run, as a ZIP

The same as the Study tab's "Download the study (zip)" and the Run tab's
ZIP of a run. `export_study_zip()` writes the study's folder as a ZIP
(the files that unpack as the study; its data only with `data = TRUE`,
as the tab's "with data" box). `zip_batch()` writes one run's folder
([`list_batches()`](https://ichirio.github.io/tflplanner/reference/run_batch.md))
as a ZIP: `what = "output"` its output, logs and run.csv; `"all"` the
whole folder (not over the size limit of config.yml's
`zip_download_limit_mb`, 500 MB).

## Usage

``` r
export_study_zip(study, file, data = FALSE)

zip_batch(study, batch, file, what = c("output", "all"))
```

## Arguments

- study:

  A study
  ([`open_study()`](https://ichirio.github.io/tflplanner/reference/create_study.md),
  [`create_study()`](https://ichirio.github.io/tflplanner/reference/create_study.md)).

- file:

  The ZIP file to write.

- data:

  Include the study's data folders (`FALSE`, as the tab does).

- batch:

  The run: its folder's name, as
  [`list_batches()`](https://ichirio.github.io/tflplanner/reference/run_batch.md)
  shows it.

- what:

  `"output"` or `"all"`.

## Value

`file`, invisibly.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b70469a3235 is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b70469a3235
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b70469a3235/studies
# \donttest{
s <- create_sample_study(run = FALSE)
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b70469a3235/studies/DMY-001-SAMPLE
z <- export_study_zip(s, tempfile(fileext = ".zip"))
head(utils::unzip(z, list = TRUE)$Name)
#> [1] "DMY-001-SAMPLE/docs/"         "DMY-001-SAMPLE/input/ard/"   
#> [3] "DMY-001-SAMPLE/input/toc/"    "DMY-001-SAMPLE/logs/preview/"
#> [5] "DMY-001-SAMPLE/output/ard/"   "DMY-001-SAMPLE/output/tfl/"  
# }
options(old)
```
