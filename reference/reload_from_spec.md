# The study's definition files: read them, compare them, write them back

A study's definition is its folder's files: `spec/` (the YAML spec: its
data, defaults, TOC, one file a report, and the study's copy of its
template series) and `study.yml`. tflplanner keeps a copy of them in its
home, with a fingerprint of each file;
[`open_study()`](https://ichirio.github.io/tflplanner/reference/create_study.md)
reads the files that changed since, so an edit made directly in them (by
hand, by a script) is what the study opens with. A file that does not
read (a key tflspec does not know, a broken value) stops nothing: the
study opens as last saved, and cannot be saved until one of these is
done.

## Usage

``` r
reload_from_spec(study, home = tflplanner_home())

write_spec(study, home = tflplanner_home())

spec_status(study, home = tflplanner_home())
```

## Arguments

- study:

  A registered study's id, or an `rtfstudy`.

- home:

  tflplanner's home.

## Value

`reload_from_spec()` and `write_spec()`: the study (its `spec` says what
was read). `spec_status()`: a data frame, `file`, `status` (`same`,
`changed`, `added`, `removed`), `size_was`, `size_now`.

## Details

- `reload_from_spec()` reads every definition file and takes them in
  (after fixing them, or to take in files copied into `spec/` by hand).
  It fails with class `tflplanner_spec_invalid` (its `problems` the
  file, sheet, row and message of each) when they do not read.

- `write_spec()` writes the files again from the study as last saved;
  the files it replaces are copied to `spec/.rejected/` first. The copy
  of the series is no part of a save: it stays as it is.

- `spec_status()` says which files changed since tflplanner last wrote
  or read them, without reading them.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b705f4741b9 is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b705f4741b9
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b705f4741b9/studies
# \donttest{
# (a few seconds: it writes the study's spec files)
s <- create_study("ABC-101", series = "tflspec_v1", title = "A phase 2 study")
spec_status("ABC-101")               # nothing changed outside tflplanner
#>                                                        file status size_was
#> 1                                                 study.yml   same      403
#> 2                                             spec/data.yml   same     1675
#> 3                                         spec/defaults.yml   same       17
#> 4                                          spec/options.yml   same      110
#> 5                                              spec/toc.yml   same       29
#> 6             spec/series/tflspec_v1/R/sample_dm_ard_rows.R   same     5810
#> 7                spec/series/tflspec_v1/R/sample_dm_table.R   same     3523
#> 8         spec/series/tflspec_v1/R/sample_km_legend_theme.R   same     2694
#> 9                 spec/series/tflspec_v1/R/sample_km_plot.R   same     8470
#> 10              spec/series/tflspec_v1/R/sample_shift_ard.R   same     8174
#> 11                   spec/series/tflspec_v1/ard_methods.yml   same    13361
#> 12                spec/series/tflspec_v1/ard_statistics.yml   same     8868
#> 13                spec/series/tflspec_v1/code_templates.yml   same     1085
#> 14                        spec/series/tflspec_v1/copied.yml   same    11643
#> 15                       spec/series/tflspec_v1/options.yml   same      317
#> 16                        spec/series/tflspec_v1/series.yml   same     5837
#> 17                    spec/series/tflspec_v1/setup_code.yml   same      546
#> 18               spec/series/tflspec_v1/templates/f_box.yml   same    27075
#> 19         spec/series/tflspec_v1/templates/f_forest_hr.yml   same    19913
#> 20                spec/series/tflspec_v1/templates/f_km.yml   same    37414
#> 21             spec/series/tflspec_v1/templates/f_km_fn.yml   same    11738
#> 22         spec/series/tflspec_v1/templates/f_rate_plot.yml   same    19793
#> 23       spec/series/tflspec_v1/templates/f_scatter_ref.yml   same    21218
#> 24             spec/series/tflspec_v1/templates/f_trend.yml   same    26115
#> 25           spec/series/tflspec_v1/templates/l_records.yml   same     8323
#> 26          spec/series/tflspec_v1/templates/page_small.yml   same     1660
#> 27       spec/series/tflspec_v1/templates/page_standard.yml   same     1709
#> 28        spec/series/tflspec_v1/templates/sample_dm_fn.yml   same    12426
#> 29      spec/series/tflspec_v1/templates/sample_dm_rows.yml   same     3425
#> 30        spec/series/tflspec_v1/templates/sample_km_fn.yml   same     8755
#> 31    spec/series/tflspec_v1/templates/sample_km_hybrid.yml   same    11164
#> 32     spec/series/tflspec_v1/templates/sample_shift_fn.yml   same     2622
#> 33        spec/series/tflspec_v1/templates/style_figure.yml   same     9947
#> 34         spec/series/tflspec_v1/templates/style_table.yml   same     1307
#> 35    spec/series/tflspec_v1/templates/t_ae_disc_soc_pt.yml   same     3434
#> 36       spec/series/tflspec_v1/templates/t_ae_overview.yml   same     2812
#> 37 spec/series/tflspec_v1/templates/t_ae_related_soc_pt.yml   same     3371
#> 38     spec/series/tflspec_v1/templates/t_ae_ser_soc_pt.yml   same     2926
#> 39     spec/series/tflspec_v1/templates/t_ae_sev_soc_pt.yml   same     3620
#> 40         spec/series/tflspec_v1/templates/t_ae_soc_pt.yml   same     2778
#> 41          spec/series/tflspec_v1/templates/t_by_visit.yml   same    16912
#> 42       spec/series/tflspec_v1/templates/t_disposition.yml   same     7464
#> 43       spec/series/tflspec_v1/templates/t_dm_baseline.yml   same     2488
#> 44             spec/series/tflspec_v1/templates/t_event.yml   same    28591
#> 45         spec/series/tflspec_v1/templates/t_hierarchy.yml   same    41134
#> 46      spec/series/tflspec_v1/templates/t_lab_by_visit.yml   same     2764
#> 47         spec/series/tflspec_v1/templates/t_lab_shift.yml   same     5493
#> 48   spec/series/tflspec_v1/templates/t_lab_shift_grade.yml   same    14006
#> 49   spec/series/tflspec_v1/templates/t_listing_summary.yml   same    16163
#> 50           spec/series/tflspec_v1/templates/t_pk_conc.yml   same    17327
#> 51          spec/series/tflspec_v1/templates/t_response.yml   same    30314
#> 52             spec/series/tflspec_v1/templates/t_shift.yml   same    18431
#> 53           spec/series/tflspec_v1/templates/t_summary.yml   same    19140
#> 54          spec/series/tflspec_v1/templates/t_survival.yml   same    32514
#> 55       spec/series/tflspec_v1/templates/t_vs_by_visit.yml   same     3902
#>    size_now
#> 1       403
#> 2      1675
#> 3        17
#> 4       110
#> 5        29
#> 6      5810
#> 7      3523
#> 8      2694
#> 9      8470
#> 10     8174
#> 11    13361
#> 12     8868
#> 13     1085
#> 14    11643
#> 15      317
#> 16     5837
#> 17      546
#> 18    27075
#> 19    19913
#> 20    37414
#> 21    11738
#> 22    19793
#> 23    21218
#> 24    26115
#> 25     8323
#> 26     1660
#> 27     1709
#> 28    12426
#> 29     3425
#> 30     8755
#> 31    11164
#> 32     2622
#> 33     9947
#> 34     1307
#> 35     3434
#> 36     2812
#> 37     3371
#> 38     2926
#> 39     3620
#> 40     2778
#> 41    16912
#> 42     7464
#> 43     2488
#> 44    28591
#> 45    41134
#> 46     2764
#> 47     5493
#> 48    14006
#> 49    16163
#> 50    17327
#> 51    30314
#> 52    18431
#> 53    19140
#> 54    32514
#> 55     3902
s <- reload_from_spec("ABC-101")
# }
options(old)
```
