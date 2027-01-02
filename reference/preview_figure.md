# Draw a figure report

Runs the figure's program – its data part, which draws the figure: a
template report's from its cards, a report of its own code from that
code – on the study's data, as the official run will (the PNG in a
temporary folder, so nothing of the study changes), and gives the PNG at
its size on the page (step 4, Page and output) with the figure checks.

## Usage

``` r
preview_figure(study, output_id, max_px = NULL)
```

## Arguments

- study:

  An `rtfstudy`.

- output_id:

  The figure.

- max_px:

  For the screen: at most this many pixels wide (the PNG is drawn at a
  lower dpi, same size); `NULL` draws it as saved.

## Value

A list: `png` (the file, `NULL` when it failed), `size` (its `width`,
`height`, `units` and `dpi`), `problems` (the figure's ARD source),
`warnings` (the figure checks and the plot's own warnings), `error`
(`NULL` or the message), `code` (the program's lines run), `objects`
(what the report's data rows made, each in short: see below).

`objects` is a list by the ids of the report's data rows and analysis
items, each a list: `class`; for a data frame `rows`, `columns` and
`head` (its first 6 rows), for anything else `text` (the first lines it
prints). Those made before an error are there.

## Examples

``` r
# a home in the temporary folder: used in this R session only, nothing
# is written to your settings
old <- options(tflplanner.home = NULL)
setup_tflplanner(home = tempfile("tflplanner-home"))
#> The home /tmp/RtmpxZQdY1/tflplanner-home1b704f1759ae is in the temporary folder: it is used in this R session only, not remembered for later ones.
#> tflplanner home: /tmp/RtmpxZQdY1/tflplanner-home1b704f1759ae
#> new studies go to: /tmp/RtmpxZQdY1/tflplanner-home1b704f1759ae/studies
# \donttest{
# (about 10 seconds: it makes the sample study, its ARD and the figure)
s <- save_study(create_sample_study(run = FALSE))
#> The sample study: /tmp/RtmpxZQdY1/tflplanner-home1b704f1759ae/studies/DMY-001-SAMPLE
update_study_ard(s, "14.1.1")  # the ARD the figure reads
#> $ok
#> [1] TRUE
#> 
#> $rows
#> [1] 45
#> 
#> $error
#> NULL
#> 
#> $output
#>  [1] ""                                                      
#>  [2] "Attaching package: ‘dplyr’"                            
#>  [3] ""                                                      
#>  [4] "The following objects are masked from ‘package:stats’:"
#>  [5] ""                                                      
#>  [6] "    filter, lag"                                       
#>  [7] ""                                                      
#>  [8] "The following objects are masked from ‘package:base’:" 
#>  [9] ""                                                      
#> [10] "    intersect, setdiff, setequal, union"               
#> [11] ""                                                      
#> [12] "14.1.1: 45 rows into output/ard/report/14.1.1.rds"     
#> 
p <- preview_figure(s, "14.2.1")
p$png      # the picture, in a temporary folder
#> NULL
p$size     # its size on the page
#> NULL
# }
options(old)
```
