# The packages tflplanner needs, and their versions

Lists the packages tflplanner needs (rtfreporter, tflspec, tflplanner
itself) and the ones its programs use when they are there (cards, cardx,
dplyr, ggplot2, ...), with the version installed and – when `check` –
the newest one.

## Usage

``` r
tflplanner_packages(check = TRUE, channel = NULL)
```

## Arguments

- check:

  Look up the newest versions (needs the internet; a version that cannot
  be found is `NA`).

- channel:

  For rtfreporter, tflspec and tflplanner: `"release"` (CRAN when the
  package is there, else its latest GitHub release) or `"dev"` (GitHub
  main). `NULL` uses the channel last used by
  [`update_tflplanner()`](https://ichirio.github.io/tflplanner/reference/update_tflplanner.md).

## Value

A data frame: `package`, `role` (`"required"` / `"suggested"`),
`installed`, `latest`, `status` (`"missing"`, `"update"`, `"ok"`, or
`NA` when not checked).

## Examples

``` r
tflplanner_packages(check = FALSE)
#>          package      role   installed latest status
#> 1    rtfreporter  required  0.9.0.9000   <NA>   <NA>
#> 2        tflspec  required 0.0.24.9239   <NA>   <NA>
#> 3     tflplanner  required  0.0.2.9286   <NA>   <NA>
#> 4        askpass suggested       1.2.1   <NA>   <NA>
#> 5          arrow suggested    26.0.1.1   <NA>   <NA>
#> 6          broom suggested      1.0.13   <NA>   <NA>
#> 7  broom.helpers suggested      1.23.0   <NA>   <NA>
#> 8          bslib suggested      0.12.0   <NA>   <NA>
#> 9       chromote suggested       0.6.0   <NA>   <NA>
#> 10          curl suggested       8.3.0   <NA>   <NA>
#> 11         dplyr suggested       1.2.1   <NA>   <NA>
#> 12            DT suggested      0.34.0   <NA>   <NA>
#> 13     ggsurvfit suggested       1.2.1   <NA>   <NA>
#> 14         haven suggested       2.6.1   <NA>   <NA>
#> 15     htmltools suggested       0.5.9   <NA>   <NA>
#> 16        httpuv suggested      1.6.17   <NA>   <NA>
#> 17         httr2 suggested       1.3.0   <NA>   <NA>
#> 18       keyring suggested       1.4.1   <NA>   <NA>
#> 19         later suggested       1.4.8   <NA>   <NA>
#> 20         logrx suggested       0.4.0   <NA>   <NA>
#> 21       officer suggested       0.7.9   <NA>   <NA>
#> 22       openssl suggested       3.0.0   <NA>   <NA>
#> 23     patchwork suggested       1.3.2   <NA>   <NA>
#> 24      pdftools suggested       3.9.1   <NA>   <NA>
#> 25         purrr suggested       1.3.0   <NA>   <NA>
#> 26       ratesci suggested       1.1.1   <NA>   <NA>
#> 27 rhandsontable suggested       0.3.8   <NA>   <NA>
#> 28         shiny suggested      1.16.1   <NA>   <NA>
#> 29      sortable suggested       0.6.0   <NA>   <NA>
#> 30      survival suggested      3.8-12   <NA>   <NA>
#> 31         tcltk suggested       4.6.2   <NA>   <NA>
#> 32          xml2 suggested       1.6.0   <NA>   <NA>
```
