# A listing's or figure's definition

`lf_rows()` gives a report's rows of `listings`, `listing_cols` or
`figures`; `set_lf_rows()` puts a listing's back, edited.
`listing_types()` are the listing types of the company standards
(rtfreporter's).

## Usage

``` r
lf_rows(x, sheet, output_id)

set_lf_rows(x, sheet, output_id, rows)
```

## Arguments

- x:

  A `tflplanner`.

- sheet:

  `listings`, `listing_cols` or `figures`.

- output_id:

  The report.

- rows:

  The rows, edited.

## Value

`lf_rows()`: a data frame; `set_lf_rows()`: the `tflplanner`;
`listing_types()`: a data frame (`type`, `label`, `note`).

## Examples

``` r
x <- add_output(new_planner(series = "tflspec_v1"), "L-1", type = "listing")
x <- set_lf_rows(x, "listings", "L-1",
                 data.frame(dataset = "ADAE", max_rows = 30))
lf_rows(x, "listings", "L-1")[, c("output_id", "dataset", "max_rows")]
#>   output_id dataset max_rows
#> 1       L-1    ADAE       30
```
