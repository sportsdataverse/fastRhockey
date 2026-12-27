# **Get ESPN NHL Providers (core-v2)**

**Get ESPN NHL Providers (core-v2)**

## Usage

``` r
espn_nhl_providers(limit = 100, follow_links = FALSE, ...)
```

## Arguments

- limit:

  Maximum number of providers to return (default `100`). The NHL
  provider catalog contains ~33 entries; `100` returns all in one
  request.

- follow_links:

  ESPN lists only links here. `TRUE` also reads the record behind each
  link (one more request for each distinct link, ten at a time) and adds
  the columns below. `FALSE` (the default) returns the links alone.

- ...:

  Reserved for forward compatibility.

## Value

A `fastRhockey_data` tibble with one row per odds provider reference:

|             |           |                                              |
|-------------|-----------|----------------------------------------------|
| col_name    | types     | description                                  |
| ref         | character | `$ref` URL for the provider object.          |
| provider_id | character | ESPN provider id parsed from the `$ref` URL. |
| count       | integer   | Total providers in the collection.           |
| page_count  | integer   | Total pages in the collection.               |

## With `follow_links = TRUE`

These columns are added after the others. A column ESPN sends for no row
of the result is left out.

|          |           |                       |
|----------|-----------|-----------------------|
| col_name | types     | description           |
| name     | character | Name.                 |
| priority | integer   | ESPN's display order. |

## See also

[family_espn_nhl](https://fastRhockey.sportsdataverse.org/reference/family_espn_nhl.md)
lists every function in this family.

## Author

Saiem Gilani

## Examples

``` r
# \donttest{
  try(espn_nhl_providers())
#> ── NHL Providers data from ESPN core-v2 ─────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-27 15:36:48 UTC
#> # A tibble: 33 × 4
#>    ref                                              provider_id count page_count
#>    <chr>                                            <chr>       <int>      <int>
#>  1 http://sports.core.api.espn.com/v2/sports/hocke… 25             33          1
#>  2 http://sports.core.api.espn.com/v2/sports/hocke… 28             33          1
#>  3 http://sports.core.api.espn.com/v2/sports/hocke… 31             33          1
#>  4 http://sports.core.api.espn.com/v2/sports/hocke… 32             33          1
#>  5 http://sports.core.api.espn.com/v2/sports/hocke… 35             33          1
#>  6 http://sports.core.api.espn.com/v2/sports/hocke… 36             33          1
#>  7 http://sports.core.api.espn.com/v2/sports/hocke… 37             33          1
#>  8 http://sports.core.api.espn.com/v2/sports/hocke… 38             33          1
#>  9 http://sports.core.api.espn.com/v2/sports/hocke… 39             33          1
#> 10 http://sports.core.api.espn.com/v2/sports/hocke… 40             33          1
#> # ℹ 23 more rows
# }
```
