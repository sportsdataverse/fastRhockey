# **Get ESPN MCH / WCH Venues (core-v2)**

**Get ESPN MCH / WCH Venues (core-v2)**

## Usage

``` r
espn_mch_venues(limit = 1000, follow_links = FALSE, ...)

espn_wch_venues(limit = 1000, follow_links = FALSE, ...)
```

## Arguments

- limit:

  Maximum number of venues to return (default `1000`). The MCH venue
  catalog contains ~180 entries; `200` returns all in one request.

- follow_links:

  ESPN lists only links here. `TRUE` also reads the record behind each
  link (one more request for each distinct link, ten at a time) and adds
  the columns below. `FALSE` (the default) returns the links alone.

- ...:

  Reserved for forward compatibility.

## Value

A `fastRhockey_data` tibble with one row per venue reference:

|            |           |                                           |
|------------|-----------|-------------------------------------------|
| col_name   | type      | description                               |
| ref        | character | `$ref` URL for the venue object.          |
| venue_id   | character | ESPN venue id parsed from the `$ref` URL. |
| count      | integer   | Total venues in the collection.           |
| page_count | integer   | Total pages in the collection.            |

## Details

League slug `mens-college-hockey`; `season` is the END year (`2026` =
2025-26). Same ESPN helper as
[`espn_nhl_venues()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_venues.md);
columns verified against a captured MCH body.

`espn_wch_venues()` is the same wrapper for women's college hockey
(league slug `womens-college-hockey`): same arguments, same columns.

## With `follow_links = TRUE`

These columns are added after the others. A column ESPN sends for no row
of the result is left out.

|                  |           |                               |
|------------------|-----------|-------------------------------|
| col_name         | types     | description                   |
| full_name        | character | Full name.                    |
| short_name       | character | Short name.                   |
| address_city     | character | City.                         |
| address_country  | character | Country.                      |
| address_state    | character | State or province.            |
| address_zip_code | character | Postal code.                  |
| grass            | logical   | Whether the surface is grass. |
| guid             | character | ESPN's global id.             |
| indoor           | logical   | Whether it is indoors.        |

## See also

[family_espn_mch](https://fastRhockey.sportsdataverse.org/reference/family_espn_mch.md)
lists every function in this family.

## Author

Saiem Gilani

## Examples

``` r
# \donttest{
  try(espn_mch_venues())
#> ── MENS-COLLEGE-HOCKEY Venues data from ESPN core-v2 ────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-27 18:57:16 UTC
#> # A tibble: 133 × 4
#>    ref                                                 venue_id count page_count
#>    <chr>                                               <chr>    <int>      <int>
#>  1 http://sports.core.api.espn.com/v2/sports/hockey/l… 14         133          1
#>  2 http://sports.core.api.espn.com/v2/sports/hockey/l… 20         133          1
#>  3 http://sports.core.api.espn.com/v2/sports/hockey/l… 64         133          1
#>  4 http://sports.core.api.espn.com/v2/sports/hockey/l… 117        133          1
#>  5 http://sports.core.api.espn.com/v2/sports/hockey/l… 135        133          1
#>  6 http://sports.core.api.espn.com/v2/sports/hockey/l… 137        133          1
#>  7 http://sports.core.api.espn.com/v2/sports/hockey/l… 138        133          1
#>  8 http://sports.core.api.espn.com/v2/sports/hockey/l… 146        133          1
#>  9 http://sports.core.api.espn.com/v2/sports/hockey/l… 148        133          1
#> 10 http://sports.core.api.espn.com/v2/sports/hockey/l… 316        133          1
#> # ℹ 123 more rows
# }
# \donttest{
  try(espn_wch_venues())
#> ── WOMENS-COLLEGE-HOCKEY Venues data from ESPN core-v2 ──── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-27 18:57:16 UTC
#> # A tibble: 58 × 4
#>    ref                                                 venue_id count page_count
#>    <chr>                                               <chr>    <int>      <int>
#>  1 http://sports.core.api.espn.com/v2/sports/hockey/l… 14          58          1
#>  2 http://sports.core.api.espn.com/v2/sports/hockey/l… 20          58          1
#>  3 http://sports.core.api.espn.com/v2/sports/hockey/l… 135         58          1
#>  4 http://sports.core.api.espn.com/v2/sports/hockey/l… 137         58          1
#>  5 http://sports.core.api.espn.com/v2/sports/hockey/l… 759         58          1
#>  6 http://sports.core.api.espn.com/v2/sports/hockey/l… 990         58          1
#>  7 http://sports.core.api.espn.com/v2/sports/hockey/l… 1204        58          1
#>  8 http://sports.core.api.espn.com/v2/sports/hockey/l… 1205        58          1
#>  9 http://sports.core.api.espn.com/v2/sports/hockey/l… 1207        58          1
#> 10 http://sports.core.api.espn.com/v2/sports/hockey/l… 1208        58          1
#> # ℹ 48 more rows
# }
```
