# **Get ESPN MCH / WCH Seasons List (core-v2)**

**Get ESPN MCH / WCH Seasons List (core-v2)**

## Usage

``` r
espn_mch_seasons(limit = 200, follow_links = FALSE, ...)

espn_wch_seasons(limit = 200, follow_links = FALSE, ...)
```

## Arguments

- limit:

  Maximum number of seasons to return (default `200`).

- follow_links:

  ESPN lists only links here. `TRUE` also reads the record behind each
  link (one more request for each distinct link, ten at a time) and adds
  the columns below. `FALSE` (the default) returns the links alone.

- ...:

  Reserved for forward compatibility.

## Value

A `fastRhockey_data` tibble with one row per season:

|            |           |                                            |
|------------|-----------|--------------------------------------------|
| col_name   | type      | description                                |
| ref        | character | `$ref` URL for the season object.          |
| season     | integer   | Season year parsed from the `$ref` URL.    |
| count      | integer   | Total number of seasons in the collection. |
| page_count | integer   | Total number of pages in the collection.   |

## Details

League slug `mens-college-hockey`; `season` is the END year (`2026` =
2025-26). Same ESPN helper as
[`espn_nhl_seasons()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_seasons.md);
columns verified against a captured MCH body.

`espn_wch_seasons()` is the same wrapper for women's college hockey
(league slug `womens-college-hockey`): same arguments, same columns.

## With `follow_links = TRUE`

These columns are added after the others. A column ESPN sends for no row
of the result is left out.

|  |  |  |
|----|----|----|
| col_name | types | description |
| display_name | character | Season label, such as 2025-26. |
| year | integer | Season end year. |
| end_date | character | Last day (ISO 8601). |
| start_date | character | First day (ISO 8601). |
| type_abbreviation | character | ESPN's current or default season type: abbreviation. |
| type_end_date | character | ESPN's current or default season type: last day (ISO 8601). |
| type_has_groups | logical | ESPN's current or default season type: whether it has groups. |
| type_has_legs | logical | ESPN's current or default season type: whether it has legs. |
| type_has_standings | logical | ESPN's current or default season type: whether it has standings. |
| type_id | character | ESPN's current or default season type: id. |
| type_name | character | ESPN's current or default season type: name. |
| type_slug | character | ESPN's current or default season type: name as used in URLs. |
| type_start_date | character | ESPN's current or default season type: first day (ISO 8601). |
| type_type | integer | ESPN's current or default season type: code. |
| type_week_end_date | character | ESPN's current or default week: last day (ISO 8601). |
| type_week_number | integer | ESPN's current or default week: week number. |
| type_week_start_date | character | ESPN's current or default week: first day (ISO 8601). |
| type_week_text | character | ESPN's current or default week: week label. |
| type_year | integer | ESPN's current or default season type: season end year. |
| athletes_ref | character | `$ref` URL for the athletes. |
| awards_ref | character | `$ref` URL for the awards. |
| coaches_ref | character | `$ref` URL for the coaches. |
| free_agents_ref | character | `$ref` URL for the free agents. |
| futures_ref | character | `$ref` URL for the futures. |
| leaders_ref | character | `$ref` URL for the leaders. |
| rankings_ref | character | `$ref` URL for the rankings. |
| type_corrections_ref | character | `$ref` URL for the type corrections. |
| type_groups_ref | character | `$ref` URL for the type groups. |
| type_leaders_ref | character | `$ref` URL for the type leaders. |
| type_ref | character | `$ref` URL for the type. |
| type_week_rankings_ref | character | `$ref` URL for the type week rankings. |
| type_week_ref | character | `$ref` URL for the type week. |
| type_weeks_ref | character | `$ref` URL for the type weeks. |

## See also

[family_espn_mch](https://fastRhockey.sportsdataverse.org/reference/family_espn_mch.md)
lists every function in this family.

## Author

Saiem Gilani

## Examples

``` r
# \donttest{
  try(espn_mch_seasons(limit = 10))
#> ── MENS-COLLEGE-HOCKEY Seasons List data from ESPN core-v2 ─────────────────────
#> ℹ Data updated: 2026-12-30 09:39:32 UTC
#> # A tibble: 10 × 4
#>    ref                                                   season count page_count
#>    <chr>                                                  <int> <int>      <int>
#>  1 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2027    25          3
#>  2 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2026    25          3
#>  3 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2025    25          3
#>  4 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2024    25          3
#>  5 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2023    25          3
#>  6 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2022    25          3
#>  7 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2021    25          3
#>  8 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2020    25          3
#>  9 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2019    25          3
#> 10 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2018    25          3
# }
# \donttest{
  try(espn_wch_seasons(limit = 10))
#> ── WOMENS-COLLEGE-HOCKEY Seasons List data from ESPN core-v2 ───────────────────
#> ℹ Data updated: 2026-12-30 09:39:32 UTC
#> # A tibble: 10 × 4
#>    ref                                                   season count page_count
#>    <chr>                                                  <int> <int>      <int>
#>  1 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2027    21          3
#>  2 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2026    21          3
#>  3 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2025    21          3
#>  4 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2024    21          3
#>  5 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2023    21          3
#>  6 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2022    21          3
#>  7 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2021    21          3
#>  8 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2020    21          3
#>  9 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2019    21          3
#> 10 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2018    21          3
# }
```
