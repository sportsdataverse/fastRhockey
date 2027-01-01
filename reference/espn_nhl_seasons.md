# **Get ESPN NHL Seasons List (core-v2)**

**Get ESPN NHL Seasons List (core-v2)**

## Usage

``` r
espn_nhl_seasons(limit = 100, follow_links = FALSE, ...)
```

## Arguments

- limit:

  Maximum number of seasons to return (default `100`).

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
| col_name   | types     | description                                |
| ref        | character | `$ref` URL for the season object.          |
| season     | integer   | Season year parsed from the `$ref` URL.    |
| count      | integer   | Total number of seasons in the collection. |
| page_count | integer   | Total number of pages in the collection.   |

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

[family_espn_nhl](https://fastRhockey.sportsdataverse.org/reference/family_espn_nhl.md)
lists every function in this family.

## Author

Saiem Gilani

## Examples

``` r
# \donttest{
  try(espn_nhl_seasons(limit = 10))
#> ── NHL Seasons List data from ESPN core-v2 ──────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2027-01-01 01:55:34 UTC
#> # A tibble: 10 × 4
#>    ref                                                   season count page_count
#>    <chr>                                                  <int> <int>      <int>
#>  1 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2027    67          7
#>  2 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2026    67          7
#>  3 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2025    67          7
#>  4 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2024    67          7
#>  5 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2023    67          7
#>  6 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2022    67          7
#>  7 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2021    67          7
#>  8 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2020    67          7
#>  9 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2019    67          7
#> 10 http://sports.core.api.espn.com/v2/sports/hockey/lea…   2018    67          7
# }
```
