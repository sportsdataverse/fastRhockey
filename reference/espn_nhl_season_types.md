# **Get ESPN NHL Season Types (core-v2)**

**Get ESPN NHL Season Types (core-v2)**

## Usage

``` r
espn_nhl_season_types(
  season = most_recent_nhl_season(),
  follow_links = FALSE,
  ...
)
```

## Arguments

- season:

  Season end-year (e.g. `2026`). Defaults to
  [`most_recent_nhl_season()`](https://fastRhockey.sportsdataverse.org/reference/most_recent_nhl_season.md).

- follow_links:

  ESPN lists only links here. `TRUE` also reads the record behind each
  link (one more request for each distinct link, ten at a time) and adds
  the columns below. `FALSE` (the default) returns the links alone.

- ...:

  Reserved for forward compatibility.

## Value

A `fastRhockey_data` tibble with one row per season type (pre-season,
regular, post-season, off-season):

|                |           |                                               |
|----------------|-----------|-----------------------------------------------|
| col_name       | types     | description                                   |
| ref            | character | `$ref` URL for the season-type object.        |
| season_type_id | integer   | Season type id (1=pre, 2=reg, 3=post, 4=off). |
| season         | integer   | Season year (echoed from arg).                |

## With `follow_links = TRUE`

These columns are added after the others. A column ESPN sends for no row
of the result is left out.

|                 |           |                                     |
|-----------------|-----------|-------------------------------------|
| col_name        | types     | description                         |
| name            | character | Name.                               |
| year            | integer   | Season end year.                    |
| abbreviation    | character | Abbreviation.                       |
| end_date        | character | Last day (ISO 8601).                |
| has_groups      | logical   | Whether it has groups.              |
| has_legs        | logical   | Whether it has legs.                |
| has_standings   | logical   | Whether it has standings.           |
| slug            | character | Name as used in URLs.               |
| start_date      | character | First day (ISO 8601).               |
| type            | integer   | Season type code.                   |
| week_end_date   | character | Current week: last day (ISO 8601).  |
| week_number     | integer   | Current week: week number.          |
| week_start_date | character | Current week: first day (ISO 8601). |
| week_text       | character | Current week: week label.           |
| corrections_ref | character | `$ref` URL for the corrections.     |
| groups_ref      | character | `$ref` URL for the groups.          |
| leaders_ref     | character | `$ref` URL for the leaders.         |
| weeks_ref       | character | `$ref` URL for the weeks.           |

## See also

[family_espn_nhl](https://fastRhockey.sportsdataverse.org/reference/family_espn_nhl.md)
lists every function in this family.

## Author

Saiem Gilani

## Examples

``` r
# \donttest{
  try(espn_nhl_season_types(season = 2026))
#> ── NHL Season Types data from ESPN core-v2 ──────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-27 19:20:54 UTC
#> # A tibble: 4 × 3
#>   ref                                                      season_type_id season
#>   <chr>                                                             <int>  <int>
#> 1 http://sports.core.api.espn.com/v2/sports/hockey/league…              1   2026
#> 2 http://sports.core.api.espn.com/v2/sports/hockey/league…              2   2026
#> 3 http://sports.core.api.espn.com/v2/sports/hockey/league…              3   2026
#> 4 http://sports.core.api.espn.com/v2/sports/hockey/league…              4   2026
# }
```
