# **Get ESPN NHL Games (core-v2)**

**Get ESPN NHL Games (core-v2)**

## Usage

``` r
espn_nhl_games(dates = NULL, limit = 100, follow_links = FALSE, ...)
```

## Arguments

- dates:

  Optional date string `"YYYYMMDD"` or range `"YYYYMMDD-YYYYMMDD"`. When
  `NULL` (default) the most recent games are returned.

- limit:

  Maximum number of events per page (default `100`).

- follow_links:

  ESPN lists only links here. `TRUE` also reads the record behind each
  link (one more request for each distinct link, ten at a time) and adds
  the columns below. `FALSE` (the default) returns the links alone.

- ...:

  Reserved for forward compatibility.

## Value

A `fastRhockey_data` tibble with one row per game event reference:

|            |           |                                              |
|------------|-----------|----------------------------------------------|
| col_name   | types     | description                                  |
| ref        | character | `$ref` URL for the event object.             |
| event_id   | character | ESPN event id parsed from the `$ref` URL.    |
| count      | integer   | Total events in the collection.              |
| page_count | integer   | Total pages in the collection.               |
| dates      | character | Dates filter (echoed from arg, if supplied). |

## With `follow_links = TRUE`

These columns are added after the others. A column ESPN sends for no row
of the result is left out.

|                 |           |                                  |
|-----------------|-----------|----------------------------------|
| col_name        | types     | description                      |
| name            | character | Matchup, away team at home team. |
| short_name      | character | Matchup in abbreviations.        |
| date            | character | Start time (ISO 8601, UTC).      |
| time_valid      | logical   | Whether the start time is set.   |
| uid             | character | ESPN's unique id.                |
| league_ref      | character | `$ref` URL for the league.       |
| season_ref      | character | `$ref` URL for the season.       |
| season_type_ref | character | `$ref` URL for the season type.  |

## See also

[family_espn_nhl](https://fastRhockey.sportsdataverse.org/reference/family_espn_nhl.md)
lists every function in this family.

## Author

Saiem Gilani

## Examples

``` r
# \donttest{
  try(espn_nhl_games(limit = 10))
#> ── NHL Games data from ESPN core-v2 ─────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-30 07:08:17 UTC
#> # A tibble: 10 × 4
#>    ref                                                 event_id count page_count
#>    <chr>                                               <chr>    <int>      <int>
#>  1 http://sports.core.api.espn.com/v2/sports/hockey/l… 4018930…    11          2
#>  2 http://sports.core.api.espn.com/v2/sports/hockey/l… 4018930…    11          2
#>  3 http://sports.core.api.espn.com/v2/sports/hockey/l… 4018930…    11          2
#>  4 http://sports.core.api.espn.com/v2/sports/hockey/l… 4018930…    11          2
#>  5 http://sports.core.api.espn.com/v2/sports/hockey/l… 4018930…    11          2
#>  6 http://sports.core.api.espn.com/v2/sports/hockey/l… 4018930…    11          2
#>  7 http://sports.core.api.espn.com/v2/sports/hockey/l… 4018930…    11          2
#>  8 http://sports.core.api.espn.com/v2/sports/hockey/l… 4018930…    11          2
#>  9 http://sports.core.api.espn.com/v2/sports/hockey/l… 4018930…    11          2
#> 10 http://sports.core.api.espn.com/v2/sports/hockey/l… 4018930…    11          2
# }
```
