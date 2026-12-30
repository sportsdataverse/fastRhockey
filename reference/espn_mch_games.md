# **Get ESPN MCH / WCH Games (core-v2)**

**Get ESPN MCH / WCH Games (core-v2)**

## Usage

``` r
espn_mch_games(dates = NULL, limit = 500, follow_links = FALSE, ...)

espn_wch_games(dates = NULL, limit = 500, follow_links = FALSE, ...)
```

## Arguments

- dates:

  Optional date string `"YYYYMMDD"` or range `"YYYYMMDD-YYYYMMDD"`. When
  `NULL` (default) the most recent games are returned.

- limit:

  Maximum number of events per page (default `500`).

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

## Details

League slug `mens-college-hockey`; `season` is the END year (`2026` =
2025-26). Same ESPN helper as
[`espn_nhl_games()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_games.md)
(columns inherited); a collection may be empty.

`espn_wch_games()` is the same wrapper for women's college hockey
(league slug `womens-college-hockey`): same arguments, same columns.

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

[family_espn_mch](https://fastRhockey.sportsdataverse.org/reference/family_espn_mch.md)
lists every function in this family.

## Author

Saiem Gilani

## Examples

``` r
# \donttest{
  try(espn_mch_games(limit = 10))
#> ── MENS-COLLEGE-HOCKEY Games data from ESPN core-v2 ─────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-30 08:28:27 UTC
#> # A tibble: 7 × 4
#>   ref                                                  event_id count page_count
#>   <chr>                                                <chr>    <int>      <int>
#> 1 http://sports.core.api.espn.com/v2/sports/hockey/le… 4019465…     7          1
#> 2 http://sports.core.api.espn.com/v2/sports/hockey/le… 4019222…     7          1
#> 3 http://sports.core.api.espn.com/v2/sports/hockey/le… 4019045…     7          1
#> 4 http://sports.core.api.espn.com/v2/sports/hockey/le… 4019157…     7          1
#> 5 http://sports.core.api.espn.com/v2/sports/hockey/le… 4019222…     7          1
#> 6 http://sports.core.api.espn.com/v2/sports/hockey/le… 4019465…     7          1
#> 7 http://sports.core.api.espn.com/v2/sports/hockey/le… 4019157…     7          1
# }
# \donttest{
  try(espn_wch_games(limit = 10))
#> ── WOMENS-COLLEGE-HOCKEY Games data from ESPN core-v2 ───── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-30 08:28:27 UTC
#> # A tibble: 1 × 4
#>   ref                                                  event_id count page_count
#>   <chr>                                                <chr>    <int>      <int>
#> 1 http://sports.core.api.espn.com/v2/sports/hockey/le… 4019038…     1          1
# }
```
