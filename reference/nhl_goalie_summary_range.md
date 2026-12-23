# **NHL Goalie Summary (Season Range)**

Aggregator helper that calls
[`nhl_stats_goalies()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_goalies.md)
with `report_type = "summary"` for every season in
`[start_season, end_season]` and concatenates the results into a single
tidy frame. Mirrors the `Stats.goalie_stats_summary` convenience helper
from the `nhl-api-py` Python client.

## Usage

``` r
nhl_goalie_summary_range(start_season, end_season, game_type = 2, limit = 50)
```

## Arguments

- start_season:

  Integer four-digit *end year* of the first season (e.g. `2022` for the
  2021-22 season).

- end_season:

  Integer four-digit *end year* of the final season (inclusive). Must be
  `>= start_season`.

- game_type:

  Integer game type: `2` = regular season (default), `3` = playoffs.

- limit:

  Integer maximum number of rows per season request. Defaults to `50` to
  match
  [`nhl_stats_goalies()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_goalies.md).

## Value

A data frame (`fastRhockey_data`) with the following columns:

|                       |           |                                           |
|-----------------------|-----------|-------------------------------------------|
| col_name              | types     | description                               |
| assists               | integer   | Assists.                                  |
| games_played          | integer   | Games played.                             |
| games_started         | integer   | Games started.                            |
| goalie_full_name      | character | Goalie full name.                         |
| goals                 | integer   | Goals scored.                             |
| goals_against         | integer   | Goals against.                            |
| goals_against_average | numeric   | Goals against average.                    |
| last_name             | character | Goalie last name.                         |
| losses                | integer   | Losses.                                   |
| ot_losses             | integer   | Overtime losses.                          |
| penalty_minutes       | integer   | Penalty minutes.                          |
| player_id             | integer   | Unique player identifier.                 |
| points                | integer   | Total points (goals + assists).           |
| save_pct              | numeric   | Save percentage.                          |
| saves                 | integer   | Saves made.                               |
| season_id             | integer   | Season identifier.                        |
| shoots_catches        | character | Shooting/catching hand.                   |
| shots_against         | integer   | Shots faced.                              |
| shutouts              | integer   | Shutouts.                                 |
| team_abbrevs          | character | Team abbreviation(s).                     |
| ties                  | logical   | Ties (legacy; typically NA).              |
| time_on_ice           | integer   | Time on ice in seconds.                   |
| wins                  | integer   | Wins.                                     |
| season                | character | Season the row came from (e.g. 20232024). |

## Examples

``` r
# \donttest{
  try(nhl_goalie_summary_range(start_season = 2023, end_season = 2024))
#> 2026-12-23 06:14:04.148818: Error fetching goalie summary for 20222023: No NHL goalie summary for 20222023 came back. 2026-12-23 06:14:04.148302: Error fetching goalie stats: HTTP 400 Bad Request from https://api.nhle.com/stats/rest/en/goalie/summary: Unsupported request (SORT)
#> 2026-12-23 06:14:04.286022: Error fetching goalie summary for 20232024: No NHL goalie summary for 20232024 came back. 2026-12-23 06:14:04.285536: Error fetching goalie stats: HTTP 400 Bad Request from https://api.nhle.com/stats/rest/en/goalie/summary: Unsupported request (SORT)
#> 2026-12-23 06:14:04.286631: No goalie summary data aggregated for 2023-2024
#> NULL
# }
```
