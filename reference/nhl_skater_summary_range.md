# **NHL Skater Summary (Season Range)**

Aggregator helper that calls
[`nhl_stats_skaters()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_skaters.md)
with `report_type = "summary"` for every season in
`[start_season, end_season]` and concatenates the results into a single
tidy frame. Mirrors the `Stats.skater_stats_summary` convenience helper
from the `nhl-api-py` Python client.

## Usage

``` r
nhl_skater_summary_range(start_season, end_season, game_type = 2, limit = 50)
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
  [`nhl_stats_skaters()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_skaters.md).

## Value

A data frame (`fastRhockey_data`) with the following columns:

|  |  |  |
|----|----|----|
| col_name | types | description |
| assists | integer | Assists. |
| ev_goals | integer | Even-strength goals. |
| ev_points | integer | Even-strength points. |
| faceoff_win_pct | numeric | Faceoff win percentage. |
| game_winning_goals | integer | Game-winning goals. |
| games_played | integer | Games played. |
| goals | integer | Goals scored. |
| last_name | character | Player last name. |
| ot_goals | integer | Overtime goals. |
| penalty_minutes | integer | Penalty minutes. |
| player_id | integer | Unique player identifier. |
| plus_minus | integer | Plus/minus rating. |
| points | integer | Total points (goals + assists). |
| points_per_game | numeric | Points per game. |
| position_code | character | Player position code. |
| pp_goals | integer | Power-play goals. |
| pp_points | integer | Power-play points. |
| season_id | integer | Season identifier. |
| sh_goals | integer | Short-handed goals. |
| sh_points | integer | Short-handed points. |
| shooting_pct | numeric | Shooting percentage. |
| shoots_catches | character | Handedness (shoots/catches). |
| shots | integer | Shots on goal. |
| skater_full_name | character | Player full name. |
| team_abbrevs | character | Team abbreviation(s). |
| time_on_ice_per_game | numeric | Average time on ice per game. |
| season | character | Season the row came from (e.g., "20232024"). |

Returns `NULL` on outer failure.

## Examples

``` r
# \donttest{
  try(nhl_skater_summary_range(start_season = 2023, end_season = 2024))
#> 2026-12-23 23:52:45.429156: Error fetching skater summary for 20222023: No NHL skater summary for 20222023 came back. 2026-12-23 23:52:45.428718: Error fetching skater stats: HTTP 400 Bad Request from https://api.nhle.com/stats/rest/en/skater/summary: Unsupported request (SORT)
#> 2026-12-23 23:52:45.618379: Error fetching skater summary for 20232024: No NHL skater summary for 20232024 came back. 2026-12-23 23:52:45.617916: Error fetching skater stats: HTTP 400 Bad Request from https://api.nhle.com/stats/rest/en/skater/summary: Unsupported request (SORT)
#> 2026-12-23 23:52:45.618903: No skater summary data aggregated for 2023-2024
#> NULL
# }
```
