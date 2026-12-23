# **NHL Team Summary (Season Range)**

Aggregator helper that calls
[`nhl_stats_teams()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_teams.md)
with `report_type = "summary"` for every season in
`[start_season, end_season]` and concatenates the results into a single
tidy frame. Mirrors the `Stats.team_summary` convenience helper from the
`nhl-api-py` Python client.

## Usage

``` r
nhl_team_summary_range(start_season, end_season, game_type = 2, limit = 50)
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
  [`nhl_stats_teams()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_teams.md).

## Value

A data frame (`fastRhockey_data`) with the following columns:

|                        |           |                                      |
|------------------------|-----------|--------------------------------------|
| col_name               | types     | description                          |
| faceoff_win_pct        | numeric   | Faceoff win percentage.              |
| games_played           | integer   | Games played.                        |
| goals_against          | integer   | Goals against.                       |
| goals_against_per_game | numeric   | Goals against per game.              |
| goals_for              | integer   | Goals for.                           |
| goals_for_per_game     | numeric   | Goals for per game.                  |
| losses                 | integer   | Losses.                              |
| ot_losses              | integer   | Overtime losses.                     |
| penalty_kill_net_pct   | numeric   | Net penalty kill percentage.         |
| penalty_kill_pct       | numeric   | Penalty kill percentage.             |
| point_pct              | numeric   | Points percentage.                   |
| points                 | integer   | Total points.                        |
| power_play_net_pct     | numeric   | Net power play percentage.           |
| power_play_pct         | numeric   | Power play percentage.               |
| regulation_and_ot_wins | integer   | Wins in regulation and overtime.     |
| season_id              | integer   | Season identifier.                   |
| shots_against_per_game | numeric   | Shots against per game.              |
| shots_for_per_game     | numeric   | Shots for per game.                  |
| team_full_name         | character | Full team name.                      |
| team_id                | integer   | Unique team identifier.              |
| team_shutouts          | integer   | Team shutouts.                       |
| ties                   | logical   | Ties (legacy; typically unused).     |
| wins                   | integer   | Wins.                                |
| wins_in_regulation     | integer   | Wins in regulation.                  |
| wins_in_shootout       | integer   | Wins in shootout.                    |
| season                 | character | Season the row came from (YYYYYYYY). |

## Examples

``` r
# \donttest{
  try(nhl_team_summary_range(start_season = 2023, end_season = 2024))
#> 2026-12-23 23:52:51.738891: Error fetching team summary for 20222023: No NHL team summary for 20222023 came back. 2026-12-23 23:52:51.738447: Error fetching team stats: HTTP 400 Bad Request from https://api.nhle.com/stats/rest/en/team/summary: Unsupported request (SORT)
#> 2026-12-23 23:52:51.801429: Error fetching team summary for 20232024: No NHL team summary for 20232024 came back. 2026-12-23 23:52:51.800953: Error fetching team stats: HTTP 400 Bad Request from https://api.nhle.com/stats/rest/en/team/summary: Unsupported request (SORT)
#> 2026-12-23 23:52:51.801974: No team summary data aggregated for 2023-2024
#> NULL
# }
```
