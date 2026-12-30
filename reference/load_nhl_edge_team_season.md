# **Load NHL EDGE team tracking by season from the SportsDataverse data repo**

Loads the `nhl_edge_team_season` release: each team's NHL EDGE tracking
for a season, with skating speed, speed bursts, distance skated, shot
speed, shots by location and zone time, and the team's rank in the
league for them. Regular season (`game_type` 2) and playoffs (3) are
separate rows, so filter on `game_type` before adding or ranking.

## Usage

``` r
load_nhl_edge_team_season(
  seasons = most_recent_nhl_season(),
  ...,
  dbConnection = NULL,
  tablename = NULL
)
```

## Arguments

- seasons:

  A vector of 4-digit season-ending years (2022 onward: EDGE data starts
  in 2021-22), or `TRUE` for every published season.

- ...:

  Not used; kept so the signature matches the other `load_*` functions.
  The database write always appends.

- dbConnection:

  A `DBIConnection` object, as returned by
  [`DBI::dbConnect()`](https://dbi.r-dbi.org/reference/dbConnect.html)

- tablename:

  The name of the data table within the database

## Value

A `fastRhockey_data` tibble, one row per team, season and game type:

|  |  |  |
|----|----|----|
| col_name | types | description |
| season | integer | Season's end year (2024 for 2023-24). |
| game_type | integer | 2 for the regular season, 3 for the playoffs. |
| team_id | integer | NHL id of the team. |
| team_abbrev | character | Team abbreviation, e.g. "TOR". |
| team_name | character | Team nickname, e.g. "Maple Leafs". |
| conference | character | Name of the team's conference, e.g. "Eastern". |
| division | character | Name of the team's division, e.g. "Atlantic". |
| games_played | integer | Games the team played, of that game type. |
| wins | integer | Games the team won, of that game type. |
| losses | integer | Games the team lost in regulation. |
| ot_losses | integer | Games the team lost in overtime or a shootout. |
| points | integer | Standings points the team earned. |
| top_speed | double | Top skating speed in km/h of the team's fastest skater. |
| top_speed_rank | integer | Team's EDGE rank in top_speed, 1 is best. |
| speed_bursts_18 | integer | Skating bursts from 18 to 20 mph. |
| speed_bursts_18_rank | integer | Team's EDGE rank in speed_bursts_18, 1 is best. |
| speed_bursts_20 | integer | Skating bursts from 20 to 22 mph. |
| speed_bursts_20_rank | integer | Team's EDGE rank in speed_bursts_20, 1 is best. |
| speed_bursts_22 | integer | Skating bursts over 22 mph. |
| speed_bursts_22_rank | integer | Team's EDGE rank in speed_bursts_22, 1 is best. |
| distance_km | double | Kilometers skated. |
| distance_km_rank | integer | Team's EDGE rank in distance_km, 1 is best. |
| distance_km_per_60 | double | Kilometers skated per 60 minutes. |
| distance_km_per_60_rank | integer | Team's EDGE rank in distance_km_per_60, 1 is best. |
| distance_km_es | double | Kilometers skated at even strength. |
| distance_km_per_60_es | double | Kilometers skated per 60 minutes at even strength. |
| distance_km_pp | double | Kilometers skated on the power play. |
| distance_km_per_60_pp | double | Kilometers skated per 60 minutes on the power play. |
| distance_km_pk | double | Kilometers skated on the penalty kill. |
| distance_km_per_60_pk | double | Kilometers skated per 60 minutes on the penalty kill. |
| distance_km_max_game | double | Most kilometers skated in one game. |
| distance_km_max_game_rank | integer | Team's EDGE rank in distance_km_max_game, 1 is best. |
| distance_km_max_period | double | Most kilometers skated in one period. |
| distance_km_max_period_rank | integer | Team's EDGE rank in distance_km_max_period, 1 is best. |
| top_shot_speed | double | Hardest shot in km/h. |
| top_shot_speed_rank | integer | Team's EDGE rank in top_shot_speed, 1 is best. |
| avg_shot_speed | double | Average shot speed in km/h. |
| avg_shot_speed_rank | integer | Team's EDGE rank in avg_shot_speed, 1 is best. |
| shots_70_to_80_mph | integer | Shot attempts at 70 to 80 mph. |
| shots_80_to_90_mph | integer | Shot attempts at 80 to 90 mph. |
| shots_90_to_100_mph | integer | Shot attempts at 90 to 100 mph. |
| shots_90_to_100_mph_rank | integer | Team's EDGE rank in shots_90_to_100_mph, 1 is best. |
| shots_over_100_mph | integer | Shot attempts over 100 mph. |
| shots_over_100_mph_rank | integer | Team's EDGE rank in shots_over_100_mph, 1 is best. |
| oz_time_pct | double | Share of time with the puck in the offensive zone, 0 to 1. |
| oz_time_pct_rank | integer | Team's EDGE rank in oz_time_pct, 1 is best. |
| nz_time_pct | double | Share of time with the puck in the neutral zone, 0 to 1. |
| nz_time_pct_rank | integer | Team's EDGE rank in nz_time_pct, 1 is best. |
| dz_time_pct | double | Share of time with the puck in the defensive zone, 0 to 1. |
| dz_time_pct_rank | integer | Team's EDGE rank in dz_time_pct, 1 is best (lowest first). |
| oz_time_pct_es | double | Share of time with the puck in the offensive zone at even strength, 0 to 1. |
| nz_time_pct_es | double | Share of time with the puck in the neutral zone at even strength, 0 to 1. |
| dz_time_pct_es | double | Share of time with the puck in the defensive zone at even strength, 0 to 1. |
| oz_time_pct_pp | double | Share of time with the puck in the offensive zone on the power play, 0 to 1. |
| nz_time_pct_pp | double | Share of time with the puck in the neutral zone on the power play, 0 to 1. |
| dz_time_pct_pp | double | Share of time with the puck in the defensive zone on the power play, 0 to 1. |
| oz_time_pct_pk | double | Share of time with the puck in the offensive zone on the penalty kill, 0 to 1. |
| nz_time_pct_pk | double | Share of time with the puck in the neutral zone on the penalty kill, 0 to 1. |
| dz_time_pct_pk | double | Share of time with the puck in the defensive zone on the penalty kill, 0 to 1. |
| shot_attempt_differential | double | Team shot attempts for minus against, per game. |
| shot_attempt_differential_rank | integer | Team's EDGE rank in shot_attempt_differential, 1 is best. |
| sog_differential | double | Team shots on goal for minus against, per game. |
| sog_differential_rank | integer | Team's EDGE rank in sog_differential, 1 is best. |
| sog | integer | Shots on goal in the season's games of that type. |
| sog_rank | integer | Team's EDGE rank in sog, 1 is best. |
| goals | integer | Goals scored in the season's games of that type. |
| goals_rank | integer | Team's EDGE rank in goals, 1 is best. |
| shooting_pct | double | Goals per shot on goal, 0 to 1. |
| shooting_pct_rank | integer | Team's EDGE rank in shooting_pct, 1 is best. |
| sog_high | integer | Shots on goal from the high-danger area. |
| sog_high_rank | integer | Team's EDGE rank in sog_high, 1 is best. |
| goals_high | integer | Goals scored from the high-danger area. |
| goals_high_rank | integer | Team's EDGE rank in goals_high, 1 is best. |
| shooting_pct_high | double | Goals per shot on goal from the high-danger area, 0 to 1. |
| shooting_pct_high_rank | integer | Team's EDGE rank in shooting_pct_high, 1 is best. |
| sog_mid | integer | Shots on goal from mid-range. |
| sog_mid_rank | integer | Team's EDGE rank in sog_mid, 1 is best. |
| goals_mid | integer | Goals scored from mid-range. |
| goals_mid_rank | integer | Team's EDGE rank in goals_mid, 1 is best. |
| shooting_pct_mid | double | Goals per shot on goal from mid-range, 0 to 1. |
| shooting_pct_mid_rank | integer | Team's EDGE rank in shooting_pct_mid, 1 is best. |
| sog_long | integer | Shots on goal from long range. |
| sog_long_rank | integer | Team's EDGE rank in sog_long, 1 is best. |
| goals_long | integer | Goals scored from long range. |
| goals_long_rank | integer | Team's EDGE rank in goals_long, 1 is best. |
| shooting_pct_long | double | Goals per shot on goal from long range, 0 to 1. |
| shooting_pct_long_rank | integer | Team's EDGE rank in shooting_pct_long, 1 is best. |

## See also

Other NHL EDGE and Pregame Loaders:
[`load_nhl_edge_goalie_season()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_goalie_season.md),
[`load_nhl_edge_skater_season()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_skater_season.md),
[`load_nhl_edge_skating_value()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_skating_value.md),
[`load_nhl_pregame_snapshots()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pregame_snapshots.md)

## Examples

``` r
try(load_nhl_edge_team_season(2026))
#> ── nhl_edge_team_season ─────────────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-25 11:35:25 UTC
#> # A tibble: 48 × 87
#>    season game_type team_id team_abbrev team_name   conference division    
#>     <int>     <int>   <int> <chr>       <chr>       <chr>      <chr>       
#>  1   2026         2       1 NJD         Devils      Eastern    Metropolitan
#>  2   2026         2       2 NYI         Islanders   Eastern    Metropolitan
#>  3   2026         2       3 NYR         Rangers     Eastern    Metropolitan
#>  4   2026         2       4 PHI         Flyers      Eastern    Metropolitan
#>  5   2026         2       5 PIT         Penguins    Eastern    Metropolitan
#>  6   2026         2       6 BOS         Bruins      Eastern    Atlantic    
#>  7   2026         2       7 BUF         Sabres      Eastern    Atlantic    
#>  8   2026         2       8 MTL         Canadiens   Eastern    Atlantic    
#>  9   2026         2       9 OTT         Senators    Eastern    Atlantic    
#> 10   2026         2      10 TOR         Maple Leafs Eastern    Atlantic    
#> # ℹ 38 more rows
#> # ℹ 80 more variables: games_played <int>, wins <int>, losses <int>,
#> #   ot_losses <int>, points <int>, top_speed <dbl>, top_speed_rank <int>,
#> #   speed_bursts_18 <int>, speed_bursts_18_rank <int>, speed_bursts_20 <int>,
#> #   speed_bursts_20_rank <int>, speed_bursts_22 <int>,
#> #   speed_bursts_22_rank <int>, distance_km <dbl>, distance_km_rank <int>,
#> #   distance_km_per_60 <dbl>, distance_km_per_60_rank <int>, …
```
