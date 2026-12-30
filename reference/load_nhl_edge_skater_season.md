# **Load NHL EDGE skater tracking by season from the SportsDataverse data repo**

Loads the `nhl_edge_skater_season` release: each skater's NHL EDGE
tracking for a season, with top skating speed, speed bursts, distance
skated, shot speed, shots by location and zone time, and the league's
percentiles for them. Percentiles are among forwards or among
defensemen. Regular season (`game_type` 2) and playoffs (3) are separate
rows, so filter on `game_type` before adding or ranking.
`current_team_abbrev` is the skater's club today, not the club of that
season.

## Usage

``` r
load_nhl_edge_skater_season(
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

A `fastRhockey_data` tibble, one row per skater, season and game type:

|  |  |  |
|----|----|----|
| col_name | types | description |
| season | integer | Season's end year (2024 for 2023-24). |
| game_type | integer | 2 for the regular season, 3 for the playoffs. |
| player_id | integer | NHL player id of the skater. |
| player_name | character | Player's first and last name. |
| current_team_abbrev | character | The player's current or last club as EDGE lists it today, not the season's club. |
| position | character | Skater's position: C, L, R or D. |
| shoots | character | Hand the skater shoots with, L or R. |
| games_played | integer | Games played, over every club the player was with that season. |
| assists | integer | Assists by the skater. |
| points | integer | Points: goals plus assists. |
| top_speed | double | Top skating speed in km/h. |
| top_speed_percentile | double | EDGE percentile of top_speed among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| speed_bursts_18 | integer | Skating bursts from 18 to 20 mph. |
| speed_bursts_18_percentile | double | EDGE percentile of speed_bursts_18 among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| speed_bursts_20 | integer | Skating bursts from 20 to 22 mph. |
| speed_bursts_20_percentile | double | EDGE percentile of speed_bursts_20 among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| speed_bursts_22 | integer | Skating bursts over 22 mph. |
| speed_bursts_22_percentile | double | EDGE percentile of speed_bursts_22 among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| distance_km | double | Kilometers skated. |
| distance_km_percentile | double | EDGE percentile of distance_km among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| distance_km_per_60 | double | Kilometers skated per 60 minutes. |
| distance_km_per_60_percentile | double | EDGE percentile of distance_km_per_60 among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| distance_km_es | double | Kilometers skated at even strength. |
| distance_km_per_60_es | double | Kilometers skated per 60 minutes at even strength. |
| distance_km_pp | double | Kilometers skated on the power play. |
| distance_km_per_60_pp | double | Kilometers skated per 60 minutes on the power play. |
| distance_km_pk | double | Kilometers skated on the penalty kill. |
| distance_km_per_60_pk | double | Kilometers skated per 60 minutes on the penalty kill. |
| distance_km_max_game | double | Most kilometers skated in one game. |
| distance_km_max_game_percentile | double | EDGE percentile of distance_km_max_game among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| distance_km_max_period | double | Most kilometers skated in one period. |
| distance_km_max_period_percentile | double | EDGE percentile of distance_km_max_period among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| top_shot_speed | double | Hardest shot in km/h. |
| top_shot_speed_percentile | double | EDGE percentile of top_shot_speed among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| avg_shot_speed | double | Average shot speed in km/h. |
| avg_shot_speed_percentile | double | EDGE percentile of avg_shot_speed among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| shots_70_to_80_mph | integer | Shot attempts at 70 to 80 mph. |
| shots_70_to_80_mph_percentile | double | EDGE percentile of shots_70_to_80_mph among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| shots_80_to_90_mph | integer | Shot attempts at 80 to 90 mph. |
| shots_80_to_90_mph_percentile | double | EDGE percentile of shots_80_to_90_mph among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| shots_90_to_100_mph | integer | Shot attempts at 90 to 100 mph. |
| shots_90_to_100_mph_percentile | double | EDGE percentile of shots_90_to_100_mph among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| shots_over_100_mph | integer | Shot attempts over 100 mph. |
| shots_over_100_mph_percentile | double | EDGE percentile of shots_over_100_mph among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| oz_time_pct | double | Share of time with the puck in the offensive zone, 0 to 1. |
| oz_time_pct_percentile | double | EDGE percentile of oz_time_pct among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| nz_time_pct | double | Share of time with the puck in the neutral zone, 0 to 1. |
| nz_time_pct_percentile | double | EDGE percentile of nz_time_pct among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| dz_time_pct | double | Share of time with the puck in the defensive zone, 0 to 1. |
| dz_time_pct_percentile | double | EDGE percentile of dz_time_pct among the season's forwards or defensemen, whichever the skater is, 0 to 1; a lower value gets a higher percentile. |
| oz_time_pct_es | double | Share of time with the puck in the offensive zone at even strength, 0 to 1. |
| nz_time_pct_es | double | Share of time with the puck in the neutral zone at even strength, 0 to 1. |
| dz_time_pct_es | double | Share of time with the puck in the defensive zone at even strength, 0 to 1. |
| oz_time_pct_pp | double | Share of time with the puck in the offensive zone on the power play, 0 to 1. |
| nz_time_pct_pp | double | Share of time with the puck in the neutral zone on the power play, 0 to 1. |
| dz_time_pct_pp | double | Share of time with the puck in the defensive zone on the power play, 0 to 1. |
| oz_time_pct_pk | double | Share of time with the puck in the offensive zone on the penalty kill, 0 to 1. |
| nz_time_pct_pk | double | Share of time with the puck in the neutral zone on the penalty kill, 0 to 1. |
| dz_time_pct_pk | double | Share of time with the puck in the defensive zone on the penalty kill, 0 to 1. |
| oz_start_pct | double | Share of the skater's zone starts that were in the offensive zone, 0 to 1. |
| oz_start_pct_percentile | double | EDGE percentile of oz_start_pct among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| nz_start_pct | double | Share of the skater's zone starts that were in the neutral zone, 0 to 1. |
| nz_start_pct_percentile | double | EDGE percentile of nz_start_pct among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| dz_start_pct | double | Share of the skater's zone starts that were in the defensive zone, 0 to 1. |
| dz_start_pct_percentile | double | EDGE percentile of dz_start_pct among the season's forwards or defensemen, whichever the skater is, 0 to 1; a lower value gets a higher percentile. |
| sog | integer | Shots on goal in the season's games of that type. |
| sog_percentile | double | EDGE percentile of sog among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| goals | integer | Goals scored in the season's games of that type. |
| goals_percentile | double | EDGE percentile of goals among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| shooting_pct | double | Goals per shot on goal, 0 to 1. |
| shooting_pct_percentile | double | EDGE percentile of shooting_pct among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| sog_high | integer | Shots on goal from the high-danger area. |
| sog_high_percentile | double | EDGE percentile of sog_high among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| goals_high | integer | Goals scored from the high-danger area. |
| goals_high_percentile | double | EDGE percentile of goals_high among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| shooting_pct_high | double | Goals per shot on goal from the high-danger area, 0 to 1. |
| shooting_pct_high_percentile | double | EDGE percentile of shooting_pct_high among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| sog_mid | integer | Shots on goal from mid-range. |
| sog_mid_percentile | double | EDGE percentile of sog_mid among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| goals_mid | integer | Goals scored from mid-range. |
| goals_mid_percentile | double | EDGE percentile of goals_mid among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| shooting_pct_mid | double | Goals per shot on goal from mid-range, 0 to 1. |
| shooting_pct_mid_percentile | double | EDGE percentile of shooting_pct_mid among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| sog_long | integer | Shots on goal from long range. |
| sog_long_percentile | double | EDGE percentile of sog_long among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| goals_long | integer | Goals scored from long range. |
| goals_long_percentile | double | EDGE percentile of goals_long among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
| shooting_pct_long | double | Goals per shot on goal from long range, 0 to 1. |
| shooting_pct_long_percentile | double | EDGE percentile of shooting_pct_long among the season's forwards or defensemen, whichever the skater is, 0 to 1. |

## See also

Other NHL EDGE and Pregame Loaders:
[`load_nhl_edge_goalie_season()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_goalie_season.md),
[`load_nhl_edge_skating_value()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_skating_value.md),
[`load_nhl_edge_team_season()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_team_season.md),
[`load_nhl_pregame_snapshots()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pregame_snapshots.md)

## Examples

``` r
try(load_nhl_edge_skater_season(2026))
#> ── nhl_edge_skater_season ───────────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-25 11:35:25 UTC
#> # A tibble: 1,287 × 89
#>    season game_type player_id player_name   current_team_abbrev position shoots
#>     <int>     <int>     <int> <chr>         <chr>               <chr>    <chr> 
#>  1   2026         2   8470613 Brent Burns   COL                 D        R     
#>  2   2026         2   8470621 Corey Perry   TBL                 R        R     
#>  3   2026         2   8471214 Alex Ovechkin WSH                 L        R     
#>  4   2026         2   8471215 Evgeni Malkin PIT                 C        L     
#>  5   2026         2   8471675 Sidney Crosby PIT                 C        L     
#>  6   2026         2   8471685 Anze Kopitar  LAK                 C        L     
#>  7   2026         2   8471724 Kris Letang   PIT                 D        R     
#>  8   2026         2   8471817 Ryan Reaves   SJS                 R        R     
#>  9   2026         2   8473419 Brad Marchand FLA                 L        L     
#> 10   2026         2   8473422 Nick Foligno  MIN                 L        L     
#> # ℹ 1,277 more rows
#> # ℹ 82 more variables: games_played <int>, assists <int>, points <int>,
#> #   top_speed <dbl>, top_speed_percentile <dbl>, speed_bursts_18 <int>,
#> #   speed_bursts_18_percentile <dbl>, speed_bursts_20 <int>,
#> #   speed_bursts_20_percentile <dbl>, speed_bursts_22 <int>,
#> #   speed_bursts_22_percentile <dbl>, distance_km <dbl>,
#> #   distance_km_percentile <dbl>, distance_km_per_60 <dbl>, …
```
