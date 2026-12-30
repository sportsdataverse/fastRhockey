# **Load NHL EDGE goalie tracking by season from the SportsDataverse data repo**

Loads the `nhl_edge_goalie_season` release: each goalie's NHL EDGE
numbers for a season, with shots, saves and save percentage by shot
location, and the league's percentiles for them. Regular season
(`game_type` 2) and playoffs (3) are separate rows, so filter on
`game_type` before adding or ranking. `goals_against` can be one off the
official total.

## Usage

``` r
load_nhl_edge_goalie_season(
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

A `fastRhockey_data` tibble, one row per goalie, season and game type:

|  |  |  |
|----|----|----|
| col_name | types | description |
| season | integer | Season's end year (2024 for 2023-24). |
| game_type | integer | 2 for the regular season, 3 for the playoffs. |
| player_id | integer | NHL player id of the goalie. |
| player_name | character | Player's first and last name. |
| current_team_abbrev | character | The player's current or last club as EDGE lists it today, not the season's club. |
| catches | character | Hand the goalie catches with, L or R. |
| games_played | integer | Games played, over every club the player was with that season. |
| wins | integer | Games won by the goalie. |
| losses | integer | Regulation losses by the goalie. |
| ot_losses | integer | Overtime and shootout losses by the goalie. |
| goals_against_avg | double | Goals the goalie allowed per 60 minutes. |
| goals_against_avg_percentile | double | EDGE percentile of goals_against_avg among the season's goalies, 0 to 1; a lower value gets a higher percentile. |
| goal_differential_per_60 | double | Goals for minus goals against with the goalie in net, per 60 minutes. |
| goal_differential_per_60_percentile | double | EDGE percentile of goal_differential_per_60 among the season's goalies, 0 to 1. |
| goal_support_avg | double | Goals the goalie's team scored with the goalie in net, per 60 minutes. |
| goal_support_avg_percentile | double | EDGE percentile of goal_support_avg among the season's goalies, 0 to 1. |
| point_pct | double | Share of possible standings points won in the goalie's games, 0 to 1. |
| point_pct_percentile | double | EDGE percentile of point_pct among the season's goalies, 0 to 1. |
| games_above_900 | integer | Starts in which the goalie's save percentage was above .900. |
| games_above_900_percentile | double | EDGE percentile of games_above_900 among the season's goalies, 0 to 1. |
| games_above_900_pct | double | Share of the goalie's starts with a save percentage above .900, 0 to 1. |
| games_above_900_pct_percentile | double | EDGE percentile of games_above_900_pct among the season's goalies, 0 to 1. |
| save_pct_5v5 | double | Goalie's save percentage at five on five, 0 to 1. |
| save_pct_5v5_percentile | double | EDGE percentile of save_pct_5v5 among the season's goalies, 0 to 1. |
| save_pct_5v5_close | double | Goalie's save percentage at five on five with the score close, 0 to 1. |
| save_pct_5v5_close_percentile | double | EDGE percentile of save_pct_5v5_close among the season's goalies, 0 to 1. |
| shots_against_5v5 | integer | Shots on goal the goalie faced at five on five. |
| shots_against_5v5_percentile | double | EDGE percentile of shots_against_5v5 among the season's goalies, 0 to 1. |
| shots_against_5v5_per_60 | double | Shots on goal the goalie faced per 60 minutes at five on five. |
| shots_against_5v5_per_60_percentile | double | EDGE percentile of shots_against_5v5_per_60 among the season's goalies, 0 to 1. |
| shots_against | integer | Shots on goal the goalie faced. |
| shots_against_percentile | double | EDGE percentile of shots_against among the season's goalies, 0 to 1. |
| saves | integer | Saves by the goalie. |
| saves_percentile | double | EDGE percentile of saves among the season's goalies, 0 to 1. |
| goals_against | integer | Goals the goalie allowed. |
| goals_against_percentile | double | EDGE percentile of goals_against among the season's goalies, 0 to 1; a lower value gets a higher percentile. |
| save_pct | double | Goalie's saves per shot faced, 0 to 1. |
| save_pct_percentile | double | EDGE percentile of save_pct among the season's goalies, 0 to 1. |
| shots_against_high | integer | Shots on goal the goalie faced from the high-danger area. |
| shots_against_high_percentile | double | EDGE percentile of shots_against_high among the season's goalies, 0 to 1. |
| saves_high | integer | Saves by the goalie on shots from the high-danger area. |
| saves_high_percentile | double | EDGE percentile of saves_high among the season's goalies, 0 to 1. |
| goals_against_high | integer | Goals the goalie allowed from the high-danger area. |
| goals_against_high_percentile | double | EDGE percentile of goals_against_high among the season's goalies, 0 to 1; a lower value gets a higher percentile. |
| save_pct_high | double | Goalie's saves per shot faced from the high-danger area, 0 to 1. |
| save_pct_high_percentile | double | EDGE percentile of save_pct_high among the season's goalies, 0 to 1. |
| shots_against_mid | integer | Shots on goal the goalie faced from mid-range. |
| shots_against_mid_percentile | double | EDGE percentile of shots_against_mid among the season's goalies, 0 to 1. |
| saves_mid | integer | Saves by the goalie on shots from mid-range. |
| saves_mid_percentile | double | EDGE percentile of saves_mid among the season's goalies, 0 to 1. |
| goals_against_mid | integer | Goals the goalie allowed from mid-range. |
| goals_against_mid_percentile | double | EDGE percentile of goals_against_mid among the season's goalies, 0 to 1; a lower value gets a higher percentile. |
| save_pct_mid | double | Goalie's saves per shot faced from mid-range, 0 to 1. |
| save_pct_mid_percentile | double | EDGE percentile of save_pct_mid among the season's goalies, 0 to 1. |
| shots_against_long | integer | Shots on goal the goalie faced from long range. |
| shots_against_long_percentile | double | EDGE percentile of shots_against_long among the season's goalies, 0 to 1. |
| saves_long | integer | Saves by the goalie on shots from long range. |
| saves_long_percentile | double | EDGE percentile of saves_long among the season's goalies, 0 to 1. |
| goals_against_long | integer | Goals the goalie allowed from long range. |
| goals_against_long_percentile | double | EDGE percentile of goals_against_long among the season's goalies, 0 to 1; a lower value gets a higher percentile. |
| save_pct_long | double | Goalie's saves per shot faced from long range, 0 to 1. |
| save_pct_long_percentile | double | EDGE percentile of save_pct_long among the season's goalies, 0 to 1. |

## See also

Other NHL EDGE and Pregame Loaders:
[`load_nhl_edge_skater_season()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_skater_season.md),
[`load_nhl_edge_skating_value()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_skating_value.md),
[`load_nhl_edge_team_season()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_team_season.md),
[`load_nhl_pregame_snapshots()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pregame_snapshots.md)

## Examples

``` r
try(load_nhl_edge_goalie_season(2026))
#> ── nhl_edge_goalie_season ───────────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-25 11:35:25 UTC
#> # A tibble: 123 × 62
#>    season game_type player_id player_name      current_team_abbrev catches
#>     <int>     <int>     <int> <chr>            <chr>               <chr>  
#>  1   2026         2   8471734 Jonathan Quick   NYR                 L      
#>  2   2026         2   8473503 James Reimer     OTT                 L      
#>  3   2026         2   8474593 Jacob Markstrom  NJD                 L      
#>  4   2026         2   8474596 Jake Allen       NJD                 L      
#>  5   2026         2   8475311 Darcy Kuemper    LAK                 L      
#>  6   2026         2   8475660 Cam Talbot       DET                 L      
#>  7   2026         2   8475683 Sergei Bobrovsky FLA                 L      
#>  8   2026         2   8475717 Calvin Pickard   EDM                 L      
#>  9   2026         2   8475809 Scott Wedgewood  COL                 L      
#> 10   2026         2   8475831 Philipp Grubauer SEA                 L      
#> # ℹ 113 more rows
#> # ℹ 56 more variables: games_played <int>, wins <int>, losses <int>,
#> #   ot_losses <int>, goals_against_avg <dbl>,
#> #   goals_against_avg_percentile <dbl>, goal_differential_per_60 <dbl>,
#> #   goal_differential_per_60_percentile <dbl>, goal_support_avg <dbl>,
#> #   goal_support_avg_percentile <dbl>, point_pct <dbl>,
#> #   point_pct_percentile <dbl>, games_above_900 <int>, …
```
