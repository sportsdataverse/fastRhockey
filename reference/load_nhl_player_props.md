# **Load NHL player projections from the SportsDataverse data repo**

Loads pregame projections of each player's shots on goal and points,
sportsdataverse-py's
[`nhl_player_props()`](https://fastRhockey.sportsdataverse.org/reference/nhl_player_props.md),
from the `nhl_player_props` release tag. No betting line is attached, so
`p_over` and `line` are always `NA`.

## Usage

``` r
load_nhl_player_props(
  seasons = most_recent_nhl_season(),
  ...,
  dbConnection = NULL,
  tablename = NULL
)
```

## Arguments

- seasons:

  A vector of 4-digit season-ending years (2010 onward), or `TRUE` for
  every published season.

- ...:

  Not used; kept so the signature matches the other `load_*` functions.
  The database write always appends.

- dbConnection:

  A `DBIConnection` object, as returned by
  [`DBI::dbConnect()`](https://dbi.r-dbi.org/reference/dbConnect.html)

- tablename:

  The name of the data table within the database

## Value

A `fastRhockey_data` tibble, one row per player, game and statistic:

|  |  |  |
|----|----|----|
| col_name | types | description |
| season | integer | Season end year. |
| game_id | integer | NHL game id. |
| player_id | integer | The player's NHL player id. |
| team | character | The player's team. |
| opp_team | character | The opponent. |
| stat | character | `shots` (shots on goal) or `points`. |
| proj_mean | double | Projected count, from the player's earlier games, the opponent's defense and the team's expected scoring. |
| proj_sd | double | Standard deviation of the projection, `sqrt(proj_mean)` (a Poisson count). |
| p_over | double | Probability of going over `line`. Always `NA`. |
| line | double | Betting line. Always `NA`. |
| game_date | Date | Date of the game. |

## See also

Other NHL Analytics Loaders:
[`load_nhl_game_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_game_predictions.md),
[`load_nhl_goalie_gsax()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_goalie_gsax.md),
[`load_nhl_score_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_score_distribution.md),
[`load_nhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_rapm.md),
[`load_nhl_skater_war()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_war.md),
[`load_nhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_special_teams_value.md),
[`load_nhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_ratings.md),
[`load_nhl_total_goals_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_total_goals_distribution.md),
[`load_nhl_unit_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_unit_ratings.md),
[`nhl_analytics_loaders`](https://fastRhockey.sportsdataverse.org/reference/nhl_analytics_loaders.md)

## Examples

``` r
try(load_nhl_player_props(2024))
#> ── nhl_player_props ─────────────────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-27 05:21:58 UTC
#> # A tibble: 100,562 × 11
#>    season  game_id player_id team  opp_team stat  proj_mean proj_sd p_over  line
#>     <int>    <int>     <int> <chr> <chr>    <chr>     <dbl>   <dbl>  <dbl> <dbl>
#>  1   2024   2.02e9   8470613 CAR   OTT      poin…     0.286   0.535     NA    NA
#>  2   2024   2.02e9   8470613 CAR   OTT      shots     1.19    1.09      NA    NA
#>  3   2024   2.02e9   8473512 OTT   CAR      poin…     0.412   0.642     NA    NA
#>  4   2024   2.02e9   8473512 OTT   CAR      shots     1.57    1.25      NA    NA
#>  5   2024   2.02e9   8473533 CAR   OTT      poin…     0.412   0.642     NA    NA
#>  6   2024   2.02e9   8473533 CAR   OTT      shots     1.57    1.25      NA    NA
#>  7   2024   2.02e9   8474612 OTT   CAR      poin…     0.286   0.535     NA    NA
#>  8   2024   2.02e9   8474612 OTT   CAR      shots     1.19    1.09      NA    NA
#>  9   2024   2.02e9   8475200 CAR   OTT      poin…     0.286   0.535     NA    NA
#> 10   2024   2.02e9   8475200 CAR   OTT      shots     1.19    1.09      NA    NA
#> # ℹ 100,552 more rows
#> # ℹ 1 more variable: game_date <date>
```
