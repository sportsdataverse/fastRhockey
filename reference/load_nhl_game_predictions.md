# **Load NHL pregame game predictions from the SportsDataverse data repo**

Loads pregame margin, win-probability and total predictions per game,
sportsdataverse-py's
[`nhl_predict_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_predict_games.md)
on each game date's
[`load_nhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_ratings.md)
snapshot, from the `nhl_game_predictions` release tag. A season's first
game date has no ratings, so its games have no row. A later game whose
home or away team has not played yet has a row with `NA` predictions.

## Usage

``` r
load_nhl_game_predictions(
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

A `fastRhockey_data` tibble, one row per game:

|  |  |  |
|----|----|----|
| col_name | types | description |
| season | integer | Season end year. |
| game_id | integer | NHL game id. |
| game_date | Date | Game date. |
| as_of_date | Date | Date of the ratings snapshot used (the game date). |
| home_team | character | Home team abbreviation. |
| away_team | character | Away team abbreviation. |
| neutral_site | logical | Always `FALSE`: the NHL schedule has no neutral-site flag. |
| exp_margin | double | Expected home-minus-away goal margin. |
| home_win_prob | double | Home win probability (overtime and shootout included). |
| exp_total | double | Expected total goals. |
| market_edge | double | Model minus market; `NA` without a market line (always, in the release). |
| home_reg_win_prob | double | Home win probability after 60 minutes. |
| reg_tie_prob | double | Probability of a tie after 60 minutes. |
| away_reg_win_prob | double | Away win probability after 60 minutes. |
| exp_home_reg_goals | double | Expected home goals in regulation. |
| exp_away_reg_goals | double | Expected away goals in regulation. |

## See also

Other NHL Analytics Loaders:
[`load_nhl_goalie_gsax()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_goalie_gsax.md),
[`load_nhl_player_props()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_player_props.md),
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
try(load_nhl_game_predictions(2024))
#> ── nhl_game_predictions ─────────────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-27 05:21:58 UTC
#> # A tibble: 1,397 × 16
#>    season    game_id game_date  as_of_date home_team away_team neutral_site
#>     <int>      <int> <date>     <date>     <chr>     <chr>     <lgl>       
#>  1   2024 2023020004 2023-10-11 2023-10-11 CAR       OTT       FALSE       
#>  2   2024 2023020005 2023-10-11 2023-10-11 TOR       MTL       FALSE       
#>  3   2024 2023020006 2023-10-11 2023-10-11 BOS       CHI       FALSE       
#>  4   2024 2023020007 2023-10-11 2023-10-11 CGY       WPG       FALSE       
#>  5   2024 2023020008 2023-10-11 2023-10-11 LAK       COL       FALSE       
#>  6   2024 2023020009 2023-10-11 2023-10-11 VAN       EDM       FALSE       
#>  7   2024 2023020010 2023-10-12 2023-10-12 BUF       NYR       FALSE       
#>  8   2024 2023020011 2023-10-12 2023-10-12 CBJ       PHI       FALSE       
#>  9   2024 2023020012 2023-10-12 2023-10-12 NJD       DET       FALSE       
#> 10   2024 2023020013 2023-10-12 2023-10-12 DAL       STL       FALSE       
#> # ℹ 1,387 more rows
#> # ℹ 9 more variables: exp_margin <dbl>, home_win_prob <dbl>, exp_total <dbl>,
#> #   market_edge <dbl>, home_reg_win_prob <dbl>, reg_tie_prob <dbl>,
#> #   away_reg_win_prob <dbl>, exp_home_reg_goals <dbl>, exp_away_reg_goals <dbl>
```
