# **Load PWHL pregame game predictions from the SportsDataverse data repo**

Loads pregame margin, win-probability and total predictions per game,
sportsdataverse-py's
[`pwhl_predict_games()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_team_ratings.md)
on each game date's
[`load_pwhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_team_ratings.md)
snapshot, from the `pwhl_game_predictions` release tag. A season's first
game date has no ratings, so its games have no row. A later game whose
home or away team has not played yet has a row with `NA` predictions.
Only played games are in the table;
[`load_pwhl_upcoming_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_upcoming_predictions.md)
has the ones still to come. The win chances run from about 48% to 61%,
so they say little beyond home ice.

## Usage

``` r
load_pwhl_game_predictions(
  seasons = most_recent_pwhl_season(),
  ...,
  dbConnection = NULL,
  tablename = NULL
)
```

## Arguments

- seasons:

  A vector of 4-digit season-ending years (2024 onward), or `TRUE` for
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
| game_id | integer | HockeyTech game id. |
| game_date | Date | Game date. |
| as_of_date | Date | Date of the ratings snapshot used (the game date). |
| home_team | character | Home team name. |
| away_team | character | Away team name. |
| neutral_site | logical | Always `FALSE`: the build passes no neutral-site flag. |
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

Other PWHL Analytics Loaders:
[`load_pwhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_special_teams_value.md),
[`load_pwhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_team_ratings.md),
[`load_pwhl_upcoming_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_upcoming_predictions.md),
[`pwhl_analytics_loaders`](https://fastRhockey.sportsdataverse.org/reference/pwhl_analytics_loaders.md)

## Examples

``` r
try(load_pwhl_game_predictions(2025))
#> ── pwhl_game_predictions ────────────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-27 18:16:48 UTC
#> # A tibble: 100 × 16
#>    season game_id game_date  as_of_date home_team away_team neutral_site
#>     <int>   <int> <date>     <date>     <chr>     <chr>     <lgl>       
#>  1   2025     107 2024-12-01 2024-12-01 Minnesota New York  FALSE       
#>  2   2025     108 2024-12-03 2024-12-03 Ottawa    Toronto   FALSE       
#>  3   2025     109 2024-12-04 2024-12-04 Boston    Minnesota FALSE       
#>  4   2025     110 2024-12-04 2024-12-04 Montréal  New York  FALSE       
#>  5   2025     172 2024-12-06 2024-12-06 Ottawa    Montréal  FALSE       
#>  6   2025     111 2024-12-07 2024-12-07 Toronto   Minnesota FALSE       
#>  7   2025     112 2024-12-08 2024-12-08 Boston    New York  FALSE       
#>  8   2025     113 2024-12-17 2024-12-17 Boston    Ottawa    FALSE       
#>  9   2025     114 2024-12-18 2024-12-18 New York  Toronto   FALSE       
#> 10   2025     115 2024-12-19 2024-12-19 Minnesota Ottawa    FALSE       
#> # ℹ 90 more rows
#> # ℹ 9 more variables: exp_margin <dbl>, home_win_prob <dbl>, exp_total <dbl>,
#> #   market_edge <dbl>, home_reg_win_prob <dbl>, reg_tie_prob <dbl>,
#> #   away_reg_win_prob <dbl>, exp_home_reg_goals <dbl>, exp_away_reg_goals <dbl>
```
