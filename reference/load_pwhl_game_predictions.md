# **Load PWHL pregame game predictions from the SportsDataverse data repo**

Loads pregame margin, win-probability and total predictions per game,
sportsdataverse-py's
[`pwhl_predict_games()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_team_ratings.md)
on each game date's
[`load_pwhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_team_ratings.md)
snapshot, from the `pwhl_game_predictions` release tag. A season's first
game date has no ratings, so its games have no row. A later game whose
home or away team has not played yet has a row with `NA` predictions
(`home_win_prob` is `NaN` there, as sportsdataverse-py returns it).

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
[`pwhl_analytics_loaders`](https://fastRhockey.sportsdataverse.org/reference/pwhl_analytics_loaders.md)

## Examples

``` r
try(load_pwhl_game_predictions(2025))
#> Warning: Failed to read
#> <https://github.com/sportsdataverse/sportsdataverse-data/releases/download/pwhl_game_predictions/pwhl_game_predictions_2025.rds>
#> after 1 attempt.
#> ! The result is incomplete: it is missing this file.
#> ✖ cannot open the connection to
#>   'https://github.com/sportsdataverse/sportsdataverse-data/releases/download/pwhl_game_predictions/pwhl_game_predictions_2025.rds';
#>   cannot open URL
#>   'https://github.com/sportsdataverse/sportsdataverse-data/releases/download/pwhl_game_predictions/pwhl_game_predictions_2025.rds':
#>   HTTP status was '404 Not Found'
#> ─────────────────────────────────────────────────────────── fastRhockey 1.1.0 ──
#> # A tibble: 0 × 0
```
