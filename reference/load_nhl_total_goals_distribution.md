# **Load NHL total-goals distributions from the SportsDataverse data repo**

Loads the distribution of final total goals per game,
sportsdataverse-py's `nhl_total_goals_distribution()` on the
[`load_nhl_game_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_game_predictions.md)
rows, from the `nhl_total_goals_distribution` release tag.

## Usage

``` r
load_nhl_total_goals_distribution(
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

A `fastRhockey_data` tibble, one row per game and total (games whose
predictions are `NA` have none):

|  |  |  |
|----|----|----|
| col_name | types | description |
| season | integer | Season end year. |
| game_id | integer | NHL game id. |
| total_goals | integer | Total goals in the final score. |
| prob | double | Probability of that total. Per game they sum to 1, and their mean is the game's `exp_total`. |
| prob_over | double | `P(total > total_goals)`: the over probability for a line of `total_goals + 0.5`. |

## See also

Other NHL Analytics Loaders:
[`load_nhl_game_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_game_predictions.md),
[`load_nhl_goalie_gsax()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_goalie_gsax.md),
[`load_nhl_score_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_score_distribution.md),
[`load_nhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_special_teams_value.md),
[`load_nhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_ratings.md),
[`nhl_analytics_loaders`](https://fastRhockey.sportsdataverse.org/reference/nhl_analytics_loaders.md)

## Examples

``` r
try(load_nhl_total_goals_distribution(2024))
#> Warning: Failed to read
#> <https://github.com/sportsdataverse/sportsdataverse-data/releases/download/nhl_total_goals_distribution/nhl_total_goals_distribution_2024.rds>
#> after 1 attempt.
#> ! The result is incomplete: it is missing this file.
#> ✖ cannot open the connection to
#>   'https://github.com/sportsdataverse/sportsdataverse-data/releases/download/nhl_total_goals_distribution/nhl_total_goals_distribution_2024.rds';
#>   cannot open URL
#>   'https://github.com/sportsdataverse/sportsdataverse-data/releases/download/nhl_total_goals_distribution/nhl_total_goals_distribution_2024.rds':
#>   HTTP status was '404 Not Found'
#> ─────────────────────────────────────────────────────────── fastRhockey 1.1.0 ──
#> # A tibble: 0 × 0
```
