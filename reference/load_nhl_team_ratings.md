# **Load NHL as-of team ratings from the SportsDataverse data repo**

Loads the opponent-adjusted, shrunk even-strength team ratings each team
carried into each game date, sportsdataverse-py's
`nhl_team_ratings(season, as_of_date = d)` for every game date `d`, from
the `nhl_team_ratings` release tag. A row for date `d` uses only games
played before `d`.

## Usage

``` r
load_nhl_team_ratings(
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

A `fastRhockey_data` tibble, one row per team and game date:

|  |  |  |
|----|----|----|
| col_name | types | description |
| season | integer | Season end year. |
| as_of_date | Date | The game date the ratings are for (games before it only). |
| team | character | Team abbreviation. |
| adj_xgf | double | Opponent-adjusted even-strength xG for per game, shrunk toward the league mean by games played. |
| adj_xga | double | Opponent-adjusted even-strength xG against per game, shrunk the same way. |
| adj_xg_net | double | `adj_xgf - adj_xga`. |
| adj_gf | double | The same adjustment on even-strength goals for. |
| adj_ga | double | The same adjustment on even-strength goals against. |
| games | integer | Games played before `as_of_date`. |
| off_rank | integer | Rank by `adj_xgf`, 1 = most. |
| def_rank | integer | Rank by `adj_xga`, 1 = fewest. |
| net_rank | integer | Rank by `adj_xg_net`, 1 = best. |
| net_z | double | `adj_xg_net` standardized across the teams on that date (0 while every team's ratings are equal, early in a season). |

## See also

Other NHL Analytics Loaders:
[`load_nhl_game_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_game_predictions.md),
[`load_nhl_goalie_gsax()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_goalie_gsax.md),
[`load_nhl_score_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_score_distribution.md),
[`load_nhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_special_teams_value.md),
[`load_nhl_total_goals_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_total_goals_distribution.md),
[`nhl_analytics_loaders`](https://fastRhockey.sportsdataverse.org/reference/nhl_analytics_loaders.md)

## Examples

``` r
try(load_nhl_team_ratings(2024))
#> Warning: Failed to read
#> <https://github.com/sportsdataverse/sportsdataverse-data/releases/download/nhl_team_ratings/nhl_team_ratings_2024.rds>
#> after 1 attempt.
#> ! The result is incomplete: it is missing this file.
#> ✖ cannot open the connection to
#>   'https://github.com/sportsdataverse/sportsdataverse-data/releases/download/nhl_team_ratings/nhl_team_ratings_2024.rds';
#>   cannot open URL
#>   'https://github.com/sportsdataverse/sportsdataverse-data/releases/download/nhl_team_ratings/nhl_team_ratings_2024.rds':
#>   HTTP status was '404 Not Found'
#> ─────────────────────────────────────────────────────────── fastRhockey 1.1.0 ──
#> # A tibble: 0 × 0
```
