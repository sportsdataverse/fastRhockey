# **Load PWHL as-of team ratings from the SportsDataverse data repo**

Loads the opponent-adjusted, shrunk team ratings each team carried into
each game date, sportsdataverse-py's
`pwhl_team_ratings(season, as_of_date = d)` for every game date `d`,
from the `pwhl_team_ratings` release tag. A row for date `d` uses only
games played before `d`.

## Usage

``` r
load_pwhl_team_ratings(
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

A `fastRhockey_data` tibble, one row per team and game date:

|  |  |  |
|----|----|----|
| col_name | types | description |
| season | integer | Season end year. |
| as_of_date | Date | The game date the ratings are for (games before it only). |
| team | character | Team name, spelled the same in every season (the 2024 schedule leaves out Montreal's accent). |
| adj_xgf | double | Opponent-adjusted xG for per game, shrunk toward the league mean by games played. |
| adj_xga | double | Opponent-adjusted xG against per game, shrunk the same way. |
| adj_xg_net | double | `adj_xgf - adj_xga`. |
| adj_gf | double | The same adjustment on goals for. |
| adj_ga | double | The same adjustment on goals against. |
| games | integer | Games played before `as_of_date`. |
| off_rank | integer | Rank by `adj_xgf`, 1 = most. |
| def_rank | integer | Rank by `adj_xga`, 1 = fewest. |
| net_rank | integer | Rank by `adj_xg_net`, 1 = best. |
| net_z | double | `adj_xg_net` standardized across the teams on that date (0 while every team's ratings are equal, early in a season). |

## See also

Other PWHL Analytics Loaders:
[`load_pwhl_game_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_game_predictions.md),
[`load_pwhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_special_teams_value.md),
[`load_pwhl_upcoming_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_upcoming_predictions.md),
[`pwhl_analytics_loaders`](https://fastRhockey.sportsdataverse.org/reference/pwhl_analytics_loaders.md)

## Examples

``` r
try(load_pwhl_team_ratings(2025))
#> ── pwhl_team_ratings ────────────────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-27 18:16:48 UTC
#> # A tibble: 538 × 13
#>    season as_of_date team      adj_xgf adj_xga adj_xg_net adj_gf adj_ga games
#>     <int> <date>     <chr>       <dbl>   <dbl>      <dbl>  <dbl>  <dbl> <int>
#>  1   2025 2024-12-01 Boston       1.61    1.63 -0.0112      2.42   2.42     1
#>  2   2025 2024-12-01 Montréal     1.62    1.62 -0.0000772   2.41   2.43     1
#>  3   2025 2024-12-01 Ottawa       1.62    1.62  0.0000772   2.43   2.41     1
#>  4   2025 2024-12-01 Toronto      1.63    1.61  0.0112      2.42   2.42     1
#>  5   2025 2024-12-03 Boston       1.61    1.63 -0.0139      2.42   2.42     1
#>  6   2025 2024-12-03 Minnesota    1.63    1.61  0.0239      2.42   2.42     1
#>  7   2025 2024-12-03 Montréal     1.62    1.62  0.000468    2.41   2.43     1
#>  8   2025 2024-12-03 New York     1.61    1.63 -0.0239      2.42   2.42     1
#>  9   2025 2024-12-03 Ottawa       1.62    1.62 -0.000468    2.43   2.41     1
#> 10   2025 2024-12-03 Toronto      1.63    1.61  0.0139      2.42   2.42     1
#> # ℹ 528 more rows
#> # ℹ 4 more variables: off_rank <int>, def_rank <int>, net_rank <int>,
#> #   net_z <dbl>
```
