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
#> ── nhl_team_ratings ─────────────────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-26 06:24:03 UTC
#> # A tibble: 7,345 × 13
#>    season as_of_date team  adj_xgf adj_xga adj_xg_net adj_gf adj_ga games
#>     <int> <date>     <chr>   <dbl>   <dbl>      <dbl>  <dbl>  <dbl> <int>
#>  1   2024 2023-10-11 CHI      2       2        0        3.10   3.10     1
#>  2   2024 2023-10-11 NSH      2       2        0        3.10   3.10     1
#>  3   2024 2023-10-11 PIT      2       2        0        3.10   3.10     1
#>  4   2024 2023-10-11 SEA      2       2        0        3.10   3.10     1
#>  5   2024 2023-10-11 TBL      2       2        0        3.10   3.10     1
#>  6   2024 2023-10-11 VGK      2       2        0        3.10   3.10     1
#>  7   2024 2023-10-12 BOS      2.00    1.97     0.0353   3.10   3.03     1
#>  8   2024 2023-10-12 CAR      2       2        0        3.10   3.10     1
#>  9   2024 2023-10-12 CGY      2       2        0        3.10   3.10     1
#> 10   2024 2023-10-12 CHI      2       2        0        3.10   3.10     2
#> # ℹ 7,335 more rows
#> # ℹ 4 more variables: off_rank <int>, def_rank <int>, net_rank <int>,
#> #   net_z <dbl>
```
