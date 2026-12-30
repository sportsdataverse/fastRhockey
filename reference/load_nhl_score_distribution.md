# **Load NHL final-score distributions from the SportsDataverse data repo**

Loads the most likely final scores per game, sportsdataverse-py's
[`nhl_score_distribution()`](https://fastRhockey.sportsdataverse.org/reference/nhl_score_distribution.md)
on the
[`load_nhl_game_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_game_predictions.md)
rows, from the `nhl_score_distribution` release tag.

## Usage

``` r
load_nhl_score_distribution(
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

A `fastRhockey_data` tibble, one row per game and final score (the ten
most likely per game; games whose predictions are `NA` have none):

|  |  |  |
|----|----|----|
| col_name | types | description |
| season | integer | Season end year. |
| game_id | integer | NHL game id. |
| rank | integer | 1 for the most likely score. |
| home_goals | integer | Home final goals. |
| away_goals | integer | Away final goals. |
| prob | double | Probability of this final score. |
| prob_beyond_regulation | double | The part of `prob` from games tied after 60 minutes (one-goal scores only). |

## See also

Other NHL Analytics Loaders:
[`load_nhl_game_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_game_predictions.md),
[`load_nhl_goalie_gsax()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_goalie_gsax.md),
[`load_nhl_player_props()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_player_props.md),
[`load_nhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_rapm.md),
[`load_nhl_skater_war()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_war.md),
[`load_nhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_special_teams_value.md),
[`load_nhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_ratings.md),
[`load_nhl_total_goals_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_total_goals_distribution.md),
[`load_nhl_unit_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_unit_ratings.md),
[`nhl_analytics_loaders`](https://fastRhockey.sportsdataverse.org/reference/nhl_analytics_loaders.md)

## Examples

``` r
try(load_nhl_score_distribution(2024))
#> ── nhl_score_distribution ───────────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-27 05:21:58 UTC
#> # A tibble: 13,810 × 7
#>    season    game_id  rank home_goals away_goals   prob prob_beyond_regulation
#>     <int>      <int> <int>      <int>      <int>  <dbl>                  <dbl>
#>  1   2024 2023020015     1          3          2 0.0833                 0.0363
#>  2   2024 2023020015     2          2          3 0.0789                 0.0335
#>  3   2024 2023020015     3          4          3 0.0715                 0.0362
#>  4   2024 2023020015     4          3          4 0.0676                 0.0335
#>  5   2024 2023020015     5          2          1 0.0475                 0.0161
#>  6   2024 2023020015     6          1          2 0.0452                 0.0149
#>  7   2024 2023020015     7          5          4 0.0362                 0.0204
#>  8   2024 2023020015     8          4          2 0.0359                 0     
#>  9   2024 2023020015     9          4          5 0.0342                 0.0188
#> 10   2024 2023020015    10          2          4 0.0335                 0     
#> # ℹ 13,800 more rows
```
