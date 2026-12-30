# **Load NHL total-goals distributions from the SportsDataverse data repo**

Loads the distribution of final total goals per game,
sportsdataverse-py's
[`nhl_total_goals_distribution()`](https://fastRhockey.sportsdataverse.org/reference/nhl_score_distribution.md)
on the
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
[`load_nhl_player_props()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_player_props.md),
[`load_nhl_score_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_score_distribution.md),
[`load_nhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_rapm.md),
[`load_nhl_skater_war()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_war.md),
[`load_nhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_special_teams_value.md),
[`load_nhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_ratings.md),
[`load_nhl_unit_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_unit_ratings.md),
[`nhl_analytics_loaders`](https://fastRhockey.sportsdataverse.org/reference/nhl_analytics_loaders.md)

## Examples

``` r
try(load_nhl_total_goals_distribution(2024))
#> ── nhl_total_goals_distribution ─────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-27 05:21:58 UTC
#> # A tibble: 45,573 × 5
#>    season    game_id total_goals   prob prob_over
#>     <int>      <int>       <int>  <dbl>     <dbl>
#>  1   2024 2023020015           0 0         1     
#>  2   2024 2023020015           1 0.0172    0.983 
#>  3   2024 2023020015           2 0.0206    0.962 
#>  4   2024 2023020015           3 0.113     0.849 
#>  5   2024 2023020015           4 0.0772    0.772 
#>  6   2024 2023020015           5 0.218     0.554 
#>  7   2024 2023020015           6 0.102     0.452 
#>  8   2024 2023020015           7 0.197     0.255 
#>  9   2024 2023020015           8 0.0692    0.186 
#> 10   2024 2023020015           9 0.103     0.0835
#> # ℹ 45,563 more rows
```
