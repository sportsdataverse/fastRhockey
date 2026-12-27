# **PWHL team ratings and game forecasts**

`pwhl_team_ratings()` gives each team's even-strength expected goals for
and against, adjusted for its opponents and home ice and pulled toward
the league average while it has played few games. `pwhl_predict_games()`
and `pwhl_game_total()` turn two ratings into a forecast. Ports of
sportsdataverse-py's functions of the same names.

Read the forecasts as a start: fitted on one season and scored on the
107 games of the next, they were no more than about one standard error
better than a coin.

## Usage

``` r
pwhl_team_ratings(
  seasons,
  as_of_date = NULL,
  xg_model = NULL,
  pbp = NULL,
  schedule = NULL,
  game_info = NULL
)

pwhl_predict_games(games, ratings, odds = NULL)

pwhl_game_total(games, ratings)
```

## Arguments

- seasons:

  Seasons by the year they end, 2024 or later. Each is rated on its own.

- as_of_date:

  Use only games before this date, for the ratings and for the shot
  model.

- xg_model:

  A model from
  [`pwhl_fit_shot_xg()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_shot_xg.md).
  `NULL` fits one: on each season's own play-by-play, or with
  `as_of_date` on the distance and angle of the shots before it.

- pbp, schedule, game_info:

  [`load_pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_pbp.md),
  [`load_pwhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_schedule.md)
  and
  [`load_pwhl_game_info()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_game_info.md)
  output for those seasons; `NULL` downloads them.

- games, ratings, odds:

  As in
  [`nhl_predict_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_predict_games.md),
  with `pwhl_team_ratings()` output for `ratings`.

## Value

`pwhl_team_ratings()`: a tibble, one row per season and team, with the
columns of
[`nhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/nhl_team_ratings.md).
`net_z` is over all the rows. The 2023-24 schedule spells Montreal
without its accent; these functions give it the accent in every season.
`pwhl_predict_games()` and `pwhl_game_total()`: the columns of
[`nhl_predict_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_predict_games.md)
and
[`nhl_game_total()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_total.md).

## See also

[`load_pwhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_team_ratings.md)
and
[`load_pwhl_game_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_game_predictions.md)
for the published ones.

## Examples

``` r
# Downloads a season of play-by-play and its schedule.
try({
  ratings <- pwhl_team_ratings(2026)
  pwhl_predict_games(
    data.frame(game_id = 1L, home_team = ratings$team[1], away_team = ratings$team[2], neutral_site = FALSE),
    ratings
  )
})
#> # A tibble: 1 × 13
#>   game_id home_team away_team neutral_site exp_margin home_win_prob exp_total
#>     <int> <chr>     <chr>     <lgl>             <dbl>         <dbl>     <dbl>
#> 1       1 Boston    Minnesota FALSE             0.163         0.554      5.12
#> # ℹ 6 more variables: market_edge <dbl>, home_reg_win_prob <dbl>,
#> #   reg_tie_prob <dbl>, away_reg_win_prob <dbl>, exp_home_reg_goals <dbl>,
#> #   exp_away_reg_goals <dbl>
```
