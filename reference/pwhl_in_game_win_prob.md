# **PWHL live win probability**

The home side's chance of winning after every play. A port of
sportsdataverse-py's `pwhl_in_game_win_prob()`.

The score is counted from the shots, and the skaters and goalies on the
ice are replayed from the penalties and goalie changes. The model is the
NHL's, unchanged: 187 PWHL games were too few to improve on it, and on
162 later ones it scored a log loss of 0.514, against 0.674 for the
pregame number alone.

## Usage

``` r
pwhl_in_game_win_prob(pbp, pregame_home_prob)
```

## Arguments

- pbp:

  One game's plays from
  [`pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_pbp.md)
  or
  [`load_pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_pbp.md).

- pregame_home_prob:

  The home side's chance before the game, above 0 and below 1, such as
  [`pwhl_predict_games()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_team_ratings.md)
  gives.

## Value

A tibble, one row per row of `pbp`, with `home_win_prob`. A shootout
reads as tied overtime, so its last row is not 1 or 0.

## See also

[`nhl_in_game_win_prob()`](https://fastRhockey.sportsdataverse.org/reference/nhl_in_game_win_prob.md).

## Examples

``` r
try(tail(pwhl_in_game_win_prob(pwhl_pbp(210), pregame_home_prob = 0.55)))
#> # A tibble: 6 × 1
#>   home_win_prob
#>           <dbl>
#> 1        0.0503
#> 2        0.0350
#> 3        0.0346
#> 4        0.0302
#> 5        0.0291
#> 6        0.0228
```
