# **NHL live win probability**

The home side's chance to win at every play, from the score, the time
left, the skaters on the ice, a pulled goalie and the pregame chance. A
port of sportsdataverse-py's `nhl_in_game_win_prob()`, and the model
behind
[`nhl_pbp_game_story()`](https://fastRhockey.sportsdataverse.org/reference/nhl_pbp_game_story.md).

## Usage

``` r
nhl_in_game_win_prob(pbp, pregame_home_prob)
```

## Arguments

- pbp:

  A play-by-play frame shaped like
  [`load_nhl_pbp_full()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_full.md)
  output, one game or several with the same pregame chance: `period`,
  `game_seconds_remaining`, `home_score`, `away_score`, `home_skaters`,
  `away_skaters`, `home_goalie_in`, `away_goalie_in`, and `period_type`
  when it has one.

- pregame_home_prob:

  The home side's chance before the game, above 0 and below 1:
  [`nhl_predict_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_predict_games.md)'s
  `home_win_prob`.

## Value

A tibble, one row per play in the order given, with `home_win_prob`
(double; `NaN` where a needed value is missing).

## Details

A play with no regulation time left and a side ahead scores 1 or 0. A
shootout reads as tied overtime throughout, so its last play is neither.
The model is read from the `nhl_xg_models` release and cached; without a
connection the copy in the package is used, and a message says so.

## See also

[`load_nhl_pbp_full()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_full.md),
whose published `home_win_prob` uses each season's own pregame number.

## Examples

``` r
try({
  pbp <- load_nhl_pbp_full(2026)
  game <- pbp[pbp$game_id == 2025020006, ]
  tail(nhl_in_game_win_prob(game, pregame_home_prob = 0.55))
})
#> # A tibble: 6 × 1
#>   home_win_prob
#>           <dbl>
#> 1         0.510
#> 2         0.510
#> 3         0.510
#> 4         0.510
#> 5         0.510
#> 6         0.510
```
