# **PWHL shot values**

One row per PWHL shot on goal or blocked shot with danger, rebounds,
what became of the puck, and flurry- and score-adjusted expected goals:
[`nhl_shot_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_value.md)
on
[`load_pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_pbp.md)
plays, and a port of sportsdataverse-py's `pwhl_shot_value()`.
[`nhl_shot_value_summary()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_value_summary.md)
and
[`nhl_deserve_to_win()`](https://fastRhockey.sportsdataverse.org/reference/nhl_deserve_to_win.md)
read the rows as they are.

## Usage

``` r
pwhl_shot_value(pbp, xg_model = NULL)
```

## Arguments

- pbp:

  [`load_pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_pbp.md)
  output, whole games.

- xg_model:

  The shot model, from
  [`pwhl_fit_shot_xg()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_shot_xg.md).
  `NULL` fits one on `pbp`, whose own goals then shape the expected
  goals the ratings are fitted to: for a backtest pass one fitted on
  earlier seasons.

## Value

A tibble with the columns of
[`nhl_shot_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_value.md),
one row per attempt. The outcome chances and the `created_xg` columns
are `NA`: only the NHL's second shot model gives them.

## Details

Three things differ from the NHL. The feed has no missed shots, so
unblocked attempts are shots on goal. It has no whistles, so `outcome`
is never `frozen`, and `stopped` is a faceoff or a penalty within three
seconds. The score and venue weights are the NHL's: PWHL teams' share of
attempts by score is within two standard errors of them.

## Examples

``` r
# Downloads a season of play-by-play.
try({
  shots <- pwhl_shot_value(load_pwhl_pbp(2025))
  nhl_deserve_to_win(shots)
})
#> # A tibble: 102 × 13
#>    game_id home_abbr         away_abbr    home_xg away_xg home_flurry_adjusted…¹
#>      <int> <chr>             <chr>          <dbl>   <dbl>                  <dbl>
#>  1     105 Toronto Sceptres  Boston Fleet    3.64    1.44                   3.44
#>  2     106 Montréal Victoire Ottawa Char…    3.69    2.55                   3.52
#>  3     107 Minnesota Frost   New York Si…    2.93    1.87                   2.87
#>  4     108 Ottawa Charge     Toronto Sce…    2.89    2.43                   2.78
#>  5     109 Boston Fleet      Minnesota F…    1.52    2.37                   1.48
#>  6     110 Montréal Victoire New York Si…    2.00    3.09                   1.92
#>  7     172 Ottawa Charge     Montréal Vi…    2.49    2.87                   2.36
#>  8     111 Toronto Sceptres  Minnesota F…    2.08    3.16                   2.05
#>  9     112 Boston Fleet      New York Si…    1.41    1.76                   1.40
#> 10     113 Boston Fleet      Ottawa Char…    2.28    2.01                   2.15
#> # ℹ 92 more rows
#> # ℹ abbreviated name: ¹​home_flurry_adjusted_xg
#> # ℹ 7 more variables: away_flurry_adjusted_xg <dbl>, home_goals <int>,
#> #   away_goals <int>, home_win_prob <dbl>, tie_prob <dbl>, away_win_prob <dbl>,
#> #   home_deserve_to_win <dbl>
```
