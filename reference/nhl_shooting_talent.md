# **NHL shooting talent**

Each shooter's goals per expected goal, pulled toward the average of
their position. A port of sportsdataverse-py's `nhl_shooting_talent()`
(`pwhl_shooting_talent()` for the PWHL's own averages).

Goals are treated as Poisson with mean `talent * xg` and talent as Gamma
around the position average, so
`talent = (goals + k) / (xg + k / mean)`, where `k` is the expected
goals of evidence the average is worth (62 for NHL forwards, 109 for
defenders). A season is a fraction of that, so one hot year moves the
number little. On seasons it had not seen, a forward's own talent
predicted their goals better than the average forward's in two of three;
a defender's never did, so read theirs as the average.

## Usage

``` r
nhl_shooting_talent(shots, positions = NULL, priors = NULL)

pwhl_shooting_talent(shots, positions = NULL, priors = NULL)
```

## Arguments

- shots:

  [`nhl_shot_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_value.md)
  or
  [`pwhl_shot_value()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_shot_value.md)
  output, ideally several seasons. Empty-net shots are left out.

- positions:

  A frame with `player_id` and `position` or `position_code`, such as
  [`load_nhl_rosters()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_rosters.md).
  Goalies are dropped; a player it does not list, or everyone when
  `NULL`, uses the forward average.

- priors:

  `list(F = c(k, mean), D = c(k, mean))` to use instead of the fitted
  ones.

## Value

A tibble, one row per shooter, best talent first:

|  |  |  |
|----|----|----|
| col_name | type | description |
| shooter_id | integer | The shooter's player id. |
| position_group | character | `F` or `D`. |
| unblocked_attempts | integer | Unblocked shots at a goalie. |
| goals | integer | Goals. |
| xg | double | Expected goals. |
| goals_above_expected | double | `goals - xg`. |
| talent | double | Goals per expected goal, pulled toward the average. |
| talent_se | double | Its standard error. |
| talent_adjusted_xg | double | `xg * talent`. |

## Examples

``` r
# Downloads three seasons of play-by-play.
try({
  shots <- nhl_shot_value(load_nhl_pbp_full(2024:2026), xg_scored = TRUE)
  head(nhl_shooting_talent(shots, load_nhl_rosters(2024:2026)), 10)
})
#> # A tibble: 10 × 9
#>    shooter_id position_group unblocked_attempts goals    xg goals_above_expected
#>         <int> <chr>                       <int> <int> <dbl>                <dbl>
#>  1    8477511 F                             416    59  32.9                 26.1
#>  2    8479987 F                             724    93  62.0                 31.0
#>  3    8477939 F                            1064   113  81.3                 31.7
#>  4    8477934 F                            1186   149 113.                  35.8
#>  5    8478550 F                            1242   110  82.0                 28.0
#>  6    8480027 F                            1169   119  93.8                 25.2
#>  7    8478483 F                             878    87  66.1                 20.9
#>  8    8471685 F                             522    60  42.6                 17.4
#>  9    8481604 F                             965    98  76.4                 21.6
#> 10    8482259 F                             677    57  40.8                 16.2
#> # ℹ 3 more variables: talent <dbl>, talent_se <dbl>, talent_adjusted_xg <dbl>
```
