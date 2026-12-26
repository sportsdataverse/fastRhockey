# **NHL skater xG RAPM**

Per-skater regularized adjusted plus-minus on expected goals, per 60
minutes, a port of sportsdataverse-py's `nhl_skater_rapm()`. Each stint
from
[`nhl_build_stints()`](https://fastRhockey.sportsdataverse.org/reference/nhl_build_stints.md)
gives two rows, one per attacking team, whose response is that team's xG
per 60 in the stint, weighted by its length. The features are `+1` for
each attacking skater (offense), `+1` for each defending skater
(defense), a home indicator and an intercept. The weighted ridge solves
`(X'WX + lambda * I) beta = X'Wy` exactly, every coefficient (the home
and intercept terms included) penalized.

Without `lam`, lambda is chosen from `lambda_grid` by cross-validation
that holds out whole games: a row's fold is
`(dense rank of its game_id - 1) mod k`, `k = min(5, games)`. With one
game the stint is the unit instead. The first lambda with the smallest
weighted out-of-fold squared error wins. No random numbers are used.

## Usage

``` r
nhl_skater_rapm(
  pbp,
  shifts,
  lam = NULL,
  as_of = NULL,
  strength_states = NULL,
  lambda_grid = c(100, 1000, 5000, 10000, 20000, 40000, 80000)
)
```

## Arguments

- pbp:

  A play-by-play frame shaped like
  [`load_nhl_pbp_full()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_full.md)
  output. Its shots are rescored with
  [`helper_nhl_calculate_xg()`](https://fastRhockey.sportsdataverse.org/reference/helper_nhl_calculate_xg.md)
  (needs xgboost and the `nhl_xg_models` release).

- shifts:

  The same games'
  [`load_nhl_shifts()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_shifts.md)
  rows.

- lam:

  Optional ridge penalty; `NULL` selects it by cross-validation.

- as_of:

  Optional `game_seconds` cutoff, passed to
  [`nhl_build_stints()`](https://fastRhockey.sportsdataverse.org/reference/nhl_build_stints.md).

- strength_states:

  Optional strength labels to keep (for example `"5v5"`); stints with
  another or no label are dropped before the fit.

- lambda_grid:

  Candidate penalties for the cross-validation, in order. The default is
  sportsdataverse-py's NHL grid. A full season at 5v5 picks 40000
  (2025-26). Not used when `lam` is given.

## Value

A tibble, one row per skater, by `player_id`:

|  |  |  |
|----|----|----|
| col_name | type | description |
| player_id | integer | The skater's NHL player id. |
| xg_rapm_off | double | Offensive coefficient: xG for per 60 above average. |
| xg_rapm_def | double | Defensive coefficient, signed so that positive is suppression (xG against per 60 below average). |
| xg_rapm | double | `xg_rapm_off + xg_rapm_def`. |
| toi_minutes | double | Minutes in the stints the fit saw. |

## See also

[`nhl_build_stints()`](https://fastRhockey.sportsdataverse.org/reference/nhl_build_stints.md).

## Examples

``` r
# Downloads a season of play-by-play, shifts and the xG models.
try({
  pbp <- load_nhl_pbp_full(2026)
  shifts <- load_nhl_shifts(2026)
  games <- unique(pbp$game_id)[1:20]
  rapm <- nhl_skater_rapm(pbp[pbp$game_id %in% games, ],
                          shifts[shifts$game_id %in% games, ])
  head(rapm[order(-rapm$xg_rapm), ])
})
#> # A tibble: 6 × 5
#>   player_id xg_rapm_off xg_rapm_def xg_rapm toi_minutes
#>       <int>       <dbl>       <dbl>   <dbl>       <dbl>
#> 1   8478445       0.433      0.238    0.670        21.0
#> 2   8471215       0.595     -0.0511   0.544        34.6
#> 3   8471724       0.454      0.0871   0.541        48.0
#> 4   8482737       0.333      0.181    0.514        28.4
#> 5   8478402       0.366      0.145    0.511        26.4
#> 6   8477934       0.363      0.145    0.508        24.7
```
