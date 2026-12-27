# **NHL faceoff value**

Each player's faceoff wins above what the zone, the skater counts and
home ice would give, and what those wins are worth. A port of
sportsdataverse-py's `nhl_faceoff_value()`.

The expectation is a logistic model of winning on the taker's zone,
strength (`even`, `pp` or `pk`) and home ice, fitted on the faceoffs in
`pbp` (0.5 for everyone below 20 rows). `faceoff_value` adds up wins
above it, each weighted by the zone's value after a faceoff (offensive
zone 1).

## Usage

``` r
nhl_faceoff_value(pbp)
```

## Arguments

- pbp:

  [`nhl_microstat_pbp()`](https://fastRhockey.sportsdataverse.org/reference/nhl_microstat_pbp.md)
  output.

## Value

A tibble, one row per player, in decreasing `faceoff_value`:

|                      |         |                                        |
|----------------------|---------|----------------------------------------|
| col_name             | type    | description                            |
| player_id            | integer | NHL player id.                         |
| faceoffs_taken       | integer | Faceoffs taken.                        |
| faceoffs_won         | integer | Faceoffs won.                          |
| fo_win_pct           | double  | Share won, 0 to 1.                     |
| fo_win_pct_above_exp | double  | Share won above the expected share.    |
| faceoff_value        | double  | Wins above expected, weighted by zone. |

## Details

sportsdataverse-py stops its fit at scikit-learn's tolerance; this one
is solved to rounding. On 60 games the two differ by at most 0.012 in
`faceoff_value`.

The weights are read from the `nhl_xg_models` release (downloaded once
and cached), as in the other microstat functions.

## See also

[`nhl_penalty_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_penalty_value.md),
[`nhl_expected_assists()`](https://fastRhockey.sportsdataverse.org/reference/nhl_expected_assists.md),
[`nhl_zone_transitions()`](https://fastRhockey.sportsdataverse.org/reference/nhl_zone_transitions.md).

## Examples

``` r
# \donttest{
  try(nhl_faceoff_value(nhl_microstat_pbp(2023020001:2023020005)))
#> # A tibble: 66 × 6
#>    player_id faceoffs_taken faceoffs_won fo_win_pct fo_win_pct_above_exp
#>        <int>          <int>        <int>      <dbl>                <dbl>
#>  1   8471215             13           10      0.769               0.208 
#>  2   8480355             11            8      0.727               0.276 
#>  3   8474564             17           12      0.706               0.147 
#>  4   8476925             13            8      0.615               0.181 
#>  5   8480018             17           11      0.647               0.206 
#>  6   8475768              5            4      0.8                 0.360 
#>  7   8476826             10            5      0.5                 0.0896
#>  8   8478403             13            8      0.615               0.0543
#>  9   8479996              7            5      0.714               0.275 
#> 10   8474189             10            8      0.8                 0.217 
#> # ℹ 56 more rows
#> # ℹ 1 more variable: faceoff_value <dbl>
# }
```
