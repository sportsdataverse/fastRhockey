# **NHL goalie goals saved above expected (GSAx)**

Per-goalie goals saved above expected over the games in `pbp`, a port of
sportsdataverse-py's `nhl_goalie_gsax()`. Every unblocked attempt
(`SHOT`, `MISSED_SHOT`, `GOAL`) with an xG value is credited to the
defending team's on-ice goalie, then `gsax = xga - ga`, where `xga` is
the sum of the attempts' xG and `ga` the goals among them. An attempt
with no defending goalie (an empty net) counts for nobody.

The shots are rescored with
[`helper_nhl_calculate_xg()`](https://fastRhockey.sportsdataverse.org/reference/helper_nhl_calculate_xg.md)
first, so any `xg` column already on `pbp` is replaced, as
sportsdataverse-py does. That needs the xgboost package and the
`nhl_xg_models` release (downloaded once and cached). Without xgboost
every `xg` is `NA`, so the result is empty (the helper warns once per
session). When the models cannot be downloaded and none are cached, it
stops with the helper's error.

It stops when `pbp` is not a data frame or lacks a column listed under
`pbp`; sportsdataverse-py fails on those too, with polars' own error.

sportsdataverse-py's `league` and `model_dir` arguments are not ported:
this is the NHL function, and the model cache is managed by
[`refresh_xg_models()`](https://fastRhockey.sportsdataverse.org/reference/refresh_xg_models.md).

## Usage

``` r
nhl_goalie_gsax(pbp, shifts = NULL)
```

## Arguments

- pbp:

  A play-by-play frame shaped like
  [`load_nhl_pbp_full()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_full.md)
  output: it needs `game_id`, `event_id`, `event_type`,
  `event_team_abbr`, `home_abbr`, `home_goalie_id`, `away_goalie_id`,
  `home_goalie`, `away_goalie` and `game_seconds`, plus the columns the
  xG model reads.

- shifts:

  Accepted for the same signature as the other player-impact functions
  and sportsdataverse-py; not used.

## Value

A tibble, one row per goalie:

|  |  |  |
|----|----|----|
| col_name | type | description |
| player_id | integer | The goalie's NHL player id. |
| goalie | character | The goalie's name. |
| shots | integer | Unblocked attempts with xG faced. |
| xga | double | Expected goals against: the sum of those attempts' xG. |
| ga | integer | Goals against among them. |
| gsax | double | Goals saved above expected, `xga - ga`. |
| gsax_per_60 | double | `gsax` per 60 minutes of the time on ice in Details. |

## Details

Time on ice is the span between a goalie's first and last event in each
game (`max(game_seconds) - min(game_seconds)` over the rows that list
them as the home or away goalie), summed over games. It is not
shift-chart TOI: time pulled for the extra attacker between a goalie's
first and last events counts, and time after their last event does not.
`gsax_per_60` is `NA` when that span is 0.

Rows come back in decreasing `gsax` (a `NaN`, from a `NaN` xG, first),
ties by `player_id`. A goalie whose name is spelled two ways in `pbp`
gets one row per spelling, as in sportsdataverse-py.

## See also

[`load_nhl_pbp_full()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_full.md)
for the input and
[`helper_nhl_calculate_xg()`](https://fastRhockey.sportsdataverse.org/reference/helper_nhl_calculate_xg.md)
for the xG model.

## Examples

``` r
# Downloads a season of play-by-play and the xG models.
try({
  pbp <- load_nhl_pbp_full(2026)
  pbp <- pbp[pbp$game_id %in% unique(pbp$game_id)[1:20], ]
  head(nhl_goalie_gsax(pbp))
})
#> # A tibble: 6 × 7
#>   player_id goalie           shots   xga    ga  gsax gsax_per_60
#>       <int> <chr>            <int> <dbl> <int> <dbl>       <dbl>
#> 1   8478048 Igor Shesterkin     90  4.63     1  3.63       0.878
#> 2   8480280 Jeremy Swayman      55  4.07     1  3.07       0.951
#> 3   8475809 Scott Wedgewood     89  4.87     2  2.87       0.684
#> 4   8479406 Filip Gustavsson    43  2.76     0  2.76       0.879
#> 5   8482487 Jakub Dobes         44  3.03     1  2.03       0.590
#> 6   8477424 Juuse Saros         51  2.73     1  1.73       0.546
```
