# **Constant-personnel stints from NHL shift charts**

Folds
[`load_nhl_shifts()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_shifts.md)
line changes into contiguous intervals with the same skaters on the ice,
a port of sportsdataverse-py's `build_stints()`
(`sportsdataverse.nhl.nhl_rapm`). It is the input to
[`nhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_rapm.md).

Per game, each shift row's team (`event_team`, a full name) is matched
to the game's `home_abbr` / `away_abbr` from `scored`, and the `ids_on`
/ `ids_off` changes are applied in time order to a running on-ice set
per side. A new interval starts at every distinct `game_seconds` in the
shift chart; the last one ends one second after the game's last event.

## Usage

``` r
nhl_build_stints(shifts, scored, as_of = NULL)
```

## Arguments

- shifts:

  A frame shaped like
  [`load_nhl_shifts()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_shifts.md)
  output (`game_id`, `game_seconds`, `period`, `event_team`, `ids_on`,
  `ids_off`). A `team_abbr` column, when present, names each row's team
  directly.

- scored:

  A play-by-play frame with xG, shaped like
  [`load_nhl_pbp_full()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_full.md)
  after
  [`helper_nhl_calculate_xg()`](https://fastRhockey.sportsdataverse.org/reference/helper_nhl_calculate_xg.md):
  `game_id`, `game_seconds`, `home_abbr`, `away_abbr`,
  `event_team_abbr`, `xg`, `home_goalie_id`, `away_goalie_id`,
  `strength_state` and `event_type`.

- as_of:

  Optional `game_seconds` cutoff (the leakage boundary): events at or
  after it are dropped before any sum, intervals that start at or after
  it are dropped, and one that straddles it ends at it.

## Value

A tibble, one row per interval:

|  |  |  |
|----|----|----|
| col_name | type | description |
| game_id | integer | The game's id. |
| period | integer | Period of the shift-chart change that starts the interval. |
| start_s | integer | Interval start, in game seconds. |
| end_s | integer | Interval end, in game seconds. |
| duration | integer | `end_s - start_s`. |
| home_ids | list | Home skater ids on the ice (integer vectors, ascending; goalie removed). |
| away_ids | list | Away skater ids on the ice. |
| home_goalie | integer | Home goalie on the ice, from the events. |
| away_goalie | integer | Away goalie on the ice. |
| strength_state | character | Strength label from the events, such as `5v5`. |
| xgf_home | double | Home xG in the interval. |
| xgf_away | double | Away xG in the interval. |

## Details

These rules follow sportsdataverse-py exactly:

- A shot or goal at a change second counts for the interval that ends
  there (the players on the ice before the change). xG sums over
  `(start_s, end_s]` (the first interval also takes its own start
  second), while the goalies and `strength_state` come from the events
  in `[start_s, end_s)`, or from the xG window when that is empty.

- The goalies and `strength_state` are each column's most common value
  in the interval (the smallest on a tie). An interval with no event
  keeps the latest earlier event's values, unless a goalie that the
  game's events name came on or went off at its start (then they are
  `NA` until the next event), and its `strength_state` is `NA` when its
  skater counts match neither the label nor the interval that set it.

- Shift charts do not mark goalies, so `home_goalie` / `away_goalie`
  come from the events, or are the one goalie the chart has on that
  side. No goalie the game's events name stays in `home_ids` /
  `away_ids`.

- The play-by-play's own line-change rows (`event_type` `CHANGE`) are
  not read as events, unless `shifts` has a `team_abbr` column.

## See also

[`nhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_rapm.md).

## Examples

``` r
# Downloads a season of play-by-play, shifts and the xG models.
try({
  gid <- 2025020001
  pbp <- load_nhl_pbp_full(2026)
  shifts <- load_nhl_shifts(2026)
  scored <- helper_nhl_calculate_xg(pbp[pbp$game_id == gid, ])
  head(nhl_build_stints(shifts[shifts$game_id == gid, ], scored))
})
#> # A tibble: 6 × 12
#>      game_id period start_s end_s duration home_ids  away_ids  home_goalie
#>        <int>  <int>   <int> <int>    <int> <list>    <list>          <int>
#> 1 2025020001      1       0    34       34 <int [5]> <int [5]>     8475683
#> 2 2025020001      1      34    39        5 <int [5]> <int [5]>     8475683
#> 3 2025020001      1      39    57       18 <int [5]> <int [5]>     8475683
#> 4 2025020001      1      57    62        5 <int [5]> <int [5]>     8475683
#> 5 2025020001      1      62    65        3 <int [5]> <int [5]>     8475683
#> 6 2025020001      1      65    66        1 <int [5]> <int [5]>     8475683
#> # ℹ 4 more variables: away_goalie <int>, strength_state <chr>, xgf_home <dbl>,
#> #   xgf_away <dbl>
```
