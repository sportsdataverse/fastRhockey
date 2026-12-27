# **NHL goalie goals saved above expected (GSAx)**

Per-goalie goals saved above expected over the games in `pbp`, a port of
sportsdataverse-py's `nhl_goalie_gsax()`. Every unblocked attempt
(`SHOT`, `MISSED_SHOT`, `GOAL`) with an xG value is credited to the
defending team's on-ice goalie (the one the league names on the shot, in
`event_goalie_id`, when `pbp` has that column), then `gsax = xga - ga`,
where `xga` is the sum of the attempts' xG and `ga` the goals among
them. An attempt with no defending goalie (an empty net) counts for
nobody.

The shots are scored with
[`nhl_shot_quality()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_quality.md)
first, so any `xg` column already on `pbp` is replaced, as
sportsdataverse-py does. That needs the xgboost package and the
`nhl_xg_models` release (downloaded once and cached). `xg_model = "v1"`
scores with
[`helper_nhl_calculate_xg()`](https://fastRhockey.sportsdataverse.org/reference/helper_nhl_calculate_xg.md),
the model behind the published play-by-play's `xg`, and
`xg_scored = TRUE` keeps the `xg` that `pbp` carries, which needs
neither.

It stops when `pbp` is not a data frame or lacks a column listed under
`pbp`; sportsdataverse-py fails on those too, with polars' own error.

sportsdataverse-py's `league` and `model_dir` arguments are not ported:
this is the NHL function, and fastRhockey manages the model cache.

## Usage

``` r
nhl_goalie_gsax(
  pbp,
  shifts = NULL,
  xg_scored = FALSE,
  xg_model = NULL,
  players = NULL
)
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

- xg_scored:

  `TRUE` when `pbp` already carries the shot `xg` to use, such as the
  published play-by-play's: it is not scored again.

- xg_model:

  `"v1"` scores the shots with
  [`helper_nhl_calculate_xg()`](https://fastRhockey.sportsdataverse.org/reference/helper_nhl_calculate_xg.md),
  `"v2"` with
  [`nhl_shot_quality()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_quality.md).
  The league rates the values are measured against are that model's.
  `NULL` is `"v2"`, as in sportsdataverse-py; with `xg_scored = TRUE` it
  is read off `pbp`: `"v2"` when
  [`nhl_shot_quality()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_quality.md)
  scored it, else `"v1"` (the published play-by-play).

- players:

  [`load_nhl_rosters()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_rosters.md)
  rows for the `"v2"` model: the shooters' positions and shooting sides.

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
for the input,
[`nhl_shot_quality()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_quality.md)
for the xG model and
[`load_nhl_goalie_gsax()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_goalie_gsax.md)
for the published seasons.

## Examples

``` r
# Downloads a season of play-by-play and rosters, and the xG models.
try({
  pbp <- load_nhl_pbp_full(2026)
  pbp <- pbp[pbp$game_id %in% unique(pbp$game_id)[1:20], ]
  head(nhl_goalie_gsax(pbp, players = load_nhl_rosters(2026)))
})
#> # A tibble: 6 × 7
#>   player_id goalie           shots   xga    ga  gsax gsax_per_60
#>       <int> <chr>            <int> <dbl> <int> <dbl>       <dbl>
#> 1   8478048 Igor Shesterkin     91  4.35     1  3.35        1.68
#> 2   8480280 Jeremy Swayman      55  4.16     1  3.16        3.17
#> 3   8479406 Filip Gustavsson    43  2.79     0  2.79        2.80
#> 4   8475809 Scott Wedgewood     90  4.77     2  2.77        1.39
#> 5   8482487 Jakub Dobes         44  3.03     1  2.03        2.03
#> 6   8477424 Juuse Saros         51  2.92     1  1.92        1.92
```
