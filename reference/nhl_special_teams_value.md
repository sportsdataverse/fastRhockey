# **NHL power-play and penalty-kill value**

Per-skater share of power-play and penalty-kill value, in goals above or
below the league rate. A port of sportsdataverse-py's
`nhl_special_teams_value()`.

Each interval of
[`nhl_build_stints()`](https://fastRhockey.sportsdataverse.org/reference/nhl_build_stints.md)
with unequal skater counts is a power play for the side with more. The
unit's value is its expected goals above the league's power-play rate,
and the other side's is what it kept below it. Every skater on the ice
takes an equal share (a fifth on a 5v4 power play, a quarter on the
kill), so a unit's skaters add up to its value. A pulled goalie (`6v5`)
counts as a power play for the trailing team.

## Usage

``` r
nhl_special_teams_value(
  pbp,
  shifts,
  xg_scored = FALSE,
  xg_model = NULL,
  players = NULL
)
```

## Arguments

- pbp:

  A play-by-play frame shaped like
  [`load_nhl_pbp_full()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_full.md)
  output.

- shifts:

  The same games'
  [`load_nhl_shifts()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_shifts.md)
  rows.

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

A tibble, one row per skater, in decreasing `pp_value`:

|  |  |  |
|----|----|----|
| col_name | type | description |
| player_id | integer | The skater's NHL player id. |
| pp_toi_minutes | double | Minutes on the power play. |
| pk_toi_minutes | double | Minutes on the penalty kill. |
| pp_value | double | Share of the units' power-play goals above the league rate. |
| pk_value | double | Share of the units' goals against kept below the league rate. |

## See also

[`nhl_skater_war()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_war.md),
which adds these to the 5v5 ratings, and
[`load_nhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_special_teams_value.md)
for the published seasons.

## Examples

``` r
# Downloads a season of play-by-play, shifts and rosters, and the shot models.
try({
  pbp <- load_nhl_pbp_full(2026)
  shifts <- load_nhl_shifts(2026)
  games <- unique(pbp$game_id)[1:20]
  head(nhl_special_teams_value(pbp[pbp$game_id %in% games, ],
                               shifts[shifts$game_id %in% games, ],
                               players = load_nhl_rosters(2026)))
})
#> # A tibble: 6 × 5
#>   player_id pp_toi_minutes pk_toi_minutes pp_value pk_value
#>       <int>          <dbl>          <dbl>    <dbl>    <dbl>
#> 1   8477946           4.42           2.35    0.208   0.0242
#> 2   8474141           4.48           1.03    0.207   0.0172
#> 3   8479337           4.53           1.03    0.206   0.0172
#> 4   8471675           3.47           1.7     0.206  -0.0526
#> 5   8474578           3.42           2.23    0.204  -0.0567
#> 6   8471215           3.73           2.07    0.202  -0.0465
```
