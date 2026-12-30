# **NHL line and defense-pair ratings**

Forward lines and defense pairs: the expected goals for and against
while they were on the ice, and a rating that sums their members'
[`nhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_rapm.md)
and shrinks it toward the team's mean by time together. A port of
sportsdataverse-py's `nhl_unit_ratings()`.

Pass `players`. With the positions, a unit is the three forwards, or the
two defenders, a side has on the ice, credited with everything that
happened. Without them nobody's position is known, so a unit is any
three (or two) of the skaters on the ice, defenders among them, and each
interval's expected goals are split evenly over those combinations.

## Usage

``` r
nhl_unit_ratings(
  pbp,
  shifts,
  unit_type = "forward_line",
  min_toi = 20,
  players = NULL,
  strength_states = "5v5",
  xg_scored = FALSE,
  xg_model = NULL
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

- unit_type:

  `"forward_line"` (three skaters) or `"defense_pair"` (two).

- min_toi:

  Minutes together a unit needs to be listed.

- players:

  [`load_nhl_rosters()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_rosters.md)
  rows: positions and names. A skater they leave out is placed by who
  they played with at 5v5, with a warning that names them. The `"v2"`
  model also reads the shooters from them.

- strength_states:

  The `strength_state` values a unit's time, expected goals and members'
  ratings are read from; `NULL` uses every state (a power-play trio then
  outranks the best 5v5 line).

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

## Value

A tibble, one row per team and unit, in decreasing `unit_value`:

|  |  |  |
|----|----|----|
| col_name | type | description |
| team | character | Team abbreviation. |
| unit_ids | character | The members' ids, ascending, joined by `-`. |
| unit_players | character | Their last names in that order; the id where `players` has none. |
| toi_minutes | double | Minutes together. |
| on_ice_xgf | double | Expected goals for while on the ice. |
| on_ice_xga | double | Expected goals against while on the ice. |
| on_ice_xgf_pct | double | `on_ice_xgf` as a share of both. |
| summed_rapm | double | Sum of the members' `xg_rapm`. |
| unit_value | double | `summed_rapm` shrunk toward the mean of the team's listed units. |

## See also

[`nhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_rapm.md),
[`nhl_build_stints()`](https://fastRhockey.sportsdataverse.org/reference/nhl_build_stints.md),
and
[`load_nhl_unit_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_unit_ratings.md)
for the published seasons.

## Examples

``` r
# Downloads a season of play-by-play, shifts and rosters, and the shot models.
try({
  pbp <- load_nhl_pbp_full(2026)
  shifts <- load_nhl_shifts(2026)
  games <- unique(pbp$game_id)[1:60]
  head(nhl_unit_ratings(pbp[pbp$game_id %in% games, ],
                        shifts[shifts$game_id %in% games, ],
                        players = load_nhl_rosters(2026)))
})
#> # A tibble: 6 × 9
#>   team  unit_ids   unit_players toi_minutes on_ice_xgf on_ice_xga on_ice_xgf_pct
#>   <chr> <chr>      <chr>              <dbl>      <dbl>      <dbl>          <dbl>
#> 1 EDM   8477934-8… Draisaitl-M…        23.4       2.26      0.409          0.847
#> 2 CAR   8480830-8… Svechnikov-…        24.6       1.94      0.585          0.768
#> 3 MIN   8478864-8… Kaprizov-Bo…        37.2       1.94      1.05           0.649
#> 4 DET   8474141-8… Kane-DeBrin…        41.0       2.08      1.15           0.644
#> 5 CAR   8473533-8… Staal-Marti…        25.6       1.56      0.811          0.658
#> 6 PHI   8480220-8… Cates-Brink…        27.2       1.76      1.16           0.602
#> # ℹ 2 more variables: summed_rapm <dbl>, unit_value <dbl>
```
