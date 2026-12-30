# **NHL skater goals and wins above replacement**

Per-skater goals above replacement (GAR) and wins above replacement
(WAR), a port of sportsdataverse-py's `nhl_skater_war()`. It adds up, in
goals:

- 5v5 offense and defense: the
  [`nhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_rapm.md)
  rates at 5v5 above a replacement-level skater's, over the skater's 5v5
  minutes;

- power play and penalty kill:
  [`nhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_special_teams_value.md);

- penalties drawn less taken, and faceoffs won above half.

## Usage

``` r
nhl_skater_war(pbp, shifts, xg_scored = FALSE, xg_model = NULL, players = NULL)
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

A tibble, one row per skater, in decreasing `war`:

|  |  |  |
|----|----|----|
| col_name | type | description |
| player_id | integer | The skater's NHL player id. |
| ev_off | double | Goals from 5v5 offense above replacement. |
| ev_def | double | Goals from 5v5 defense above replacement. |
| pp | double | Goals on the power play above the league rate. |
| pk | double | Goals kept out on the penalty kill below the league rate. |
| pens | double | Goals from penalties drawn less taken. |
| faceoffs | double | Goals from faceoffs won above half. |
| gar | double | The sum of the six. |
| war | double | `gar` divided by the goals a win is worth. |

## Details

The replacement level, the league rates, the goals per win and the
penalty and faceoff weights are sportsdataverse-py's fitted constants
for each shot model. They come with the package, because a replacement
level only means something beside ratings fitted at the same penalties.

Read `ev_off` and `ev_def` as a sum. The ridge pulls defense in so far
that the average skater and the replacement pool are within 0.01
expected goals per 60 of each other, and `ev_def` alone adds up to less
than zero over a league.

Ratings from a few games are mostly the ridge's prior: use a season.

## See also

[`nhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_rapm.md),
[`nhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_special_teams_value.md),
[`nhl_goalie_gsax()`](https://fastRhockey.sportsdataverse.org/reference/nhl_goalie_gsax.md)
for goalies, and
[`load_nhl_skater_war()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_war.md)
for the published seasons.

## Examples

``` r
# Downloads a season of play-by-play, shifts and rosters, and the shot models.
try({
  war <- nhl_skater_war(load_nhl_pbp_full(2026), load_nhl_shifts(2026),
                        players = load_nhl_rosters(2026))
  head(war)
})
#> # A tibble: 6 × 9
#>   player_id ev_off  ev_def    pp    pk  pens faceoffs   gar   war
#>       <int>  <dbl>   <dbl> <dbl> <dbl> <dbl>    <dbl> <dbl> <dbl>
#> 1   8477492  20.0  -1.30    3.17 1.03   1.98     0.41  25.2  4.15
#> 2   8478402  13.8  -3.31    4.45 1.08   5.94    -0.1   21.9  3.60
#> 3   8480800  10.3   1.84    2.71 1.57   3.42     0     19.9  3.26
#> 4   8483457  12.7   0.0806  2.72 1.96   0.9      0     18.4  3.03
#> 5   8478403   9.31  3.05    3.34 0.683  1.62    -0.85  17.2  2.82
#> 6   8480018   4.34  4.59    3.81 2.11   0.18     0.26  15.3  2.51
```
