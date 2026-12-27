# **NHL shot values**

One row per shot attempt with the columns public hockey analysis builds
on expected goals: flurry- and score-adjusted xG, danger, rebounds and
what became of the puck. A port of sportsdataverse-py's
`nhl_shot_value()`; every fitted number is that package's, from its own
play-by-play.

## Usage

``` r
nhl_shot_value(pbp, xg_scored = FALSE, xg_model = NULL, players = NULL)
```

## Arguments

- pbp:

  A play-by-play frame shaped like
  [`load_nhl_pbp_full()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_full.md)
  output, in file order and whole games. Pass every row, line changes
  included: `outcome` reads them.

- xg_scored:

  `TRUE` when `pbp` already carries the shot `xg` to use, such as the
  published play-by-play's.

- xg_model:

  `"v1"` scores the shots with
  [`helper_nhl_calculate_xg()`](https://fastRhockey.sportsdataverse.org/reference/helper_nhl_calculate_xg.md),
  `"v2"` (what `NULL` means) with
  [`nhl_shot_quality()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_quality.md).

- players:

  [`load_nhl_rosters()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_rosters.md)
  rows for the `"v2"` model: the shooters' positions and shooting sides.

## Value

A tibble, one row per attempt, in file order:

|  |  |  |
|----|----|----|
| col_name | type | description |
| game_id | integer | The game's id. |
| event_id | integer | Event id, unique within a game. |
| season | integer | Season, both years (20252026). |
| period | integer | Period number. |
| period_type | character | `REGULAR` or `OVERTIME`. |
| game_seconds | integer | Seconds played. |
| event_type | character | `SHOT`, `MISSED_SHOT`, `GOAL` or `BLOCKED_SHOT`. |
| team_abbr | character | The shooting team. |
| opponent_abbr | character | The other team. |
| is_home | logical | The home team shot. |
| shooter_id | integer | The shooter's player id. |
| goalie_id | integer | The goalie in the other net. |
| strength_state | character | Skaters, the shooting team's first. |
| empty_net | logical | The net was empty. |
| score_diff | integer | The shooting team's lead before the shot. |
| is_unblocked | logical | Not blocked. |
| is_on_goal | logical | A save or a goal. |
| is_goal | logical | A goal. |
| xg | double | Expected goals; `NA` for a blocked shot. |
| danger | character | `low` below 8% xG, `high` from 20%, `medium` between. |
| is_rebound | logical | Within three seconds of the same team's shot, with no play between. |
| outcome | character | `goal`, `rebound`, `frozen`, `stopped` (any other whistle within three seconds, or the period ends), `in_zone` (next play in the same end, no line change) or `out_of_zone`. |
| seconds_until_next_event | integer | Seconds to the next play or the end of the period. |
| flurry_id | integer | The flurry's number in the frame. |
| flurry_adjusted_xg | double | Chance this shot scores and nothing earlier in the flurry did. |
| attempt_weight | double | Score and venue weight of an attempt. |
| unblocked_weight | double | Score and venue weight of an unblocked attempt. |
| score_venue_adjusted_xg | double | `xg` with its score and venue weight. |
| flurry_score_venue_adjusted_xg | double | `flurry_adjusted_xg` with that weight. |
| x_rebound to x_on_goal | double | [`nhl_shot_quality()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_quality.md)'s six outcome chances, `NA` when another model scored the shots. |
| created_xg | double | Expected goals credited to whoever made the chance; `NA` without the outcome chances. |
| score_venue_adjusted_created_xg | double | `created_xg` with the score and venue weight. |
| flurry_score_venue_adjusted_created_xg | double | The same, flurry-adjusted. |
| rebound_xg_generated | double | xG of the rebound the shot left; 0 when it left none. |

## Details

- `flurry_adjusted_xg` is the chance that this shot scores *and* nothing
  earlier in the same flurry did. Three rebounds in a row can score
  once, so their plain xG overstates the sequence.

- `attempt_weight`, `unblocked_weight` and `score_venue_adjusted_xg`
  correct 5v5 shots for score and venue: trailing teams and home teams
  shoot more, whoever they are. Other strengths and empty nets keep a
  weight of 1.

- `created_xg` credits the player who earns a rebound instead of the one
  who taps it in: a rebound shot counts 0, and every shot adds its
  chance of a rebound times what the average rebound is worth.

Shootouts are left out. A penalty shot is its own flurry and never a
rebound. A blocked shot has no xG and only the attempt columns.

## See also

[`nhl_shot_value_summary()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_value_summary.md)
sums these rows,
[`nhl_skater_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_games.md)
and
[`nhl_team_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_team_games.md)
by who was on the ice;
[`nhl_shooting_talent()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shooting_talent.md)
and
[`nhl_deserve_to_win()`](https://fastRhockey.sportsdataverse.org/reference/nhl_deserve_to_win.md)
read them.

## Examples

``` r
# Downloads a season of play-by-play.
try({
  shots <- nhl_shot_value(load_nhl_pbp_full(2026), xg_scored = TRUE)
  aggregate(flurry_adjusted_xg ~ team_abbr, shots, sum)
})
#>    team_abbr flurry_adjusted_xg
#> 1        ANA           300.8356
#> 2        BOS           246.1295
#> 3        BUF           295.8282
#> 4        CAR           357.1161
#> 5        CBJ           244.7958
#> 6        CGY           213.8834
#> 7        CHI           210.5260
#> 8        COL           327.7640
#> 9        DAL           264.4718
#> 10       DET           248.6747
#> 11       EDM           284.5616
#> 12       FLA           243.7275
#> 13       LAK           235.4561
#> 14       MIN           277.3497
#> 15       MTL           314.0526
#> 16       NJD           247.4422
#> 17       NSH           235.3061
#> 18       NYI           237.4384
#> 19       NYR           217.9499
#> 20       OTT           278.2475
#> 21       PHI           264.3183
#> 22       PIT           273.1343
#> 23       SEA           216.4525
#> 24       SJS           224.1445
#> 25       STL           223.2846
#> 26       TBL           286.6884
#> 27       TOR           228.2930
#> 28       UTA           261.9296
#> 29       VAN           218.1606
#> 30       VGK           325.4810
#> 31       WPG           228.1104
#> 32       WSH           255.3576
```
