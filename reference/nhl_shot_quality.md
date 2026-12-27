# **NHL all-situations expected goals and shot outcomes**

Scores every unblocked shot that has a location: the chance it scores,
and the chance of each thing that can happen when it does not. A port of
sportsdataverse-py's `nhl_shot_quality()`, the shot model its
player-impact functions use by default. `xg` and the five outcome
chances add to 1.

Beside
[`helper_nhl_calculate_xg()`](https://fastRhockey.sportsdataverse.org/reference/helper_nhl_calculate_xg.md),
the first model: this is one model for every strength, told the skater
counts, whether the net is empty, the shooter's position and shooting
side, and the previous play's place and time. Seasons to 2022-23 and
seasons from 2023-24 have their own fit.

Needs the xgboost package (3.1.0 or newer) and the `xg_v2` files of the
`nhl_xg_models` release (about 11 MB, downloaded once, checked against
the release manifest and cached). It stops when either is missing.

## Usage

``` r
nhl_shot_quality(pbp, players = NULL)
```

## Arguments

- pbp:

  A play-by-play frame shaped like
  [`load_nhl_pbp_full()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_full.md)
  output, in event order.

- players:

  Optional: one row or more per player with `player_id`, `position_code`
  and `shoots_catches`, such as
  [`load_nhl_rosters()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_rosters.md).
  Without it, or for a player it does not list, the three shooter inputs
  are `NA` and the models use the branch they learned for an unknown
  shooter.

## Value

`pbp` as a tibble in its own row order with these columns added,
replacing any it carried. They are `NA` on rows that are not unblocked
shots, on shootout attempts and on shots without a location. A penalty
shot gets the constant chance that one scores, no `x_on_goal`, and the
rest in `x_stopped`, because play stops after it.

|  |  |  |
|----|----|----|
| col_name | type | description |
| xg | double | Chance the shot scores. |
| x_rebound | double | Chance of a rebound shot by the same team within three seconds. |
| x_frozen | double | Chance the goalie covers it. |
| x_stopped | double | Chance of another whistle within three seconds. |
| x_in_zone | double | Chance play goes on in the attacking zone. |
| x_out_of_zone | double | Chance play goes on outside it. |
| x_on_goal | double | Chance the shot is on goal. |

## See also

[`nhl_shot_features()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_features.md)
for the inputs.

## Examples

``` r
# Downloads a season of play-by-play, its rosters and the shot models.
try({
  pbp <- load_nhl_pbp_full(2026)
  pbp <- pbp[pbp$game_id %in% unique(pbp$game_id)[1:5], ]
  shots <- nhl_shot_quality(pbp, load_nhl_rosters(2026))
  aggregate(xg ~ event_team_abbr, shots, sum)
})
#>    event_team_abbr       xg
#> 1              BOS 2.150352
#> 2              CHI 1.988757
#> 3              COL 1.715663
#> 4              FLA 3.895076
#> 5              LAK 2.457316
#> 6              MTL 3.185151
#> 7              NYR 1.697227
#> 8              PIT 3.648269
#> 9              TOR 3.555026
#> 10             WSH 4.161245
```
