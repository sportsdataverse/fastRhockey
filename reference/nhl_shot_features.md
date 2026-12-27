# **NHL shot features for the all-situations xG model**

The inputs of
[`nhl_shot_quality()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_quality.md):
one row per unblocked shot, with everything known before the puck left
the stick. A port of sportsdataverse-py's `nhl_shot_features()`.

Shootout attempts and penalty shots are left out. Line changes,
delayed-penalty rows and other rows that are not plays are skipped when
looking for the previous play, and a previous play never crosses a
period.

## Usage

``` r
nhl_shot_features(pbp, players = NULL)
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

A tibble, one row per shot: `game_id`, `event_id`, `season_end` and the
40 model inputs. An input the feed does not give is `NA`; the yes/no
inputs are 0 when unknown, except the shooter's two, and
`last_same_team` for the first play of a period, which are `NA`.

|  |  |  |
|----|----|----|
| col_name | type | description |
| game_id | integer | The game's id. |
| event_id | integer | Event id, unique within a game. |
| season_end | integer | Season as its end year. |
| distance | double | Feet from the shot to the middle of the net. |
| angle | double | Degrees off the line straight out from the net. |
| x_attack | double | Shot x with the attacked net at x = 89. |
| y_abs | double | Feet from the middle of the ice. |
| is_empty_net | double | 1 when the net was empty. |
| skaters_for | double | Skaters on the shooting team. |
| skaters_against | double | Skaters on the other team. |
| type\_\* | double | 1 for the shot's type (11 columns: `type_wrist`, `type_snap`, ...). |
| seconds_since_last | double | Seconds since the previous play. |
| distance_from_last | double | Feet from the previous play. |
| last_x_attack | double | Previous play's x in the same frame. |
| last_y_side | double | Previous play's y, positive on the side the shot came from. |
| last_same_team | double | 1 when the same team made the previous play. |
| puck_speed | double | Feet a second between the previous play and the shot. |
| angle_change | double | Degrees between the previous play and the shot, seen from the net. |
| own_rebound | double | 1 within three seconds of the same team's shot. |
| off_rush | double | 1 within four seconds of a play outside the zone. |
| last\_\* | double | 1 for the previous play's type (10 columns: `last_faceoff`, ...). |
| shooter_is_defence | double | 1 for a defender. |
| shooter_shoots_right | double | 1 for a right shot. |
| y_off_wing | double | Shot y, positive from the shooter's off wing. |

## See also

[`nhl_shot_quality()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_quality.md).

## Examples

``` r
# Downloads a season of play-by-play and its rosters.
try({
  pbp <- load_nhl_pbp_full(2026)
  pbp <- pbp[pbp$game_id %in% unique(pbp$game_id)[1:5], ]
  head(nhl_shot_features(pbp, load_nhl_rosters(2026)))
})
#> # A tibble: 6 × 43
#>      game_id event_id season_end distance angle x_attack y_abs is_empty_net
#>        <int>    <int>      <int>    <dbl> <dbl>    <dbl> <dbl>        <dbl>
#> 1 2025020001       21       2026     38.0  35.4       58    22            0
#> 2 2025020001       27       2026     59.1  18.7       33    19            0
#> 3 2025020001       30       2026     44.7  40.5       55    29            0
#> 4 2025020001       35       2026     63.3  31.4       35    33            0
#> 5 2025020001       53       2026     68.1  30.0       30    34            0
#> 6 2025020001       65       2026     41.8  42.1       58    28            0
#> # ℹ 35 more variables: skaters_for <dbl>, skaters_against <dbl>,
#> #   type_wrist <dbl>, type_snap <dbl>, type_slap <dbl>, type_backhand <dbl>,
#> #   type_wrap <dbl>, type_tip <dbl>, type_deflect <dbl>, type_poke <dbl>,
#> #   type_bat <dbl>, type_between <dbl>, type_cradle <dbl>,
#> #   seconds_since_last <dbl>, distance_from_last <dbl>, last_x_attack <dbl>,
#> #   last_y_side <dbl>, last_same_team <dbl>, puck_speed <dbl>,
#> #   angle_change <dbl>, own_rebound <dbl>, off_rush <dbl>, …
```
