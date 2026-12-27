# **PWHL expected goals**

Expected goals for every PWHL shot on goal, from the league's own shots:
a logistic regression on distance and angle, the shot type, the
strength, rebounds, an empty net and the play before. Ports of
sportsdataverse-py's `pwhl_shot_xg()` and `fit_pwhl_coord_xg()`.

`pwhl_fit_shot_xg()` fits the model and `pwhl_shot_xg()` scores with it.
The NHL's models run about a third low on PWHL shots, so every PWHL
function here scores with this one. Fitted on 2024-25 and scored on
2025-26 (7,438 shots) it had an AUC of 0.746.

## Usage

``` r
pwhl_shot_xg(pbp, xg_model = NULL)

pwhl_fit_shot_xg(pbp, calibrate = TRUE)
```

## Arguments

- pbp:

  [`load_pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_pbp.md)
  output, whole games: what came before a shot is read from the other
  plays.

- xg_model:

  A model from `pwhl_fit_shot_xg()`. `NULL` fits one on `pbp`, whose own
  goals then shape its `xg`; for a backtest, or for a few games, pass
  one fitted on earlier seasons.

- calibrate:

  Give even strength, power plays and short-handed shots a recalibration
  of their own, where a strength has 200 shots.

## Value

`pwhl_shot_xg()`: a tibble, one row per shot on goal, in `pbp`'s order.
A penalty shot is its own event in the feed and has no row.

|                |           |                                               |
|----------------|-----------|-----------------------------------------------|
| col_name       | type      | description                                   |
| game_id        | integer   | The game's id.                                |
| game_season    | integer   | Calendar year of the game.                    |
| game_date      | character | Game date.                                    |
| team_id        | integer   | The shooting team's id.                       |
| player_id      | integer   | The shooter's id.                             |
| goalie_id      | integer   | The goalie's id.                              |
| period_of_game | character | Period: `1`, `2`, `3`, `OT1`, ...             |
| sec_from_start | integer   | Seconds since the game began.                 |
| clock          | character | Time on the clock.                            |
| x_coord        | double    | Shot x, feet.                                 |
| y_coord        | double    | Shot y, feet.                                 |
| shot_distance  | double    | Feet to the net.                              |
| shot_angle     | double    | Degrees off the line straight out from it.    |
| event_type     | character | Shot type.                                    |
| shot_quality   | character | The league's own quality label.               |
| power_play     | integer   | 1 on the power play, by the feed.             |
| short_handed   | character | `1` short-handed, by the feed.                |
| empty_net      | character | `1` into an empty net; known for goals only.  |
| penalty_shot   | character | `1` for a penalty shot; known for goals only. |
| goal           | logical   | Scored.                                       |
| xg             | double    | Expected goals.                               |

`pwhl_fit_shot_xg()`: an object of class `pwhl_shot_xg_model` to pass as
`xg_model`: a list of the coefficients (`beta`, the intercept first),
the `features` they go with, the goal `rate` used for a shot without a
location, and the `calibration` of each strength.

## Details

The coefficients carry scikit-learn's default L2 penalty and are solved
to rounding. sportsdataverse-py's solver stops a little earlier, so its
`xg` differs in about the third decimal.

The skaters are counted from the penalties, the goals that end them and
the goalie changes, not from the feed's strength, which lacks a skater
on about a tenth of the shots. Fewer than 200 shots give a constant
rate.

## See also

[`load_pwhl_xg_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_xg_pbp.md)
for the published values, scored by one model for every season.

## Examples

``` r
# Downloads two seasons of play-by-play.
try({
  model <- pwhl_fit_shot_xg(load_pwhl_pbp(2025))
  shots <- pwhl_shot_xg(load_pwhl_pbp(2026), xg_model = model)
  mean(shots$goal) / mean(shots$xg)
})
#> [1] 0.8870046
```
