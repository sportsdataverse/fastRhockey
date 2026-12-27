# **Arena-adjusted shot locations**

Shot distance and location with each arena's recording habit taken out.
NHL shot locations are entered by hand, and some buildings place shots
nearer the net than others: 1.5 feet in the average rink of 2009-10, 0.4
feet in 2025-26. A port of sportsdataverse-py's
`nhl_arena_adjusted_shots()` and `pwhl_arena_adjusted_shots()`.

The method is Schuckers and Curro's (2013): the distances recorded in a
team's home games are matched, quantile by quantile, to those in the
same team's road games, and the shot is moved along its own line to the
net. Each season is fitted on its own, and every rink's change is shrunk
by the share of the spread between rinks that chance explains, so a
season whose rinks agree is left almost alone.

## Usage

``` r
nhl_arena_adjusted_shots(pbp)

pwhl_arena_adjusted_shots(pbp)
```

## Arguments

- pbp:

  Plays of one or more whole seasons:
  [`load_nhl_pbp_full()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_full.md)
  rows for `nhl_arena_adjusted_shots()`,
  [`load_pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_pbp.md)
  rows for `pwhl_arena_adjusted_shots()`. A rink with fewer than 500
  offensive-zone shots, or a team with fewer on the road, is not
  changed.

## Value

A tibble, one row per unblocked shot with a location (on goal, in the
PWHL). Shots from outside the offensive zone or behind the goal line,
and those of the 2020 playoffs, keep their location. No shot is moved
past the boards.

|  |  |  |
|----|----|----|
| col_name | type | description |
| game_id | integer | The game's id. |
| event_id | integer | Event id, unique within a game; the one [`nhl_shot_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_value.md) or [`pwhl_shot_value()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_shot_value.md) gives the play. |
| distance | double | Feet to the middle of the goal line, as recorded. |
| arena_adjusted_distance | double | The same, corrected. |
| arena_adjusted_x | double | Corrected x, on the rink as `x_fixed` is. |
| arena_adjusted_y | double | Corrected y. |
| arena_adjusted_x_abs | double | `arena_adjusted_x` without its sign. |
| arena_adjusted_y_abs | double | `arena_adjusted_y` without its sign. |

## Examples

``` r
# Downloads a season of play-by-play.
try({
  shots <- nhl_arena_adjusted_shots(load_nhl_pbp_full(2012))
  summary(shots$arena_adjusted_distance - shots$distance)
})
#>     Min.  1st Qu.   Median     Mean  3rd Qu.     Max. 
#> -5.48767 -1.23678 -0.07709 -0.00099  0.85090 11.01020 
```
