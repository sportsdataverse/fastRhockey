# **How long both sides had been out at each NHL shot**

One row per shot: how long the shooter and both groups of skaters had
been on the ice, and how long their penalties had left. A port of
sportsdataverse-py's `nhl_shot_shift_context()`.

Describe with these, don't predict with them. The league edits its shift
charts after goals, so who is listed at a goal, and since when, already
depends on the goal. For that reason no expected-goals model here reads
them.

## Usage

``` r
nhl_shot_shift_context(pbp, shots, positions, shifts = NULL)
```

## Arguments

- pbp:

  The
  [`load_nhl_pbp_full()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_full.md)-shaped
  frame `shots` came from, line changes included.

- shots:

  [`nhl_shot_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_value.md)
  output for the same games.

- positions:

  A frame with `player_id` and `position` or `position_code`, such as
  [`load_nhl_rosters()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_rosters.md).
  A skater it leaves out is placed by who they played with, with a
  warning that names them.

- shifts:

  Line changes as `game_id`, `game_seconds`, `team_abbr`, `ids_on` and
  `ids_off`, for plays that carry none of their own.

## Value

A tibble, one row per shot of `shots` in a game with line changes. Times
are `NA` where the chart names nobody.

|  |  |  |
|----|----|----|
| col_name | type | description |
| game_id | integer | The game's id. |
| event_id | integer | Event id, unique within a game. |
| shooter_time_on_ice | integer | Seconds since the shooter came on. |
| time_since_faceoff | integer | Seconds since the last faceoff. |
| for_forwards, for_defence, against_forwards, against_defence | integer | Skaters of each kind on the ice. |
| for\_time_on_ice, against\_time_on_ice | double | The `average`, `max` and `min` over the side's skaters, all together and for `forwards` and `defence` apart. |
| \*\_since_faceoff | double | The same counted from the last faceoff. |
| for_penalty_length, for_penalty_time_left | integer | Seconds of the penalty the shooting side is serving that ends first, and what is left of it; 0 when it serves none. |
| against_penalty_length, against_penalty_time_left | integer | The other side's. |
| rest_difference | double | The shooting side's average since the faceoff less the other side's: below zero, the defense is the more tired. |
| change_difference | integer | The two sides' freshest skaters compared the same way. |

## Details

Times are seconds since the player came on. The `*_since_faceoff` twin
of each counts from the last faceoff when that is later: a player who
took a breather through a whistle is fresher than their shift says.

A power-play goal ends a minor. Equal penalties called together cancel,
except a lone minor each with nobody else in the box, which is played
four a side and which no goal ends. Two minutes against a double minor
leave two. A player's second penalty waits for the first, a team's third
for a place in the box, and misconducts don't count.

## See also

[`nhl_shot_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_value.md).

## Examples

``` r
# Downloads a season of play-by-play and its rosters.
try({
  pbp <- load_nhl_pbp_full(2026)
  pbp <- pbp[pbp$game_id %in% unique(pbp$game_id)[1:20], ]
  nhl_shot_shift_context(pbp, nhl_shot_value(pbp, xg_scored = TRUE), load_nhl_rosters(2026))
})
#> # A tibble: 2,339 × 51
#>       game_id event_id shooter_time_on_ice time_since_faceoff for_forwards
#>         <int>    <int>               <int>              <int>        <int>
#>  1 2025020001        4                  22                 22            3
#>  2 2025020001       17                   8                 39            3
#>  3 2025020001       21                  10                  1            3
#>  4 2025020001       27                  33                  3            3
#>  5 2025020001       30                  29                  8            3
#>  6 2025020001       35                  16                 16            3
#>  7 2025020001       36                  22                 22            3
#>  8 2025020001       53                  24                 13            3
#>  9 2025020001       64                  28                 52            3
#> 10 2025020001       65                   5                 55            3
#> # ℹ 2,329 more rows
#> # ℹ 46 more variables: for_defence <int>, against_forwards <int>,
#> #   against_defence <int>, for_average_time_on_ice <dbl>,
#> #   for_max_time_on_ice <int>, for_min_time_on_ice <int>,
#> #   for_forwards_average_time_on_ice <dbl>, for_forwards_max_time_on_ice <int>,
#> #   for_forwards_min_time_on_ice <int>, for_defence_average_time_on_ice <dbl>,
#> #   for_defence_max_time_on_ice <int>, for_defence_min_time_on_ice <int>, …
```
