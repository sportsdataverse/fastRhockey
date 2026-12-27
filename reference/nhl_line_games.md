# **NHL line and pair games**

Forward trios and defense pairs at 5v5: ice time together, and shots and
box-score counts for and against, per game. A port of
sportsdataverse-py's `nhl_line_games()`.

A line is exactly three forwards (or two defenders) on the ice together
with both teams at five skaters and both goalies in; seconds with four
forwards and one defender belong to no line. Sum over `game_id` for a
season.
[`nhl_unit_ratings()`](https://fastRhockey.sportsdataverse.org/reference/nhl_unit_ratings.md)
rates the same lines from their players' ratings; these are the plain
totals.

## Usage

``` r
nhl_line_games(pbp, shots, positions, shifts = NULL)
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

A tibble, one row per line and game, most ice time first. Every line
that shared a second has a row.

|  |  |  |
|----|----|----|
| col_name | type | description |
| season | integer | Season, both years (20252026). |
| game_id | integer | The game's id. |
| team_abbr | character | The line's team. |
| opponent_abbr | character | The other team. |
| is_home | logical | The line's team is at home. |
| line_type | character | `line` (three forwards) or `pair` (two defenders). |
| unit_ids | character | The players' ids, ascending, joined by `-`. |
| ice_time | integer | Seconds together. |
| ice_time_rank | integer | 1 for the team's most used line (or pair) of the game. |
| on_for\_*, on_against\_* | double | [`nhl_shot_value_summary()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_value_summary.md) of both teams' shots while the line was on. |
| on_for_hits to on_against_penalty_minutes | integer | Each side's hits, takeaways, giveaways, faceoffs won, blocks and penalties. |

## Examples

``` r
# Downloads a season of play-by-play and its rosters.
try({
  pbp <- load_nhl_pbp_full(2026)
  pbp <- pbp[pbp$game_id %in% unique(pbp$game_id)[1:20], ]
  head(nhl_line_games(pbp, nhl_shot_value(pbp, xg_scored = TRUE), load_nhl_rosters(2026)))
})
#> # A tibble: 6 × 99
#>     season   game_id team_abbr opponent_abbr is_home line_type unit_ids ice_time
#>      <int>     <int> <chr>     <chr>         <lgl>   <chr>     <chr>       <int>
#> 1 20252026    2.03e9 MIN       STL           FALSE   pair      8478136…     1114
#> 2 20252026    2.03e9 DET       MTL           TRUE    pair      8482762…     1087
#> 3 20252026    2.03e9 TOR       MTL           TRUE    pair      8475690…     1054
#> 4 20252026    2.03e9 LAK       VGK           FALSE   pair      8474563…     1051
#> 5 20252026    2.03e9 FLA       CHI           TRUE    pair      8477495…     1032
#> 6 20252026    2.03e9 FLA       CHI           TRUE    pair      8477932…     1023
#> # ℹ 91 more variables: ice_time_rank <int>, on_for_shot_attempts <int>,
#> #   on_for_unblocked_attempts <int>, on_for_shots_on_goal <int>,
#> #   on_for_goals <int>, on_for_xg <dbl>, on_for_flurry_adjusted_xg <dbl>,
#> #   on_for_score_venue_adjusted_xg <dbl>,
#> #   on_for_flurry_score_venue_adjusted_xg <dbl>,
#> #   on_for_score_venue_adjusted_attempts <dbl>,
#> #   on_for_score_venue_adjusted_unblocked <dbl>, on_for_rebound_shots <int>, …
```
