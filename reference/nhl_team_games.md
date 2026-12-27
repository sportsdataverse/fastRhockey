# **NHL team games**

One row per team, game and situation: time played, every
[`nhl_shot_value_summary()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_value_summary.md)
column for and against, and the box counts both ways. A port of
sportsdataverse-py's `nhl_team_games()`.

## Usage

``` r
nhl_team_games(pbp, shots, shifts = NULL)
```

## Arguments

- pbp:

  The
  [`load_nhl_pbp_full()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_full.md)-shaped
  frame `shots` came from, line changes included.

- shots:

  [`nhl_shot_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_value.md)
  output for the same games.

- shifts:

  Line changes as `game_id`, `game_seconds`, `team_abbr`, `ids_on` and
  `ids_off`, for plays that carry none of their own.

## Value

A tibble, five rows per team and game, zeros where a situation never
came up. Games without line changes are absent.

|  |  |  |
|----|----|----|
| col_name | type | description |
| season | integer | Season, both years (20252026). |
| game_id | integer | The game's id. |
| team_abbr | character | The team. |
| opponent_abbr | character | The other team. |
| is_home | logical | The team is at home. |
| situation | character | `all`, `5v5`, `5v4`, `4v5` or `other`. |
| ice_time | integer | Seconds played in it. |
| attempt_share, unblocked_share, goal_share, xg_share | double | The team's part of both teams' total. Work it out again after summing games. |
| for\_*, against\_* | double | [`nhl_shot_value_summary()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_value_summary.md) of the team's shots and the opponent's. |
| for_hits to against_penalty_minutes | integer | Each side's hits, takeaways, giveaways (in the defensive zone too), faceoffs won, blocks, penalties and penalty minutes. |

## Details

`situation` is read from the team's side as in
[`nhl_skater_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_games.md):
`all`, `5v5`, `5v4` (this team on the power play), `4v5` or `other`. The
four add up to `all`. A bench penalty counts here though no player took
it.

## See also

[`nhl_goalie_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_goalie_games.md),
[`nhl_skater_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_games.md).

## Examples

``` r
# Downloads a season of play-by-play.
try({
  pbp <- load_nhl_pbp_full(2026)
  pbp <- pbp[pbp$game_id %in% unique(pbp$game_id)[1:20], ]
  teams <- nhl_team_games(pbp, nhl_shot_value(pbp, xg_scored = TRUE))
  teams[teams$situation == "5v5", c("team_abbr", "ice_time", "for_xg", "against_xg")]
})
#> # A tibble: 40 × 4
#>    team_abbr ice_time for_xg against_xg
#>    <chr>        <int>  <dbl>      <dbl>
#>  1 CHI           2962   1.55       2.89
#>  2 FLA           2962   2.89       1.55
#>  3 PIT           3217   2.09       1.46
#>  4 NYR           3217   1.46       2.09
#>  5 COL           2468   1.23       1.37
#>  6 LAK           2468   1.37       1.23
#>  7 MTL           3015   2.20       1.71
#>  8 TOR           3015   1.71       2.20
#>  9 BOS           2818   1.22       2.35
#> 10 WSH           2818   2.35       1.22
#> # ℹ 30 more rows
```
