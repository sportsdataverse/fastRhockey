# **NHL goalie games**

One row per goalie, game and situation: time in goal, shots and expected
goals faced, and goals saved. A port of sportsdataverse-py's
`nhl_goalie_games()`.

## Usage

``` r
nhl_goalie_games(pbp, shots, shifts = NULL)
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

A tibble, one row per goalie, game and situation played, plus `all`.
Games without line changes are absent.

|  |  |  |
|----|----|----|
| col_name | type | description |
| season | integer | Season, both years (20252026). |
| game_id | integer | The game's id. |
| player_id | integer | The goalie's player id. |
| team_abbr | character | The goalie's team. |
| opponent_abbr | character | The other team. |
| is_home | logical | The goalie's team is at home. |
| started | logical | In net when the game began. |
| situation | character | `all`, `5v5`, `5v4`, `4v5` or `other`. |
| ice_time | integer | Seconds in goal. |
| goals_saved_above_expected | double | `xg` less `goals`, unadjusted; [`nhl_goalie_gsax()`](https://fastRhockey.sportsdataverse.org/reference/nhl_goalie_gsax.md) rates goalies from it. |
| saves | integer | Shots on goal stopped. |
| shot_attempts to flurry_score_venue_adjusted_created_xg | double | [`nhl_shot_value_summary()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_value_summary.md) of the shots faced. |
| penalties_taken, penalty_minutes | integer | The goalie's own penalties. |

## Details

`situation` is read from the goalie's side: `5v4` means their own team
has the power play. Shots into an empty net belong to nobody, and
neither does a shot the plays name no goalie for. A goal whose shot has
no `xg` is in `goals` but not in `goals_saved_above_expected`.

## See also

[`nhl_team_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_team_games.md),
[`nhl_goalie_gsax()`](https://fastRhockey.sportsdataverse.org/reference/nhl_goalie_gsax.md).

## Examples

``` r
# Downloads a season of play-by-play.
try({
  pbp <- load_nhl_pbp_full(2026)
  pbp <- pbp[pbp$game_id %in% unique(pbp$game_id)[1:20], ]
  goalies <- nhl_goalie_games(pbp, nhl_shot_value(pbp, xg_scored = TRUE))
  goalies[goalies$situation == "all", c("player_id", "ice_time", "saves", "goals_saved_above_expected")]
})
#> # A tibble: 41 × 4
#>    player_id ice_time saves goals_saved_above_expected
#>        <int>    <int> <int>                      <dbl>
#>  1   8481519     3544    34                     0.895 
#>  2   8475683     3600    17                    -0.0112
#>  3   8481668     3600    25                     1.70  
#>  4   8478048     3577    28                     1.09  
#>  5   8475809     3593    24                     1.46  
#>  6   8475311     3446    19                    -2.28  
#>  7   8478470     3513    22                    -1.18  
#>  8   8476932     3582    29                     1.19  
#>  9   8480280     3600    35                     3.16  
#> 10   8480313     3507    19                    -0.487 
#> # ℹ 31 more rows
```
