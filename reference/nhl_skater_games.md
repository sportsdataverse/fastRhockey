# **NHL skater games: ice time, shifts and on-ice results**

One row per skater, game and situation: ice time, where shifts began and
ended, box-score counts, the skater's own shots, and everything for and
against while they were on the ice, while they were on the bench and in
the five seconds after they left on the fly. `nhl_skater_totals()` sums
those rows over a season or any other grouping and adds the shares.
Ports of sportsdataverse-py's `nhl_skater_games()` and
`nhl_skater_totals()`.

## Usage

``` r
nhl_skater_games(pbp, shots, positions = NULL, shifts = NULL)

nhl_skater_totals(games, by = c("season", "player_id", "situation"))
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
  `ice_time_rank` then ranks forwards and defenders apart, and goalies
  the feed never names in net are left out.

- shifts:

  Line changes as `game_id`, `game_seconds`, `team_abbr`, `ids_on` and
  `ids_off`, for plays that carry none of their own.

- games:

  `nhl_skater_games()` output, filtered first for one season type if you
  want one.

- by:

  Grouping columns. Keep `situation` among them: `all` already contains
  the other four.

## Value

`nhl_skater_games()` returns a tibble, one row per skater, game and
situation. Games without line changes are absent.

|  |  |  |
|----|----|----|
| col_name | type | description |
| season | integer | Season, both years (20252026). |
| game_id | integer | The game's id. |
| player_id | integer | The skater's player id. |
| position | character | `F` or `D`; `NA` without `positions`. |
| team_abbr | character | The skater's team. |
| opponent_abbr | character | The other team. |
| is_home | logical | The skater's team is at home. |
| situation | character | `all`, `5v5`, `5v4`, `4v5` or `other`. |
| ice_time | integer | Seconds on the ice. |
| bench_time | integer | Seconds of the situation spent on the bench. |
| ice_time_rank | integer | Rank in the team, 1 the most ice time. |
| game_score | double | Dom Luszczyszyn's Game Score, on `all` rows. |
| shifts | integer | Shifts that began in the situation. |
| shift_starts\_*, shift_ends\_* | integer | Shifts by the faceoff they began or ended on, from the skater's side: `offensive`, `defensive`, `neutral`, or `fly` for a change with no faceoff in that second. |
| hits to penalty_minutes_drawn | integer | The skater's box-score counts. |
| shot_attempts to flurry_score_venue_adjusted_created_xg | double | [`nhl_shot_value_summary()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_value_summary.md) of the skater's own shots. |
| on_for\_*, on_against\_* | double | The same of both teams' shots while they were on the ice. |
| after_shift_for\_*, after_shift_against\_* | double | Attempts, unblocked attempts and xG in the five seconds after the skater left on the fly. |
| bench_for\_*, bench_against\_* | double | Attempts, unblocked attempts, goals and xG while they were on the bench. |

`nhl_skater_totals()` returns a tibble, one row per group, most ice time
first: the `by` columns, `games_played`, `ice_time`, `bench_time`, the
mean `ice_time_rank`, `game_score`, eight shares
(`on_ice_attempt_share`, `on_ice_unblocked_share`, `on_ice_goal_share`,
`on_ice_xg_share` and the same for `bench`), and every other count
summed.

## Details

`situation` is `all`, `5v5`, `5v4` (the skater's team is on the power
play), `4v5` or `other` (anything else, and any time a net is empty).
The four add up to `all`. A penalty called while the other team has its
goalie off for the delay counts as if that goalie were in.

A stretch the feed has no line changes for adds nothing to ice time,
bench time or on-ice totals; what a skater did in it still counts in
their own columns.

## See also

[`nhl_line_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_line_games.md),
[`nhl_team_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_team_games.md),
[`nhl_goalie_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_goalie_games.md).

## Examples

``` r
# Downloads a season of play-by-play and its rosters.
try({
  pbp <- load_nhl_pbp_full(2026)
  pbp <- pbp[pbp$game_id %in% unique(pbp$game_id)[1:20], ]
  shots <- nhl_shot_value(pbp, xg_scored = TRUE)
  games <- nhl_skater_games(pbp, shots, load_nhl_rosters(2026))
  totals <- nhl_skater_totals(games)
  head(totals[totals$situation == "5v5", ])
})
#> # A tibble: 6 × 163
#>     season player_id situation games_played ice_time bench_time ice_time_rank
#>      <int>     <int> <chr>            <int>    <int>      <int>         <dbl>
#> 1 20252026   8478859 5v5                  2     2397       3397           1  
#> 2 20252026   8478055 5v5                  2     2336       3458           2  
#> 3 20252026   8471724 5v5                  2     2257       3678           1.5
#> 4 20252026   8483457 5v5                  2     2228       3732           2.5
#> 5 20252026   8478854 5v5                  2     2227       3708           2  
#> 6 20252026   8478450 5v5                  2     2208       3727           2.5
#> # ℹ 156 more variables: game_score <dbl>, on_ice_attempt_share <dbl>,
#> #   on_ice_unblocked_share <dbl>, on_ice_goal_share <dbl>,
#> #   on_ice_xg_share <dbl>, bench_attempt_share <dbl>,
#> #   bench_unblocked_share <dbl>, bench_goal_share <dbl>, bench_xg_share <dbl>,
#> #   shifts <int>, shift_starts_offensive <int>, shift_starts_defensive <int>,
#> #   shift_starts_neutral <int>, shift_starts_fly <int>,
#> #   shift_ends_offensive <int>, shift_ends_defensive <int>, …
```
