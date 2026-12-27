# **NHL play-by-play for the microstat values**

The NHL's own play-by-play feed in the shape
[`nhl_faceoff_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_faceoff_value.md),
[`nhl_penalty_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_penalty_value.md),
[`nhl_expected_assists()`](https://fastRhockey.sportsdataverse.org/reference/nhl_expected_assists.md)
and
[`nhl_zone_transitions()`](https://fastRhockey.sportsdataverse.org/reference/nhl_zone_transitions.md)
read: one row per play, with the zone, the situation code, the penalty
type and who took part. Ports of sportsdataverse-py's
`nhl_microstat_pbp()` and `nhl_web_pbp_to_microstat()`.

`nhl_microstat_pbp()` requests each game from
`api-web.nhle.com/v1/gamecenter/{game_id}/play-by-play`, one at a time.
`nhl_web_pbp_to_microstat()` converts payloads you already have and
makes no request. The released play-by-play
([`load_nhl_pbp_full()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_full.md))
has no zone, situation or penalty-type code, so it can't stand in.

## Usage

``` r
nhl_microstat_pbp(game_ids, sleep_seconds = 0.25, require_final = TRUE)

nhl_web_pbp_to_microstat(payloads, require_final = TRUE)
```

## Arguments

- game_ids:

  NHL game ids, such as `2023020001`. A season's are in
  [`load_nhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_schedule.md).

- sleep_seconds:

  Seconds to wait between two requests.

- require_final:

  Stop on a game that is not final, whose plays would be missing or
  partial. `FALSE` keeps what there is.

- payloads:

  One raw payload, or a list of them: the feed's JSON as
  [`jsonlite::fromJSON()`](https://rdrr.io/pkg/jsonlite/man/fromJSON.html)
  reads it (unflattened).

## Value

A tibble, one row per play, in the feed's order. `nhl_microstat_pbp()`
returns `NULL` and says why when a game could not be read, never the
games before it.

|  |  |  |
|----|----|----|
| col_name | type | description |
| game_id | integer | The game's id. |
| season | integer | Season end year. |
| event_idx | integer | The play's number in its game, from 0. |
| period | integer | Period number. |
| time_in_period | character | Time played in the period, `MM:SS`. |
| type_desc_key | character | Play type, such as `faceoff` or `shot-on-goal`. |
| event_owner_team_id | integer | Team the play belongs to. |
| zone_code | character | `O`, `N` or `D`, from that team's side. |
| x_coord | double | Feet from center ice, along the rink. |
| y_coord | double | Feet from center ice, across it. |
| situation_code | character | Away goalie, away skaters, home skaters, home goalie, as four digits. |
| home_team_id | integer | The home team. |
| home_team_defending_side | character | `left` or `right`. |
| winning_player_id | integer | Faceoff winner. |
| losing_player_id | integer | Faceoff loser. |
| scoring_player_id | integer | Goal scorer. |
| assist1_player_id | integer | First assist. |
| assist2_player_id | integer | Second assist. |
| shooting_player_id | integer | Shooter of a shot that did not score. |
| committed_player_id | integer | Who took the penalty. |
| drawn_player_id | integer | Who drew it. |
| penalty_type_code | character | `MIN`, `MAJ`, `BEN`, ... |
| shot_type | character | Shot type, such as `wrist`. |

## Details

Ids are integers, so they join
[`load_nhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_schedule.md)
and
[`load_nhl_rosters()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_rosters.md);
sportsdataverse-py's frame carries them as text. The goal values the
four functions use were fitted on regular-season games.

## Examples

``` r
# \donttest{
  try(nhl_microstat_pbp(2023020001))
#> # A tibble: 328 × 23
#>       game_id season event_idx period time_in_period type_desc_key
#>         <int>  <int>     <int>  <int> <chr>          <chr>        
#>  1 2023020001   2024         0      1 00:00          period-start 
#>  2 2023020001   2024         1      1 00:00          faceoff      
#>  3 2023020001   2024         2      1 00:35          stoppage     
#>  4 2023020001   2024         3      1 00:35          faceoff      
#>  5 2023020001   2024         4      1 00:48          hit          
#>  6 2023020001   2024         5      1 00:58          giveaway     
#>  7 2023020001   2024         6      1 01:01          shot-on-goal 
#>  8 2023020001   2024         7      1 01:10          shot-on-goal 
#>  9 2023020001   2024         8      1 01:36          hit          
#> 10 2023020001   2024         9      1 01:47          shot-on-goal 
#> # ℹ 318 more rows
#> # ℹ 17 more variables: event_owner_team_id <int>, zone_code <chr>,
#> #   x_coord <dbl>, y_coord <dbl>, situation_code <chr>, home_team_id <int>,
#> #   home_team_defending_side <chr>, winning_player_id <int>,
#> #   losing_player_id <int>, scoring_player_id <int>, assist1_player_id <int>,
#> #   assist2_player_id <int>, shooting_player_id <int>,
#> #   committed_player_id <int>, drawn_player_id <int>, …
# }
```
