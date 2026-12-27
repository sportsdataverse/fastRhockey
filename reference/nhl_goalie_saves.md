# **NHL goalie save projections**

How many saves each starting goalie was expected to make, with a range.
A port of sportsdataverse-py's `nhl_goalie_saves()`.

Expected shots average the team's shots against with the opponent's
shots, over earlier games of the season pulled toward the league's
average, then move for home ice and for goalies being replaced. The save
percentage is the goalie's own over every earlier game in `seasons`,
pulled hard toward the league's. Every row uses only games before its
own.

## Usage

``` r
nhl_goalie_saves(seasons, starters = NULL, coverage = 0.8, box = NULL)
```

## Arguments

- seasons:

  Seasons by the year they end whose goalie box scores make the history.

- starters:

  Games still to play, one row per projected starter: `game_id`,
  `game_date`, `team`, `is_home` and `player_id`, both teams of every
  game. Only these are returned. A game already in the box scores is
  projected without its own result, and none of the games listed counts
  in another's history: ask for past days one at a time.

- coverage:

  The chance the range should hold, between 0 and 1.

- box:

  [`load_nhl_goalie_boxscores()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_goalie_boxscores.md)
  output; `NULL` downloads it.

## Value

A tibble, one row per starter and game (or per row of `starters`), by
`game_id`, away side first:

|  |  |  |
|----|----|----|
| col_name | type | description |
| season | integer | Both years (`20252026`). |
| game_id | integer | The game's id. |
| game_date | Date | Game date. |
| player_id | integer | The goalie's NHL player id. |
| team | character | The goalie's team. |
| opp_team | character | The opponent. |
| is_home | logical | The goalie's team is at home. |
| exp_shots_against | double | Expected shots on goal faced. |
| exp_save_pct | double | Expected save percentage, 0 to 1. |
| exp_saves | double | Expected saves. |
| saves_lo | integer | Low end of the range. |
| saves_hi | integer | High end. |
| coverage | double | The `coverage` asked for. Saves are whole numbers, so the range holds at least that. |

## See also

[`nhl_player_props()`](https://fastRhockey.sportsdataverse.org/reference/nhl_player_props.md)
for skaters.

## Examples

``` r
# Downloads the season's goalie box scores.
try(tail(nhl_goalie_saves(2026)))
#> # A tibble: 6 × 13
#>     season game_id game_date  player_id team  opp_team is_home exp_shots_against
#>      <int>   <int> <date>         <int> <chr> <chr>    <lgl>               <dbl>
#> 1 20252026  2.03e9 2026-06-09   8483548 CAR   VGK      FALSE                25.9
#> 2 20252026  2.03e9 2026-06-09   8479394 VGK   CAR      TRUE                 26.7
#> 3 20252026  2.03e9 2026-06-11   8479394 VGK   CAR      FALSE                28.1
#> 4 20252026  2.03e9 2026-06-11   8483548 CAR   VGK      TRUE                 24.5
#> 5 20252026  2.03e9 2026-06-14   8483548 CAR   VGK      FALSE                25.9
#> 6 20252026  2.03e9 2026-06-14   8479394 VGK   CAR      TRUE                 26.7
#> # ℹ 5 more variables: exp_save_pct <dbl>, exp_saves <dbl>, saves_lo <int>,
#> #   saves_hi <int>, coverage <dbl>
```
