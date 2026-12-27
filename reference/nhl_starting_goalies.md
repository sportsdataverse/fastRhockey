# **NHL starting goalies**

The chance that each of a team's goalies starts, for every game played
in a season and each team's next one. A port of sportsdataverse-py's
`nhl_starting_goalies()`.

The candidates are the goalies the team dressed in its last 25 games of
the season (plus, in its first five, those who started somewhere last
season), less any who has since dressed for another team. A boosted
choice model weighs them against each other, so a team's chances add up
to one. It reads who started, who dressed, how the last start went, rest
and the schedule on both sides of the game, all from before the day.

Nothing announced is read: a confirmed starter is a better guide. On
2024-25 to December 2026, seasons the tested model was not fitted on,
the likeliest goalie started 77% of the time, against 59% for the goalie
with the most starts in the team's last ten games.

## Usage

``` r
nhl_starting_goalies(season, box = NULL, schedule = NULL)
```

## Arguments

- season:

  The year the season ends (2027 is 2026-27), 2011 or later.

- box:

  [`load_nhl_goalie_boxscores()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_goalie_boxscores.md)
  output for `season` and up to three seasons before it; `NULL`
  downloads them.

- schedule:

  [`load_nhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_schedule.md)
  output for `season`; `NULL` downloads it.

## Value

A tibble, one row per team-game and candidate, likeliest first. A goalie
new to a team has no row before the first game they dress for.

|             |           |                                            |
|-------------|-----------|--------------------------------------------|
| col_name    | type      | description                                |
| season      | integer   | Season end year.                           |
| game_id     | integer   | The game's id.                             |
| game_date   | Date      | Game date.                                 |
| team        | character | Team abbreviation.                         |
| opp_team    | character | The opponent.                              |
| is_home     | logical   | The team is at home.                       |
| player_id   | integer   | The goalie's NHL player id.                |
| player_name | character | The goalie's name.                         |
| start_prob  | double    | Chance of starting.                        |
| started     | logical   | Did start; `NA` for a game not played yet. |

## See also

[`nhl_goalie_saves()`](https://fastRhockey.sportsdataverse.org/reference/nhl_goalie_saves.md),
which takes projected starters.

## Examples

``` r
# Downloads four seasons of goalie box scores and a schedule.
try({
  goalies <- nhl_starting_goalies(2027)
  goalies[is.na(goalies$started), ] # each team's next game
})
#> # A tibble: 94 × 10
#>    season    game_id game_date  team  opp_team is_home player_id player_name   
#>     <int>      <int> <date>     <chr> <chr>    <lgl>       <int> <chr>         
#>  1   2027 2026020601 2026-12-26 TBL   FLA      FALSE     8476883 A. Vasilevskiy
#>  2   2027 2026020601 2026-12-26 TBL   FLA      FALSE     8483710 D. Hildeby    
#>  3   2027 2026020601 2026-12-26 TBL   FLA      FALSE     8481544 M. Sogaard    
#>  4   2027 2026020601 2026-12-26 FLA   TBL      TRUE      8474593 J. Markstrom  
#>  5   2027 2026020601 2026-12-26 FLA   TBL      TRUE      8481033 A. Schmid     
#>  6   2027 2026020601 2026-12-26 FLA   TBL      TRUE      8484900 C. Black      
#>  7   2027 2026020602 2026-12-26 NYI   BOS      FALSE     8473575 S. Varlamov   
#>  8   2027 2026020602 2026-12-26 NYI   BOS      FALSE     8478009 I. Sorokin    
#>  9   2027 2026020602 2026-12-26 NYI   BOS      FALSE     8486136 J. Kotai      
#> 10   2027 2026020602 2026-12-26 BOS   NYI      TRUE      8480022 M. DiPietro   
#> # ℹ 84 more rows
#> # ℹ 2 more variables: start_prob <dbl>, started <lgl>
```
