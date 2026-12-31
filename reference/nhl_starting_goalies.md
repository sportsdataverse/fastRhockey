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
#> # A tibble: 92 × 10
#>    season    game_id game_date  team  opp_team is_home player_id player_name 
#>     <int>      <int> <date>     <chr> <chr>    <lgl>       <int> <chr>       
#>  1   2027 2026020642 2026-12-31 PIT   OTT      FALSE     8481668 A. Silovs   
#>  2   2027 2026020642 2026-12-31 PIT   OTT      FALSE     8483703 S. Murashov 
#>  3   2027 2026020642 2026-12-31 OTT   PIT      TRUE      8476999 L. Ullmark  
#>  4   2027 2026020642 2026-12-31 OTT   PIT      TRUE      8481035 S. Ersson   
#>  5   2027 2026020642 2026-12-31 OTT   PIT      TRUE      8477992 J. Johansson
#>  6   2027 2026020642 2026-12-31 OTT   PIT      TRUE      8485142 J. Parsons  
#>  7   2027 2026020643 2026-12-31 CAR   DET      FALSE     8481611 P. Kochetkov
#>  8   2027 2026020643 2026-12-31 CAR   DET      FALSE     8483548 B. Bussi    
#>  9   2027 2026020643 2026-12-31 DET   CAR      TRUE      8485545 M. Postava  
#> 10   2027 2026020643 2026-12-31 DET   CAR      TRUE      8480193 D. Tarasov  
#> # ℹ 82 more rows
#> # ℹ 2 more variables: start_prob <dbl>, started <lgl>
```
