# **NHL player projections**

What every NHL skater should do next regular season, from the last
three. A port of sportsdataverse-py's `nhl_player_projection()`.

Goals, assists, shots, hits and blocked shots per 60 minutes are
averaged over the three seasons, the latest counting most, and pulled
toward the league rate at the skater's position; ice time a game is
projected the same way. Games come from how much they played in the last
two seasons and in the last month of the latest, their ice time a game
and their age. It is the simple forecast a better one has to beat: it
does not know a new team, an injury or a retirement, and its rates do
not know a player's age, so they run high past 28. Skaters with no NHL
game in the three seasons have no row, and goalies are not projected.

## Usage

``` r
nhl_player_projection(season, box = NULL, births = NULL, season_games = NULL)
```

## Arguments

- season:

  Season to project, as the year it ends in (2027 is 2026-27); 2013 or
  later.

- box:

  [`load_nhl_skater_boxscores()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_boxscores.md)
  output for the three seasons before it; `NULL` downloads them.

- births:

  `player_id` and `birth_date` of the skaters. `NULL` reads the NHL's
  bios report, about 15 requests. A skater it lacks counts as 26.

- season_games:

  Games a team plays that season; `NULL` is the NHL schedule's length
  (84 from 2026-27, 82 before, 48 and 56 in the two shortened seasons).

## Value

A tibble, one row per skater, most projected points first:

|  |  |  |
|----|----|----|
| col_name | type | description |
| season | integer | Season projected, as the year it ends in. |
| player_id | integer | NHL player id. |
| player_name | character | Player name. |
| team_abbrev | character | Team of the latest game, which may not be next season's. |
| position_group | character | `F` or `D`. |
| last_season | integer | Latest season played in. |
| prior_toi | double | Hours of ice time in the three seasons read: how much record there is. |
| games | double | Games projected, with the chance of not playing counted in. |
| toi_per_game | double | Minutes of ice time a game. |
| toi | double | Hours of ice time in the season. |
| goals | double | Goals. |
| assists | double | Assists. |
| points | double | Goals plus assists. |
| shots_on_goal | double | Shots on goal. |
| hits | double | Hits. |
| blocked_shots | double | Blocked shots. |
| goals_per_60 | double | Goals per 60 minutes of ice time. |
| assists_per_60 | double | Assists per 60 minutes. |
| points_per_60 | double | Points per 60 minutes. |
| shots_on_goal_per_60 | double | Shots on goal per 60 minutes. |
| hits_per_60 | double | Hits per 60 minutes. |
| blocked_shots_per_60 | double | Blocked shots per 60 minutes. |

## See also

[`nhl_player_props()`](https://fastRhockey.sportsdataverse.org/reference/nhl_player_props.md)
for single games.

## Examples

``` r
# Downloads three seasons of skater box scores and the skaters' birth dates.
try(head(nhl_player_projection(2027)[, c("player_name", "games", "goals", "assists", "points")]))
#> # A tibble: 6 × 5
#>   player_name  games goals assists points
#>   <chr>        <dbl> <dbl>   <dbl>  <dbl>
#> 1 C. McDavid    79.1  37.5    88.1  126. 
#> 2 N. MacKinnon  77.9  41.3    74.2  115. 
#> 3 N. Kucherov   72.3  35.1    76.0  111. 
#> 4 M. Celebrini  82.0  37.0    59.3   96.4
#> 5 D. Pastrnak   76.5  34.2    62.0   96.2
#> 6 L. Draisaitl  68.8  37.7    56.6   94.3
```
