# **NHL game predictions**

A forecast for each game from the two teams' ratings: the expected goal
margin and total, the home side's chance to win, and the chance of a win
or a tie after 60 minutes. A port of sportsdataverse-py's
`nhl_predict_games()`.

A team's expected goals are the average of its own attack and the
opponent's defense, moved by half the home edge. The win chance is the
normal probability of that margin. The regulation columns come from a
60-minute score model whose own win chance and total match the first
two.

## Usage

``` r
nhl_predict_games(games, ratings, odds = NULL, league = "nhl")
```

## Arguments

- games:

  One row per game: `game_id`, `home_team`, `away_team` and
  `neutral_site`, the teams spelled as in `ratings`.

- ratings:

  [`nhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/nhl_team_ratings.md)
  output, or one `as_of_date` of
  [`load_nhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_ratings.md)
  (or of
  [`load_pwhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_team_ratings.md)).
  For a fair forecast use ratings from before the games.

- odds:

  Optional closing lines, `game_id` and `close_puck_line_home`:
  `market_edge` is then the expected margin less the line.

- league:

  `"nhl"` or `"pwhl"`: whose home edge, spread and averages to use.

## Value

A tibble, one row per game in the order given. A game with an unrated
team has `NA` forecasts, and so does every game when `ratings` has no
rows yet.

|  |  |  |
|----|----|----|
| col_name | type | description |
| game_id | integer | The game's id. |
| home_team | character | Home team. |
| away_team | character | Away team. |
| neutral_site | logical | Played at a neutral site. |
| exp_margin | double | Expected home margin, on the ratings' own narrow scale. |
| home_win_prob | double | Chance the home side wins, overtime and shootout included. |
| exp_total | double | Expected total goals. |
| market_edge | double | `exp_margin` less the line; `NA` without `odds`. |
| home_reg_win_prob | double | Chance the home side leads after 60 minutes. |
| reg_tie_prob | double | Chance of a tie after 60 minutes. |
| away_reg_win_prob | double | Chance the away side leads after 60 minutes. |
| exp_home_reg_goals | double | Home side's mean goals in the 60-minute model, before ties are made likelier. |
| exp_away_reg_goals | double | Away side's mean goals in the 60-minute model, before ties are made likelier. |

## See also

[`nhl_score_distribution()`](https://fastRhockey.sportsdataverse.org/reference/nhl_score_distribution.md),
[`nhl_total_goals_distribution()`](https://fastRhockey.sportsdataverse.org/reference/nhl_score_distribution.md)
and
[`load_nhl_game_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_game_predictions.md)
for the published forecasts.

## Examples

``` r
# Downloads the season's ratings and schedule.
try({
  ratings <- load_nhl_team_ratings(2026)
  day <- as.Date("2026-01-10")
  games <- subset(load_nhl_schedule(2026), as.Date(game_date) == day)
  nhl_predict_games(
    data.frame(game_id = games$game_id, home_team = games$home_team_abbr,
               away_team = games$away_team_abbr, neutral_site = FALSE),
    subset(ratings, as.Date(as_of_date) == day)
  )
})
#> # A tibble: 14 × 13
#>      game_id home_team away_team neutral_site exp_margin home_win_prob exp_total
#>        <int> <chr>     <chr>     <lgl>             <dbl>         <dbl>     <dbl>
#>  1    2.03e9 BOS       NYR       FALSE          -0.00933         0.493      5.64
#>  2    2.03e9 PIT       CGY       FALSE           0.0907          0.570      6.24
#>  3    2.03e9 COL       CBJ       FALSE           0.285           0.711      6.78
#>  4    2.03e9 SJS       DAL       FALSE          -0.103           0.420      6.06
#>  5    2.03e9 BUF       ANA       FALSE           0.0640          0.550      6.47
#>  6    2.03e9 TOR       VAN       FALSE           0.137           0.606      6.27
#>  7    2.03e9 MTL       DET       FALSE           0.0693          0.554      6.24
#>  8    2.03e9 OTT       FLA       FALSE           0.0458          0.536      5.72
#>  9    2.03e9 PHI       TBL       FALSE          -0.0735          0.443      5.93
#> 10    2.03e9 CAR       SEA       FALSE           0.352           0.755      6.33
#> 11    2.03e9 NSH       CHI       FALSE           0.131           0.601      6.18
#> 12    2.03e9 MIN       NYI       FALSE           0.0551          0.543      6.27
#> 13    2.03e9 EDM       LAK       FALSE          -0.0352          0.473      6.19
#> 14    2.03e9 VGK       STL       FALSE           0.146           0.613      6.07
#> # ℹ 6 more variables: market_edge <dbl>, home_reg_win_prob <dbl>,
#> #   reg_tie_prob <dbl>, away_reg_win_prob <dbl>, exp_home_reg_goals <dbl>,
#> #   exp_away_reg_goals <dbl>
```
