# **NHL final-score and total-goals chances**

The most likely final scores of each forecast game, and the chance of
each total. Ports of sportsdataverse-py's `nhl_score_distribution()` and
`nhl_total_goals_distribution()`.

Both come from the 60-minute score model behind
[`nhl_predict_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_predict_games.md),
where an overtime or shootout win counts one goal, as the NHL scores it.
Over every score, the home side's chance is the game's `home_win_prob`
and the average total its `exp_total`.

## Usage

``` r
nhl_score_distribution(preds, top_n = 10, league = "nhl")

nhl_total_goals_distribution(preds, league = "nhl")
```

## Arguments

- preds:

  [`nhl_predict_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_predict_games.md)
  output, or any frame with `game_id`, `home_win_prob` and `exp_total`.
  A game missing either is skipped.

- top_n:

  How many scores to keep for a game, the most likely first.

- league:

  `"nhl"` or `"pwhl"`: whose home edge, spread and averages to use.

## Value

`nhl_score_distribution()`: a tibble, up to `top_n` rows per game:

|  |  |  |
|----|----|----|
| col_name | type | description |
| game_id | integer | The game's id. |
| rank | integer | 1 is the most likely score. |
| home_goals | integer | Home goals. |
| away_goals | integer | Away goals. |
| prob | double | Chance of the score. |
| prob_beyond_regulation | double | The part of it from games tied after 60 minutes. |

`nhl_total_goals_distribution()`: a tibble, one row per game and total
from 0 to 32:

|  |  |  |
|----|----|----|
| col_name | type | description |
| game_id | integer | The game's id. |
| total_goals | integer | Both teams' goals. |
| prob | double | Chance of the total. |
| prob_over | double | Chance of more: the over for a line half a goal higher. |

## See also

[`load_nhl_score_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_score_distribution.md)
and
[`load_nhl_total_goals_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_total_goals_distribution.md)
for the published games.

## Examples

``` r
preds <- data.frame(game_id = 2025020001, home_win_prob = 0.55, exp_total = 6.2)
try(nhl_score_distribution(preds, top_n = 5))
#> # A tibble: 5 × 6
#>      game_id  rank home_goals away_goals   prob prob_beyond_regulation
#>        <int> <int>      <int>      <int>  <dbl>                  <dbl>
#> 1 2025020001     1          3          2 0.0862                 0.0381
#> 2 2025020001     2          2          3 0.0752                 0.0312
#> 3 2025020001     3          4          3 0.0743                 0.0382
#> 4 2025020001     4          3          4 0.0643                 0.0312
#> 5 2025020001     5          2          1 0.0489                 0.0169
try(nhl_total_goals_distribution(preds))
#> # A tibble: 33 × 4
#>       game_id total_goals   prob prob_over
#>         <int>       <int>  <dbl>     <dbl>
#>  1 2025020001           0 0         1     
#>  2 2025020001           1 0.0170    0.983 
#>  3 2025020001           2 0.0205    0.963 
#>  4 2025020001           3 0.113     0.850 
#>  5 2025020001           4 0.0771    0.773 
#>  6 2025020001           5 0.217     0.556 
#>  7 2025020001           6 0.102     0.454 
#>  8 2025020001           7 0.197     0.257 
#>  9 2025020001           8 0.0696    0.187 
#> 10 2025020001           9 0.103     0.0843
#> # ℹ 23 more rows
```
