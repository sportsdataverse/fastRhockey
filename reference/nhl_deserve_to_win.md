# **Deserve to win**

How often each team would win a game if its shots were taken again. A
port of sportsdataverse-py's `nhl_deserve_to_win()`.

Each flurry scores at most once, with the chance that any of its shots
goes in, and a team's goals are the sum of those independent draws, so
the score distribution is computed exactly, not simulated. Only
regulation shots at a goalie count: empty-net and overtime shots depend
on the score, not the other way round.

It describes the shots, not the future: over 2025-26 and 2026-27 to date
the team above 50% won about 57% of games, because goaltending and
trailing teams' extra shots are not in it.

## Usage

``` r
nhl_deserve_to_win(shots)
```

## Arguments

- shots:

  [`nhl_shot_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_value.md)
  or
  [`pwhl_shot_value()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_shot_value.md)
  output, whole games.

## Value

A tibble, one row per game with a shot, in the order they appear:

|  |  |  |
|----|----|----|
| col_name | type | description |
| game_id | integer | The game's id. |
| home_abbr | character | The home team. |
| away_abbr | character | The visiting team. |
| home_xg | double | The home team's expected goals on those shots. |
| away_xg | double | The visitors'. |
| home_flurry_adjusted_xg | double | The home team's, flurry-adjusted. |
| away_flurry_adjusted_xg | double | The visitors'. |
| home_goals | integer | Goals the home team scored, all of them. |
| away_goals | integer | The visitors'. |
| home_win_prob | double | Chance the home team leads after regulation. |
| tie_prob | double | Chance of a tie. |
| away_win_prob | double | Chance the visitors lead. |
| home_deserve_to_win | double | `home_win_prob` and half of `tie_prob`. |

## Examples

``` r
# Downloads a season of play-by-play.
try({
  shots <- nhl_shot_value(load_nhl_pbp_full(2026), xg_scored = TRUE)
  nhl_deserve_to_win(shots)
})
#> # A tibble: 1,394 × 13
#>       game_id home_abbr away_abbr home_xg away_xg home_flurry_adjusted_xg
#>         <int> <chr>     <chr>       <dbl>   <dbl>                   <dbl>
#>  1 2025020001 FLA       CHI          3.90    1.99                    3.81
#>  2 2025020002 NYR       PIT          1.70    2.09                    1.68
#>  3 2025020003 LAK       COL          2.46    1.72                    2.37
#>  4 2025020004 TOR       MTL          1.82    3.19                    1.76
#>  5 2025020005 WSH       BOS          4.16    1.51                    3.91
#>  6 2025020006 EDM       CGY          2.43    1.53                    2.40
#>  7 2025020007 VGK       LAK          2.66    1.96                    2.63
#>  8 2025020008 BOS       CHI          3.68    2.06                    3.41
#>  9 2025020009 BUF       NYR          2.26    2.18                    2.19
#> 10 2025020010 DET       MTL          3.03    2.09                    2.77
#> # ℹ 1,384 more rows
#> # ℹ 7 more variables: away_flurry_adjusted_xg <dbl>, home_goals <int>,
#> #   away_goals <int>, home_win_prob <dbl>, tie_prob <dbl>, away_win_prob <dbl>,
#> #   home_deserve_to_win <dbl>
```
