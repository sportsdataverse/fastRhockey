# **NHL expected total goals**

The `exp_total` of
[`nhl_predict_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_predict_games.md)
alone, a port of sportsdataverse-py's `nhl_game_total()`.

## Usage

``` r
nhl_game_total(games, ratings, league = "nhl")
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

- league:

  `"nhl"` or `"pwhl"`: whose home edge, spread and averages to use.

## Value

A tibble, one row per game: `game_id` (integer) and `exp_total`
(double).

## See also

[`nhl_total_goals_distribution()`](https://fastRhockey.sportsdataverse.org/reference/nhl_score_distribution.md)
for the chance of each total.

## Examples

``` r
try({
  ratings <- subset(load_nhl_team_ratings(2026), as.Date(as_of_date) == as.Date("2026-01-10"))
  nhl_game_total(data.frame(game_id = 1, home_team = "BOS", away_team = "NYR",
                            neutral_site = FALSE), ratings)
})
#> # A tibble: 1 × 2
#>   game_id exp_total
#>     <int>     <dbl>
#> 1       1      5.64
```
