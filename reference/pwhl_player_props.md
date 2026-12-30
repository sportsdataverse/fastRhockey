# **PWHL skater shot and point projections**

What each PWHL skater was expected to do in each game, from earlier
games, the opponent and the expected margin:
[`nhl_player_props()`](https://fastRhockey.sportsdataverse.org/reference/nhl_player_props.md)
with the PWHL's averages. A port of sportsdataverse-py's
`pwhl_player_props()`.

## Usage

``` r
pwhl_player_props(
  seasons,
  as_of_date = NULL,
  stats = c("shots", "points"),
  box = NULL,
  ratings = NULL,
  schedule = NULL,
  game_info = NULL
)
```

## Arguments

- seasons:

  Seasons by the year they end, 2024 or later. With more than one, a
  skater's earlier games include those of the seasons before.

- as_of_date:

  Project only games before this date, with ratings from before it.

- stats:

  `"shots"`, `"points"` or both.

- box, schedule, game_info:

  [`load_pwhl_skater_box()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_skater_box.md),
  [`load_pwhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_schedule.md)
  and
  [`load_pwhl_game_info()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_game_info.md)
  output for those seasons; `NULL` downloads them. A box row whose game
  or team is not in `schedule` is left out.

- ratings:

  [`pwhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_team_ratings.md)
  output for the matchups; `NULL` rates the teams.

## Value

A tibble with the columns of
[`nhl_player_props()`](https://fastRhockey.sportsdataverse.org/reference/nhl_player_props.md),
one row per skater, game and stat. `team` is the schedule's team name
and `season` the ending year.

## Examples

``` r
# Downloads the season's box scores, schedule and play-by-play.
try(head(pwhl_player_props(2026, stats = "shots")))
#> # A tibble: 6 × 10
#>   season game_id player_id team   opp_team  stat  proj_mean proj_sd p_over  line
#>    <int>   <int>     <int> <chr>  <chr>     <chr>     <dbl>   <dbl>  <dbl> <dbl>
#> 1   2026     213         1 Boston Montréal  shots      1.80    1.34     NA    NA
#> 2   2026     218         1 Boston Toronto   shots      1.72    1.31     NA    NA
#> 3   2026     220         1 Boston Vancouver shots      1.64    1.28     NA    NA
#> 4   2026     225         1 Boston Minnesota shots      1.52    1.23     NA    NA
#> 5   2026     228         1 Boston New York  shots      1.51    1.23     NA    NA
#> 6   2026     230         1 Boston Minnesota shots      1.44    1.20     NA    NA
```
