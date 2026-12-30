# **NHL skater shot and point projections**

What each skater was expected to do in each game, shots on goal and
points, from their earlier games, the opponent and the expected margin.
A port of sportsdataverse-py's `nhl_player_props()`.

A skater's average over earlier games is pulled toward the average of
their position, strongly at first. It is then scaled by the opponent's
`adj_xga` against the league's, and lowered a little for the favorite.

## Usage

``` r
nhl_player_props(
  seasons,
  as_of_date = NULL,
  stats = c("shots", "points"),
  box = NULL,
  ratings = NULL
)
```

## Arguments

- seasons:

  Seasons by the year they end (2024 is 2023-24). With more than one, a
  skater's earlier games include those of the seasons before.

- as_of_date:

  Project only games before this date, with ratings from before it.

- stats:

  `"shots"`, `"points"` or both.

- box:

  [`load_nhl_skater_boxscores()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_boxscores.md)
  output; `NULL` downloads it.

- ratings:

  [`nhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/nhl_team_ratings.md)
  output for the matchups; `NULL` rates the teams (a download of the
  season's play-by-play).

## Value

A tibble, one row per skater, game and stat:

|           |           |                                                  |
|-----------|-----------|--------------------------------------------------|
| col_name  | type      | description                                      |
| season    | integer   | Both years, as in the box score (`20252026`).    |
| game_id   | integer   | The game's id.                                   |
| player_id | integer   | NHL player id.                                   |
| team      | character | The skater's team.                               |
| opp_team  | character | The opponent.                                    |
| stat      | character | `shots` or `points`.                             |
| proj_mean | double    | Projected number.                                |
| proj_sd   | double    | Its spread, the square root of the mean.         |
| p_over    | double    | `NA`: kept for a line, as in sportsdataverse-py. |
| line      | double    | `NA`.                                            |

For a line of 2.5 shots, the chance of the over is
`ppois(2, proj_mean, lower.tail = FALSE)`.

## Details

The skater's own average only ever uses earlier games. The ratings are
one set for every game: with no `as_of_date` they are the whole
season's, which a real forecast would not have had. The opponent's part
is small, but for a backtest pass `ratings` from before the games.

## See also

[`nhl_goalie_saves()`](https://fastRhockey.sportsdataverse.org/reference/nhl_goalie_saves.md),
[`load_nhl_skater_boxscores()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_boxscores.md),
and
[`load_nhl_player_props()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_player_props.md)
for the published seasons.

## Examples

``` r
# Downloads the season's skater box scores and play-by-play.
try(head(nhl_player_props(2026, stats = "shots")))
#> # A tibble: 6 × 10
#>     season game_id player_id team  opp_team stat  proj_mean proj_sd p_over  line
#>      <int>   <int>     <int> <chr> <chr>    <chr>     <dbl>   <dbl>  <dbl> <dbl>
#> 1 20252026  2.03e9   8470613 COL   LAK      shots      1.08    1.04     NA    NA
#> 2 20252026  2.03e9   8470613 COL   UTA      shots      1.62    1.27     NA    NA
#> 3 20252026  2.03e9   8470613 COL   DAL      shots      1.79    1.34     NA    NA
#> 4 20252026  2.03e9   8470613 COL   BUF      shots      2.09    1.45     NA    NA
#> 5 20252026  2.03e9   8470613 COL   CBJ      shots      1.95    1.40     NA    NA
#> 6 20252026  2.03e9   8470613 COL   BOS      shots      2.07    1.44     NA    NA
```
