# **NHL team ratings**

Each team's expected goals for and against at 5-on-5, adjusted for its
opponents and home ice and pulled toward the league average while it has
played few games. A port of sportsdataverse-py's `nhl_team_ratings()`
and `nhl_team_ratings_history()`.

`nhl_team_ratings()` gives one set of ratings, from all the games or
only those before `as_of_date`. `nhl_team_ratings_history()` gives the
ratings every team carried into each game day, from one download.

## Usage

``` r
nhl_team_ratings(seasons, as_of_date = NULL, pbp = NULL, schedule = NULL)

nhl_team_ratings_history(
  seasons,
  as_of_dates = NULL,
  pbp = NULL,
  schedule = NULL
)
```

## Arguments

- seasons:

  Seasons by the year they end (2024 is 2023-24). Several seasons are
  pooled into one set of ratings by `nhl_team_ratings()`, labeled with
  the first that has games; `nhl_team_ratings_history()` rates each on
  its own.

- as_of_date:

  Use only games before this date.

- pbp, schedule:

  [`load_nhl_pbp_full()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_full.md)
  and
  [`load_nhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_schedule.md)
  frames of those seasons; `NULL` downloads them. Only played
  regular-season games count, and the shots' own `xg` is used as it is.

- as_of_dates:

  The days to rate. `NULL` is every scheduled game day up to the first
  one after the last game played.

## Value

A tibble, one row per team, by `team`. The history adds `as_of_date`
after `season`; a day with no game before it has no rows.

|            |           |                                                    |
|------------|-----------|----------------------------------------------------|
| col_name   | type      | description                                        |
| season     | integer   | Season end year.                                   |
| team       | character | Team abbreviation.                                 |
| adj_xgf    | double    | Adjusted 5-on-5 expected goals for, per game.      |
| adj_xga    | double    | Adjusted 5-on-5 expected goals against, per game.  |
| adj_xg_net | double    | `adj_xgf - adj_xga`.                               |
| adj_gf     | double    | The same for real goals scored.                    |
| adj_ga     | double    | The same for real goals allowed.                   |
| games      | integer   | Games rated.                                       |
| off_rank   | integer   | Rank by `adj_xgf`, 1 the highest.                  |
| def_rank   | integer   | Rank by `adj_xga`, 1 the lowest.                   |
| net_rank   | integer   | Rank by `adj_xg_net`.                              |
| net_z      | double    | `adj_xg_net` in standard deviations from the mean. |

## See also

[`nhl_predict_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_predict_games.md),
which turns two ratings into a forecast, and
[`load_nhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_ratings.md)
for the published history.

## Examples

``` r
# Downloads a season of play-by-play and its schedule.
try({
  pbp <- load_nhl_pbp_full(2026)
  schedule <- load_nhl_schedule(2026)
  nhl_team_ratings(2026, as_of_date = "2026-01-01", pbp = pbp, schedule = schedule)
  nhl_team_ratings_history(2026, pbp = pbp, schedule = schedule)
})
#> # A tibble: 5,267 × 13
#>    season as_of_date team  adj_xgf adj_xga adj_xg_net adj_gf adj_ga games
#>     <int> <date>     <chr>   <dbl>   <dbl>      <dbl>  <dbl>  <dbl> <int>
#>  1   2026 2025-10-08 CHI      2.02    2.06   -0.0408    3.10   3.09     1
#>  2   2026 2025-10-08 COL      2.04    2.04   -0.00362   3.14   3.05     1
#>  3   2026 2025-10-08 FLA      2.06    2.02    0.0408    3.09   3.10     1
#>  4   2026 2025-10-08 LAK      2.04    2.04    0.00362   3.05   3.14     1
#>  5   2026 2025-10-08 NYR      2.03    2.05   -0.0206    3.08   3.11     1
#>  6   2026 2025-10-08 PIT      2.05    2.03    0.0206    3.11   3.08     1
#>  7   2026 2025-10-09 BOS      2.02    2.06   -0.0346    3.10   3.09     1
#>  8   2026 2025-10-09 CGY      2.03    2.05   -0.0251    3.11   3.08     1
#>  9   2026 2025-10-09 CHI      2.02    2.06   -0.0408    3.10   3.09     1
#> 10   2026 2025-10-09 COL      2.03    2.03   -0.00863   3.12   2.98     1
#> # ℹ 5,257 more rows
#> # ℹ 4 more variables: off_rank <int>, def_rank <int>, net_rank <int>,
#> #   net_z <dbl>
```
