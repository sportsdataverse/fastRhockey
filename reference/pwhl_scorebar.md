# **PWHL Scorebar**

Retrieves recent and upcoming PWHL game scores.

## Usage

``` r
pwhl_scorebar(days_back = 3, days_ahead = 3)
```

## Arguments

- days_back:

  Number of days back to include. Default 3.

- days_ahead:

  Number of days ahead to include. Default 3.

## Value

A data frame (`fastRhockey_data`) with the following columns:

|                |           |                                          |
|----------------|-----------|------------------------------------------|
| col_name       | types     | description                              |
| game_id        | numeric   | Unique game identifier.                  |
| season_id      | numeric   | Season identifier.                       |
| date           | character | Game date.                               |
| game_date      | character | Game date.                               |
| status         | character | Status of the game.                      |
| home_team      | character | Home team name.                          |
| home_team_id   | numeric   | Home team identifier.                    |
| home_team_code | character | Home team abbreviation.                  |
| home_score     | character | Home team score.                         |
| away_team      | character | Away team name.                          |
| away_team_id   | numeric   | Away team identifier.                    |
| away_team_code | character | Away team abbreviation.                  |
| away_score     | character | Away team score.                         |
| period         | character | Current period for live/completed games. |
| clock          | character | Current clock time for live games.       |

## Examples

``` r
# \donttest{
  try(pwhl_scorebar(days_back = 7, days_ahead = 7))
#> ── PWHL Scorebar ────────────────────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-11-30 22:34:36 UTC
#> # A tibble: 28 × 15
#>    game_id season_id date       game_date   status home_team        home_team_id
#>      <dbl>     <dbl> <chr>      <chr>       <chr>  <chr>                   <dbl>
#>  1     348         9 2026-05-18 Mon, May 18 4      Ottawa Charge               5
#>  2     349         9 2026-05-20 Wed, May 20 4      Ottawa Charge               5
#>  3     353        10 2026-11-22 Sun, Nov 22 4      Vegas Vanguards            12
#>  4     360        10 2026-11-23 Mon, Nov 23 4      Ottawa Charge               5
#>  5     354        10 2026-11-23 Mon, Nov 23 4      Minnesota Frost             2
#>  6     361        10 2026-11-23 Mon, Nov 23 4      Hamilton Havoc             11
#>  7     356        10 2026-11-23 Mon, Nov 23 4      Boston Fleet                1
#>  8     362        10 2026-11-24 Tue, Nov 24 4      Detroit Clutch             10
#>  9     355        10 2026-11-24 Tue, Nov 24 4      Vancouver Golde…            9
#> 10     357        10 2026-11-24 Tue, Nov 24 4      New York Sirens             4
#> # ℹ 18 more rows
#> # ℹ 8 more variables: home_team_code <chr>, home_score <chr>, away_team <chr>,
#> #   away_team_id <dbl>, away_team_code <chr>, away_score <chr>, period <chr>,
#> #   clock <chr>
# }
```
