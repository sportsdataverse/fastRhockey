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
#> ℹ Data updated: 2026-12-12 04:34:28 UTC
#> # A tibble: 27 × 15
#>    game_id season_id date       game_date   status home_team        home_team_id
#>      <dbl>     <dbl> <chr>      <chr>       <chr>  <chr>                   <dbl>
#>  1     363        10 2026-11-29 Sun, Nov 29 4      San Jose Sea Li…           13
#>  2     364        10 2026-11-30 Mon, Nov 30 4      Seattle Torrent             8
#>  3     365        11 2026-12-05 Sat, Dec 5  4      Vancouver Golde…            9
#>  4     366        11 2026-12-05 Sat, Dec 5  4      Montréal Victoi…            3
#>  5     367        11 2026-12-05 Sat, Dec 5  4      San Jose Sea Li…           13
#>  6     368        11 2026-12-06 Sun, Dec 6  4      Ottawa Charge               5
#>  7     369        11 2026-12-06 Sun, Dec 6  4      New York Sirens             4
#>  8     370        11 2026-12-06 Sun, Dec 6  4      Vegas Vanguards            12
#>  9     371        11 2026-12-08 Tue, Dec 8  4      Toronto Sceptres            6
#> 10     372        11 2026-12-09 Wed, Dec 9  4      Boston Fleet                1
#> # ℹ 17 more rows
#> # ℹ 8 more variables: home_team_code <chr>, home_score <chr>, away_team <chr>,
#> #   away_team_id <dbl>, away_team_code <chr>, away_score <chr>, period <chr>,
#> #   clock <chr>
# }
```
