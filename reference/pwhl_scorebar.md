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
| game_id        | integer   | Unique game identifier.                  |
| season_id      | integer   | Season identifier.                       |
| date           | character | Game date.                               |
| game_date      | character | Game date.                               |
| status         | character | Status of the game.                      |
| home_team      | character | Home team name.                          |
| home_team_id   | integer   | Home team identifier.                    |
| home_team_code | character | Home team abbreviation.                  |
| home_score     | character | Home team score.                         |
| away_team      | character | Away team name.                          |
| away_team_id   | integer   | Away team identifier.                    |
| away_team_code | character | Away team abbreviation.                  |
| away_score     | character | Away team score.                         |
| period         | character | Current period for live/completed games. |
| clock          | character | Current clock time for live games.       |

## Examples

``` r
# \donttest{
  try(pwhl_scorebar(days_back = 7, days_ahead = 7))
#> ── PWHL Scorebar ────────────────────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-23 05:38:50 UTC
#> # A tibble: 28 × 15
#>    game_id season_id date       game_date   status home_team        home_team_id
#>      <int>     <int> <chr>      <chr>       <chr>  <chr>                   <int>
#>  1     373        11 2026-12-12 Sat, Dec 12 4      Detroit Clutch             10
#>  2     379        11 2026-12-12 Sat, Dec 12 4      Montréal Victoi…            3
#>  3     380        11 2026-12-12 Sat, Dec 12 4      Toronto Sceptres            6
#>  4     381        11 2026-12-12 Sat, Dec 12 4      Vancouver Golde…            9
#>  5     374        11 2026-12-13 Sun, Dec 13 4      Hamilton Havoc             11
#>  6     375        11 2026-12-13 Sun, Dec 13 4      Minnesota Frost             2
#>  7     382        11 2026-12-15 Tue, Dec 15 4      Ottawa Charge               5
#>  8     383        11 2026-12-16 Wed, Dec 16 4      Boston Fleet                1
#>  9     384        11 2026-12-17 Thu, Dec 17 4      Hamilton Havoc             11
#> 10     385        11 2026-12-17 Thu, Dec 17 4      Minnesota Frost             2
#> # ℹ 18 more rows
#> # ℹ 8 more variables: home_team_code <chr>, home_score <chr>, away_team <chr>,
#> #   away_team_id <int>, away_team_code <chr>, away_score <chr>, period <chr>,
#> #   clock <chr>
# }
```
