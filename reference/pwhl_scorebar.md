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
#> ℹ Data updated: 2026-12-30 08:43:39 UTC
#> # A tibble: 28 × 15
#>    game_id season_id date       game_date   status home_team        home_team_id
#>      <int>     <int> <chr>      <chr>       <chr>  <chr>                   <int>
#>  1     386        11 2026-12-19 Sat, Dec 19 4      Detroit Clutch             10
#>  2     387        11 2026-12-19 Sat, Dec 19 4      New York Sirens             4
#>  3     388        11 2026-12-20 Sun, Dec 20 4      Minnesota Frost             2
#>  4     544        11 2026-12-20 Sun, Dec 20 4      Toronto Sceptres            6
#>  5     376        11 2026-12-20 Sun, Dec 20 4      Seattle Torrent             8
#>  6     389        11 2026-12-22 Tue, Dec 22 4      Toronto Sceptres            6
#>  7     390        11 2026-12-22 Tue, Dec 22 4      Vancouver Golde…            9
#>  8     391        11 2026-12-23 Wed, Dec 23 4      Ottawa Charge               5
#>  9     392        11 2026-12-23 Wed, Dec 23 4      Seattle Torrent             8
#> 10     393        11 2026-12-26 Sat, Dec 26 4      Montréal Victoi…            3
#> # ℹ 18 more rows
#> # ℹ 8 more variables: home_team_code <chr>, home_score <chr>, away_team <chr>,
#> #   away_team_id <int>, away_team_code <chr>, away_score <chr>, period <chr>,
#> #   clock <chr>
# }
```
