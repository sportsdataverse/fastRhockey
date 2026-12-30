# **Load forecasts of upcoming PWHL games from the SportsDataverse data repo**

Loads the forecasts of the season's games still to be played,
sportsdataverse-py's `pwhl_upcoming_predictions()`, from the
`pwhl_upcoming_predictions` release tag. The file is built again after
each daily PWHL build, and every game in it uses the ratings of that day
(`as_of_date`), however far off it is. A game that has been played
leaves the table and is then in
[`load_pwhl_game_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_game_predictions.md).
A game of a team that has not played yet this season has `NA`
predictions. When the season is over the table has no rows. Only the
current file is kept, so read `as_of_date` to see how fresh it is.

## Usage

``` r
load_pwhl_upcoming_predictions(
  seasons = most_recent_pwhl_season(),
  ...,
  dbConnection = NULL,
  tablename = NULL
)
```

## Arguments

- seasons:

  A vector of 4-digit season-ending years (2027 onward), or `TRUE` for
  every published season.

- ...:

  Not used; kept so the signature matches the other `load_*` functions.
  The database write always appends.

- dbConnection:

  A `DBIConnection` object, as returned by
  [`DBI::dbConnect()`](https://dbi.r-dbi.org/reference/dbConnect.html)

- tablename:

  The name of the data table within the database

## Value

A `fastRhockey_data` tibble, one row per game still to be played:

|  |  |  |
|----|----|----|
| col_name | types | description |
| season | integer | Season end year. |
| game_id | integer | HockeyTech game id. |
| game_date | Date | Game date. |
| as_of_date | Date | The day the file was built: the forecast uses only games before it. |
| home_team | character | Home team name. |
| away_team | character | Away team name. |
| neutral_site | logical | Always `FALSE`: the league does not mark neutral-site games. |
| exp_margin | double | Expected home-minus-away goal margin. |
| home_win_prob | double | Home win probability (overtime and shootout included). |
| exp_total | double | Expected total goals. |
| market_edge | double | Model minus market; `NA` without a market line (always, in the release). |
| home_reg_win_prob | double | Home win probability after 60 minutes. |
| reg_tie_prob | double | Probability of a tie after 60 minutes. |
| away_reg_win_prob | double | Away win probability after 60 minutes. |
| exp_home_reg_goals | double | Expected home goals in regulation. |
| exp_away_reg_goals | double | Expected away goals in regulation. |

## See also

Other PWHL Analytics Loaders:
[`load_pwhl_game_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_game_predictions.md),
[`load_pwhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_special_teams_value.md),
[`load_pwhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_team_ratings.md),
[`pwhl_analytics_loaders`](https://fastRhockey.sportsdataverse.org/reference/pwhl_analytics_loaders.md)

## Examples

``` r
try(load_pwhl_upcoming_predictions())
#> ── pwhl_upcoming_predictions ────────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-30 16:57:14 UTC
#> # A tibble: 143 × 16
#>    season game_id game_date  as_of_date home_team away_team neutral_site
#>     <int>   <int> <date>     <date>     <chr>     <chr>     <lgl>       
#>  1   2027     401 2026-12-30 2026-12-30 San Jose  Boston    FALSE       
#>  2   2027     402 2026-12-31 2026-12-30 Seattle   New York  FALSE       
#>  3   2027     403 2026-12-31 2026-12-30 Minnesota Hamilton  FALSE       
#>  4   2027     404 2027-01-02 2026-12-30 Boston    Ottawa    FALSE       
#>  5   2027     405 2027-01-02 2026-12-30 Vancouver New York  FALSE       
#>  6   2027     406 2027-01-03 2026-12-30 Minnesota San Jose  FALSE       
#>  7   2027     407 2027-01-03 2026-12-30 Hamilton  Vegas     FALSE       
#>  8   2027     408 2027-01-03 2026-12-30 Toronto   Montréal  FALSE       
#>  9   2027     409 2027-01-05 2026-12-30 Hamilton  Detroit   FALSE       
#> 10   2027     410 2027-01-05 2026-12-30 Vancouver Ottawa    FALSE       
#> # ℹ 133 more rows
#> # ℹ 9 more variables: exp_margin <dbl>, home_win_prob <dbl>, exp_total <dbl>,
#> #   market_edge <dbl>, home_reg_win_prob <dbl>, reg_tie_prob <dbl>,
#> #   away_reg_win_prob <dbl>, exp_home_reg_goals <dbl>, exp_away_reg_goals <dbl>
```
