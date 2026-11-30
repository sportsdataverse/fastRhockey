# **Load NHL goalie GSAx from the SportsDataverse data repo**

Loads season-level goals saved above expected per goalie,
sportsdataverse-py's
[`nhl_goalie_gsax()`](https://fastRhockey.sportsdataverse.org/reference/nhl_goalie_gsax.md)
over the season's
[`load_nhl_pbp_full()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_full.md)
play-by-play, from the `nhl_goalie_gsax` release tag.

## Usage

``` r
load_nhl_goalie_gsax(
  seasons = most_recent_nhl_season(),
  ...,
  dbConnection = NULL,
  tablename = NULL
)
```

## Arguments

- seasons:

  A vector of 4-digit season-ending years (2010 onward), or `TRUE` for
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

A `fastRhockey_data` tibble, one row per goalie-season:

|  |  |  |
|----|----|----|
| col_name | types | description |
| season | integer | Season end year. |
| player_id | integer | The goalie's NHL player id. |
| goalie | character | The goalie's name. |
| shots | integer | Unblocked attempts with xG faced. |
| xga | double | Expected goals against: the sum of those attempts' xG. |
| ga | integer | Goals against among them. |
| gsax | double | Goals saved above expected, `xga - ga`. |
| gsax_per_60 | double | `gsax` per 60 minutes of the goalie's first-to-last-event span, summed over games. |

## See also

Other NHL Analytics Loaders:
[`load_nhl_game_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_game_predictions.md),
[`load_nhl_score_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_score_distribution.md),
[`load_nhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_special_teams_value.md),
[`load_nhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_ratings.md),
[`load_nhl_total_goals_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_total_goals_distribution.md),
[`nhl_analytics_loaders`](https://fastRhockey.sportsdataverse.org/reference/nhl_analytics_loaders.md)

## Examples

``` r
try(load_nhl_goalie_gsax(2024))
#> Warning: Failed to read
#> <https://github.com/sportsdataverse/sportsdataverse-data/releases/download/nhl_goalie_gsax/nhl_goalie_gsax_2024.rds>
#> after 1 attempt.
#> ! The result is incomplete: it is missing this file.
#> ✖ cannot open the connection to
#>   'https://github.com/sportsdataverse/sportsdataverse-data/releases/download/nhl_goalie_gsax/nhl_goalie_gsax_2024.rds';
#>   cannot open URL
#>   'https://github.com/sportsdataverse/sportsdataverse-data/releases/download/nhl_goalie_gsax/nhl_goalie_gsax_2024.rds':
#>   HTTP status was '404 Not Found'
#> ─────────────────────────────────────────────────────────── fastRhockey 1.1.0 ──
#> # A tibble: 0 × 0
```
