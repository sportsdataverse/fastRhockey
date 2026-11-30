# **Load NHL special-teams value from the SportsDataverse data repo**

Loads season-level power-play and penalty-kill value per skater,
sportsdataverse-py's `nhl_special_teams_value()` over the season's
[`load_nhl_pbp_full()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_full.md)
and
[`load_nhl_shifts()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_shifts.md),
from the `nhl_special_teams_value` release tag.

## Usage

``` r
load_nhl_special_teams_value(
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

A `fastRhockey_data` tibble, one row per skater-season:

|  |  |  |
|----|----|----|
| col_name | types | description |
| season | integer | Season end year. |
| player_id | integer | The skater's NHL player id. |
| pp_toi_minutes | double | The skater's own power-play time on ice, in minutes. |
| pk_toi_minutes | double | The skater's own penalty-kill time on ice, in minutes. |
| pp_value | double | Power-play goals above the league rate. Each skater carries an equal share of the unit's value (a fifth on a 5v4), so a unit's skaters sum to it. |
| pk_value | double | Penalty-kill value against the league rate, shared the same way. |

## See also

Other NHL Analytics Loaders:
[`load_nhl_game_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_game_predictions.md),
[`load_nhl_goalie_gsax()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_goalie_gsax.md),
[`load_nhl_score_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_score_distribution.md),
[`load_nhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_ratings.md),
[`load_nhl_total_goals_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_total_goals_distribution.md),
[`nhl_analytics_loaders`](https://fastRhockey.sportsdataverse.org/reference/nhl_analytics_loaders.md)

## Examples

``` r
try(load_nhl_special_teams_value(2024))
#> Warning: Failed to read
#> <https://github.com/sportsdataverse/sportsdataverse-data/releases/download/nhl_special_teams_value/nhl_special_teams_value_2024.rds>
#> after 1 attempt.
#> ! The result is incomplete: it is missing this file.
#> ✖ cannot open the connection to
#>   'https://github.com/sportsdataverse/sportsdataverse-data/releases/download/nhl_special_teams_value/nhl_special_teams_value_2024.rds';
#>   cannot open URL
#>   'https://github.com/sportsdataverse/sportsdataverse-data/releases/download/nhl_special_teams_value/nhl_special_teams_value_2024.rds':
#>   HTTP status was '404 Not Found'
#> ─────────────────────────────────────────────────────────── fastRhockey 1.1.0 ──
#> # A tibble: 0 × 0
```
