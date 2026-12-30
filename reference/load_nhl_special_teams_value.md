# **Load NHL special-teams value from the SportsDataverse data repo**

Loads season-level power-play and penalty-kill value per skater,
sportsdataverse-py's
[`nhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_special_teams_value.md)
over the season's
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
[`load_nhl_player_props()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_player_props.md),
[`load_nhl_score_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_score_distribution.md),
[`load_nhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_rapm.md),
[`load_nhl_skater_war()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_war.md),
[`load_nhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_ratings.md),
[`load_nhl_total_goals_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_total_goals_distribution.md),
[`load_nhl_unit_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_unit_ratings.md),
[`nhl_analytics_loaders`](https://fastRhockey.sportsdataverse.org/reference/nhl_analytics_loaders.md)

## Examples

``` r
try(load_nhl_special_teams_value(2024))
#> ── nhl_special_teams_value ──────────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-26 11:17:40 UTC
#> # A tibble: 899 × 6
#>    season player_id pp_toi_minutes pk_toi_minutes pp_value pk_value
#>     <int>     <int>          <dbl>          <dbl>    <dbl>    <dbl>
#>  1   2024   8478402           257.           181.     5.38    1.67 
#>  2   2024   8475786           238.           162.     5.33    1.88 
#>  3   2024   8477934           265.           201.     4.98    1.55 
#>  4   2024   8480803           265.           186.     4.90    2.09 
#>  5   2024   8476454           312.           282.     4.52    0.666
#>  6   2024   8478550           248.           150.     4.02    1.20 
#>  7   2024   8477404           191.           116.     4.00    0.761
#>  8   2024   8479314           282.           214.     3.88    2.11 
#>  9   2024   8476453           231.           170.     3.82    1.35 
#> 10   2024   8477409           219.           145.     3.71    1.69 
#> # ℹ 889 more rows
```
