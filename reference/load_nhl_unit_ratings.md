# **Load NHL forward line and defense pair ratings from the SportsDataverse data repo**

Loads a rating for every forward line and defense pair with at least 20
minutes together at 5v5, sportsdataverse-py's
[`nhl_unit_ratings()`](https://fastRhockey.sportsdataverse.org/reference/nhl_unit_ratings.md),
from the `nhl_unit_ratings` release tag.

## Usage

``` r
load_nhl_unit_ratings(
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

A `fastRhockey_data` tibble, one row per unit, team and season:

|  |  |  |
|----|----|----|
| col_name | types | description |
| season | integer | Season end year. |
| unit_type | character | `forward_line` (three forwards) or `defense_pair` (two defensemen). |
| team | character | Abbreviation of the team the unit played for. |
| unit_ids | character | The players' NHL ids, sorted and joined with hyphens. |
| unit_players | character | The players' last names in the order of `unit_ids`, joined with hyphens. |
| toi_minutes | double | Minutes the unit was on the ice together at 5v5. |
| on_ice_xgf | double | Expected goals for in those minutes. |
| on_ice_xga | double | Expected goals against in those minutes. |
| on_ice_xgf_pct | double | `on_ice_xgf / (on_ice_xgf + on_ice_xga)`, from 0 to 1. |
| summed_rapm | double | Sum of the players' `xg_rapm` in [`load_nhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_rapm.md). A player without a rating counts as 0. |
| unit_value | double | `summed_rapm` pulled toward the average of the team's units of the same type (its forward lines or its defense pairs), more so for units with little ice time. |

## See also

Other NHL Analytics Loaders:
[`load_nhl_game_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_game_predictions.md),
[`load_nhl_goalie_gsax()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_goalie_gsax.md),
[`load_nhl_player_props()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_player_props.md),
[`load_nhl_score_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_score_distribution.md),
[`load_nhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_rapm.md),
[`load_nhl_skater_war()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_war.md),
[`load_nhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_special_teams_value.md),
[`load_nhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_ratings.md),
[`load_nhl_total_goals_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_total_goals_distribution.md),
[`nhl_analytics_loaders`](https://fastRhockey.sportsdataverse.org/reference/nhl_analytics_loaders.md)

## Examples

``` r
try(load_nhl_unit_ratings(2024))
#> ── nhl_unit_ratings ─────────────────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-27 05:55:29 UTC
#> # A tibble: 2,080 × 11
#>    season unit_type    team  unit_ids        unit_players toi_minutes on_ice_xgf
#>     <int> <chr>        <chr> <chr>           <chr>              <dbl>      <dbl>
#>  1   2024 forward_line EDM   8475786-847793… Hyman-Drais…       377.       33.2 
#>  2   2024 forward_line EDM   8475786-847645… Hyman-Nugen…       601.       42.9 
#>  3   2024 forward_line EDM   8475786-847799… Hyman-Foege…        52.5       5.24
#>  4   2024 forward_line COL   8477476-847749… Lehkonen-Ma…       111.        6.47
#>  5   2024 forward_line COL   8477492-847749… MacKinnon-D…       468.       28.9 
#>  6   2024 forward_line COL   8477476-847749… Lehkonen-Ma…       187.       12.1 
#>  7   2024 forward_line EDM   8474641-847578… Henrique-Hy…        74.2       4.19
#>  8   2024 forward_line FLA   8477493-847793… Barkov-Rein…       404.       21.9 
#>  9   2024 forward_line EDM   8475786-847840… Hyman-McDav…        22.9       1.11
#> 10   2024 forward_line EDM   8475169-847578… Kane-Hyman-…        63.7       3.87
#> # ℹ 2,070 more rows
#> # ℹ 4 more variables: on_ice_xga <dbl>, on_ice_xgf_pct <dbl>,
#> #   summed_rapm <dbl>, unit_value <dbl>
```
