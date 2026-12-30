# **Load NHL skater goals and wins above replacement from the SportsDataverse data repo**

Loads goals and wins above replacement per skater, split by where they
came from, sportsdataverse-py's
[`nhl_skater_war()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_war.md),
from the `nhl_skater_war` release tag.

## Usage

``` r
load_nhl_skater_war(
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
| ev_off | double | Goals above replacement from even-strength offense. Read it with `ev_def`: their sum is more certain than the split. |
| ev_def | double | Goals above replacement from even-strength defense. |
| pp | double | Goals above replacement on the power play. |
| pk | double | Goals above replacement on the penalty kill. |
| pens | double | Goals above replacement from penalties drawn less penalties taken. |
| faceoffs | double | Goals above replacement from faceoffs. |
| gar | double | Goals above replacement, the sum of the six columns before it. |
| war | double | Wins above replacement: `gar` divided by goals per win. |

## See also

Other NHL Analytics Loaders:
[`load_nhl_game_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_game_predictions.md),
[`load_nhl_goalie_gsax()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_goalie_gsax.md),
[`load_nhl_player_props()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_player_props.md),
[`load_nhl_score_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_score_distribution.md),
[`load_nhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_rapm.md),
[`load_nhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_special_teams_value.md),
[`load_nhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_ratings.md),
[`load_nhl_total_goals_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_total_goals_distribution.md),
[`load_nhl_unit_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_unit_ratings.md),
[`nhl_analytics_loaders`](https://fastRhockey.sportsdataverse.org/reference/nhl_analytics_loaders.md)

## Examples

``` r
try(load_nhl_skater_war(2024))
#> ── nhl_skater_war ───────────────────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-27 05:55:29 UTC
#> # A tibble: 994 × 10
#>    season player_id ev_off ev_def    pp    pk  pens faceoffs   gar   war
#>     <int>     <int>  <dbl>  <dbl> <dbl> <dbl> <dbl>    <dbl> <dbl> <dbl>
#>  1   2024   8478402  17.8   2.02   5.38 1.67   6.12    -0.3   32.7  5.37
#>  2   2024   8475786  18.6   2.51   5.33 1.88  -0.36    -0.01  28.0  4.60
#>  3   2024   8477492  18.0   2.60   3.24 1.87   2.52    -1.17  27.0  4.45
#>  4   2024   8480803  13.7   6.93   4.90 2.09  -0.9      0     26.7  4.39
#>  5   2024   8479314  15.0  -2.31   3.88 2.11   3.24    -0.05  21.8  3.59
#>  6   2024   8479323   9.14  6.40   2.40 0.602  1.44     0     20.0  3.29
#>  7   2024   8477493   8.68  3.85   2.80 0.668  1.8      2.03  19.8  3.26
#>  8   2024   8478550  13.7  -1.75   4.02 1.20   1.8     -0.08  18.9  3.11
#>  9   2024   8480036   7.53  6.08   2.89 0.836  1.44     0     18.8  3.09
#> 10   2024   8477404  11.2   0.169  4.00 0.761  2.16    -0.11  18.2  2.99
#> # ℹ 984 more rows
```
