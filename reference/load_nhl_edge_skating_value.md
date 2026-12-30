# **Load NHL EDGE skating value from the SportsDataverse data repo**

Loads the `nhl_edge_skating_value` release: one skating score per skater
from the regular season's EDGE tracking, the plain average of four
z-scores: top speed, distance skated, speed bursts of 20 to 22 mph and
offensive-zone time. It has no games-played column: join `games_played`
from
[`load_nhl_edge_skater_season()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_skater_season.md)
to set a floor before ranking.

## Usage

``` r
load_nhl_edge_skating_value(
  seasons = most_recent_nhl_season(),
  ...,
  dbConnection = NULL,
  tablename = NULL
)
```

## Arguments

- seasons:

  A vector of 4-digit season-ending years (2022 onward: EDGE data starts
  in 2021-22), or `TRUE` for every published season.

- ...:

  Not used; kept so the signature matches the other `load_*` functions.
  The database write always appends.

- dbConnection:

  A `DBIConnection` object, as returned by
  [`DBI::dbConnect()`](https://dbi.r-dbi.org/reference/dbConnect.html)

- tablename:

  The name of the data table within the database

## Value

A `fastRhockey_data` tibble, one row per skater and season:

|  |  |  |
|----|----|----|
| col_name | types | description |
| player_id | integer | NHL player id of the skater. |
| season | integer | Season's end year (2024 for 2023-24). |
| top_speed | double | Skater's top skating speed from the EDGE data, used as a component of `skating_value`. |
| distance_km | double | Distance the skater covered on the ice, in kilometers, used as a component of `skating_value`. |
| speed_bursts_20 | double | Skating bursts from 20 to 22 mph, used as a component of `skating_value`. |
| oz_time_pct | double | Share of time spent in the offensive zone, as a fraction from 0 to 1, used as a component of `skating_value`. |
| skating_value | double | Weighted mean z-score of top_speed, distance_km, speed_bursts_20 and oz_time_pct across the season's skaters. |
| skating_value_rank | integer | Rank of skating_value in the season, 1 = highest. |

## See also

Other NHL EDGE and Pregame Loaders:
[`load_nhl_edge_goalie_season()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_goalie_season.md),
[`load_nhl_edge_skater_season()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_skater_season.md),
[`load_nhl_edge_team_season()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_team_season.md),
[`load_nhl_pregame_snapshots()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pregame_snapshots.md)

## Examples

``` r
try(load_nhl_edge_skating_value(2026))
#> ── nhl_edge_skating_value ───────────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-25 11:35:25 UTC
#> # A tibble: 940 × 8
#>    player_id season top_speed distance_km speed_bursts_20 oz_time_pct
#>        <int>  <int>     <dbl>       <dbl>           <dbl>       <dbl>
#>  1   8470613   2026      35.6       360.               29       0.425
#>  2   8470621   2026      33.5       223.                3       0.443
#>  3   8471214   2026      34.8       314.               12       0.446
#>  4   8471215   2026      34.6       264.               37       0.449
#>  5   8471675   2026      36.8       333.              129       0.462
#>  6   8471685   2026      34.3       342.               57       0.431
#>  7   8471724   2026      35.6       374.               51       0.429
#>  8   8471817   2026      34.7        98.6              22       0.414
#>  9   8473419   2026      36.1       243.               99       0.460
#> 10   8473422   2026      34.3       162.               15       0.419
#> # ℹ 930 more rows
#> # ℹ 2 more variables: skating_value <dbl>, skating_value_rank <int>
```
