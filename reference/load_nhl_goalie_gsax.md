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
[`load_nhl_player_props()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_player_props.md),
[`load_nhl_score_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_score_distribution.md),
[`load_nhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_rapm.md),
[`load_nhl_skater_war()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_war.md),
[`load_nhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_special_teams_value.md),
[`load_nhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_ratings.md),
[`load_nhl_total_goals_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_total_goals_distribution.md),
[`load_nhl_unit_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_unit_ratings.md),
[`nhl_analytics_loaders`](https://fastRhockey.sportsdataverse.org/reference/nhl_analytics_loaders.md)

## Examples

``` r
try(load_nhl_goalie_gsax(2024))
#> ── nhl_goalie_gsax ──────────────────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-27 05:55:29 UTC
#> # A tibble: 98 × 8
#>    season player_id goalie            shots   xga    ga  gsax gsax_per_60
#>     <int>     <int> <chr>             <int> <dbl> <int> <dbl>       <dbl>
#>  1   2024   8480280 Jeremy Swayman     2451 156.    133  22.9       0.418
#>  2   2024   8478048 Igor Shesterkin    3112 198.    180  18.4       0.257
#>  3   2024   8476412 Jordan Binnington  2573 172.    156  16.0       0.290
#>  4   2024   8475883 Frederik Andersen  1019  71.2    56  15.2       0.585
#>  5   2024   8479496 David Rittich       968  68.8    54  14.8       0.597
#>  6   2024   8474593 Jacob Markstrom    2009 146.    131  14.8       0.312
#>  7   2024   8476932 Anthony Stolarz    1052  68.0    54  14.0       0.540
#>  8   2024   8476999 Linus Ullmark      1823 122.    108  13.6       0.329
#>  9   2024   8477967 Thatcher Demko     2130 138.    125  13.0       0.253
#> 10   2024   8476945 Connor Hellebuyck  2810 179.    166  12.7       0.198
#> # ℹ 88 more rows
```
