# **Load NHL skater RAPM from the SportsDataverse data repo**

Loads regularized adjusted plus-minus per skater, in expected goals per
60 minutes at 5v5, sportsdataverse-py's
[`nhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_rapm.md)
over the season's play-by-play and shifts, from the `nhl_skater_rapm`
release tag.

## Usage

``` r
load_nhl_skater_rapm(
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
| xg_rapm_off | double | Effect on the skater's own team's expected goals per 60 minutes at 5v5, with teammates and opponents held fixed. Higher is better. |
| xg_rapm_def | double | Effect on the opponent's expected goals per 60 minutes, with the sign turned round: positive means fewer allowed. |
| xg_rapm | double | `xg_rapm_off + xg_rapm_def`. |
| toi_minutes | double | The skater's 5v5 minutes in the season. |

## See also

Other NHL Analytics Loaders:
[`load_nhl_game_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_game_predictions.md),
[`load_nhl_goalie_gsax()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_goalie_gsax.md),
[`load_nhl_player_props()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_player_props.md),
[`load_nhl_score_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_score_distribution.md),
[`load_nhl_skater_war()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_war.md),
[`load_nhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_special_teams_value.md),
[`load_nhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_ratings.md),
[`load_nhl_total_goals_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_total_goals_distribution.md),
[`load_nhl_unit_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_unit_ratings.md),
[`nhl_analytics_loaders`](https://fastRhockey.sportsdataverse.org/reference/nhl_analytics_loaders.md)

## Examples

``` r
try(load_nhl_skater_rapm(2024))
#> ── nhl_skater_rapm ──────────────────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-27 05:55:29 UTC
#> # A tibble: 927 × 6
#>    season player_id xg_rapm_off xg_rapm_def  xg_rapm toi_minutes
#>     <int>     <int>       <dbl>       <dbl>    <dbl>       <dbl>
#>  1   2024   8470600     -0.119      0.122    0.00332       1689.
#>  2   2024   8470604     -0.182     -0.0637  -0.246          656.
#>  3   2024   8470610      0.0511     0.00239  0.0535         483.
#>  4   2024   8470613      0.100     -0.0485   0.0519        1447.
#>  5   2024   8470621      0.0223     0.0698   0.0920         781.
#>  6   2024   8470794     -0.0933    -0.0123  -0.106         1341.
#>  7   2024   8470966      0.140      0.0141   0.154          621.
#>  8   2024   8471214      0.0233    -0.407   -0.383         1120.
#>  9   2024   8471215      0.0991    -0.130   -0.0313        1138.
#> 10   2024   8471218     -0.0166    -0.149   -0.165          618.
#> # ℹ 917 more rows
```
