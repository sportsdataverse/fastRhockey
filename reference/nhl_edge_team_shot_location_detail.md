# **NHL Edge Team Shot Location Detail**

Returns the NHL Edge shot-location detail payload for a single team.
Wraps
`https://api-web.nhle.com/v1/edge/team-shot-location-detail/{teamId}/...`.
When `season` is `NULL` (default) the `/now` endpoint is used to fetch
the current season.

## Usage

``` r
nhl_edge_team_shot_location_detail(team_id, season = NULL, game_type = 2)
```

## Arguments

- team_id:

  Integer NHL team ID (e.g., `10` for Toronto Maple Leafs).

- season:

  Optional 4-digit end-year (e.g., `2025` for the 2024-25 season), an
  8-character API season (e.g., `"20242025"`), or `NULL` (default) for
  the current season via the `/now` endpoint.

- game_type:

  Integer game type. 1 = preseason, 2 = regular season (default), 3 =
  playoffs.

## Value

A data frame (`fastRhockey_data`) with the following columns:

|  |  |  |
|----|----|----|
| col_name | types | description |
| area | character | Shot-location area on the ice. |
| sog | integer | Shots on goal from the area. |
| sog_rank | integer | League rank for shots on goal from the area. |
| goals | integer | Goals scored from the area. |
| goals_rank | integer | League rank for goals scored from the area. |
| shooting_pctg | numeric | Shooting percentage from the area. |
| shooting_pctg_rank | integer | League rank for shooting percentage from the area. |

## Examples

``` r
# \donttest{
  try(nhl_edge_team_shot_location_detail(team_id = 10))
#> ── NHL Edge Team Shot Location Detail ───────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-11-30 02:09:29 UTC
#> # A tibble: 17 × 7
#>    area           sog sog_rank goals goals_rank shooting_pctg shooting_pctg_rank
#>    <chr>        <int>    <int> <int>      <int>         <dbl>              <int>
#>  1 Behind the …     6       17     0         10       NA                      NA
#>  2 Beyond Red …    28        2     2          4        0.0714                 13
#>  3 Center Point    58       11     3         10        0.0517                 16
#>  4 Crease          19       26     2         30        0.105                  32
#>  5 High Slot       79        9    11         13        0.139                  18
#>  6 L Circle        85        4     8         12        0.0941                 20
#>  7 L Corner         1       12     1          1        1                       1
#>  8 L Net Side      10       29     0         29       NA                      NA
#>  9 L Point         42       19     2         10        0.0476                 14
#> 10 Low Slot       197        9    43          3        0.218                   6
#> 11 Offensive N…    15       18     1          7        0.0667                 12
#> 12 Outside L       31       30     2          8        0.0645                  7
#> 13 Outside R       44        4     3          5        0.0682                  7
#> 14 R Circle        74        9     6         20        0.0811                 25
#> 15 R Corner         1       10     0          2       NA                      NA
#> 16 R Net Side      21        9     1         15        0.0476                 23
#> 17 R Point         51       11     2          7        0.0392                 10
# }
```
