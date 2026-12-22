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
#> ℹ Data updated: 2026-12-22 02:32:55 UTC
#> # A tibble: 17 × 7
#>    area           sog sog_rank goals goals_rank shooting_pctg shooting_pctg_rank
#>    <chr>        <int>    <int> <int>      <int>         <dbl>              <int>
#>  1 Behind the …     6       25     0         12       NA                      NA
#>  2 Beyond Red …    32       11     2         10        0.0625                 14
#>  3 Center Point    79       12     3         18        0.038                  23
#>  4 Crease          23       31     3         29        0.130                  29
#>  5 High Slot      107       10    15         16        0.140                  22
#>  6 L Circle       100       16    10         15        0.1                    17
#>  7 L Corner         2        9     1          1        0.5                     2
#>  8 L Net Side      13       31     1         24        0.0769                 21
#>  9 L Point         56       21     2         15        0.0357                 17
#> 10 Low Slot       262       11    52          8        0.198                  12
#> 11 Offensive N…    17       25     1         11        0.0588                 12
#> 12 Outside L       46       28     2         14        0.0435                 13
#> 13 Outside R       57        9     3          7        0.0526                 10
#> 14 R Circle        92       21     6         29        0.0652                 29
#> 15 R Corner         1       15     0          4       NA                      NA
#> 16 R Net Side      31        5     2         15        0.0645                 19
#> 17 R Point         69       11     2          9        0.029                  13
# }
```
