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
#> ℹ Data updated: 2026-12-05 04:51:28 UTC
#> # A tibble: 17 × 7
#>    area           sog sog_rank goals goals_rank shooting_pctg shooting_pctg_rank
#>    <chr>        <int>    <int> <int>      <int>         <dbl>              <int>
#>  1 Behind the …     6       19     0         10       NA                      NA
#>  2 Beyond Red …    29        3     2          7        0.069                  15
#>  3 Center Point    66       10     3         11        0.0455                 17
#>  4 Crease          19       29     2         30        0.105                  31
#>  5 High Slot       87        7    11         17        0.126                  24
#>  6 L Circle        88        8     8         14        0.0909                 21
#>  7 L Corner         1       13     1          1        1                       1
#>  8 L Net Side      11       29     0         30       NA                      NA
#>  9 L Point         47       17     2         10        0.0426                 12
#> 10 Low Slot       212        8    46          4        0.217                   6
#> 11 Offensive N…    15       19     1          9        0.0667                 11
#> 12 Outside L       33       29     2          9        0.0606                 10
#> 13 Outside R       46        5     3          5        0.0652                  8
#> 14 R Circle        79       11     6         22        0.0759                 26
#> 15 R Corner         1       10     0          2       NA                      NA
#> 16 R Net Side      27        2     2         13        0.0741                 17
#> 17 R Point         54       13     2          7        0.037                  10
# }
```
