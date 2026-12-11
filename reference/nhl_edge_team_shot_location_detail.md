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
#> ℹ Data updated: 2026-12-11 13:49:41 UTC
#> # A tibble: 17 × 7
#>    area           sog sog_rank goals goals_rank shooting_pctg shooting_pctg_rank
#>    <chr>        <int>    <int> <int>      <int>         <dbl>              <int>
#>  1 Behind the …     6       20     0         11       NA                      NA
#>  2 Beyond Red …    31        3     2          7        0.0645                 15
#>  3 Center Point    70       11     3         14        0.0429                 20
#>  4 Crease          20       30     2         30        0.1                    32
#>  5 High Slot       91        8    12         18        0.132                  21
#>  6 L Circle        92       12     9         14        0.0978                 17
#>  7 L Corner         1       15     1          1        1                       1
#>  8 L Net Side      13       29     1         23        0.0769                 22
#>  9 L Point         53       16     2         12        0.0377                 17
#> 10 Low Slot       226       10    46          9        0.204                  12
#> 11 Offensive N…    15       25     1          9        0.0667                 12
#> 12 Outside L       39       27     2         13        0.0513                 14
#> 13 Outside R       50        8     3          5        0.06                    7
#> 14 R Circle        84       17     6         27        0.0714                 27
#> 15 R Corner         1       11     0          2       NA                      NA
#> 16 R Net Side      28        5     2         13        0.0714                 15
#> 17 R Point         56       14     2          8        0.0357                 10
# }
```
