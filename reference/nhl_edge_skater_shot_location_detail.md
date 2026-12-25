# **NHL Edge Skater Shot Location Detail**

Returns the NHL Edge shot-location detail payload for a single skater
(heatmap-style data). Wraps
`https://api-web.nhle.com/v1/edge/skater-shot-location-detail/{playerId}/...`.
When `season` is `NULL` (default) the `/now` endpoint is used to fetch
the current season.

## Usage

``` r
nhl_edge_skater_shot_location_detail(player_id, season = NULL, game_type = 2)
```

## Arguments

- player_id:

  Integer NHL player ID (e.g., `8478402` for Connor McDavid).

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
| area | character | Shot location area on the ice. |
| sog | integer | Shots on goal from the area. |
| goals | integer | Goals scored from the area. |
| shooting_pctg | numeric | Shooting percentage from the area. |
| sog_percentile | numeric | League percentile rank for shots on goal. |
| goals_percentile | numeric | League percentile rank for goals. |
| shooting_pctg_percentile | numeric | League percentile rank for shooting percentage. |

## Examples

``` r
# \donttest{
  try(nhl_edge_skater_shot_location_detail(player_id = 8478402))
#> ── NHL Edge Skater Shot Location Detail ─────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-25 01:49:42 UTC
#> # A tibble: 17 × 7
#>    area                  sog goals shooting_pctg sog_percentile goals_percentile
#>    <chr>               <int> <int>         <dbl>          <dbl>            <dbl>
#>  1 Behind the Net          4     0         0              0.998            0.98 
#>  2 Beyond Red Line         0     0        NA              0.554            0.929
#>  3 Center Point            2     0         0              0.788            0.942
#>  4 Crease                 10     6         0.6            0.991            1    
#>  5 High Slot              10     1         0.1            0.884            0.800
#>  6 L Circle               14     2         0.143          0.962            0.964
#>  7 L Corner                0     0        NA              0.916            0.995
#>  8 L Net Side              3     2         0.667          0.895            0.995
#>  9 L Point                 1     0         0              0.673            0.942
#> 10 Low Slot               32     9         0.281          0.947            0.98 
#> 11 Offensive Neutral …     4     3         0.75           0.976            1    
#> 12 Outside L               5     0         0              0.898            0.900
#> 13 Outside R               4     0         0              0.844            0.900
#> 14 R Circle               15     2         0.133          0.956            0.960
#> 15 R Corner                0     0        NA              0.935            0.995
#> 16 R Net Side              3     1         0.333          0.913            0.986
#> 17 R Point                 1     0         0              0.704            0.962
#> # ℹ 1 more variable: shooting_pctg_percentile <dbl>
# }
```
