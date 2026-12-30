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
#> ℹ Data updated: 2026-12-30 23:07:25 UTC
#> # A tibble: 17 × 7
#>    area                  sog goals shooting_pctg sog_percentile goals_percentile
#>    <chr>               <int> <int>         <dbl>          <dbl>            <dbl>
#>  1 Behind the Net          4     0         0              0.996            0.980
#>  2 Beyond Red Line         1     0         0              0.787            0.926
#>  3 Center Point            2     0         0              0.773            0.939
#>  4 Crease                 11     6         0.546          0.993            1    
#>  5 High Slot              11     2         0.182          0.904            0.924
#>  6 L Circle               16     2         0.125          0.973            0.959
#>  7 L Corner                0     0        NA              0.910            0.995
#>  8 L Net Side              4     2         0.5            0.932            0.995
#>  9 L Point                 1     0         0              0.656            0.939
#> 10 Low Slot               33    10         0.303          0.942            0.989
#> 11 Offensive Neutral …     4     3         0.75           0.971            1    
#> 12 Outside L               5     0         0              0.885            0.896
#> 13 Outside R               4     0         0              0.838            0.892
#> 14 R Circle               15     2         0.133          0.955            0.957
#> 15 R Corner                0     0        NA              0.932            0.995
#> 16 R Net Side              3     1         0.333          0.901            0.986
#> 17 R Point                 1     0         0              0.699            0.960
#> # ℹ 1 more variable: shooting_pctg_percentile <dbl>
# }
```
