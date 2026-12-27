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
#> ℹ Data updated: 2026-12-27 17:32:59 UTC
#> # A tibble: 17 × 7
#>    area           sog sog_rank goals goals_rank shooting_pctg shooting_pctg_rank
#>    <chr>        <int>    <int> <int>      <int>         <dbl>              <int>
#>  1 Behind the …     8       21     0         13       NA                      NA
#>  2 Beyond Red …    37        6     2         10        0.0541                 16
#>  3 Center Point    88       10     3         19        0.0341                 24
#>  4 Crease          29       26     4         29        0.138                  29
#>  5 High Slot      120        5    16         17        0.133                  24
#>  6 L Circle       107       13    10         17        0.0935                 19
#>  7 L Corner         2       10     1          1        0.5                     1
#>  8 L Net Side      15       30     2         18        0.133                  12
#>  9 L Point         59       23     2         16        0.0339                 17
#> 10 Low Slot       277       10    53          9        0.191                  15
#> 11 Offensive N…    19       21     1         12        0.0526                 13
#> 12 Outside L       50       23     2         15        0.04                   17
#> 13 Outside R       57       15     3          7        0.0526                 11
#> 14 R Circle       100       16     6         29        0.06                   30
#> 15 R Corner         1       15     0          4       NA                      NA
#> 16 R Net Side      33        4     3         10        0.0909                 18
#> 17 R Point         71       12     2          9        0.0282                 13
# }
```
