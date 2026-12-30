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
#> ℹ Data updated: 2026-12-30 07:14:15 UTC
#> # A tibble: 17 × 7
#>    area           sog sog_rank goals goals_rank shooting_pctg shooting_pctg_rank
#>    <chr>        <int>    <int> <int>      <int>         <dbl>              <int>
#>  1 Behind the …     8       22     0         13       NA                      NA
#>  2 Beyond Red …    37        8     2         10        0.0541                 15
#>  3 Center Point    90       10     3         20        0.0333                 24
#>  4 Crease          32       24     6         29        0.188                  28
#>  5 High Slot      125        5    16         19        0.128                  26
#>  6 L Circle       108       15    10         18        0.0926                 20
#>  7 L Corner         2       11     1          1        0.5                     1
#>  8 L Net Side      15       31     2         20        0.133                  11
#>  9 L Point         60       23     2         16        0.0333                 17
#> 10 Low Slot       285        9    55          9        0.193                  15
#> 11 Offensive N…    22       17     2          6        0.0909                  8
#> 12 Outside L       50       28     2         16        0.04                   16
#> 13 Outside R       59       16     3          9        0.0508                 13
#> 14 R Circle       101       19     6         29        0.0594                 31
#> 15 R Corner         1       15     0          4       NA                      NA
#> 16 R Net Side      33        4     3         10        0.0909                 17
#> 17 R Point         74       12     2          9        0.027                  14
# }
```
