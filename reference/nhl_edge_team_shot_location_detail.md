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
#> ℹ Data updated: 2026-12-24 02:21:48 UTC
#> # A tibble: 17 × 7
#>    area           sog sog_rank goals goals_rank shooting_pctg shooting_pctg_rank
#>    <chr>        <int>    <int> <int>      <int>         <dbl>              <int>
#>  1 Behind the …     7       21     0         13       NA                      NA
#>  2 Beyond Red …    35        8     2         10        0.0571                 14
#>  3 Center Point    87        8     3         18        0.0345                 24
#>  4 Crease          25       31     3         29        0.12                   29
#>  5 High Slot      115        6    16         15        0.139                  22
#>  6 L Circle       103       15    10         16        0.0971                 17
#>  7 L Corner         2        9     1          1        0.5                     1
#>  8 L Net Side      15       30     2         18        0.133                  12
#>  9 L Point         58       22     2         16        0.0345                 17
#> 10 Low Slot       268       10    52         10        0.194                  14
#> 11 Offensive N…    19       21     1         11        0.0526                 13
#> 12 Outside L       48       26     2         15        0.0417                 16
#> 13 Outside R       57       14     3          7        0.0526                 11
#> 14 R Circle        97       17     6         29        0.0619                 30
#> 15 R Corner         1       15     0          4       NA                      NA
#> 16 R Net Side      33        4     3         10        0.0909                 18
#> 17 R Point         71       12     2          9        0.0282                 13
# }
```
