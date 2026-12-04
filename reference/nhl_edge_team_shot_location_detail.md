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
#> ℹ Data updated: 2026-12-04 02:55:18 UTC
#> # A tibble: 17 × 7
#>    area           sog sog_rank goals goals_rank shooting_pctg shooting_pctg_rank
#>    <chr>        <int>    <int> <int>      <int>         <dbl>              <int>
#>  1 Behind the …     6       19     0         10       NA                      NA
#>  2 Beyond Red …    28        3     2          4        0.0714                 14
#>  3 Center Point    59       11     3         11        0.0508                 17
#>  4 Crease          19       28     2         30        0.105                  31
#>  5 High Slot       82        7    11         15        0.134                  19
#>  6 L Circle        87        6     8         13        0.092                  21
#>  7 L Corner         1       13     1          1        1                       1
#>  8 L Net Side      11       29     0         29       NA                      NA
#>  9 L Point         45       19     2         10        0.0444                 11
#> 10 Low Slot       208        8    46          2        0.221                   6
#> 11 Offensive N…    15       19     1          9        0.0667                 13
#> 12 Outside L       33       29     2          8        0.0606                  9
#> 13 Outside R       44        5     3          5        0.0682                  7
#> 14 R Circle        77       11     6         21        0.0779                 25
#> 15 R Corner         1       10     0          2       NA                      NA
#> 16 R Net Side      23        8     1         15        0.0435                 24
#> 17 R Point         53       12     2          7        0.0377                 10
# }
```
