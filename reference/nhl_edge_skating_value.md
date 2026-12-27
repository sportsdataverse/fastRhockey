# **NHL EDGE skating value**

One number for a skater's tracked skating: top speed, distance, bursts
of 20 to 22 mph and share of time in the offensive zone, each put on the
scale of the skaters given and averaged. A port of sportsdataverse-py's
`nhl_edge_skating_value()`.

## Usage

``` r
nhl_edge_skating_value(
  detail_frames,
  method = c("zscore", "percentile"),
  include_zone_balance = FALSE
)
```

## Arguments

- detail_frames:

  The skaters to rank, one row each: `player_id`, `season`, `top_speed`,
  `distance_km`, `speed_bursts_20`, `oz_time_pct`, and `dz_time_pct` for
  `include_zone_balance`. The `nhl_edge_skater_*()` functions have them.
  Values are relative to the skaters in it, so pass a season, not one
  player.

- method:

  `"zscore"` averages standard scores; `"percentile"` averages
  percentile ranks, which one extreme value moves less.

- include_zone_balance:

  Adds a fifth part, offensive less defensive zone time.

## Value

A tibble, one row per skater, in the order given:

|                    |         |                                         |
|--------------------|---------|-----------------------------------------|
| col_name           | type    | description                             |
| player_id          | integer | NHL player id.                          |
| season             | integer | Season end year.                        |
| top_speed          | double  | Top speed, as given.                    |
| distance_km        | double  | Distance, as given.                     |
| speed_bursts_20    | double  | Bursts of 20 to 22 mph, as given.       |
| oz_time_pct        | double  | Offensive-zone share of time, as given. |
| skating_value      | double  | The average.                            |
| skating_value_rank | integer | 1 is the highest.                       |

With `include_zone_balance` and a `dz_time_pct` column, also
`oz_dz_time_balance`.

## Details

It has no adjustment for the team: a skater on a team that keeps the
puck spends more time in the offensive zone whoever they are.

## See also

[`nhl_edge_skater_detail()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_skater_detail.md).

## Examples

``` r
# Three skaters' 2023-24 EDGE pages.
skaters <- data.frame(
  player_id = c(8471218, 8473446, 8473449), season = 2024,
  top_speed = c(35.99, 34.142, 35.483), distance_km = c(170.204, 209.8773, 224.8889),
  speed_bursts_20 = c(69, 11, 41), oz_time_pct = c(0.42078722, 0.38063995, 0.42274787)
)
try(nhl_edge_skating_value(skaters))
#> # A tibble: 3 × 8
#>   player_id season top_speed distance_km speed_bursts_20 oz_time_pct
#>       <int>  <int>     <dbl>       <dbl>           <dbl>       <dbl>
#> 1   8471218   2024      36.0        170.              69       0.421
#> 2   8473446   2024      34.1        210.              11       0.381
#> 3   8473449   2024      35.5        225.              41       0.423
#> # ℹ 2 more variables: skating_value <dbl>, skating_value_rank <int>
```
