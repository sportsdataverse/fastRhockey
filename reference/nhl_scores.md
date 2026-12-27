# **NHL Scores**

Returns scores for all games on a given date.

## Usage

``` r
nhl_scores(date = NULL)
```

## Arguments

- date:

  Character date in "YYYY-MM-DD" format. If NULL, returns current
  scores.

## Value

Returns a data frame with game scores.

## Examples

``` r
# \donttest{
  try(nhl_scores())
#> ── NHL Scores ───────────────────────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-27 19:04:33 UTC
#> # A tibble: 7 × 30
#>           id   season game_type game_date  start_time_utc     eastern_utc_offset
#>        <int>    <int>     <int> <chr>      <chr>              <chr>             
#> 1 2026020612 20262027         2 2026-12-27 2026-12-27T20:00:… -05:00            
#> 2 2026020614 20262027         2 2026-12-27 2026-12-27T22:00:… -05:00            
#> 3 2026020613 20262027         2 2026-12-27 2026-12-27T23:00:… -05:00            
#> 4 2026020615 20262027         2 2026-12-27 2026-12-28T00:00:… -05:00            
#> 5 2026020616 20262027         2 2026-12-27 2026-12-28T00:00:… -05:00            
#> 6 2026020617 20262027         2 2026-12-27 2026-12-28T00:00:… -05:00            
#> 7 2026020618 20262027         2 2026-12-27 2026-12-28T01:00:… -05:00            
#> # ℹ 24 more variables: venue_utc_offset <chr>, tv_broadcasts <list>,
#> #   game_state <chr>, game_schedule_state <chr>, game_center_link <chr>,
#> #   neutral_site <lgl>, venue_timezone <chr>, tickets_link <chr>,
#> #   tickets_link_fr <chr>, team_leaders <list>, venue_default <chr>,
#> #   away_team_id <int>, away_team_abbrev <chr>, away_team_record <chr>,
#> #   away_team_logo <chr>, away_team_odds <list>, away_team_name_default <chr>,
#> #   away_team_name_fr <chr>, home_team_id <int>, home_team_abbrev <chr>, …
# }
```
