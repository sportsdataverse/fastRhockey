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
#> ℹ Data updated: 2026-12-05 19:12:41 UTC
#> # A tibble: 12 × 43
#>            id   season game_type game_date  start_time_utc    eastern_utc_offset
#>         <int>    <int>     <int> <chr>      <chr>             <chr>             
#>  1 2026020464 20262027         2 2026-12-05 2026-12-05T18:00… -05:00            
#>  2 2026020465 20262027         2 2026-12-05 2026-12-05T18:00… -05:00            
#>  3 2026020466 20262027         2 2026-12-05 2026-12-05T19:00… -05:00            
#>  4 2026020467 20262027         2 2026-12-05 2026-12-05T20:00… -05:00            
#>  5 2026020468 20262027         2 2026-12-05 2026-12-05T20:30… -05:00            
#>  6 2026020469 20262027         2 2026-12-05 2026-12-06T00:00… -05:00            
#>  7 2026020470 20262027         2 2026-12-05 2026-12-06T00:00… -05:00            
#>  8 2026020471 20262027         2 2026-12-05 2026-12-06T00:00… -05:00            
#>  9 2026020472 20262027         2 2026-12-05 2026-12-06T00:00… -05:00            
#> 10 2026020473 20262027         2 2026-12-05 2026-12-06T01:00… -05:00            
#> 11 2026020474 20262027         2 2026-12-05 2026-12-06T03:00… -05:00            
#> 12 2026020475 20262027         2 2026-12-05 2026-12-06T03:00… -05:00            
#> # ℹ 37 more variables: venue_utc_offset <chr>, tv_broadcasts <list>,
#> #   game_state <chr>, game_schedule_state <chr>, game_center_link <chr>,
#> #   neutral_site <lgl>, venue_timezone <chr>, period <int>, goals <list>,
#> #   tickets_link <chr>, tickets_link_fr <chr>, team_leaders <list>,
#> #   venue_default <chr>, away_team_id <int>, away_team_abbrev <chr>,
#> #   away_team_score <int>, away_team_sog <int>, away_team_logo <chr>,
#> #   away_team_record <chr>, away_team_odds <list>, …
# }
```
