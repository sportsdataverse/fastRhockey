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
#> ℹ Data updated: 2026-12-27 03:56:30 UTC
#> # A tibble: 11 × 50
#>            id   season game_type game_date  start_time_utc    eastern_utc_offset
#>         <int>    <int>     <int> <chr>      <chr>             <chr>             
#>  1 2026020601 20262027         2 2026-12-26 2026-12-26T23:00… -05:00            
#>  2 2026020602 20262027         2 2026-12-26 2026-12-27T00:00… -05:00            
#>  3 2026020603 20262027         2 2026-12-26 2026-12-27T00:00… -05:00            
#>  4 2026020604 20262027         2 2026-12-26 2026-12-27T00:00… -05:00            
#>  5 2026020606 20262027         2 2026-12-26 2026-12-27T00:00… -05:00            
#>  6 2026020607 20262027         2 2026-12-26 2026-12-27T00:00… -05:00            
#>  7 2026020608 20262027         2 2026-12-26 2026-12-27T00:00… -05:00            
#>  8 2026020605 20262027         2 2026-12-26 2026-12-27T01:00… -05:00            
#>  9 2026020609 20262027         2 2026-12-26 2026-12-27T03:00… -05:00            
#> 10 2026020610 20262027         2 2026-12-26 2026-12-27T03:00… -05:00            
#> 11 2026020611 20262027         2 2026-12-26 2026-12-27T03:00… -05:00            
#> # ℹ 44 more variables: venue_utc_offset <chr>, tv_broadcasts <list>,
#> #   game_state <chr>, game_schedule_state <chr>, game_center_link <chr>,
#> #   three_min_recap <chr>, three_min_recap_fr <chr>, condensed_game <chr>,
#> #   neutral_site <lgl>, venue_timezone <chr>, period <int>, goals <list>,
#> #   condensed_game_fr <chr>, team_leaders <list>, venue_default <chr>,
#> #   away_team_id <int>, away_team_abbrev <chr>, away_team_score <int>,
#> #   away_team_sog <int>, away_team_logo <chr>, away_team_name_default <chr>, …
# }
```
