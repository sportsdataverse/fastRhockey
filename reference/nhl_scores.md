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
#> ℹ Data updated: 2026-12-04 02:56:27 UTC
#> # A tibble: 12 × 56
#>            id   season game_type game_date  start_time_utc    eastern_utc_offset
#>         <int>    <int>     <int> <chr>      <chr>             <chr>             
#>  1 2026020448 20262027         2 2026-12-03 2026-12-04T00:00… -05:00            
#>  2 2026020449 20262027         2 2026-12-03 2026-12-04T00:00… -05:00            
#>  3 2026020450 20262027         2 2026-12-03 2026-12-04T00:00… -05:00            
#>  4 2026020451 20262027         2 2026-12-03 2026-12-04T00:00… -05:00            
#>  5 2026020453 20262027         2 2026-12-03 2026-12-04T00:00… -05:00            
#>  6 2026020452 20262027         2 2026-12-03 2026-12-04T00:30… -05:00            
#>  7 2026020454 20262027         2 2026-12-03 2026-12-04T01:00… -05:00            
#>  8 2026020455 20262027         2 2026-12-03 2026-12-04T01:00… -05:00            
#>  9 2026020456 20262027         2 2026-12-03 2026-12-04T01:00… -05:00            
#> 10 2026020457 20262027         2 2026-12-03 2026-12-04T03:00… -05:00            
#> 11 2026020458 20262027         2 2026-12-03 2026-12-04T03:00… -05:00            
#> 12 2026020459 20262027         2 2026-12-03 2026-12-04T03:00… -05:00            
#> # ℹ 50 more variables: venue_utc_offset <chr>, tv_broadcasts <list>,
#> #   game_state <chr>, game_schedule_state <chr>, game_center_link <chr>,
#> #   three_min_recap <chr>, neutral_site <lgl>, venue_timezone <chr>,
#> #   period <int>, goals <list>, three_min_recap_fr <chr>, condensed_game <chr>,
#> #   condensed_game_fr <chr>, tickets_link <chr>, tickets_link_fr <chr>,
#> #   team_leaders <list>, venue_default <chr>, away_team_id <int>,
#> #   away_team_abbrev <chr>, away_team_score <int>, away_team_sog <int>, …
# }
```
