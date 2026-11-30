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
#> ℹ Data updated: 2026-11-30 22:33:58 UTC
#> # A tibble: 6 × 48
#>           id   season game_type game_date  start_time_utc     eastern_utc_offset
#>        <int>    <int>     <int> <chr>      <chr>              <chr>             
#> 1 2026020430 20262027         2 2026-11-30 2026-11-30T18:00:… -05:00            
#> 2 2026020431 20262027         2 2026-11-30 2026-12-01T00:00:… -05:00            
#> 3 2026020432 20262027         2 2026-11-30 2026-12-01T00:00:… -05:00            
#> 4 2026020433 20262027         2 2026-11-30 2026-12-01T00:30:… -05:00            
#> 5 2026020434 20262027         2 2026-11-30 2026-12-01T00:30:… -05:00            
#> 6 2026020435 20262027         2 2026-11-30 2026-12-01T02:30:… -05:00            
#> # ℹ 42 more variables: venue_utc_offset <chr>, tv_broadcasts <list>,
#> #   game_state <chr>, game_schedule_state <chr>, game_center_link <chr>,
#> #   three_min_recap <chr>, three_min_recap_fr <chr>, condensed_game <chr>,
#> #   condensed_game_fr <chr>, neutral_site <lgl>, venue_timezone <chr>,
#> #   period <int>, goals <list>, tickets_link <chr>, tickets_link_fr <chr>,
#> #   team_leaders <list>, venue_default <chr>, away_team_id <int>,
#> #   away_team_abbrev <chr>, away_team_score <int>, away_team_sog <int>, …
# }
```
