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
#> ℹ Data updated: 2027-01-01 02:03:31 UTC
#> # A tibble: 8 × 61
#>           id   season game_type game_date  start_time_utc     eastern_utc_offset
#>        <int>    <int>     <int> <chr>      <chr>              <chr>             
#> 1 2026020642 20262027         2 2026-12-31 2026-12-31T19:00:… -05:00            
#> 2 2026020643 20262027         2 2026-12-31 2026-12-31T19:00:… -05:00            
#> 3 2026020644 20262027         2 2026-12-31 2026-12-31T19:00:… -05:00            
#> 4 2026020645 20262027         2 2026-12-31 2026-12-31T19:00:… -05:00            
#> 5 2026020646 20262027         2 2026-12-31 2026-12-31T20:00:… -05:00            
#> 6 2026020647 20262027         2 2026-12-31 2026-12-31T23:00:… -05:00            
#> 7 2026020648 20262027         2 2026-12-31 2027-01-01T01:00:… -05:00            
#> 8 2026020649 20262027         2 2026-12-31 2027-01-01T02:00:… -05:00            
#> # ℹ 55 more variables: venue_utc_offset <chr>, tv_broadcasts <list>,
#> #   game_state <chr>, game_schedule_state <chr>, game_center_link <chr>,
#> #   three_min_recap <chr>, three_min_recap_fr <chr>, condensed_game <chr>,
#> #   condensed_game_fr <chr>, neutral_site <lgl>, venue_timezone <chr>,
#> #   period <int>, goals <list>, tickets_link <chr>, tickets_link_fr <chr>,
#> #   team_leaders <list>, venue_default <chr>, away_team_id <int>,
#> #   away_team_abbrev <chr>, away_team_score <int>, away_team_sog <int>, …
# }
```
