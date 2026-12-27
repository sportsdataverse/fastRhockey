# **Sum NHL shot values by shooter, team, goalie or game**

Adds up
[`nhl_shot_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_value.md)
rows. A port of sportsdataverse-py's `nhl_shot_value_summary()`.

## Usage

``` r
nhl_shot_value_summary(shots, by = "shooter_id")
```

## Arguments

- shots:

  [`nhl_shot_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_value.md)
  output. Filter it first for one strength state or season type.

- by:

  Grouping columns, for example `"shooter_id"`,
  `c("season", "team_abbr")` or `"goalie_id"` (the totals are then what
  the goalie faced). Rows with an `NA` in the first column are dropped,
  so `"goalie_id"` leaves out empty nets.

## Value

A tibble, one row per group, most `xg` first: the `by` columns, the
counts `shot_attempts`, `unblocked_attempts`, `shots_on_goal` and
`goals`, the sums of the xG columns, `score_venue_adjusted_attempts` and
`score_venue_adjusted_unblocked`, `rebound_shots`, `rebound_goals`,
`rebound_xg` and `rebound_xg_generated`, the shots, xG and goals in each
danger band (`low_danger_shots`, ...), how the shots ended
(`rebounds_generated`, `shots_frozen`, `shots_play_stopped`,
`shots_continued_in_zone`, `shots_continued_out_of_zone`), and the sums
of the outcome chances and of the `created_xg` columns, `NA` when the
plays carry none.

## Examples

``` r
# Downloads a season of play-by-play.
try({
  shots <- nhl_shot_value(load_nhl_pbp_full(2026), xg_scored = TRUE)
  head(nhl_shot_value_summary(shots, c("season", "shooter_id")))
})
#> # A tibble: 6 × 39
#>     season shooter_id shot_attempts unblocked_attempts shots_on_goal goals    xg
#>      <int>      <int>         <int>              <int>         <int> <int> <dbl>
#> 1 20252026    8477492           702                546           399    60  51.8
#> 2 20252026    8478402           537                452           327    49  47.1
#> 3 20252026    8481540           539                448           301    57  44.5
#> 4 20252026    8482093           456                395           271    36  41.9
#> 5 20252026    8478864           607                473           294    49  41.5
#> 6 20252026    8480027           595                458           325    50  41.3
#> # ℹ 32 more variables: flurry_adjusted_xg <dbl>, score_venue_adjusted_xg <dbl>,
#> #   flurry_score_venue_adjusted_xg <dbl>, score_venue_adjusted_attempts <dbl>,
#> #   score_venue_adjusted_unblocked <dbl>, rebound_shots <int>,
#> #   rebound_goals <int>, rebound_xg <dbl>, rebound_xg_generated <dbl>,
#> #   low_danger_shots <int>, low_danger_xg <dbl>, low_danger_goals <int>,
#> #   medium_danger_shots <int>, medium_danger_xg <dbl>,
#> #   medium_danger_goals <int>, high_danger_shots <int>, high_danger_xg <dbl>, …
```
