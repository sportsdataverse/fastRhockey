# **Get Fox Sports NHL statistical leaders**

**Get Fox Sports NHL statistical leaders**

## Usage

``` r
fox_nhl_league_leaders(category = "scoring", who = "player", page = 0)
```

## Arguments

- category:

  Stat category (default `"scoring"`).

- who:

  `"player"` or `"team"` (default `"player"`).

- page:

  0-based page index (default `0`).

## Value

A `fastRhockey_data` tibble of leaderboard rows (`entity_id` + stat
columns).

## Examples

``` r
 try(fox_nhl_league_leaders("scoring")) 
#> ── Fox Sports NHL league_leaders ────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-04 02:51:08 UTC
#> # A tibble: 100 × 7
#>    players v2           gp    entity_id g     a     p    
#>    <chr>   <chr>        <chr> <chr>     <chr> <chr> <chr>
#>  1 1       S. Couturier 30    3364      NA    NA    NA   
#>  2 2       D. Orlov     30    3393      NA    NA    NA   
#>  3 3       M. Scheifele 30    3394      NA    NA    NA   
#>  4 4       T. Toffoli   30    3448      NA    NA    NA   
#>  5 5       J. Brodin    30    3449      NA    NA    NA   
#>  6 6       A. Lee       30    3473      NA    NA    NA   
#>  7 7       R. Hartman   30    3642      NA    NA    NA   
#>  8 8       V. Trocheck  30    3817      NA    NA    NA   
#>  9 9       M. Weegar    30    3820      NA    NA    NA   
#> 10 10      C. Murphy    30    4062      NA    NA    NA   
#> # ℹ 90 more rows
```
