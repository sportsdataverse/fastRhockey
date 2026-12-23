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
#> ℹ Data updated: 2026-12-23 05:33:35 UTC
#> # A tibble: 100 × 7
#>    players v2           gp    entity_id g     a     p    
#>    <chr>   <chr>        <chr> <chr>     <chr> <chr> <chr>
#>  1 1       M. Sasson    40    7724      NA    NA    NA   
#>  2 2       C. Fowler    39    3109      NA    NA    NA   
#>  3 3       S. Couturier 39    3364      NA    NA    NA   
#>  4 4       D. Orlov     39    3393      NA    NA    NA   
#>  5 5       M. Scheifele 39    3394      NA    NA    NA   
#>  6 6       A. Lee       39    3473      NA    NA    NA   
#>  7 7       R. Hartman   39    3642      NA    NA    NA   
#>  8 8       V. Trocheck  39    3817      NA    NA    NA   
#>  9 9       M. Weegar    39    3820      NA    NA    NA   
#> 10 10      C. Murphy    39    4062      NA    NA    NA   
#> # ℹ 90 more rows
```
