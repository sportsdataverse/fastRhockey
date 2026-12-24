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
#> ℹ Data updated: 2026-12-24 01:01:05 UTC
#> # A tibble: 100 × 7
#>    players v2           gp    entity_id g     a     p    
#>    <chr>   <chr>        <chr> <chr>     <chr> <chr> <chr>
#>  1 1       D. Orlov     40    3393      NA    NA    NA   
#>  2 2       W. Smith     40    7501      NA    NA    NA   
#>  3 3       M. Sasson    40    7724      NA    NA    NA   
#>  4 4       M. Misa      40    8372      NA    NA    NA   
#>  5 5       C. Fowler    39    3109      NA    NA    NA   
#>  6 6       S. Couturier 39    3364      NA    NA    NA   
#>  7 7       M. Scheifele 39    3394      NA    NA    NA   
#>  8 8       T. Toffoli   39    3448      NA    NA    NA   
#>  9 9       A. Lee       39    3473      NA    NA    NA   
#> 10 10      A. Killorn   39    3497      NA    NA    NA   
#> # ℹ 90 more rows
```
