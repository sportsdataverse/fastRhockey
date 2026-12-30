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
#> ℹ Data updated: 2026-12-30 08:29:59 UTC
#> # A tibble: 100 × 7
#>    players v2            gp    entity_id g     a     p    
#>    <chr>   <chr>         <chr> <chr>     <chr> <chr> <chr>
#>  1 1       D. Orlov      43    3393      NA    NA    NA   
#>  2 2       W. Smith      43    7501      NA    NA    NA   
#>  3 3       T. Toffoli    42    3448      NA    NA    NA   
#>  4 4       B. Goodrow    42    3744      NA    NA    NA   
#>  5 5       D. Nurse      42    3792      NA    NA    NA   
#>  6 6       M. Kesselring 42    6931      NA    NA    NA   
#>  7 7       I. Stenberg   42    8772      NA    NA    NA   
#>  8 8       C. Fowler     41    3109      NA    NA    NA   
#>  9 9       B. McNabb     41    3271      NA    NA    NA   
#> 10 10      S. Couturier  41    3364      NA    NA    NA   
#> # ℹ 90 more rows
```
