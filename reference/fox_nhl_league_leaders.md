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
#> ℹ Data updated: 2026-12-05 04:47:06 UTC
#> # A tibble: 100 × 7
#>    players v2           gp    entity_id g     a     p    
#>    <chr>   <chr>        <chr> <chr>     <chr> <chr> <chr>
#>  1 1       D. Orlov     32    3393      NA    NA    NA   
#>  2 2       T. Toffoli   32    3448      NA    NA    NA   
#>  3 3       M. Marchment 32    5010      NA    NA    NA   
#>  4 4       W. Smith     32    7501      NA    NA    NA   
#>  5 5       M. Misa      32    8372      NA    NA    NA   
#>  6 6       I. Stenberg  32    8772      NA    NA    NA   
#>  7 7       S. Couturier 31    3364      NA    NA    NA   
#>  8 8       J. Brodin    31    3449      NA    NA    NA   
#>  9 9       A. Lee       31    3473      NA    NA    NA   
#> 10 10      R. Hartman   31    3642      NA    NA    NA   
#> # ℹ 90 more rows
```
