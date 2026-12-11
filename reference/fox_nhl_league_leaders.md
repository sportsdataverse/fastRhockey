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
#> ℹ Data updated: 2026-12-11 07:39:10 UTC
#> # A tibble: 100 × 7
#>    players v2           gp    entity_id g     a     p    
#>    <chr>   <chr>        <chr> <chr>     <chr> <chr> <chr>
#>  1 1       D. Orlov     35    3393      NA    NA    NA   
#>  2 2       T. Toffoli   35    3448      NA    NA    NA   
#>  3 3       W. Smith     35    7501      NA    NA    NA   
#>  4 4       M. Misa      35    8372      NA    NA    NA   
#>  5 5       I. Stenberg  35    8772      NA    NA    NA   
#>  6 6       C. Giroux    34    2762      NA    NA    NA   
#>  7 7       M. Scheifele 34    3394      NA    NA    NA   
#>  8 8       R. Hartman   34    3642      NA    NA    NA   
#>  9 9       B. Goodrow   34    3744      NA    NA    NA   
#> 10 10      D. Nurse     34    3792      NA    NA    NA   
#> # ℹ 90 more rows
```
