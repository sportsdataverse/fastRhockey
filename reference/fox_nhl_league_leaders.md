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
#> ℹ Data updated: 2026-11-30 23:31:13 UTC
#> # A tibble: 100 × 7
#>    players v2           gp    entity_id g     a     p    
#>    <chr>   <chr>        <chr> <chr>     <chr> <chr> <chr>
#>  1 1       C. Giroux    29    2762      NA    NA    NA   
#>  2 2       S. Couturier 29    3364      NA    NA    NA   
#>  3 3       D. Orlov     29    3393      NA    NA    NA   
#>  4 4       T. Toffoli   29    3448      NA    NA    NA   
#>  5 5       J. Brodin    29    3449      NA    NA    NA   
#>  6 6       R. Hartman   29    3642      NA    NA    NA   
#>  7 7       B. Goodrow   29    3744      NA    NA    NA   
#>  8 8       C. Murphy    29    4062      NA    NA    NA   
#>  9 9       L. Draisaitl 29    4393      NA    NA    NA   
#> 10 10      K. Kapanen   29    4405      NA    NA    NA   
#> # ℹ 90 more rows
```
