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
#> ℹ Data updated: 2026-12-27 05:38:08 UTC
#> # A tibble: 100 × 7
#>    players v2           gp    entity_id g     a     p    
#>    <chr>   <chr>        <chr> <chr>     <chr> <chr> <chr>
#>  1 1       D. Orlov     40    3393      NA    NA    NA   
#>  2 2       M. Scheifele 40    3394      NA    NA    NA   
#>  3 3       R. Hartman   40    3642      NA    NA    NA   
#>  4 4       A. Lowry     40    4262      NA    NA    NA   
#>  5 5       J. McCabe    40    4325      NA    NA    NA   
#>  6 6       D. Raddysh   40    4543      NA    NA    NA   
#>  7 7       N. Paul      40    4617      NA    NA    NA   
#>  8 8       W. Nylander  40    4633      NA    NA    NA   
#>  9 9       B. Coleman   40    4822      NA    NA    NA   
#> 10 10      T. Blueger   40    5034      NA    NA    NA   
#> # ℹ 90 more rows
```
