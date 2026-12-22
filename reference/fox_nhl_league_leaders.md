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
#> ℹ Data updated: 2026-12-22 03:42:01 UTC
#> # A tibble: 100 × 7
#>    players v2           gp    entity_id g     a     p    
#>    <chr>   <chr>        <chr> <chr>     <chr> <chr> <chr>
#>  1 1       D. Orlov     39    3393      NA    NA    NA   
#>  2 2       C. Murphy    39    4062      NA    NA    NA   
#>  3 3       L. Draisaitl 39    4393      NA    NA    NA   
#>  4 4       K. Kapanen   39    4405      NA    NA    NA   
#>  5 5       C. McDavid   39    4743      NA    NA    NA   
#>  6 6       M. Joseph    39    4943      NA    NA    NA   
#>  7 7       A. Formenton 39    5726      NA    NA    NA   
#>  8 8       E. Bouchard  39    5877      NA    NA    NA   
#>  9 9       R. Shea      39    6592      NA    NA    NA   
#> 10 10      V. Podkolzin 39    7049      NA    NA    NA   
#> # ℹ 90 more rows
```
