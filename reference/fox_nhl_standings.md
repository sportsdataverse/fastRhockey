# **Get Fox Sports NHL standings**

**Get Fox Sports NHL standings**

## Usage

``` r
fox_nhl_standings(team_id)
```

## Arguments

- team_id:

  Fox Bifrost team id (standings of that team's division/conference).

## Value

A `fastRhockey_data` tibble of standings rows (`team_id`, `section`, the
standings columns, `entity_id`).

## Examples

``` r
 try(fox_nhl_standings("1")) 
#> ── Fox Sports NHL standings ─────────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-11 19:35:34 UTC
#> # A tibble: 128 × 24
#>    team_id section    eastern_conference v2      w_l_otl pts   gp    row   sow  
#>    <chr>   <chr>      <chr>              <chr>   <chr>   <chr> <chr> <chr> <chr>
#>  1 1       CONFERENCE 1                  Hurric… 23-4-3  49    30    23    0    
#>  2 1       CONFERENCE 2                  Devils  24-8-0  48    32    22    2    
#>  3 1       CONFERENCE 3                  Senato… 22-9-3  47    34    20    2    
#>  4 1       CONFERENCE 4                  Panthe… 19-10-3 41    32    19    0    
#>  5 1       CONFERENCE 5                  Lightn… 17-10-3 37    30    17    0    
#>  6 1       CONFERENCE 6                  Bruins  18-11-1 37    30    17    1    
#>  7 1       CONFERENCE 7                  Canadi… 15-12-6 36    33    13    2    
#>  8 1       CONFERENCE 8                  Island… 14-11-6 34    31    12    2    
#>  9 1       CONFERENCE 9                  Capita… 16-13-0 32    29    16    0    
#> 10 1       CONFERENCE 10                 Rangers 15-14-2 32    31    15    0    
#> # ℹ 118 more rows
#> # ℹ 15 more variables: sol <chr>, gf <chr>, ga <chr>, gd <chr>, home <chr>,
#> #   away <chr>, l10 <chr>, strk <chr>, entity_id <chr>,
#> #   western_conference <chr>, east_atlantic <chr>, east_metropolitan <chr>,
#> #   west_central <chr>, west_pacific <chr>, wild_card <chr>
```
