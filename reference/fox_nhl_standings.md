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
#> ℹ Data updated: 2026-12-23 23:48:07 UTC
#> # A tibble: 128 × 24
#>    team_id section    eastern_conference v2      w_l_otl pts   gp    row   sow  
#>    <chr>   <chr>      <chr>              <chr>   <chr>   <chr> <chr> <chr> <chr>
#>  1 1       CONFERENCE 1                  Hurric… 27-6-3  57    36    27    0    
#>  2 1       CONFERENCE 2                  Devils  27-11-0 54    38    25    2    
#>  3 1       CONFERENCE 3                  Senato… 23-10-5 51    38    21    2    
#>  4 1       CONFERENCE 4                  Panthe… 21-11-5 47    37    20    1    
#>  5 1       CONFERENCE 5                  Lightn… 20-12-5 45    37    20    0    
#>  6 1       CONFERENCE 6                  Canadi… 18-12-8 44    38    16    2    
#>  7 1       CONFERENCE 7                  Sabres  19-13-5 43    37    19    0    
#>  8 1       CONFERENCE 8                  Island… 18-12-7 43    37    16    2    
#>  9 1       CONFERENCE 9                  Rangers 19-16-3 41    38    19    0    
#> 10 1       CONFERENCE 10                 Bruins  19-17-1 39    37    18    1    
#> # ℹ 118 more rows
#> # ℹ 15 more variables: sol <chr>, gf <chr>, ga <chr>, gd <chr>, home <chr>,
#> #   away <chr>, l10 <chr>, strk <chr>, entity_id <chr>,
#> #   western_conference <chr>, east_atlantic <chr>, east_metropolitan <chr>,
#> #   west_central <chr>, west_pacific <chr>, wild_card <chr>
```
