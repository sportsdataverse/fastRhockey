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
#> ℹ Data updated: 2026-12-30 09:41:00 UTC
#> # A tibble: 128 × 24
#>    team_id section    eastern_conference v2      w_l_otl pts   gp    row   sow  
#>    <chr>   <chr>      <chr>              <chr>   <chr>   <chr> <chr> <chr> <chr>
#>  1 1       CONFERENCE 1                  Hurric… 30-6-3  63    39    30    0    
#>  2 1       CONFERENCE 2                  Devils  27-14-0 54    41    25    2    
#>  3 1       CONFERENCE 3                  Senato… 24-11-5 53    40    22    2    
#>  4 1       CONFERENCE 4                  Panthe… 23-11-5 51    39    22    1    
#>  5 1       CONFERENCE 5                  Canadi… 20-13-8 48    41    18    2    
#>  6 1       CONFERENCE 6                  Lightn… 20-14-6 46    40    20    0    
#>  7 1       CONFERENCE 7                  Sabres  20-14-5 45    39    20    0    
#>  8 1       CONFERENCE 8                  Island… 19-13-7 45    39    17    2    
#>  9 1       CONFERENCE 9                  Rangers 21-16-3 45    40    21    0    
#> 10 1       CONFERENCE 10                 Bruins  21-17-1 43    39    20    1    
#> # ℹ 118 more rows
#> # ℹ 15 more variables: sol <chr>, gf <chr>, ga <chr>, gd <chr>, home <chr>,
#> #   away <chr>, l10 <chr>, strk <chr>, entity_id <chr>,
#> #   western_conference <chr>, east_atlantic <chr>, east_metropolitan <chr>,
#> #   west_central <chr>, west_pacific <chr>, wild_card <chr>
```
