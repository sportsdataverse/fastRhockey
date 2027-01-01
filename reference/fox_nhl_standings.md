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
#> ℹ Data updated: 2027-01-01 01:56:11 UTC
#> # A tibble: 128 × 24
#>    team_id section    eastern_conference v2      w_l_otl pts   gp    row   sow  
#>    <chr>   <chr>      <chr>              <chr>   <chr>   <chr> <chr> <chr> <chr>
#>  1 1       CONFERENCE 1                  Hurric… 31-6-3  65    40    31    0    
#>  2 1       CONFERENCE 2                  Devils  27-14-0 54    41    25    2    
#>  3 1       CONFERENCE 3                  Senato… 25-11-5 55    41    23    2    
#>  4 1       CONFERENCE 4                  Panthe… 24-11-5 53    40    22    2    
#>  5 1       CONFERENCE 5                  Canadi… 21-13-8 50    42    19    2    
#>  6 1       CONFERENCE 6                  Lightn… 20-15-6 46    41    20    0    
#>  7 1       CONFERENCE 7                  Sabres  20-14-6 46    40    20    0    
#>  8 1       CONFERENCE 8                  Rangers 21-16-3 45    40    21    0    
#>  9 1       CONFERENCE 9                  Island… 19-14-7 45    40    17    2    
#> 10 1       CONFERENCE 10                 Capita… 23-15-0 46    38    23    0    
#> # ℹ 118 more rows
#> # ℹ 15 more variables: sol <chr>, gf <chr>, ga <chr>, gd <chr>, home <chr>,
#> #   away <chr>, l10 <chr>, strk <chr>, entity_id <chr>,
#> #   western_conference <chr>, east_atlantic <chr>, east_metropolitan <chr>,
#> #   west_central <chr>, west_pacific <chr>, wild_card <chr>
```
