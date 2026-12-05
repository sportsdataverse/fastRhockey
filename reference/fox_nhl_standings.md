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
#> ℹ Data updated: 2026-12-05 04:47:07 UTC
#> # A tibble: 128 × 24
#>    team_id section    eastern_conference v2      w_l_otl pts   gp    row   sow  
#>    <chr>   <chr>      <chr>              <chr>   <chr>   <chr> <chr> <chr> <chr>
#>  1 1       CONFERENCE 1                  Hurric… 21-4-3  45    28    21    0    
#>  2 1       CONFERENCE 2                  Devils  21-8-0  42    29    19    2    
#>  3 1       CONFERENCE 3                  Senato… 18-9-3  39    30    16    2    
#>  4 1       CONFERENCE 4                  Panthe… 17-9-3  37    29    17    0    
#>  5 1       CONFERENCE 5                  Lightn… 17-8-2  36    27    17    0    
#>  6 1       CONFERENCE 6                  Bruins  16-10-1 33    27    15    1    
#>  7 1       CONFERENCE 7                  Island… 14-10-5 33    29    12    2    
#>  8 1       CONFERENCE 8                  Canadi… 14-10-5 33    29    12    2    
#>  9 1       CONFERENCE 9                  Rangers 15-12-1 31    28    15    0    
#> 10 1       CONFERENCE 10                 Sabres  12-11-5 29    28    12    0    
#> # ℹ 118 more rows
#> # ℹ 15 more variables: sol <chr>, gf <chr>, ga <chr>, gd <chr>, home <chr>,
#> #   away <chr>, l10 <chr>, strk <chr>, entity_id <chr>,
#> #   western_conference <chr>, east_atlantic <chr>, east_metropolitan <chr>,
#> #   west_central <chr>, west_pacific <chr>, wild_card <chr>
```
