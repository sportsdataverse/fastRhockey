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
#> ℹ Data updated: 2026-11-30 03:56:40 UTC
#> # A tibble: 128 × 24
#>    team_id section    eastern_conference v2      w_l_otl pts   gp    row   sow  
#>    <chr>   <chr>      <chr>              <chr>   <chr>   <chr> <chr> <chr> <chr>
#>  1 1       CONFERENCE 1                  Hurric… 20-3-3  43    26    20    0    
#>  2 1       CONFERENCE 2                  Devils  19-8-0  38    27    17    2    
#>  3 1       CONFERENCE 3                  Senato… 17-8-3  37    28    15    2    
#>  4 1       CONFERENCE 4                  Lightn… 16-8-2  34    26    16    0    
#>  5 1       CONFERENCE 5                  Bruins  16-9-1  33    26    15    1    
#>  6 1       CONFERENCE 6                  Panthe… 15-9-3  33    27    15    0    
#>  7 1       CONFERENCE 7                  Canadi… 14-9-4  32    27    12    2    
#>  8 1       CONFERENCE 8                  Island… 13-8-5  31    26    11    2    
#>  9 1       CONFERENCE 9                  Rangers 14-11-1 29    26    14    0    
#> 10 1       CONFERENCE 10                 Sabres  11-11-4 26    26    11    0    
#> # ℹ 118 more rows
#> # ℹ 15 more variables: sol <chr>, gf <chr>, ga <chr>, gd <chr>, home <chr>,
#> #   away <chr>, l10 <chr>, strk <chr>, entity_id <chr>,
#> #   western_conference <chr>, east_atlantic <chr>, east_metropolitan <chr>,
#> #   west_central <chr>, west_pacific <chr>, wild_card <chr>
```
