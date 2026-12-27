# **Get Fox Sports NHL team game log**

**Get Fox Sports NHL team game log**

## Usage

``` r
fox_nhl_team_gamelog(team_id)
```

## Arguments

- team_id:

  Fox Bifrost team id.

## Value

A `fastRhockey_data` tibble (long): `team_id`, `season_type`,
`category`, `game_id`, `game_date`, `opponent`, `stat`, `value`.

## Examples

``` r
 try(fox_nhl_team_gamelog("1")) 
#> ── Fox Sports NHL gamelog ───────────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-27 15:37:17 UTC
#> # A tibble: 50 × 8
#>    team_id season_type    category game_id game_date opponent stat       value
#>    <chr>   <chr>          <chr>    <chr>   <chr>     <chr>    <chr>      <chr>
#>  1 1       REGULAR SEASON overall  45158   12/26     NYI      g          5    
#>  2 1       REGULAR SEASON overall  45158   12/26     NYI      a          8.0  
#>  3 1       REGULAR SEASON overall  45158   12/26     NYI      ga         2    
#>  4 1       REGULAR SEASON overall  45158   12/26     NYI      sa         26.0 
#>  5 1       REGULAR SEASON overall  45158   12/26     NYI      sv         24.0 
#>  6 1       REGULAR SEASON overall  45158   12/26     NYI      sv_percent .923 
#>  7 1       REGULAR SEASON overall  45158   12/26     NYI      g_2        1    
#>  8 1       REGULAR SEASON overall  45158   12/26     NYI      opp        2    
#>  9 1       REGULAR SEASON overall  45158   12/26     NYI      kpct       -    
#> 10 1       REGULAR SEASON overall  45158   12/26     NYI      fpwpct     40.7 
#> # ℹ 40 more rows
```
