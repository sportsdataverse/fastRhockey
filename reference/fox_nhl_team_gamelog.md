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
#> ℹ Data updated: 2026-12-04 02:51:09 UTC
#> # A tibble: 50 × 8
#>    team_id season_type    category game_id game_date opponent stat       value
#>    <chr>   <chr>          <chr>    <chr>   <chr>     <chr>    <chr>      <chr>
#>  1 1       REGULAR SEASON overall  44993   12/1      COL      g          3    
#>  2 1       REGULAR SEASON overall  44993   12/1      COL      a          6.0  
#>  3 1       REGULAR SEASON overall  44993   12/1      COL      ga         6    
#>  4 1       REGULAR SEASON overall  44993   12/1      COL      sa         40.0 
#>  5 1       REGULAR SEASON overall  44993   12/1      COL      sv         34.0 
#>  6 1       REGULAR SEASON overall  44993   12/1      COL      sv_percent .850 
#>  7 1       REGULAR SEASON overall  44993   12/1      COL      g_2        1    
#>  8 1       REGULAR SEASON overall  44993   12/1      COL      opp        3    
#>  9 1       REGULAR SEASON overall  44993   12/1      COL      kpct       -    
#> 10 1       REGULAR SEASON overall  44993   12/1      COL      fpwpct     49.2 
#> # ℹ 40 more rows
```
