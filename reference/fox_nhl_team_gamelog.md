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
#> ℹ Data updated: 2026-12-31 16:29:08 UTC
#> # A tibble: 50 × 8
#>    team_id season_type    category game_id game_date opponent stat       value
#>    <chr>   <chr>          <chr>    <chr>   <chr>     <chr>    <chr>      <chr>
#>  1 1       REGULAR SEASON overall  45190   12/30     EDM      g          1    
#>  2 1       REGULAR SEASON overall  45190   12/30     EDM      a          2.0  
#>  3 1       REGULAR SEASON overall  45190   12/30     EDM      ga         4    
#>  4 1       REGULAR SEASON overall  45190   12/30     EDM      sa         28.0 
#>  5 1       REGULAR SEASON overall  45190   12/30     EDM      sv         24.0 
#>  6 1       REGULAR SEASON overall  45190   12/30     EDM      sv_percent .857 
#>  7 1       REGULAR SEASON overall  45190   12/30     EDM      g_2        0    
#>  8 1       REGULAR SEASON overall  45190   12/30     EDM      opp        3    
#>  9 1       REGULAR SEASON overall  45190   12/30     EDM      kpct       -    
#> 10 1       REGULAR SEASON overall  45190   12/30     EDM      fpwpct     47.5 
#> # ℹ 40 more rows
```
