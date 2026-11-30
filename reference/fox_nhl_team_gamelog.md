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
#> ℹ Data updated: 2026-11-30 22:30:15 UTC
#> # A tibble: 50 × 8
#>    team_id season_type    category game_id game_date opponent stat       value
#>    <chr>   <chr>          <chr>    <chr>   <chr>     <chr>    <chr>      <chr>
#>  1 1       REGULAR SEASON overall  44982   11/29     VAN      g          4    
#>  2 1       REGULAR SEASON overall  44982   11/29     VAN      a          7.0  
#>  3 1       REGULAR SEASON overall  44982   11/29     VAN      ga         3    
#>  4 1       REGULAR SEASON overall  44982   11/29     VAN      sa         24.0 
#>  5 1       REGULAR SEASON overall  44982   11/29     VAN      sv         21.0 
#>  6 1       REGULAR SEASON overall  44982   11/29     VAN      sv_percent .875 
#>  7 1       REGULAR SEASON overall  44982   11/29     VAN      g_2        2    
#>  8 1       REGULAR SEASON overall  44982   11/29     VAN      opp        4    
#>  9 1       REGULAR SEASON overall  44982   11/29     VAN      kpct       -    
#> 10 1       REGULAR SEASON overall  44982   11/29     VAN      fpwpct     65.1 
#> # ℹ 40 more rows
```
