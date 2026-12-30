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
#> ℹ Data updated: 2026-12-30 07:09:15 UTC
#> # A tibble: 50 × 8
#>    team_id season_type    category game_id game_date opponent stat       value
#>    <chr>   <chr>          <chr>    <chr>   <chr>     <chr>    <chr>      <chr>
#>  1 1       REGULAR SEASON overall  45167   12/27     @NJ      g          4    
#>  2 1       REGULAR SEASON overall  45167   12/27     @NJ      a          6.0  
#>  3 1       REGULAR SEASON overall  45167   12/27     @NJ      ga         1    
#>  4 1       REGULAR SEASON overall  45167   12/27     @NJ      sa         34.0 
#>  5 1       REGULAR SEASON overall  45167   12/27     @NJ      sv         33.0 
#>  6 1       REGULAR SEASON overall  45167   12/27     @NJ      sv_percent .971 
#>  7 1       REGULAR SEASON overall  45167   12/27     @NJ      g_2        1    
#>  8 1       REGULAR SEASON overall  45167   12/27     @NJ      opp        2    
#>  9 1       REGULAR SEASON overall  45167   12/27     @NJ      kpct       -    
#> 10 1       REGULAR SEASON overall  45167   12/27     @NJ      fpwpct     51.9 
#> # ℹ 40 more rows
```
