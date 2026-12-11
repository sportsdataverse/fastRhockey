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
#> ℹ Data updated: 2026-12-11 13:45:23 UTC
#> # A tibble: 50 × 8
#>    team_id season_type    category game_id game_date opponent stat       value
#>    <chr>   <chr>          <chr>    <chr>   <chr>     <chr>    <chr>      <chr>
#>  1 1       REGULAR SEASON overall  45056   12/10     @TB      g          5    
#>  2 1       REGULAR SEASON overall  45056   12/10     @TB      a          8.0  
#>  3 1       REGULAR SEASON overall  45056   12/10     @TB      ga         1    
#>  4 1       REGULAR SEASON overall  45056   12/10     @TB      sa         35.0 
#>  5 1       REGULAR SEASON overall  45056   12/10     @TB      sv         34.0 
#>  6 1       REGULAR SEASON overall  45056   12/10     @TB      sv_percent .971 
#>  7 1       REGULAR SEASON overall  45056   12/10     @TB      g_2        1    
#>  8 1       REGULAR SEASON overall  45056   12/10     @TB      opp        2    
#>  9 1       REGULAR SEASON overall  45056   12/10     @TB      kpct       -    
#> 10 1       REGULAR SEASON overall  45056   12/10     @TB      fpwpct     54.1 
#> # ℹ 40 more rows
```
