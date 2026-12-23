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
#> ℹ Data updated: 2026-12-23 23:48:07 UTC
#> # A tibble: 50 × 8
#>    team_id season_type    category game_id game_date opponent stat       value
#>    <chr>   <chr>          <chr>    <chr>   <chr>     <chr>    <chr>      <chr>
#>  1 1       REGULAR SEASON overall  45144   12/22     @NYI     g          2    
#>  2 1       REGULAR SEASON overall  45144   12/22     @NYI     a          3.0  
#>  3 1       REGULAR SEASON overall  45144   12/22     @NYI     ga         5    
#>  4 1       REGULAR SEASON overall  45144   12/22     @NYI     sa         24.0 
#>  5 1       REGULAR SEASON overall  45144   12/22     @NYI     sv         19.0 
#>  6 1       REGULAR SEASON overall  45144   12/22     @NYI     sv_percent .792 
#>  7 1       REGULAR SEASON overall  45144   12/22     @NYI     g_2        1    
#>  8 1       REGULAR SEASON overall  45144   12/22     @NYI     opp        2    
#>  9 1       REGULAR SEASON overall  45144   12/22     @NYI     kpct       -    
#> 10 1       REGULAR SEASON overall  45144   12/22     @NYI     fpwpct     43.1 
#> # ℹ 40 more rows
```
