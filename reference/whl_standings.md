# **WHL Standings**

WHL standings from the HockeyTech feed (one row per team).

## Usage

``` r
whl_standings(season = NULL, season_id = NULL)
```

## Arguments

- season:

  End-year season (e.g. 2025); optional (defaults to most-recent).

- season_id:

  Explicit HockeyTech season id; optional.

## Value

A `fastRhockey_data` data frame, one row per team.

## See also

Other WHL Functions:
[`most_recent_whl_season()`](https://fastRhockey.sportsdataverse.org/reference/most_recent_whl_season.md),
[`whl`](https://fastRhockey.sportsdataverse.org/reference/whl.md),
[`whl_game_corsi()`](https://fastRhockey.sportsdataverse.org/reference/whl_game_corsi.md),
[`whl_game_shifts()`](https://fastRhockey.sportsdataverse.org/reference/whl_game_shifts.md),
[`whl_game_summary()`](https://fastRhockey.sportsdataverse.org/reference/whl_game_summary.md),
[`whl_leaders()`](https://fastRhockey.sportsdataverse.org/reference/whl_leaders.md),
[`whl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/whl_pbp.md),
[`whl_player_stats()`](https://fastRhockey.sportsdataverse.org/reference/whl_player_stats.md),
[`whl_player_toi()`](https://fastRhockey.sportsdataverse.org/reference/whl_player_toi.md),
[`whl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/whl_schedule.md),
[`whl_season_id()`](https://fastRhockey.sportsdataverse.org/reference/whl_season_id.md),
[`whl_team_roster()`](https://fastRhockey.sportsdataverse.org/reference/whl_team_roster.md),
[`whl_teams()`](https://fastRhockey.sportsdataverse.org/reference/whl_teams.md)

## Examples

``` r
 try(whl_standings()) 
#> ── WHL Standings from HockeyTech ────────────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-22 02:36:39 UTC
#> # A tibble: 23 × 21
#>    team_code wins  losses ties  ot_losses ot_wins shootout_wins shootout_losses
#>    <chr>     <chr>  <dbl> <chr> <chr>     <chr>   <chr>         <chr>          
#>  1 PA        20        10 0     1         2       1             2              
#>  2 SAS       18         7 0     6         3       2             1              
#>  3 BDN       18        10 0     4         4       2             2              
#>  4 REG       16        13 0     0         2       1             3              
#>  5 SC        13        19 0     1         1       2             0              
#>  6 MJ        12        18 0     2         3       5             0              
#>  7 MH        23         6 0     1         3       1             2              
#>  8 RD        20         9 0     3         2       1             2              
#>  9 CGY       19        13 0     1         3       1             1              
#> 10 EDM       16        11 0     3         1       2             2              
#> # ℹ 13 more rows
#> # ℹ 13 more variables: regulation_wins <dbl>, row <chr>, points <dbl>,
#> #   penalty_minutes <chr>, streak <chr>, goals_for <chr>, goals_against <chr>,
#> #   goals_diff <chr>, percentage <chr>, games_played <dbl>, team_rank <int>,
#> #   past_10 <chr>, team <chr>
```
