# **PWHL skater, line, team and goalie games**

The NHL game tables for the PWHL, on
[`load_pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_pbp.md)
and
[`load_pwhl_shifts()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_shifts.md)
as they are published. Ports of sportsdataverse-py's functions of the
same names.

- `pwhl_skater_games()`: ice time, shifts, box counts, and the shots for
  and against with each skater on the ice and on the bench
  ([`nhl_skater_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_games.md)).
  Sum it with
  [`nhl_skater_totals()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_games.md).

- `pwhl_line_games()`: forward trios and defense pairs at 5v5
  ([`nhl_line_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_line_games.md)).

- `pwhl_team_games()`: each team's game by situation
  ([`nhl_team_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_team_games.md)).

- `pwhl_goalie_games()`: time in goal, shots faced and goals saved
  ([`nhl_goalie_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_goalie_games.md)).

- `pwhl_shot_shift_context()`: how long both sides had been out at each
  shot
  ([`nhl_shot_shift_context()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_shift_context.md)).

## Usage

``` r
pwhl_skater_games(pbp, shifts, positions = NULL, xg_model = NULL)

pwhl_line_games(pbp, shifts, positions, xg_model = NULL)

pwhl_team_games(pbp, shifts, xg_model = NULL)

pwhl_goalie_games(pbp, shifts, xg_model = NULL)

pwhl_shot_shift_context(pbp, shifts, positions, xg_model = NULL)
```

## Arguments

- pbp:

  [`load_pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_pbp.md)
  output, whole games.

- shifts:

  The same games'
  [`load_pwhl_shifts()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_shifts.md)
  rows.

- positions:

  A frame with `player_id` and `position`, such as
  [`load_pwhl_rosters()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_rosters.md).

- xg_model:

  The shot model, from
  [`pwhl_fit_shot_xg()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_shot_xg.md).
  `NULL` fits one on `pbp`, whose own goals then shape the expected
  goals the ratings are fitted to: for a backtest pass one fitted on
  earlier seasons.

## Value

A tibble with the columns of the NHL function it is named after. The
outcome chances (`x_rebound` and the rest) and the `created_xg` columns
are `NA`.

## Details

Ice time, shifts, goals, assists, hits, blocks, faceoffs and penalty
minutes match the league's own box scores, ice time to the second in 96%
of player games. The feed has no giveaways, takeaways or missed shots:
those columns are 0. Its shift chart leaves goalies out, so when a net
is empty, and who is in it, is read from the play-by-play's goalie
changes.

A short-handed goal frees the penalized player in the PWHL, and
`pwhl_shot_shift_context()` knows it. The league's chart has the shooter
off the ice at about one shot in nine: `shooter_time_on_ice` is `NA`
there.

## See also

[`pwhl_shot_value()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_shot_value.md),
[`pwhl_skater_war()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_player_impact.md).

## Examples

``` r
# Downloads a season of play-by-play, shifts and rosters.
try({
  pbp <- load_pwhl_pbp(2025)
  shifts <- load_pwhl_shifts(2025)
  rosters <- load_pwhl_rosters(2025)
  head(nhl_skater_totals(pwhl_skater_games(pbp, shifts, rosters)))
  head(pwhl_line_games(pbp, shifts, rosters))
})
#> # A tibble: 6 × 99
#>     season game_id team_abbr   opponent_abbr is_home line_type unit_ids ice_time
#>      <int>   <int> <chr>       <chr>         <lgl>   <chr>     <chr>       <int>
#> 1 20242025     199 Montréal V… Ottawa Charge TRUE    pair      83-84        2428
#> 2 20242025     199 Ottawa Cha… Montréal Vic… FALSE   pair      50-71        2412
#> 3 20242025     199 Montréal V… Ottawa Charge TRUE    pair      196-203      2129
#> 4 20242025     208 Minnesota … Ottawa Charge TRUE    pair      24-169       2020
#> 5 20242025     208 Minnesota … Ottawa Charge TRUE    pair      11-129       1908
#> 6 20242025     208 Ottawa Cha… Minnesota Fr… FALSE   pair      50-71        1890
#> # ℹ 91 more variables: ice_time_rank <int>, on_for_shot_attempts <int>,
#> #   on_for_unblocked_attempts <int>, on_for_shots_on_goal <int>,
#> #   on_for_goals <int>, on_for_xg <dbl>, on_for_flurry_adjusted_xg <dbl>,
#> #   on_for_score_venue_adjusted_xg <dbl>,
#> #   on_for_flurry_score_venue_adjusted_xg <dbl>,
#> #   on_for_score_venue_adjusted_attempts <dbl>,
#> #   on_for_score_venue_adjusted_unblocked <dbl>, on_for_rebound_shots <int>, …
```
