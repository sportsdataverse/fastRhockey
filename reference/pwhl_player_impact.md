# **PWHL player ratings, wins above replacement and goalies**

The NHL player-impact functions for the PWHL, on
[`load_pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_pbp.md)
and
[`load_pwhl_shifts()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_shifts.md)
as they are published. Ports of sportsdataverse-py's functions of the
same names.

- `pwhl_goalie_gsax()`: goals saved above expected
  ([`nhl_goalie_gsax()`](https://fastRhockey.sportsdataverse.org/reference/nhl_goalie_gsax.md)).

- `pwhl_skater_rapm()`: 5-on-5 and other expected-goal ratings adjusted
  for who else was on the ice
  ([`nhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_rapm.md)).

- `pwhl_unit_ratings()`: forward lines and defense pairs
  ([`nhl_unit_ratings()`](https://fastRhockey.sportsdataverse.org/reference/nhl_unit_ratings.md)).

- `pwhl_special_teams_value()`: power play and penalty kill
  ([`nhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_special_teams_value.md)).

- `pwhl_skater_war()`: goals and wins above replacement
  ([`nhl_skater_war()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_war.md)).

## Usage

``` r
pwhl_goalie_gsax(pbp, shifts = NULL, xg_model = NULL)

pwhl_skater_rapm(
  pbp,
  shifts,
  lam = NULL,
  as_of = NULL,
  strength_states = NULL,
  lambda_grid = c(100, 1000, 5000, 10000, 20000, 40000, 80000),
  xg_model = NULL
)

pwhl_unit_ratings(
  pbp,
  shifts,
  unit_type = "forward_line",
  min_toi = 20,
  players = NULL,
  strength_states = "5v5",
  xg_model = NULL
)

pwhl_special_teams_value(pbp, shifts, xg_model = NULL)

pwhl_skater_war(pbp, shifts, xg_model = NULL)
```

## Arguments

- pbp:

  [`load_pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_pbp.md)
  output, whole games.

- shifts:

  The same games'
  [`load_pwhl_shifts()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_shifts.md)
  rows.

- xg_model:

  The shot model, from
  [`pwhl_fit_shot_xg()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_shot_xg.md).
  `NULL` fits one on `pbp`, whose own goals then shape the expected
  goals the ratings are fitted to: for a backtest pass one fitted on
  earlier seasons.

- lam, as_of, strength_states, lambda_grid:

  As in
  [`nhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_rapm.md).

- unit_type, min_toi:

  As in
  [`nhl_unit_ratings()`](https://fastRhockey.sportsdataverse.org/reference/nhl_unit_ratings.md).

- players:

  [`load_pwhl_rosters()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_rosters.md)
  rows: a unit is then the three forwards or the two defenders on the
  ice, with their names. Without it a unit is any three (or two)
  skaters.

## Value

A tibble with the columns of the NHL function it is named after. With
fewer than 10 shift rows, the ratings that need them warn and are empty.

|  |  |
|----|----|
| function | columns |
| pwhl_goalie_gsax() | `player_id`, `goalie`, `shots`, `xga`, `ga`, `gsax`, `gsax_per_60` |
| pwhl_skater_rapm() | `player_id`, `xg_rapm_off`, `xg_rapm_def`, `xg_rapm`, `toi_minutes` |
| pwhl_unit_ratings() | `team`, `unit_ids`, `unit_players`, `toi_minutes`, `on_ice_xgf`, `on_ice_xga`, `on_ice_xgf_pct`, `summed_rapm`, `unit_value` |
| pwhl_special_teams_value() | `player_id`, `pp_toi_minutes`, `pk_toi_minutes`, `pp_value`, `pk_value` |
| pwhl_skater_war() | `player_id`, `ev_off`, `ev_def`, `pp`, `pk`, `pens`, `faceoffs`, `gar`, `war` |

## Details

What the league's feed cannot give:

- no missed shots, so attempts are shots on goal and blocked shots;

- who drew a penalty is never named, so `pens` in the WAR only takes
  away and the league's `war` adds up to less than zero: compare players
  with one another, not with zero;

- play-by-play parsed before the visiting faceoff taker was read has
  only the home one.

Skaters are counted from the penalties, the goals that end them and the
goalie changes, because the shift chart lacks a skater on about a tenth
of the shots. Three seasons are a thin record for any of these ratings.

## See also

[`pwhl_shot_value()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_shot_value.md)
and
[`pwhl_skater_games()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_game_tables.md)
for the tables,
[`load_pwhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_special_teams_value.md)
for a published season.

## Examples

``` r
# Downloads a season of play-by-play, shifts and rosters.
try({
  pbp <- load_pwhl_pbp(2025)
  shifts <- load_pwhl_shifts(2025)
  model <- pwhl_fit_shot_xg(pbp)
  head(pwhl_skater_war(pbp, shifts, xg_model = model))
  head(pwhl_unit_ratings(pbp, shifts, players = load_pwhl_rosters(2025), xg_model = model))
})
#> # A tibble: 6 × 9
#>   team    unit_ids unit_players toi_minutes on_ice_xgf on_ice_xga on_ice_xgf_pct
#>   <chr>   <chr>    <chr>              <dbl>      <dbl>      <dbl>          <dbl>
#> 1 Montré… 31-32-1… Poulin-Stac…       232.       11.0       6.84           0.616
#> 2 Minnes… 20-23-1… Coyne Schof…        48.3       2.81      0.959          0.745
#> 3 Ottawa… 4-161-2… Darkangelo-…        55         2.84      1.18           0.707
#> 4 Montré… 31-32-2… Poulin-Stac…        33.8       1.63      1.00           0.620
#> 5 Minnes… 20-23-25 Coyne Schof…        27.8       1.18      0.759          0.608
#> 6 Ottawa… 4-58-161 Darkangelo-…       250.        9.88      8.16           0.548
#> # ℹ 2 more variables: summed_rapm <dbl>, unit_value <dbl>
```
