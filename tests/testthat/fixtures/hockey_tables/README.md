# Parity fixtures of the NHL and PWHL game tables

Inputs and oracles for `test-nhl_game_tables.R`, `test-nhl_player_forecasts.R` and `test-pwhl_analytics.R`, written by
`data-raw/parity_hockey_tables_oracle.py` (see its docstring for the run command) on 2026-12-27 from sportsdataverse-py
a47ea574 (polars 2.2.0, numpy 2.5.5, scikit-learn 1.10.0, xgboost 3.5.0). The folder is not in the source package
(`.Rbuildignore`), so the tests that read it skip there.

`pwhl_ratings` was recomputed on 2026-12-31 from the same inputs after sportsdataverse-py #2376 put the goal ratings on the
even-strength level (`avg_xgf`): `adj_gf` and `adj_ga` are 0.8 lower in every row, and no other column or file changed.

Every input is real. The release files, from sportsdataverse-data, with the first 16 digits of their sha256:

| File | Release asset | sha256 |
|---|---|---|
| NHL plays, 2025-26 | `nhl_pbp_full/play_by_play_2026.parquet` | `c56339fb9bac2c27` |
| NHL plays, 2022-23 (arenas) | `nhl_pbp_full/play_by_play_2023.parquet` | `f36d88a400c3001c` |
| NHL rosters, 2025-26 | `nhl_rosters/rosters_2026.parquet` | `6e5d04342aafcb78` |
| NHL skater boxes | `nhl_skater_boxscores/skater_box_{2024,2026}.parquet` | `5120fa16c1d004d7`, `781c2bc6611cdce4` |
| PWHL plays, 2025-26 and 2024-25 (arenas) | `pwhl_pbp/play_by_play_{2026,2025}.parquet` | `d4965d402fe3b531`, `f00d362c99c03a14` |
| PWHL shifts, 2025-26 | `pwhl_shifts/shifts_2026.parquet` | `6686c29bda654c61` |
| PWHL schedule, game info, boxes, rosters, 2025-26 | `pwhl_schedules`, `pwhl_game_info`, `pwhl_skater_boxscores`, `pwhl_rosters` | `b6f92a9b931c1d00`, `51ea772364a751e8`, `3838915c934af087`, `2464e99d815f4668` |
| NHL shot model | `nhl_xg_models/xg_v2_*`, version 2026-12-24 | in `xg_v2_meta.json` |

NHL games: 2025021204 (a penalty shot, overtime, a shootout, empty nets), 2025030413 (overtime, three goalies, one the
chart forgot), 2025021250 (four goalies) and 2025020222 (a double minor and a match penalty). PWHL games: 210, 224, 248,
260, 269, 286, 305 and 341 (penalty shots, shootouts, five on three, goalie changes, short-handed goals, shifts the feed
never closed, a playoff game of two overtimes).

| File | What |
|---|---|
| `nhl_pbp`, `nhl_players`, `nhl_scores` | the four games' plays with the published xG, their rosters, and the second shot model's scores |
| `nhl_shots_v1`, `nhl_shots` | `nhl_shot_value()` on either xG; the rest is from the second |
| `nhl_sum_shooter`, `nhl_sum_team`, `nhl_talent`, `nhl_deserve` | what is read from those rows |
| `nhl_skaters`, `nhl_totals`, `nhl_teams`, `nhl_goalies`, `nhl_context` | the game tables |
| `nhl_lines` | the lines with 8477447 and 8482093 left out of the rosters |
| `nhl_arena_shots`, `nhl_arena` | the shots of BOS, COL, MIN and STL games in 2022-23, and every 12th corrected one |
| `goalie_box`, `goalie_schedule`, `starting_goalie_inputs`, `starting_goalies` | goalie boxes of 2023-24 to December 2026 and the 2026-27 schedule (sportsdataverse-py `tests/fixtures/nhl_prediction`), the inputs built from them, and the forecast |
| `skater_box`, `births`, `projection` | every ninth skater's boxes of 2023-24 and 2025-26, birth dates of all but one (the NHL's bios report, 2026-12-27), and the projection of 2026-27 |
| `pwhl_pbp`, `pwhl_shifts`, `pwhl_rosters`, `pwhl_schedule`, `pwhl_info`, `pwhl_box` | the eight games' inputs |
| `pwhl_strength`, `pwhl_timeline`, `pwhl_state`, `pwhl_chart` | the replayed strength at each play and change, the game state of the win probability, the line changes |
| `pwhl_xg`, `pwhl_xg_shipped` | the shot model solved to rounding (`newton-cholesky`, `tol=1e-12`), which everything below uses, and as scikit-learn leaves it by default |
| `pwhl_gsax`, `pwhl_rapm`, `pwhl_units`, `pwhl_special_teams`, `pwhl_war`, `pwhl_shots`, `pwhl_talent` | the ratings and shot values |
| `pwhl_skaters`, `pwhl_lines` | the tables of 260, 269 and 341; `pwhl_teams`, `pwhl_goalies` and `pwhl_context` cover all eight |
| `pwhl_ratings` | from every game (`all`) and as of 2026-03-01 (`as_of`) |
| `pwhl_predictions`, `pwhl_props`, `pwhl_win_prob` | the forecasts on those ratings; the win probability from a pregame 0.55 |
| `pwhl_arena_shots`, `pwhl_arena` | the shots on goal of 2024-25, and every fifth corrected one |
