# Parity fixtures of the NHL analytics ports

Inputs and oracles for `test-nhl_shot_quality.R`, `test-nhl_player_impact.R`, `test-nhl_microstats.R` and
`test-nhl_market.R`, written by `data-raw/parity_nhl_analytics_oracle.py` (see its docstring for the run command) on
2026-12-27 from sportsdataverse-py a47ea574 (polars 2.2.0, numpy 2.5.5, scikit-learn 1.10.0, xgboost 3.5.0). The
folder is not in the source package (`.Rbuildignore`), so the tests that read it skip there.

Every input is real. The release files, from sportsdataverse-data:

| File | Release asset | sha256 |
|---|---|---|
| plays, 2025-26 | `nhl_pbp_full/play_by_play_2026.parquet` | `c56339fb9bac2c27f6ae9184b9113d027019f6542cf8bda81f1636408d57405e` |
| plays, 2022-23 | `nhl_pbp_full/play_by_play_2023.parquet` | `f36d88a400c3001c3f43061e4bd2a35b622d24665456a8a7da8dd9d88509dffd` |
| rosters, 2025-26 | `nhl_rosters/rosters_2026.parquet` | `6e5d04342aafcb781415d05656f953931fc4ce826700a7905d8689edc2428c00` |
| schedule, 2025-26 | `nhl_schedules/nhl_schedule_2026.parquet` | `5d063f2b4334abd4953f12702c8caee2703576177e2083c945a0ce5363ab6b1b` |
| skater boxes, 2025-26 | `nhl_skater_boxscores/skater_box_2026.parquet` | `781c2bc6611cdce4d4f311cf8ce1d54a60891f089e49f77d847140cc7eb08567` |
| goalie boxes, 2025-26 | `nhl_goalie_boxscores/goalie_box_2026.parquet` | `e7a765628402cda039a722bce9b03805ed7fef9713e2d68fe9adf973cf0cd76d` |
| shot model | `nhl_xg_models/xg_v2_*`, version 2026-12-24 | in `xg_v2_meta.json` |

The seven games of `../nhl_rapm/` (plays, line changes and first-model xG) are the input of the player-impact functions.

| File | What |
|---|---|
| `players` | name, position and shooting side of everyone in those games |
| `shots_more_pbp` | two more games for the shot model: 2022020001 (the early model) and 2025020077 (a penalty shot in play) |
| `shot_features`, `shot_scores` | `nhl_shot_features()` and `nhl_shot_quality()` on all nine games |
| `special_teams`, `war`, `gsax` | `case` `v1`: on the first model's xG, given; `v2`: on the second model |
| `rapm_v2` | `nhl_skater_rapm()` at 5v5 on the second model |
| `units` | `line`, `pair`, `line_all` (every strength), `any_two` (no positions), `unlisted` (rosters without two regulars) |
| `unlisted` | the two skaters left out there |
| `impact_constants.json` | the rates and penalties behind both models |
| `win_prob` | `nhl_in_game_win_prob()` on a shootout game and an overtime game, named `{game}_{pregame chance}` |
| `web_pbp_2023020001.json`, `microstat_pbp` | one raw api-web payload (sportsdataverse-py `tests/fixtures/nhl_microstat`, captured 2026-11-30) and its conversion |
| `microstat_games` | the first 60 games of the same folder's 2023-24 capture (2026-07-08) |
| `penalty_value`, `zone_events`, `zone_transitions` | the functions on those games |
| `faceoff_value`, `expected_assists` | `shipped`: as they run; `exact`: with scikit-learn's fit solved to rounding (`newton-cholesky`, `tol=1e-12`) |
| `edge_detail`, `edge_value` | 108 skaters' EDGE pages of 2023-24 (same folder) and their skating value, four ways |
| `ratings_pbp`, `schedule` | shots with xG from opening night to 2025-11-30, and the season's schedule |
| `team_ratings`, `ratings_history`, `ratings_dates` | ratings from all of it and as of 2025-11-15; four days of history; every day's team count |
| `predictions` | games of 2025-11-15 to 17 on the 2025-11-15 ratings: as they are, on neutral ice, with an unrated team, with PWHL constants |
| `score_distribution`, `total_distribution` | from those predictions |
| `skater_box`, `player_props` | box scores to 2025-11-09 and the projections on the 2025-11-15 ratings |
| `goalie_box`, `starters`, `goalie_saves` | box scores to 2025-11-30, that night's starters as if still to play, and the projections |

sportsdataverse-py's constants for the microstats, ratings and forecasts are the released ones, in
`../nhl/model_constants/`.

`adj_gf` and `adj_ga` of `team_ratings` and `ratings_history` were computed again on 2026-12-31 from the same inputs, with
sportsdataverse-py c29b57546 (sportsdataverse-py #2376: goals centered on the even-strength level). Both moved by -1.055 in
every row; every other column is unchanged.
