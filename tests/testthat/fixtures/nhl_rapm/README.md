# nhl_build_stints / nhl_skater_rapm parity fixtures

Inputs and oracle for `test-nhl_rapm.R`, written by `data-raw/parity_nhl_rapm_oracle.py` (see its docstring for the
run command).

| File | What |
|---|---|
| `nhl_rapm_pbp.parquet` | 5,733 rows: seven real 2025-26 games, every column, from the `load_nhl_pbp_full` season file `play_by_play_2026.parquet` (the `nhl_pbp_full` release asset updated 2026-12-24, sha256 `80195091d06645593081cce99517e004735661acca70dc9fcf6bf6059668a4c5`), its `CHANGE` rows included. The tests overwrite the file's own `xg` |
| `nhl_rapm_shifts.parquet` | 3,462 rows: the same games from `shifts_2026.parquet` (the `nhl_shifts` release asset updated 2026-12-13, sha256 `daa91821e1aaf0cd3c47c4575fc7316d3e0c5884093561f1116f0afe94ac211c`) |
| `nhl_rapm_xg.parquet` | `game_id`, `event_id`, `xg` from sportsdataverse-py `nhl_xg()` on that input, with the `nhl_xg_models` set whose `xg_model_meta.json` has sha256 `6dea82994e81dcd47f837b83e5b093eee76b671f286069231e7c91b88d29ed15` |
| `nhl_rapm_stints_oracle.parquet` | 2,941 rows: sportsdataverse-py `build_stints()` on the scored input |
| `nhl_rapm_oracle.parquet` | 804 rows: sportsdataverse-py `nhl_skater_rapm()`, four cases (`cv`, `lam100`, `ev`, `as_of`) |
| `nhl_rapm_lambda.parquet` | The penalty sportsdataverse-py's cross-validation picks (`cv` 10000, `ev` 5000) |

| Game | Why |
|---|---|
| 2025020002 (PIT at NYR) | two empty-net goals: an interval with one goalie on the ice |
| 2025020004 (MTL at TOR) | Montreal, whose shift-chart name carries an accent |
| 2025020006 (CGY at EDM) | a shootout |
| 2025020008 (CHI at BOS) | overtime |
| 2025020010 (MTL at DET) | a mid-game goalie change: two home goalies |
| 2025020035 (VAN at EDM) | one more game, so the cross-validation has five folds of whole games |
| 2025020053 (VGK at CGY) | the chart keeps a goalie on the ice that the interval's events do not name |

The script picks the games by rule (`pick_games()`), so a re-capture on the same season files picks the same seven. It
refuses a dirty sdv-py checkout and prints the sha256 values above. Captured 2026-12-25 from sportsdataverse-py
d902d65528e (polars 2.2.0, numpy 2.5.0).

The whole 2025-26 season was compared once by hand that day: 556,094 stints identical in every column, and 940 skaters'
5v5 ratings within 2e-14, with the penalty (40000) chosen by each side's own cross-validation.
