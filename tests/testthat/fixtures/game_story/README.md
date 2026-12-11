# Game story parity fixtures

Inputs and oracle for `test-game_story.R`, written by `data-raw/parity_game_story_oracle.py` (see its docstring
for the run command). The inputs are real released games, projected to the columns `nhl_pbp_game_story()` /
`pwhl_game_story()` read, with a `case` column; the oracles are sportsdataverse-py's `nhl_game_story()` /
`pwhl_game_story()` output on the same inputs, one parquet per frame with `case` and `league`.

| Games | Source | Why |
|---|---|---|
| NHL 2024020022, 2024020009, 2024020001 (2024-25) | sportsdataverse-py's own game-story fixtures (`load_nhl_pbp_full` / `load_nhl_schedules` / `load_nhl_skater_boxscores`) | a shootout (its goal no play carries, the `SO` period); overtime with a 6v5 goal (even strength); regulation with an empty-net goal |
| NHL 2025020182, 2025030132 (2025-26) | the same loaders' 2026 season | a penalty-shot goal in regulation; a playoff game into a second overtime (`OT2`) |
| PWHL 106, 107, 105 (2025) | sportsdataverse-py's fixtures (`load_pwhl_pbp` / `load_pwhl_schedules` / `load_pwhl_skater_boxscores` / `load_pwhl_xg_pbp`) | a shootout, overtime, regulation |
| PWHL 277, 212, 341 (2026) | the same loaders' 2026 season | a penalty-shot goal; empty-net and short-handed goals; three overtimes (`OT`, `OT2`, `OT3`) |

Cases: `as_released`, `null_game_id` (the first three plays and the first skater row without a `game_id`:
dropped, with one warning), `tie` (NHL: 2024020001's finals both set to the away score, so no winner) and
`no_xg` (PWHL without `xg_shots`).

Captured 2026-11-30 from sportsdataverse-py 1d406cafb81 (polars 2.2.0). The NHL rows of
`game_story_moment_oracle.parquet` were recaptured 2026-12-11 from the in-game WP refit (sdv-py `93ad42a1a56`, squash-merged to main as `f24a908be73` with the model file unchanged)
by replaying the committed inputs; every other NHL frame came out identical and the PWHL rows were kept. The
generator prints the commit and the date.
