# nhl_goalie_gsax parity fixtures

Inputs and oracle for `test-nhl_gsax.R`, written by `data-raw/parity_nhl_gsax_oracle.py` (see its docstring for
the run command).

| File | What |
|---|---|
| `nhl_gsax_pbp.parquet` | Six real 2025-26 games, every column, from the `load_nhl_pbp_full` season file `play_by_play_2026.parquet` (`fastRhockey-nhl-data` `nhl/pbp/parquet`, the asset behind the `nhl_pbp_full` release tag) |
| `nhl_gsax_xg.parquet` | `game_id`, `event_id`, `xg` from sportsdataverse-py `nhl_xg()` on that input (the `nhl_xg_models` set of 2026-11-13) |
| `nhl_gsax_oracle.parquet` | sportsdataverse-py `nhl_goalie_gsax()` on that input, sorted by `player_id` |

| Game | Why |
|---|---|
| 2025020006 (CGY at EDM) | a shootout: its `GOAL` rows carry no xG and must not count |
| 2025020077 (NYI at OTT) | a penalty shot (`1v0`), scored by the special-teams booster |
| 2025020010 (MTL at DET) | a mid-game goalie change: two home goalies, each with their own TOI span |
| 2025020002 (PIT at NYR) | two empty-net goals: no defending goalie, so they count for nobody |
| 2025020035 (VAN at EDM), 2025020051 (EDM at NYR) | two more Edmonton games, so its goalies' GSAx and TOI sum across games |

The script picks the games by rule (`pick_games()`), so a re-capture on the same season file picks the same six.
`shots` in the oracle is `UInt32`: sportsdataverse-py builds it with `pl.len()`, while its empty-result schema says
`Int64`. The R test compares values, not that dtype.

Captured 2026-11-30 from sportsdataverse-py 5e2fc0cb5ad (polars 2.0.0); the script prints the commit and the date.
