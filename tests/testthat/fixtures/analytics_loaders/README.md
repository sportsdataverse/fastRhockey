# Analytics loader fixtures

Inputs for `test-analytics_loaders.R`, written by `data-raw/analytics_loader_fixtures.py` (see its docstring for the
run command).

The analytics tags had not been published when the loaders were written. These files are the first three and last two rows
of each tag's season file from the producers' one-season dry-run builds (`fastRhockey-nhl-data`
`python/nhl_data_build/analytics_publish.py` and `fastRhockey-pwhl-data` `python/pwhl_model_publish`; nothing uploaded),
rewritten as `.rds` with sportsdataverse-py's `write_rds()`, the writer behind the published `.rds` assets. So the
test checks the column names and R types each loader will return.

`manifests.csv` records each file's tag, season, the row count of the full season file, the sportsdataverse-py and
producer commits, the parquet sha256 and the build time, all copied from the tag's `{tag}_manifest.json`.

| Tag | Season | Built from |
|---|---|---|
| `nhl_goalie_gsax`, `nhl_team_ratings`, `nhl_game_predictions`, `nhl_score_distribution`, `nhl_total_goals_distribution` | 2024 | sportsdataverse-py `e9fbb9c8d29`, fastRhockey-nhl-data `f6951f5d0d8` |
| `pwhl_special_teams_value`, `pwhl_team_ratings`, `pwhl_game_predictions` | 2025 | sportsdataverse-py `e9fbb9c8d29`, fastRhockey-pwhl-data `6ed94cc9533` |

`nhl_special_teams_value` was not in the dry run, so the test checks only its URL. Its columns are those of
`pwhl_special_teams_value` (both come from sportsdataverse-py `nhl_special_teams_value()`). The
`pwhl_special_teams_value` constants are being refit, so the test checks that tag's columns and types, never its
values; the only value any test checks is `season` (the end year).

`nhl_player_props` is left out until its `season` column holds the end year (the dry run has `20232024`).

Recorded 2026-11-30. When a tag is published, re-record from its release files and drop it from this note.
