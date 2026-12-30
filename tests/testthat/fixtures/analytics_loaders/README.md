# Analytics loader fixtures

Inputs for `test-analytics_loaders.R`, written by `data-raw/analytics_loader_fixtures.py` (see its docstring for the
run command).

Each file is the first three and last two rows of one season file of a sportsdataverse-data release (and, in
`nhl_unit_ratings`, two defense pairs of the first row's team), checked against the
sha256 in the release's `{tag}_manifest.json` and rewritten as `.rds` with sportsdataverse-py's `write_rds()`, the writer
behind the published `.rds` files. So the test checks the column names and R types each loader returns.

`manifests.csv` records each file's tag, season, the row count of the full season file, the sportsdataverse-py and
producer commits, the parquet sha256 and the build time, all copied from the manifest.

| Tag | Season | Built from |
|---|---|---|
| `nhl_goalie_gsax`, `nhl_special_teams_value`, `nhl_team_ratings`, `nhl_game_predictions`, `nhl_score_distribution`, `nhl_total_goals_distribution`, `nhl_skater_rapm`, `nhl_unit_ratings`, `nhl_skater_war`, `nhl_player_props` | 2024 | the release, sportsdataverse-py `3c102cacabc` |
| `pwhl_team_ratings`, `pwhl_game_predictions` | 2025 | the release, sportsdataverse-py `1020915df24` |
| `pwhl_upcoming_predictions` | 2027 | the release, sportsdataverse-py `9e1681b6fb9` |
| `pwhl_special_teams_value` | 2025 | a dry run of 2026-11-30, sportsdataverse-py `e9fbb9c8d29`: this tag has no release yet |

Recorded 2026-12-27, `nhl_skater_rapm`, `nhl_unit_ratings`, `nhl_skater_war`, `nhl_player_props` and `pwhl_upcoming_predictions` on 2026-12-30. When `pwhl_special_teams_value` is published, add it to `TAGS` in the script and run it again.
