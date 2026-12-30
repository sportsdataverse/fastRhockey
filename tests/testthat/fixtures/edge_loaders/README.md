# NHL EDGE and pregame loader fixtures

Inputs for `test-nhl_edge_loaders.R`: rows copied, unchanged, from the season files of the sportsdataverse-data releases
on 2026-12-30. Each file has the name of the file it was cut from.

| File | Release rows | Rows kept |
|---|---|---|
| `nhl_edge_skater_season_2026.rds` | 1,287 | the first two regular-season rows and the first playoff row |
| `nhl_edge_goalie_season_2026.rds` | 123 | the same |
| `nhl_edge_team_season_2026.rds` | 48 | the same |
| `nhl_edge_skating_value_2026.rds` | 940 | the first three |
| `nhl_pregame_snapshots_2027.parquet` | 1,418 | one goalie going from Expected to Confirmed, and one injured player |
