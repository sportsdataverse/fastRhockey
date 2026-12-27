# NHL fixtures

`xg_two_games.rds`: a list of two data frames, the `nhl_game_pbp()` output for
games 2025021229 (TBL at BUF) and 2025021230, captured from the public NHL API
(`api-web.nhle.com`) on 2026-11-02 and cut to the 21 columns
`helper_nhl_calculate_xg()` reads (the `xg` column is dropped). Used by
`test-calculate_xg.R` to check that a multi-game frame keeps one row per event.

`pbp_2025021229.rds` / `shifts_2025021229.rds`: for game 2025021229, the raw
play-by-play JSON text from `api-web.nhle.com/v1/gamecenter/2025021229/play-by-play`
and the `nhl_game_shifts()` output, captured on 2026-11-02. `test-nhl_game_pbp.R`
mocks the two network calls with them to build the full PBP offline.

`pbp_2023020504.rds` / `shifts_2023020504.rds`: the same pair for game 2023020504, captured on 2026-12-27. The
league's shift chart lists one shift of player 8478178 twice, with two starts and the same end, so
`test-nhl_game_pbp.R` checks with it that a doubled shift counts once.

`xg_model_meta.json`: the `nhl_xg_models` release manifest as published on 2026-11-13 by
`fastRhockey-nhl-data`'s `nhl_data_build.xg_publish` (version 2026-11-13, from commit `f21290b`): the
penalty-shot constant, `version`, `trained_at` and the sha256 of each asset.
`test-xg_model_cache.R` checks the manifest format against it.

`boxscore_2026020305.json`: the `api-web.nhle.com/v1/gamecenter/2026020305/boxscore`
response for BUF at CHI, as committed to `fastRhockey-nhl-raw` (`boxscore_raw` in
`nhl/json/raw/2026020305.json`, captured 2026-11-13), trimmed to the game header, the
two teams' ids/names/score, two forwards and one defenseman a side (including the
unspaced "J.Kulich") and all four goalies. `test-nhl_game_boxscore.R` mocks the
network call with it.

`model_constants/`: the sportsdataverse-py model constants set as `fastRhockey-nhl-data`'s
`nhl_data_build.xg_publish --only constants` builds it for the `nhl_xg_models` release (2026-11-30,
from sportsdataverse-py `5e2fc0cb5`; `nhl_in_game_wp.json` and its manifest sha256 replaced by hand on
2026-12-11, so the manifest's `source` still names `5e2fc0cb5` until the release is republished):
`nhl_in_game_wp.json` (sdv-py's `sportsdataverse/nhl/models/nhl_in_game_wp.json` byte for byte, the
2026-12-11 refit from sportsdataverse-py `93ad42a1a56`, on main as `f24a908be73`),
`nhl_prediction_constants.json`, `nhl_player_impact_constants.json` and
`nhl_microstat_constants.json` (each module's `LEAGUE_CONSTANTS`, by league) and the manifest
`nhl_model_constants_meta.json` with each file's sha256. `test-nhl_model_constants.R` and
`test-game_story.R` serve them as a mocked release.

`in_game_wp_parity.csv`: 1,913 rows from the released `nhl_pbp_full`: every play of four 2025-26 games
(2025020001 regulation, 2025020008 overtime, 2025020006 shootout, 2025020002 regulation with a pulled
goalie) and of 2024030143 (a 2024-25 playoff game into a second overtime), every shootout row of eight
2010-11 to 2013-14 games whose pbp adds the winner's shootout goal to the score (2010020008, 2010020015, 2011020003,
2011020020, 2012020010, 2012020020, 2013020009, 2013020011: sportsdataverse-py's
`pbp_shootout_rows_2011_2014.parquet` games, 82 rows, 43 untied), then 14 edge rows (`edge` names
each: a real play with a null period, clock, score, skater count or goalie flag, a clock outside 0..3600, a tied
end of regulation, a shootout attempt, tied or untied, without `period_type`): the columns `.nhl_gs_win_prob()` reads and
sportsdataverse-py's `nhl_in_game_win_prob()` home win probability at the constant home-ice prior (`NaN`
where it scores none). Captured 2026-12-11 from sportsdataverse-py `65858c2585e` (polars 2.2.0);
`data-raw/nhl_in_game_wp_parity.py` rebuilds it and prints both. `test-game_story.R` checks the R scorer
against it to 1e-12.

`shiftcharts_2025020004.json.gz`: the `api.nhle.com/stats/rest/en/shiftcharts?cayenneExp=gameId=2025020004`
response (TOR at MTL's season opener, 2025-10-08) captured 2026-11-30, gzipped. The endpoint serves
Montreal's team name and some player names double-encoded (UTF-8 read as latin-1 and encoded
again). `test-nhl_shift_names.R` mocks the request with it.

`espn_player_injuries_5291946_2027.json`: the ESPN core-v2
`sports.core.api.espn.com/v2/sports/hockey/leagues/nhl/seasons/2027/athletes/5291946/injuries?limit=1000`
response, captured 2026-12-04 (one day-to-day record, pretty-printed, otherwise untouched).
`test-espn_nhl_athletes_core.R` mocks the request with it. The list carries only the
athlete's latest report: fetched again the same evening it listed a newer one (602302, Out)
instead of 601978.

`text_plays.json`: one real play of each goal, miss, penalty and rare event kind, 2009-10 to 2025-26, from
`nhl/json/raw/<game_id>.json` in `sportsdataverse/fastRhockey-nhl-raw`, with the game's `home_id` and `away_id` added.
`test-play_text.R` reads it.

`blocked_shots.json`: 9 real blocks from games 2023020096, 2023020124 and 2023020127 of the same source, with only the
players involved kept in `rosterSpots`: 3 `blocked`, 5 `teammate-blocked` and 1 `other-block`, which names no blocker.
The feed gives all of them the shooter's team. A copy of the same file in `fastRhockey-nhl-raw`; `test-play_text.R` reads it.

`blocked_shots_2010.json`: 2 real blocks (one by each team) from game 2010020001 of the same source, trimmed the same
way, without the `null` keys the saved copy adds: the feed leaves out a key it has no value for. It gives no reason on a
blocked shot before 2023-24. `test-play_text.R` reads it.

`toi_home_2025020305.html.gz`, `boxscore_2025020305.json` and `shiftcharts_ot_2025020305.json`: a regular-season overtime
game (MTL at CBJ, 2025-11-17), captured 2026-12-24. The first is Columbus's time-on-ice report
(`www.nhl.com/scores/htmlreports/20252026/TH020305.HTM`, gzipped), whose overtime rows say `OT`. The second is the
`api-web.nhle.com/v1/gamecenter/2025020305/boxscore` response. The third is Columbus's 14 overtime shifts from the
`shiftcharts` endpoint, five fields each, to check the report against. `test-nhl_shift_overtime.R` reads all three.
