# Changelog

## **fastRhockey 1.1.0**

#### Breaking changes

These change the shape, type or values of output that CRAN 1.0.0
returned. Code that upgrades from 1.0.0 may need to change.

- [`espn_nhl_team_schedule()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_team_schedule.md):
  `home_score` and `away_score` are now always character, as documented.
  A fully played season used to return them as double
  ([\#84](https://github.com/sportsdataverse/fastRhockey/issues/84)).

- [`ahl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/ahl_schedule.md),
  [`ohl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/ohl_schedule.md),
  [`whl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/whl_schedule.md)
  and
  [`qmjhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/qmjhl_schedule.md)
  now return every column but the ids as character, and `game_status`
  carries the schedule view’s strings (`Final OT` where 1.0.0 returned
  `Final 1st OT`)
  ([\#74](https://github.com/sportsdataverse/fastRhockey/issues/74)).

- The `pwhl_*()`, `ahl_*()`, `ohl_*()`, `whl_*()` and `qmjhl_*()`
  functions return every id column (`player_id`, `team_id`, `game_id`,
  `season_id`, …) as integer. The type used to follow the feed’s view:
  `player_id` was character from
  [`pwhl_leaders()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_leaders.md),
  double from
  [`pwhl_player_info()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_player_info.md)
  and integer from
  [`pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_pbp.md),
  so joining two results stopped with an error. The `load_pwhl_*()`
  loaders do the same (`team_id` in
  [`load_pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_pbp.md)
  and `player_id` in
  [`load_pwhl_player_box()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_player_box.md)
  were character), so releases and live results join too, and the ids
  match sportsdataverse-py’s. Drop any
  [`as.character()`](https://rdrr.io/r/base/character.html) around these
  ids before a join. A database table built by an earlier version keeps
  its text ids: rebuild it once with
  `update_pwhl_db(force_rebuild = TRUE)`.

- [`load_pwhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_schedule.md)
  /
  [`load_pwhl_schedules()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_schedules.md):
  `game_id`, `home_team_id` and `away_team_id` are now integer (were
  character) and `game_json_url` is character (was glue), for every
  season. The release data changed, so every fastRhockey version reads
  the new types: the PWHL schedules and rosters are now built by the
  Python producer in fastRhockey-pwhl-data, which republished 2024-2026
  and added 2027.

- [`pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_pbp.md)
  and the AHL / OHL / WHL / QMJHL `*_pbp()` functions: the derived
  coordinates are now rotations of the feet frame. `x_coord_fixed` /
  `y_coord_fixed` have the home team shooting right, `x_coord_right` /
  `y_coord_right` have every team shooting right, and `x_coord_vertical`
  / `y_coord_vertical` have every team shooting up. The right and
  vertical columns are `NA` when an event’s side is unknown. See the bug
  fix below for the details
  ([\#75](https://github.com/sportsdataverse/fastRhockey/issues/75)).

- NHL play-by-play
  ([`nhl_game_pbp()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_pbp.md),
  [`nhl_game_feed()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_feed.md)):
  `x_fixed` / `y_fixed` now rotate the rink by `homeTeamDefendingSide`,
  so an event a team makes in its own half is no longer mirrored into
  its attacking half. `shot_distance`, `shot_angle`, the previous-event
  features and therefore `xg` change with them. Shot-quality and xG
  numbers computed with 1.0.0 are not comparable with 1.1.0 ones. See
  the bug fix below for the details
  ([\#103](https://github.com/sportsdataverse/fastRhockey/issues/103)).
  \### New features

- [`load_pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_pbp.md)
  has `home_win_prob` and `away_win_prob`, the win probability after
  each play, for every season (2024 on). The release data changed, so
  every fastRhockey version reads them.

- [`nhl_game_pbp()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_pbp.md)
  and
  [`nhl_game_feed()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_feed.md)
  have `include_source_event_id = TRUE`, which keeps the league’s own
  play id as `source_event_id`, as in sportsdataverse-py. It is unique
  within a game and `NA` on shift changes. `event_id` counts rows, so it
  moves when the league corrects a game.

- `follow_links = TRUE` in ESPN’s NHL and college hockey lists. ESPN
  lists venues, athletes, coaches, teams, seasons, groups, weeks, games,
  awards, franchises, positions, providers and tournaments as links
  only, so those 61 `espn_nhl_*()`, `espn_mch_*()` and `espn_wch_*()`
  functions returned a link and an id, with no names. The argument reads
  the record behind each link and adds its fields as columns, for
  example `espn_nhl_venues(follow_links = TRUE)$full_name`. The six
  `espn_*_leaders_core()` and `espn_*_season_type_leaders()` functions
  add each leader’s id, name and team. It costs one more request for
  each distinct link, ten at a time (100 players take a few seconds), so
  the default is `FALSE` and returns what it did. A link that fails is
  tried three times, then reported once and left `NA`. In a season’s
  list a player’s team is that season’s last one; the number, age and
  status are ESPN’s latest.

- European hockey and ESPN college hockey (453 wrappers), at parity with
  sportsdataverse-py. Seasons are END years (2027 = 2026-27). Every
  request waits at least one second after the last one to the same host,
  429/500/502/ 503/504 answers are retried honouring `Retry-After`
  (capped at 120 s), and failures raise classed conditions:
  `fastRhockey_no_data` (the provider has nothing for the request),
  `fastRhockey_asset_fetch` (the answer is unknown: a 403/5xx, a block,
  an empty body, a body for another game) and `fastRhockey_bad_request`,
  all inheriting `fastRhockey_error`. Results are `fastRhockey_data`;
  `return_parsed = FALSE` returns the raw payload
  ([\#83](https://github.com/sportsdataverse/fastRhockey/issues/83)).

  - eSports (DEL, ICE Hockey League, EIHL, Metal Ligaen): 41 wrappers,
    `del_*` (12), `icehl_*` (12), `eihl_*` (9), `metal_*` (8).
  - KHL: 23 `khl_*` wrappers over khl.ru and the webcaster API.
  - SHL: 29 `shl_*` wrappers, including
    [`shl_ssgt_uuid()`](https://fastRhockey.sportsdataverse.org/reference/shl_ssgt_uuid.md)
    and
    [`shl_player_crosswalk()`](https://fastRhockey.sportsdataverse.org/reference/shl_player_crosswalk.md).
  - Liiga: 23 `liiga_*` wrappers.
  - SIHF (Swiss Ice Hockey Federation, data.sihf.ch): 33 `sihf_*`
    wrappers.
  - Czech Extraliga: 9 `elh_*` wrappers.
  - HockeyAllsvenskan: 11 `ha_*` wrappers.
  - Swiss National League (nationalleague.ch): 17 `nl_*` wrappers. The
    site’s robots.txt disallows `/api`, so use these functions
    sparingly: requests are spaced at least 1 s apart, and they suit
    interactive, incremental access rather than bulk backfills or public
    mirrors.
  - Ligue Magnus: 11 `magnus_*` wrappers.
  - VHL (Russia): 13 `vhl_*` wrappers plus
    [`vhl_tn()`](https://fastRhockey.sportsdataverse.org/reference/vhl_tn.md).
  - ESPN men’s and women’s college hockey: 242 wrappers, 121 per league
    (`espn_mch_*` and `espn_wch_*`).

- Deliberate differences from sportsdataverse-py: R has no 64-bit
  integer, so ids past 2^31 (SIHF `game_id`, National League `game_id`
  and unix times, eSports epoch-millisecond timestamps, KHL webcaster
  `*_ts`, Czech Extraliga `sort_order`) are doubles, and
  `return_as_pandas` and `**kwargs` are dropped
  ([\#83](https://github.com/sportsdataverse/fastRhockey/issues/83)).

- [`load_nhl_groups()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_groups.md),
  [`load_nhl_group_seasons()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_group_seasons.md),
  [`load_nhl_group_aliases()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_group_aliases.md)
  and
  [`load_nhl_team_group_seasons()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_group_seasons.md)
  — season-by-season conference and division reference tables from the
  `nhl_groups` sportsdataverse-data release: each group’s name and
  parent as of every season, every source’s ids and names for it, and
  each team’s conference and division by season (1918+, keyed by the
  season’s end year)
  ([\#70](https://github.com/sportsdataverse/fastRhockey/issues/70)).

- [`load_nhl_team_aliases()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_aliases.md)
  reads the `nhl_team_aliases` table from the same release: every CBS,
  Fox and Yahoo team id and name, and every NHL team id, mapped to the
  ESPN team id with the seasons it is valid for
  ([\#122](https://github.com/sportsdataverse/fastRhockey/issues/122)).

- [`nhl_pbp_game_story()`](https://fastRhockey.sportsdataverse.org/reference/nhl_pbp_game_story.md)
  and
  [`pwhl_game_story()`](https://fastRhockey.sportsdataverse.org/reference/nhl_pbp_game_story.md):
  how the winner won it, for one or many games, from the released
  play-by-play, schedules and skater box scores
  ([`load_nhl_pbp_full()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_full.md)
  /
  [`load_nhl_schedules()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_schedules.md)
  /
  [`load_nhl_skater_boxscores()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_boxscores.md);
  [`load_pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_pbp.md)
  /
  [`load_pwhl_schedules()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_schedules.md)
  /
  [`load_pwhl_skater_boxscores()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_skater_boxscores.md)
  and optionally
  [`load_pwhl_xg_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_xg_pbp.md)).
  Six tibbles: the summary, the winner’s edges in goals (goals by
  situation, which add up to the margin exactly with a shootout’s goal,
  and expected-goals splits), the moment (the largest NHL in-game
  win-probability swing; the deciding goal in the PWHL), the score by
  period (`OT`, `OT2`, …, `SO`), each side’s longest unanswered run and
  points leader. They match sportsdataverse-py’s
  [`nhl_game_story()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_story.md)
  /
  [`pwhl_game_story()`](https://fastRhockey.sportsdataverse.org/reference/nhl_pbp_game_story.md)
  frame for frame; a parity test replays its output on real games. The
  NHL one is not
  [`nhl_game_story()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_story.md),
  the existing wrapper for the NHL web service’s recap of one game.

- [`nhl_pbp_game_story()`](https://fastRhockey.sportsdataverse.org/reference/nhl_pbp_game_story.md)
  scores its moment with sportsdataverse-py’s 2026-12-11 in-game win
  probability, trained on the 2010-11 to 2023-24 seasons. A lead is
  worth more as the regulation clock runs down, the pregame prior fades
  through the game and returns for overtime (a tie at the end of
  regulation scores as the overtime it goes to), and a play with no
  regulation clock left and a side ahead (an overtime goal, the end of a
  decided regulation) scores 1 or 0. On the 2024-25 and 2025-26 holdout
  seasons the Brier score falls from 0.1767 to 0.1740 and the
  calibration error in the last five minutes of the third period from
  0.060 to 0.007. The scorer reads every shootout row as tied overtime,
  as sportsdataverse-py does: the 2009-10 to 2019-20 pbp adds the
  winner’s shootout goal to the score on some shootout rows. The game
  story already leaves shootout rows out, so its output does not change.

- Loaders for the NHL and PWHL analytics that sportsdataverse-py
  computes and the data repos publish, one release tag per analytic,
  named after the sportsdataverse-py function:
  [`load_nhl_goalie_gsax()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_goalie_gsax.md),
  [`load_nhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_special_teams_value.md),
  [`load_nhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_ratings.md)
  (as-of each game date),
  [`load_nhl_game_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_game_predictions.md),
  [`load_nhl_score_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_score_distribution.md),
  [`load_nhl_total_goals_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_total_goals_distribution.md),
  [`load_nhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_rapm.md),
  [`load_nhl_unit_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_unit_ratings.md)
  (forward lines and defense pairs),
  [`load_nhl_skater_war()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_war.md),
  [`load_nhl_player_props()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_player_props.md)
  (pregame projections of shots on goal and points, with no betting
  line),
  [`load_pwhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_special_teams_value.md),
  [`load_pwhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_team_ratings.md),
  [`load_pwhl_game_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_game_predictions.md)
  and
  [`load_pwhl_upcoming_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_upcoming_predictions.md)
  (the season’s games still to be played, forecast again every day). The
  NHL tables start in 2010. All but `pwhl_special_teams_value` are
  published; until that one is, its loader returns an empty frame with a
  warning.

- Five loaders for NHL releases that only the Python package could read.
  NHL EDGE tracking by season, from 2021-22 on:
  [`load_nhl_edge_skater_season()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_skater_season.md),
  [`load_nhl_edge_goalie_season()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_goalie_season.md),
  [`load_nhl_edge_team_season()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_team_season.md)
  and
  [`load_nhl_edge_skating_value()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_skating_value.md)
  (one skating score per skater).
  [`load_nhl_pregame_snapshots()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pregame_snapshots.md)
  reads the starting goalies and injuries known before each game, from
  2026-11-25 on; its files are Parquet only, so it needs the ‘arrow’
  package. The Python twins have the same names.

- [`nhl_pbp_game_story()`](https://fastRhockey.sportsdataverse.org/reference/nhl_pbp_game_story.md)
  reads its in-game win-probability model and home-ice prior from the
  sportsdataverse-data `nhl_xg_models` release instead of coefficients
  copied into the package, so a refit in sportsdataverse-py reaches
  installed copies without a fastRhockey release. fastRhockey-nhl-data’s
  publisher writes sportsdataverse-py’s model constants there under
  their own manifest (`nhl_model_constants_meta.json`, a sha256 per
  file): `nhl_in_game_wp.json` (sdv-py’s model file byte for byte) and
  the `LEAGUE_CONSTANTS` of its prediction, player-impact and microstat
  modules (`nhl_prediction_constants.json`,
  `nhl_player_impact_constants.json`, `nhl_microstat_constants.json`).
  They load on first use (no network call at
  [`library()`](https://rdrr.io/r/base/library.html)), are cached with
  the xG models ([`tempdir()`](https://rdrr.io/r/base/tempfile.html)
  under `R CMD check`) as one verified set, and when the release cannot
  be read (offline, mid-update) the last complete cached set is used;
  with none, the game story uses the constants bundled in the package,
  with a message, for the rest of the session.

- [`nhl_goalie_gsax()`](https://fastRhockey.sportsdataverse.org/reference/nhl_goalie_gsax.md):
  goals saved above expected per goalie over a
  [`load_nhl_pbp_full()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_full.md)
  frame, a port of sportsdataverse-py’s
  [`nhl_goalie_gsax()`](https://fastRhockey.sportsdataverse.org/reference/nhl_goalie_gsax.md)
  (the first of its Python-only player-impact analytics). Shots are
  scored with
  [`nhl_shot_quality()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_quality.md),
  or with
  [`helper_nhl_calculate_xg()`](https://fastRhockey.sportsdataverse.org/reference/helper_nhl_calculate_xg.md)
  for `xg_model = "v1"`. Parity tests replay sportsdataverse-py’s output
  on real 2025-26 games.

- [`nhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_rapm.md)
  and
  [`nhl_build_stints()`](https://fastRhockey.sportsdataverse.org/reference/nhl_build_stints.md):
  per-skater xG RAPM (offense, defense and total per 60) from
  [`load_nhl_pbp_full()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_full.md)
  and
  [`load_nhl_shifts()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_shifts.md)
  frames, ports of sportsdataverse-py’s
  [`nhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_rapm.md)
  and `build_stints()`. The ridge is solved exactly, and lambda is
  chosen by cross-validation over whole games with no random numbers,
  matching sportsdataverse-py. A parity test replays its output on seven
  real 2025-26 games, and the whole 2025-26 season gives the same stints
  and ratings. Needs the Matrix package (Suggests).

- The rest of sportsdataverse-py’s NHL value and forecasting functions,
  each with a parity test that replays its output on real games (R 4.5
  against sportsdataverse-py 94363edf):

  - [`nhl_shot_quality()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_quality.md)
    and
    [`nhl_shot_features()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_features.md):
    its second shot model, one model for every strength that also gives
    the chance of a rebound, a freeze and each other way a shot can end.
    It is the default of the player-impact functions, as in Python;
    `xg_model = "v1"` keeps the first model and `xg_scored = TRUE` the
    `xg` a frame already has.
  - [`nhl_skater_war()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_war.md),
    [`nhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_special_teams_value.md)
    and
    [`nhl_unit_ratings()`](https://fastRhockey.sportsdataverse.org/reference/nhl_unit_ratings.md):
    goals and wins above replacement, power-play and penalty-kill value,
    and forward lines and defense pairs.
  - [`nhl_faceoff_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_faceoff_value.md),
    [`nhl_penalty_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_penalty_value.md),
    [`nhl_expected_assists()`](https://fastRhockey.sportsdataverse.org/reference/nhl_expected_assists.md)
    and
    [`nhl_zone_transitions()`](https://fastRhockey.sportsdataverse.org/reference/nhl_zone_transitions.md),
    on the NHL’s own feed from
    [`nhl_microstat_pbp()`](https://fastRhockey.sportsdataverse.org/reference/nhl_microstat_pbp.md)
    (or
    [`nhl_web_pbp_to_microstat()`](https://fastRhockey.sportsdataverse.org/reference/nhl_microstat_pbp.md)
    for payloads already saved), and
    [`nhl_edge_skating_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_skating_value.md)
    for EDGE tracking.
  - [`nhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/nhl_team_ratings.md)
    and
    [`nhl_team_ratings_history()`](https://fastRhockey.sportsdataverse.org/reference/nhl_team_ratings.md),
    [`nhl_predict_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_predict_games.md),
    [`nhl_game_total()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_total.md),
    [`nhl_score_distribution()`](https://fastRhockey.sportsdataverse.org/reference/nhl_score_distribution.md),
    [`nhl_total_goals_distribution()`](https://fastRhockey.sportsdataverse.org/reference/nhl_score_distribution.md)
    and
    [`nhl_in_game_win_prob()`](https://fastRhockey.sportsdataverse.org/reference/nhl_in_game_win_prob.md).
  - [`nhl_player_props()`](https://fastRhockey.sportsdataverse.org/reference/nhl_player_props.md)
    and
    [`nhl_goalie_saves()`](https://fastRhockey.sportsdataverse.org/reference/nhl_goalie_saves.md):
    shots, points and saves expected in each game.
  - [`nhl_shot_value()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_value.md),
    [`nhl_shot_value_summary()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_value_summary.md),
    [`nhl_shooting_talent()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shooting_talent.md),
    [`nhl_deserve_to_win()`](https://fastRhockey.sportsdataverse.org/reference/nhl_deserve_to_win.md)
    and
    [`nhl_arena_adjusted_shots()`](https://fastRhockey.sportsdataverse.org/reference/nhl_arena_adjusted_shots.md):
    what each shot was worth, who finishes better than average, how
    often a team wins a game with those shots, and shot locations
    corrected for the arena’s scorer.
  - [`nhl_skater_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_games.md),
    [`nhl_skater_totals()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_games.md),
    [`nhl_line_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_line_games.md),
    [`nhl_team_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_team_games.md),
    [`nhl_goalie_games()`](https://fastRhockey.sportsdataverse.org/reference/nhl_goalie_games.md)
    and
    [`nhl_shot_shift_context()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shot_shift_context.md):
    ice time, on-ice and individual numbers per game and situation.
  - [`nhl_starting_goalies()`](https://fastRhockey.sportsdataverse.org/reference/nhl_starting_goalies.md):
    the chance that each goalie starts. The model ships with the package
    (245 KB).
  - [`nhl_player_projection()`](https://fastRhockey.sportsdataverse.org/reference/nhl_player_projection.md):
    next season’s games, goals, assists and shots.

- The same analytics for the PWHL, with that league’s own rates and
  expected goals:
  [`pwhl_shot_xg()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_shot_xg.md)
  and
  [`pwhl_fit_shot_xg()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_shot_xg.md),
  [`pwhl_goalie_gsax()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_player_impact.md),
  [`pwhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_player_impact.md),
  [`pwhl_unit_ratings()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_player_impact.md),
  [`pwhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_player_impact.md),
  [`pwhl_skater_war()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_player_impact.md),
  [`pwhl_shot_value()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_shot_value.md),
  [`pwhl_shooting_talent()`](https://fastRhockey.sportsdataverse.org/reference/nhl_shooting_talent.md),
  [`pwhl_arena_adjusted_shots()`](https://fastRhockey.sportsdataverse.org/reference/nhl_arena_adjusted_shots.md),
  [`pwhl_skater_games()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_game_tables.md),
  [`pwhl_line_games()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_game_tables.md),
  [`pwhl_team_games()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_game_tables.md),
  [`pwhl_goalie_games()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_game_tables.md),
  [`pwhl_shot_shift_context()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_game_tables.md),
  [`pwhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_team_ratings.md),
  [`pwhl_predict_games()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_team_ratings.md),
  [`pwhl_game_total()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_team_ratings.md),
  [`pwhl_in_game_win_prob()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_in_game_win_prob.md)
  and
  [`pwhl_player_props()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_player_props.md).
  Every one is tested against sportsdataverse-py on real games. The
  ratings, forecasts and projections call Montréal by one name: the
  league’s 2023-24 schedule leaves out the accent.

- ESPN college hockey follow-ups: the `espn_mch_*` / `espn_wch_*`
  wrappers take the sportsdataverse-py arguments the shared helpers used
  to drop (scoreboard `week`, `season_type`, `groups`, `limit`;
  standings `group`, `standings_type`; leaders `sort`; coach_record
  `record_type`; `limit` on teams_site, team_roster, transactions and
  season_awards); `espn_nhl_*` requests are unchanged. New
  `espn_{mch,wch}_{pbp,team_box,player_box}` wrappers mirror the NHL
  ones. The college `@return` tables are now checked against captured
  mch/wch bodies (30 verified; injuries, transactions and rosters were
  empty in every capture and say so)
  ([\#84](https://github.com/sportsdataverse/fastRhockey/issues/84)).

- VHL: requests use the shared polite retry (429/5xx with `Retry-After`)
  and HTML tables parse about 6x faster (a stats page 24.7 s -\> 4.0 s)
  ([\#84](https://github.com/sportsdataverse/fastRhockey/issues/84)).

- Documentation: a data status section and navbar link
  ([\#71](https://github.com/sportsdataverse/fastRhockey/issues/71)),
  the HockeyTech raw-coordinate canvas documented
  ([\#73](https://github.com/sportsdataverse/fastRhockey/issues/73)),
  the newer SportsDataverse packages in the site’s SDV menu
  ([\#77](https://github.com/sportsdataverse/fastRhockey/issues/77)),
  BibTeX spelled correctly
  ([\#78](https://github.com/sportsdataverse/fastRhockey/issues/78)),
  and a star history chart in the README
  ([\#86](https://github.com/sportsdataverse/fastRhockey/issues/86)).
  The pkgdown articles moved onto the shared SportsDataverse article
  template
  ([\#67](https://github.com/sportsdataverse/fastRhockey/issues/67)),
  the site gained Plausible analytics and a trimmed search index
  ([\#68](https://github.com/sportsdataverse/fastRhockey/issues/68)),
  and the README and site link the package cheat sheet and cite the
  current release year.

- Testing and CI: live tests now always skip on CRAN and CI and run only
  when their `RUN_*_TESTS` toggle is `1` or `true`; an unset toggle
  skips. CI adds an R-devel check job, a urlchecker job and a
  test-coverage job
  ([\#88](https://github.com/sportsdataverse/fastRhockey/issues/88)).

#### Bug fixes

- [`espn_nhl_injuries()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_injuries.md)
  fills `player_id`, which was always `NA`: ESPN leaves the id out of
  this payload, so it is read from the link to the player’s page.
  [`espn_mch_injuries()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_injuries.md)
  and
  [`espn_wch_injuries()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_injuries.md)
  share the fix.

- `nhl_schedule(season = )` playoff games now carry the league’s date in
  `game_date`. It was the UTC date of the start, one day late for any
  game starting at 8 PM Eastern or later (about half of each year’s
  playoffs). `nhl_schedule(season = 2020)` also returns the 12
  round-robin games of August 2020, which belong to no playoff series:
  `playoff_round` is 0 and `series_letter` is `NA`. The Rangers and
  Islanders are “New York” in playoff rows too, not “NY”. Seasons
  already in
  [`load_nhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_schedule.md)
  keep the old dates until they are rebuilt
  ([\#141](https://github.com/sportsdataverse/fastRhockey/issues/141)).

- [`pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_pbp.md)
  gives a goal the players who were on the ice for it (`on_ice_home`,
  `on_ice_away`, `strength_state`), overtime goals included. It read the
  shift chart at the second of the goal, when the next line is already
  on. The chart still lacks a skater now and then.

- [`pwhl_game_shifts()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_game_shifts.md)
  and the AHL / OHL / WHL / QMJHL shift functions treat a shift that the
  league never closed as open again. The feed now ends such a shift at
  `00:00`, which kept the player on the ice until the end of the period
  in `on_ice_home` / `on_ice_away`, `strength_state` and
  [`pwhl_player_toi()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_player_toi.md).

- [`pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_pbp.md),
  [`ahl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/ahl_pbp.md),
  [`ohl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/ohl_pbp.md),
  [`whl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/whl_pbp.md)
  and
  [`qmjhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/qmjhl_pbp.md):
  `clock` was a minute low on a whole minute (3:00 played read 16:00,
  now 17:00) and -1:00 at a period’s end. `sec_from_start` restarted at
  the third overtime and on the rows of overtime goals.

- [`nhl_game_feed()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_feed.md)
  and
  [`nhl_game_pbp()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_pbp.md)
  count a shift the league’s chart lists twice as one shift. With
  another start or end on the second listing, the player stayed on or
  off the ice in `home_on_*`, `away_on_*`, `home_goalie` and
  `away_goalie` to the end of the game: in game 2023020504 the home
  skaters matched the feed’s own count on 171 of 326 plays, now on 321.

- [`nhl_game_shifts()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_shifts.md)
  returns the overtime shifts of a regular-season game when the league’s
  shiftcharts response is empty and it reads the time-on-ice reports
  instead. The reports label that period `OT`, and every shift in it was
  dropped.

- [`pwhl_player_box()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_player_box.md)
  keeps missing goalie time on ice as `NA` and preserves the recorded
  values for shots against, goals against and saves.

- [`pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_pbp.md)
  and the other HockeyTech `*_pbp()` functions name the blocker of a
  blocked shot (`player_two_*`) and the shooter, goalie and team of a
  penalty shot or shootout attempt. Those fields were empty. `goal` is
  now TRUE or FALSE on those two rows instead of `NA`: count goals with
  `event == "goal"`.

- [`pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_pbp.md)
  and the other HockeyTech `*_pbp()` functions keep the visiting faceoff
  taker and the player who was hit (`player_two_*`), and the goalie who
  left the ice (new `goalie_out_id`, `goalie_out_first`,
  `goalie_out_last`). An id of 0, which the feed writes for nobody, is
  now `NA`.

- [`nhl_game_feed()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_feed.md)
  and
  [`nhl_game_pbp()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_pbp.md):
  an unassisted goal no longer credits the beaten goalie with the first
  assist, the description of a missed shot says where it went (every
  miss read “wide of net”), game misconducts and penalty shots have a
  `penalty_severity`, and delayed penalties, bench penalties, failed
  shot attempts and the end of a shootout have a description. A goal
  with no shot type and a shot with no goalie no longer read “NA”. The
  files behind
  [`load_nhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp.md)
  keep the old values until they are rebuilt.

- [`nhl_game_feed()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_feed.md)
  and
  [`nhl_game_pbp()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_pbp.md):
  a shot blocked by the shooter’s own teammate (named by the feed from
  2023-24) stays with the shooter’s team. It was given to the opponent;
  `shot_distance` and `shot_angle` do not change. A block with no named
  blocker reads “shot blocked”, not “shot blocked by NA”.

- Internal PHF play-by-play parser: it reads the saved games again (it
  failed with stringr 1.6.0, “`pattern` can not contain NAs”) and keeps
  player names whole (“Babstock” came back as “Babsck”).
  [`phf_pbp()`](https://fastRhockey.sportsdataverse.org/reference/phf_pbp.md)
  and
  [`phf_game_all()`](https://fastRhockey.sportsdataverse.org/reference/phf_game_all.md)
  are still retired and stop with an error.

- `load_nhl_*()` and `load_pwhl_*()` loaders with `dbConnection`: when
  no file could be read, they warn and leave the database alone. They
  stopped with a database error (“`x` must be character or SQL”) that
  hid the failed download.

- [`update_nhl_db()`](https://fastRhockey.sportsdataverse.org/reference/update_nhl_db.md)
  now includes the 2009-10 season, as its documentation said: it started
  at 2010-11 although 2010 play-by-play is published. An existing
  database downloads that season on its next update.

- [`load_pwhl_shootout()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_shootout.md):
  the documentation and example now name 2026, the first season with a
  published shootout file, instead of 2024.

- [`update_pwhl_db()`](https://fastRhockey.sportsdataverse.org/reference/update_pwhl_db.md)
  /
  [`update_nhl_db()`](https://fastRhockey.sportsdataverse.org/reference/update_nhl_db.md):
  the games index is read only from the release. The fallback to a copy
  on the data repo’s main branch could run only in edge cases such as
  `options(warn = 2)` (the reader warns and returns an empty table
  rather than an error); the PWHL copy has been deleted.

- [`update_pwhl_db()`](https://fastRhockey.sportsdataverse.org/reference/update_pwhl_db.md)
  /
  [`update_nhl_db()`](https://fastRhockey.sportsdataverse.org/reference/update_nhl_db.md)
  now catch up any database that is missing games, by reloading each
  season a missing game belongs to, and warn about games still missing
  afterwards. They used to act only past 50 (PWHL) or 100 (NHL) missing
  games, and then took the seasons from the first four digits of each
  `game_id`: PWHL ids carry no season, so nothing was rebuilt, and NHL
  ids start with the season’s start year, so the previous season was
  reloaded instead. An unreadable games index now stops them with an
  error naming the index, as `build_*_db()` does, instead of a
  missing-column error.

- `build_nhl_db()` / `build_pwhl_db()`: rebuilding given seasons now
  reads each season before touching the table, then swaps its rows in
  one transaction, so a failed release read keeps the rows that season
  had instead of leaving it empty. The old delete matched `season`, a
  column the PWHL play-by-play files do not have (they carry a
  calendar-year `game_season`), so a PWHL season rebuild failed; PWHL
  seasons are now matched on their game ids. NHL seasons are matched on
  `season` in its `"20242025"` form (the numeric end year never matched,
  so rebuilt NHL seasons were appended twice); not on game ids, because
  the release leaves `game_id` empty on line changes (`CHANGE`).

- [`espn_nhl_player_injuries()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_player_injuries.md),
  [`espn_mch_player_injuries()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_player_injuries.md)
  and
  [`espn_wch_player_injuries()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_player_injuries.md)
  gain a `season` argument (season end year) and return the injury
  report(s) ESPN currently lists for the athlete under that season,
  normally just the latest one: ESPN keeps no per-season injury history
  there; for a history, snapshot
  [`espn_nhl_injuries()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_injuries.md)
  over time. Only ESPN’s current season lists reports (a past season
  answers with none), and `season` must be a four-digit end year
  (`2027`, not `20262027`). ESPN core-v2 keeps the reports under the
  season (`seasons/{season}/athletes/{athlete_id}/injuries`); the
  unseasoned `athletes/{athlete_id}/injuries` the functions requested
  answers 404, so they always returned an empty data frame.
  `season = NULL` (the default) reads ESPN’s current season from core-v2
  `leagues/{league}/season`, because ESPN starts a season in September,
  before
  [`most_recent_nhl_season()`](https://fastRhockey.sportsdataverse.org/reference/most_recent_nhl_season.md)
  rolls over. The year is read once a day per R session; if that request
  fails the functions say so and use
  [`most_recent_nhl_season()`](https://fastRhockey.sportsdataverse.org/reference/most_recent_nhl_season.md).
  In a loop over athletes, pass `season` explicitly. An athlete with no
  report, or an id ESPN does not know, gets an empty data frame.

- [`nhl_game_shifts()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_shifts.md)
  (and so the shift rows of
  [`nhl_game_pbp()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_pbp.md)
  /
  [`nhl_game_feed()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_feed.md))
  and `nhl_stats_misc(endpoint = "shiftcharts")` repair names the NHL
  shiftcharts endpoint serves double-encoded: UTF-8 read as latin-1 and
  encoded again, so `Montréal Canadiens` arrived as
  `MontrÃ©al Canadiens` and `Slafkovský` as `SlafkovskÃ½`, and a join on
  the team name dropped every Montreal shift. A non-ASCII string is
  repaired only when it maps back to valid UTF-8 byte for byte (repeated
  for text encoded more than twice) and the result is Latin, Greek or
  Cyrillic letters and common punctuation; correctly accented names are
  untouched
  ([\#118](https://github.com/sportsdataverse/fastRhockey/issues/118)).

- [`nhl_game_boxscore()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_boxscore.md):
  `player_name` is now always `"X. Surname"`. The API sends a few
  players unspaced (`"J.Kulich"`, `"D.Jiricek"`), which no longer pass
  through as-is; a name already containing a space (`"J.T. Compher"`) is
  unchanged.

- NHL `x_fixed` / `y_fixed` rotate the rink by `homeTeamDefendingSide`
  (home shoots right; `(x, y) -> (-x, -y)` when the home team defends
  the right end) instead of `x_fixed = abs(x)` for home events and
  `-abs(x)` for away. The old form mirrored every attempt from the
  shooter’s own half into the attacking zone, so a 159 ft shot was
  measured at 20 ft (and scored as a high-danger chance), and flipped
  `y` on the sign of `x`. Plays without a side use the period’s, then
  where each team’s shots cluster. `shot_distance` / `shot_angle` for a
  `BLOCKED_SHOT` (whose event team is the blocker) are measured to the
  shooter’s target net
  ([\#103](https://github.com/sportsdataverse/fastRhockey/issues/103)).

- The NHL xG models are no longer downloaded in `.onLoad()`, which CRAN
  policy forbids:
  [`library(fastRhockey)`](https://fastRhockey.sportsdataverse.org/)
  makes no network call, and
  [`helper_nhl_calculate_xg()`](https://fastRhockey.sportsdataverse.org/reference/helper_nhl_calculate_xg.md)
  (and so
  [`nhl_game_pbp()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_pbp.md)
  /
  [`nhl_game_feed()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_feed.md))
  loads them on first use. They now come from the sportsdataverse-data
  `nhl_xg_models` release that sportsdataverse-py reads, checked against
  the sha256s in the release’s manifest (`xg_model_meta.json`, written
  by fastRhockey-nhl-data’s publisher) rather than hashes pinned in this
  package: a cached copy that matches is used (offline too, with the
  last manifest seen), one that does not (another training) is replaced,
  so a retrain reaches installed copies without a fastRhockey release:
  the first load that fetches the new manifest replaces the cached
  boosters (offline, the last manifest seen keeps validating the copies
  it named). A refresh commits only a complete, verified set, so one
  that fails part-way leaves the previous set usable.
  [`refresh_xg_models()`](https://fastRhockey.sportsdataverse.org/reference/refresh_xg_models.md)
  still clears and re-fetches them
  ([\#97](https://github.com/sportsdataverse/fastRhockey/issues/97),
  [\#102](https://github.com/sportsdataverse/fastRhockey/issues/102)).

- The PHF games index csv
  ([`update_phf_db()`](https://fastRhockey.sportsdataverse.org/reference/update_phf_db.md))
  is read through `.release_csv_from_url()`, the release-read helper the
  loaders use (150 s timeout floor, two retries, a warning naming the
  url), instead of `utils::read.csv(url())` with no retry. `data.table`
  floor raised to 1.15.0 for `fread(file = url)`.

- [`update_nhl_db()`](https://fastRhockey.sportsdataverse.org/reference/update_nhl_db.md),
  [`update_pwhl_db()`](https://fastRhockey.sportsdataverse.org/reference/update_pwhl_db.md)
  and the PHF builder no longer drop the play-by-play table on a bad
  games-index read. `force_rebuild = TRUE` reads the index, drops the
  table and reloads only the seasons the index lists, so a failed, empty
  or partial index read used to lose seasons from the database. The
  builder now aborts, naming the index url, and leaves the table
  untouched. Release csvs are downloaded with libcurl to a temporary
  file before `fread()` reads it (with `download.file.method = "curl"`,
  `fread(url)` shelled out to curl, which ignores HTTP errors and R’s
  `timeout`), and the games-index read treats an `fread()` warning (a
  read that stopped early) as an error, without retrying it.

- [`ahl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/ahl_pbp.md),
  [`ohl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/ohl_pbp.md),
  [`whl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/whl_pbp.md),
  [`qmjhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/qmjhl_pbp.md)
  and the four `*_game_corsi()` functions: a game with no events failed
  with “replacement has 1 row, data has 0”. They now return an empty
  data frame.

- The nine deprecated NHL Edge top-10 functions
  ([`nhl_edge_goalie_5v5_top_10()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_goalie_5v5_top_10.md)
  and friends) no longer send a request to the removed endpoint. They
  warn and return `NULL`.

- The
  [`espn_mch_coach()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_coach.md),
  [`espn_mch_coach_record()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_coach_record.md),
  [`espn_wch_coach()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_coach.md)
  and
  [`espn_wch_coach_record()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_coach_record.md)
  examples called functions that do not exist. They now use
  [`espn_mch_season_coaches()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_season_coaches.md)
  /
  [`espn_wch_season_coaches()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_season_coaches.md).

- [`nhl_game_pbp()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_pbp.md)
  /
  [`nhl_game_feed()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_feed.md):
  the shift `CHANGE` rows had `game_id = NA` (465 of 789 rows in game
  2025021229), because the shift rows were padded with `NA` for every
  play-by-play column. Grouping or filtering by `game_id` dropped every
  shift. `game_id` is now set on every row.

- [`helper_nhl_calculate_xg()`](https://fastRhockey.sportsdataverse.org/reference/helper_nhl_calculate_xg.md)
  joined the xG predictions back by `event_id`, which restarts at 0 in
  every game, so a frame of two or more games got extra rows (two
  2025-26 games: 1,540 rows in, 1,554 out) and shots took xG from the
  wrong game. It now joins by `game_id` and `event_id` and keeps the
  input row order. Given a frame that already has `xg` (as
  [`nhl_game_pbp()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_pbp.md)
  output does), it now replaces that column instead of returning `xg.x`
  / `xg.y`.

- [`helper_nhl_calculate_xg()`](https://fastRhockey.sportsdataverse.org/reference/helper_nhl_calculate_xg.md)
  stopped with an error when `xgboost` was not installed, though
  [`?nhl_xg`](https://fastRhockey.sportsdataverse.org/reference/nhl_xg.md)
  says xG comes back `NA`. It now warns (class `fastRhockey_no_xgboost`,
  once per session) and returns `pbp` with `xg = NA`.
  [`nhl_game_pbp()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_pbp.md)
  /
  [`nhl_game_feed()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_feed.md)
  pass that warning on.

- SHL: `www.shl.se`’s `statistics-v2/layout-info` renamed its season
  directory from `seasonSeriesGameTypeTeams` to
  `originalSeasonSeriesGameTypeTeams`, so every SHL lookup (and
  [`shl_last_game_day()`](https://fastRhockey.sportsdataverse.org/reference/shl_last_game_day.md))
  stopped with “no ssgt directory in the body”. The SHL functions read
  the new key and fall back to the old one
  ([\#90](https://github.com/sportsdataverse/fastRhockey/issues/90)).

- [`pwhl_standings()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_standings.md)
  ignored `season` and `regular` and always returned 2023-24. It now
  resolves the HockeyTech season id from them, and its default is
  [`most_recent_pwhl_season()`](https://fastRhockey.sportsdataverse.org/reference/most_recent_pwhl_season.md)
  ([\#90](https://github.com/sportsdataverse/fastRhockey/issues/90)).

- The PWHL season-id fallback table, used when the HockeyTech season
  list cannot be read, now runs through 2026-27, and the AHL / OHL / WHL
  / QMJHL most-recent-season fallback is computed from the date instead
  of a fixed 2026
  ([\#90](https://github.com/sportsdataverse/fastRhockey/issues/90)).

- [`nhl_stats_skaters()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_skaters.md),
  [`nhl_stats_goalies()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_goalies.md),
  [`nhl_stats_teams()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_teams.md)
  and
  [`nhl_playoff_carousel()`](https://fastRhockey.sportsdataverse.org/reference/nhl_playoff_carousel.md)
  asked for the next season (`"20272028"` in November 2026); they now
  default to
  [`most_recent_nhl_season_api_param()`](https://fastRhockey.sportsdataverse.org/reference/most_recent_nhl_season_api_param.md)
  ([\#90](https://github.com/sportsdataverse/fastRhockey/issues/90)).

- The PWHL and NHL release loaders called with their default season now
  load the newest published season, with a message, when the current one
  has no file yet (every `load_pwhl_*()` returned an empty table from 1
  November until the first 2026-27 game). An explicit request for an
  unpublished season still returns an empty table, and a season outside
  the published range is a cli error
  ([\#90](https://github.com/sportsdataverse/fastRhockey/issues/90)).

- The European hockey per-host throttle stamped each request at its
  scheduled time, not when its wait actually ended, so an oversleeping
  [`Sys.sleep()`](https://rdrr.io/r/base/Sys.sleep.html) (macOS timer
  coalescing on a loaded machine) let the next request to that host go
  out early, inside the one-second spacing. The clock now records the
  real wake time
  ([\#87](https://github.com/sportsdataverse/fastRhockey/issues/87)).

- `khl_player_stats(position = "goalies")` returned 20 goalies who had
  not played (khl.ru orders goalies by goals-against average ascending
  and ignores sort fields). It now fetches every page (the count from
  `nav.max`) and returns one list sorted by games played, then wins,
  then name, as sportsdataverse-py does; `page` is ignored for goalies.
  A partial list (a missing page, a row count that does not fit the page
  count, a player on two pages, more than 30 pages) raises
  `fastRhockey_asset_fetch`. The goalie columns (`w`, `l`, `sop`, `ga`,
  `sv`, `sv_pct`, `gaa`, `so`, `toi`) are now documented and typed as in
  sportsdataverse-py: `sv_pct` is on a 0-100 scale (92.2), `gaa` is
  double, `toi` is mm:ss text with `"-"` as `NA`. Skaters are unchanged
  ([\#85](https://github.com/sportsdataverse/fastRhockey/issues/85)).

- ESPN college hockey routes match sportsdataverse-py: `coach_record`
  asks for `coaches/{id}/record/{record_type}` (default `0`) and
  `coach_season` for `coaches/{id}/seasons/{season}`. `calendar`
  deliberately keeps reading the scoreboard payload:
  sportsdataverse-py’s `/calendar` route answers 404 for both college
  leagues
  ([\#84](https://github.com/sportsdataverse/fastRhockey/issues/84)).

- ESPN scoreboards
  ([`espn_nhl_scoreboard()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_scoreboard.md)
  and the college ones): the `broadcast` column joins every network name
  with “,” (“ESPNU, ESPN+”; feed order, deduped), exactly as
  sportsdataverse-py; it used to carry ESPN’s “/”-joined first-market
  string. Team schedules use the same rule
  ([\#84](https://github.com/sportsdataverse/fastRhockey/issues/84)).

- ESPN `teams_site`, `team_schedule` and `standings` returned empty
  frames on college bodies (no `alternateColor`; played and unplayed
  games mixing score types, which also hit NHL schedules spanning both;
  a standings table at the root of the body)
  ([\#84](https://github.com/sportsdataverse/fastRhockey/issues/84)).
  [`espn_nhl_team_schedule()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_team_schedule.md)
  scores are now always character (see Breaking changes).

- ESPN college `limit` arguments now default as in sportsdataverse-py
  (`scoreboard`, `team_roster` and `transactions` 500, `teams_site`
  1000, `season_awards` 200), so R and Python fetch the same page; NHL
  requests are unchanged
  ([\#84](https://github.com/sportsdataverse/fastRhockey/issues/84)).

- KHL: when khl.ru answers session priming with its ServicePipe anti-bot
  challenge page, the error now says so (“khl.ru served an anti-bot
  challenge page; try again later or through
  `getOption('fastRhockey.proxy')`”) instead of reporting a missing
  `sessid`
  ([\#84](https://github.com/sportsdataverse/fastRhockey/issues/84)).

- The NHL release loaders rejected the 2009-10 season: every
  `load_nhl_*()` release loader (and `.nhl_release_loader()`’s default)
  required `seasons >= 2011`, but each sportsdataverse-data release
  publishes from 2010. They now accept 2010, matching sportsdataverse-py
  (sportsdataverse/sportsdataverse-py#765)
  ([\#79](https://github.com/sportsdataverse/fastRhockey/issues/79)).
  Two of those 2009-10 files are thinner at the source:
  [`load_nhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp.md)
  comes from a lighter feed (53 columns, not 92), and
  [`load_nhl_three_stars()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_three_stars.md)
  covers 324 of 1,318 games.
  [`load_nhl_pbp_lite()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_lite.md)’s
  `play_by_play_lite_<year>` files started at 2024 until the release was
  backfilled for 2010-2023 (2026-10-11), so earlier lite seasons used to
  download nothing.
  [`load_nhl_game_rosters()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_game_rosters.md)
  documents all twelve of its columns
  ([\#79](https://github.com/sportsdataverse/fastRhockey/issues/79)).

- `shot_distance` / `shot_angle` (and `scoring_chance`) of an empty-net
  goal from a team’s own half were measured to the nearer net: 59 ft for
  a median 126-ft goal (27 such goals in 320 PWHL games). Empty-net
  goals are now measured to the net their team attacks. Every other
  event keeps the nearer net: per-event validation showed own-half
  events with a goalie in net are near-net events whose coordinates the
  feed mirrored
  ([\#76](https://github.com/sportsdataverse/fastRhockey/issues/76)).

- The derived play-by-play coordinates of
  [`pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_pbp.md)
  and the AHL / OHL / WHL / QMJHL `*_pbp()` functions put home-team
  events off the rink: the home flip applied a 0-200 x 0-85 mirror to
  coordinates already in center-origin feet, so home `x_coord_right` ran
  191 to 290 ft (PWHL game 42). The feed puts the home team’s attack
  toward x = 0 in every period (320 PWHL games), and the columns are now
  rotations of the feet frame: `x_coord_fixed` / `y_coord_fixed` = (-x,
  -y), home team shooting right (the NHL `x_fixed` convention);
  `x_coord_right` / `y_coord_right` = home (-x, -y), visitor (x, y);
  `x_coord_vertical` / `y_coord_vertical` = (-y_right, x_right). The
  right and vertical columns are `NA` when an event’s side is unknown
  (no team, as on faceoffs, or no home team id) instead of being treated
  as the visitor’s. `x_coord`, `y_coord`, `shot_distance` and
  `shot_angle` are unchanged
  ([\#75](https://github.com/sportsdataverse/fastRhockey/issues/75)).

- [`ahl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/ahl_schedule.md),
  [`ohl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/ohl_schedule.md),
  [`whl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/whl_schedule.md)
  and
  [`qmjhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/qmjhl_schedule.md)
  returned other seasons’ games. They read HockeyTech’s
  `modulekit/scorebar`, which ignores the `season_id` it is sent,
  returns games oldest first and stops at 10,000 rows, so
  `ahl_schedule(season = 2026)` returned AHL games from 1995 to 2012 and
  none from 2025-26. They now read `modulekit/schedule`, which the feed
  scopes to one season (live 2026-10-08: AHL 2025-26 = 1,152 games, OHL
  682, WHL 782, QMJHL 578), and drop any row from another season. With
  neither `season` nor `season_id` they return the newest regular
  season. `game_status` now carries the schedule view’s strings
  (`Final OT` where the scorebar said `Final 1st OT`), and every column
  but the ids is character
  ([\#74](https://github.com/sportsdataverse/fastRhockey/issues/74)).

- The AHL, OHL, WHL and QMJHL functions that take `season =` (schedule,
  standings, teams, rosters, leaders, …) could resolve it to the wrong
  HockeyTech season. `ahl_schedule(season = 2026)` resolved to the “2026
  All-Star Challenge”, which the feed lists ahead of the 2025-26 regular
  season, and the WHL’s “2025 - 26” season names read as 2025, so
  `whl_schedule(season = 2026)` returned 2026-27. Season names now read
  as their end year the way sportsdataverse-py reads them (spaced and
  slashed spans, `YY-ZZ`, compact `YYZZ`, a one-year preseason that
  opens the next season), one-off events are skipped for regular-season
  and playoff lookups, and the newest season counts only real regular
  seasons. On the 20 leagues’ real seasons captures, R and
  sportsdataverse-py now agree on all 485 seasons’ end year and type
  ([\#74](https://github.com/sportsdataverse/fastRhockey/issues/74)).

- `nhl_teams(season =)` stopped with “missing value where TRUE/FALSE
  needed” (reported as “Error fetching teams”) instead of returning
  `NULL` with “No team data found” when the NHL API has no standings for
  the date it asks for: the API then returns an empty list, whose
  [`nrow()`](https://rdrr.io/r/base/nrow.html) is `NULL`. It also now
  says that `season` is the year the season starts in (2024 for
  2024-25), which is what it queries (January of `season + 1`), while
  [`most_recent_nhl_season()`](https://fastRhockey.sportsdataverse.org/reference/most_recent_nhl_season.md)
  returns the year the season ends
  ([\#69](https://github.com/sportsdataverse/fastRhockey/issues/69)).

- [`tail()`](https://rdrr.io/r/utils/head.html) works on the result of
  every loader and every function that returns a `fastRhockey_data`
  tibble. The class vector they set, in the loaders and in
  `make_fastRhockey_data()`, still listed `data.table`, so
  [`tail()`](https://rdrr.io/r/utils/head.html) failed with “Can’t
  subset columns past the end” (the bug fixed in hoopR as
  [hoopR#88](https://github.com/sportsdataverse/hoopR/issues/88)). The
  class is now `fastRhockey_data` / `tbl_df` / `tbl` / `data.frame`.

- A slow release download no longer drops a season from a multi-season
  load. The `.rds` and group `.csv` reads behind every release-backed
  `load_*()` loader raise the download timeout to at least 150 seconds
  (a larger `options(timeout)` is kept, and the option is restored
  afterwards) and retry a failed download twice. A 404 is not retried.
  If a file still fails, the warning names its URL and says the result
  is incomplete; the seasons that loaded are still returned.

- [`nhl_teams_stats()`](https://fastRhockey.sportsdataverse.org/reference/nhl_teams_stats.md),
  [`nhl_player_stats()`](https://fastRhockey.sportsdataverse.org/reference/nhl_player_stats.md),
  [`nhl_game_content()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_content.md)
  and
  [`pwhl_player_box()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_player_box.md)
  return `NULL` with a message when the request fails, and
  [`pwhl_standings()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_standings.md)
  when the response can’t be parsed, as the other NHL and PWHL wrappers
  do. They used to stop with “object ‘…’ not found”.

- [`espn_nhl_draft()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_draft.md)
  returns ESPN’s draft board, one row per pick (`year`, `overall`,
  `round`, `pick`, `status`, `traded` and the team holding the pick). It
  read an `items` list the endpoint does not send, so it always returned
  an empty tibble.

- [`fox_nhl_odds()`](https://fastRhockey.sportsdataverse.org/reference/fox_nhl_odds.md)
  finds the six-pack odds in the `sectionList` modules, where Fox now
  sends them; it returned an empty tibble for every game.

- [`espn_nhl_franchise()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_franchise.md),
  [`espn_mch_franchise()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_franchise.md)
  and
  [`espn_wch_franchise()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_franchise.md)
  report a missing or empty `franchise_id` and return an empty data
  frame without a request. A `NULL` id (from an empty
  [`espn_mch_franchises()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_franchises.md)
  listing) used to request the franchise collection and fail with
  “arguments imply differing number of rows”. The college examples skip
  the detail call when the listing is empty.

- The same goes for the `event_id` of `espn_{nhl,mch,wch}_game()`, the
  `event_id`, `cid` and `official_id` of
  `espn_{nhl,mch,wch}_game_official_detail()` and the `team_id` of
  `espn_{nhl,mch,wch}_team_roster()`: a `NULL`, empty or `NA` id is
  reported before any request. ESPN lists no officials for college
  games, so the official-detail examples skip the call then, and the
  women’s examples use 2026-01-10, since ESPN has no women’s college
  games for 2025-01-10.

- [`espn_mch_team_roster()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_team_roster.md)
  and
  [`espn_wch_team_roster()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_team_roster.md)
  parse college rosters. These are flat (not grouped by position) and
  every athlete carries empty `injuries` and `contracts` lists, so the
  wrapper failed with “arguments imply differing number of rows: 1, 0”
  and returned an empty frame. College rosters now get the same columns
  as NHL ones, with `position_group` and any field ESPN leaves out set
  to `NA`.

- A warning no longer empties the result. 150
  [`tryCatch()`](https://rdrr.io/r/base/conditions.html) blocks had a
  `warning =` handler: 124 in the ESPN NHL and college helpers reported
  the warning, and 26 (NHL, PWHL,
  [`espn_nhl_game_all()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_game_all.md)
  and the defunct PHF wrappers) were empty. Either way a warning while
  parsing (a coercion `NA`, a partial read) stopped the parse and
  returned an empty or half-built frame. Each warning is now re-raised
  as a `fastRhockey_warning` that names the function, for example
  `espn_mch_team_roster(): NAs introduced by coercion`, and the function
  finishes and returns its data. Use
  `suppressWarnings(classes = "fastRhockey_warning")` to quiet them; the
  warning also keeps its original class, so an existing `classes =`
  filter still matches.

- Error messages now carry the cause. 36 NHL, PWHL and ESPN handlers
  printed only “Invalid arguments or no … data available!” or a fixed
  “endpoint is not available”, so an HTTP 429, a 403 and a parse failure
  all read like an empty result; they now end with the underlying error.
  Three PWHL helpers that returned nothing silently (the schedule,
  player game log and streaks lookups) now say what failed.
  [`pwhl_teams()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_teams.md),
  [`pwhl_team_roster()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_team_roster.md),
  [`pwhl_standings()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_standings.md)
  and
  [`nhl_game_shifts()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_shifts.md)
  made their requests before their
  [`tryCatch()`](https://rdrr.io/r/base/conditions.html), so a failed
  request raised an error instead of the documented message and empty
  result; the requests are now inside it.

- [`update_nhl_db()`](https://fastRhockey.sportsdataverse.org/reference/update_nhl_db.md)
  and
  [`update_pwhl_db()`](https://fastRhockey.sportsdataverse.org/reference/update_pwhl_db.md)
  no longer need dbplyr, which is not a dependency: the stored game ids
  are read with a plain `DBI` query.

- [`nhl_teams()`](https://fastRhockey.sportsdataverse.org/reference/nhl_teams.md),
  [`nhl_standings()`](https://fastRhockey.sportsdataverse.org/reference/nhl_standings.md),
  [`nhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/nhl_schedule.md),
  [`nhl_draft()`](https://fastRhockey.sportsdataverse.org/reference/nhl_draft.md),
  [`nhl_draft_year()`](https://fastRhockey.sportsdataverse.org/reference/nhl_draft_year.md),
  [`nhl_draft_prospects()`](https://fastRhockey.sportsdataverse.org/reference/nhl_draft_prospects.md),
  [`nhl_draft_prospects_info()`](https://fastRhockey.sportsdataverse.org/reference/nhl_draft_prospects_info.md)
  and the HTML fallback of
  [`nhl_game_shifts()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_shifts.md)
  fetch through the package’s request layer, so they get the same
  retries, timeout and `fastRhockey.proxy` option as the other NHL
  wrappers.

- The
  [`pwhl_player_box()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_player_box.md)
  failure message points to
  [`pwhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_schedule.md),
  not the defunct
  [`phf_schedule()`](https://fastRhockey.sportsdataverse.org/reference/phf_schedule.md).

- ESPN NHL and college hockey functions that build a URL from an id
  (`event_id`, `cid`, `team_id`, `athlete_id`, `game_id`, `play_id`,
  `coach_id`, `group_id`, …) reject a `NULL`, `NA` or empty id with a
  message naming the argument, before any request. They used to ask for
  the collection endpoint instead (`events/` for `events/{id}`) and
  parse whatever came back. The message names the argument as the
  function calls it:
  [`espn_mch_summary()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_summary.md)
  /
  [`espn_wch_summary()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_summary.md)
  say `event_id` (not `game_id`) and
  [`espn_mch_player_vs_player()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_player_vs_player.md)
  /
  [`espn_wch_player_vs_player()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_player_vs_player.md)
  say `opp_id` (not `opponent_id`). A failure report whose hint holds a
  `NULL` argument shows `NULL` instead of an empty line.

- The NHL, NHL Stats / Records, ESPN and Fox functions that answered a
  non-2xx reply with “The API returned an error” now report the status
  and the URL (without its query string), e.g. “HTTP 404 Not Found from
  <https://api-web.nhle.com/v1/roster/TOR/20242025>”. The error is a
  `fastRhockey_http_error`. Any 2xx status is accepted, not only 200.

- A HockeyTech reply (every PWHL and AHL / OHL / WHL / QMJHL function)
  with a non-2xx status raises a `fastRhockey_http_error` naming the
  status and host, which the function reports, instead of being parsed
  as data. A 404 on the game summary or shifts that `*_pbp()` adds still
  leaves those columns `NA`.

- [`pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_pbp.md)
  and the AHL / OHL / WHL / QMJHL `*_pbp()` functions keep the feed’s
  `power_play` / `short_handed` flags when the home and away team ids
  are unknown (for example when the game summary returns a 404). The
  power-play back-fill used to flag every shot inside a penalty window
  as short-handed in that case; a penalty whose advantage team is
  unknown is now skipped
  ([\#106](https://github.com/sportsdataverse/fastRhockey/issues/106)).

- [`pwhl_game_info()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_game_info.md),
  [`pwhl_player_box()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_player_box.md),
  [`pwhl_team_roster()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_team_roster.md)
  and
  [`pwhl_teams()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_teams.md)
  read the JSONP reply through the shared HockeyTech parser rather than
  a regex on the callback tail of each reply, so a reply whose tail
  differs no longer fails to parse. Output is unchanged.

- Functions that build on another function’s data now report why that
  lookup failed, rather than only “no data”:
  [`nhl_conferences()`](https://fastRhockey.sportsdataverse.org/reference/nhl_conferences.md),
  [`nhl_conferences_info()`](https://fastRhockey.sportsdataverse.org/reference/nhl_conferences_info.md),
  [`nhl_divisions()`](https://fastRhockey.sportsdataverse.org/reference/nhl_divisions.md),
  [`nhl_divisions_info()`](https://fastRhockey.sportsdataverse.org/reference/nhl_divisions_info.md),
  [`nhl_teams_info()`](https://fastRhockey.sportsdataverse.org/reference/nhl_teams_info.md),
  [`nhl_all_players_by_season()`](https://fastRhockey.sportsdataverse.org/reference/nhl_all_players_by_season.md),
  [`nhl_game_ids_by_season()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_ids_by_season.md),
  [`nhl_goalie_summary_range()`](https://fastRhockey.sportsdataverse.org/reference/nhl_goalie_summary_range.md),
  [`nhl_skater_summary_range()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_summary_range.md),
  [`nhl_team_summary_range()`](https://fastRhockey.sportsdataverse.org/reference/nhl_team_summary_range.md),
  [`espn_nhl_game_scoringplays()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_game_scoringplays.md)
  (and the college versions),
  [`pwhl_game_corsi()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_game_corsi.md),
  [`pwhl_player_toi()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_player_toi.md)
  and
  [`pwhl_team_roster()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_team_roster.md).
  [`pwhl_team_roster()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_team_roster.md)
  used to fail with a “column `team_label` not found” error when the
  team list could not be fetched, and
  [`pwhl_player_toi()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_player_toi.md)
  printed nothing of its own.

- The ESPN “not available” messages and help pages no longer contain
  internal review wording.

#### Tests

- Recorded API responses replay offline, so the NHL, ESPN NHL, Fox, PWHL
  and AHL / OHL / WHL / QMJHL wrappers are tested on CI without the
  network (`data-raw/http_fixtures/` records them; the fixtures are not
  in the package tarball, and those tests skip when they are missing).
  The defunct PHF code is left out of the coverage figure
  (`.covrignore`).
- `test-handler_causes.R` makes every request fail offline and checks
  that each of the 223 functions with a block
  [`tryCatch()`](https://rdrr.io/r/base/conditions.html) error handler
  reports the cause without the error escaping;
  `test-fastRhockey_with_warnings.R` checks that no wrapper has a
  `tryCatch(warning =)` handler and that a wrapper keeps its rows when
  parsing warns. A message counts only when the function itself reports
  it, not a function it calls.
- `test-espn_id_guards.R` calls every ESPN helper with each required id
  set to `NULL` and fails if any request is made; `test-http_status.R`
  covers the non-2xx check; `test-pwhl_jsonp.R` checks the four PWHL
  wrappers against their previous output on recorded replies.

#### Dependencies

- `httr2 (>= 1.2.0)`, for the parallel requests of `follow_links`.
- `xml2 (>= 1.3)` and `stats` moved from Suggests to Imports and `utils`
  is now listed in Imports
  ([\#83](https://github.com/sportsdataverse/fastRhockey/issues/83));
  the `testthat` floor is raised to 3.1.7
  ([\#74](https://github.com/sportsdataverse/fastRhockey/issues/74)).
- `Rcpp` and `RcppParallel` are no longer Imports (fastRhockey has no
  compiled code), and furrr, future, ggplot2, ggrepel, rmarkdown,
  stringi and usethis are no longer in Suggests: nothing used them
  ([\#90](https://github.com/sportsdataverse/fastRhockey/issues/90)).
- `glue (>= 1.5.0)`, for the `.null` argument the failure reports use.
- `xgboost (>= 3.1.0)` for expected goals. Older versions load the
  released xG models without an error and score them wrongly, about
  seven times too high at 5v5. With one installed, `xg` is now `NA` with
  a warning, as without xgboost, and
  [`refresh_xg_models()`](https://fastRhockey.sportsdataverse.org/reference/refresh_xg_models.md)
  stops.

#### Documentation

- [`nhl_game_pbp()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_pbp.md),
  [`load_nhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp.md)
  and
  [`load_nhl_pbp_lite()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_lite.md)
  document how a shootout appears in the play-by-play: each attempt is a
  row with `period_type` `SHOOTOUT` (`1v0`, no `xg`), an attempt that
  scores is logged as `GOAL`, the score columns do not count those
  goals, and the goal the official final credits the winner is on no
  row. Count goals with `period_type != "SHOOTOUT"` and take the final
  from the schedule
  ([\#117](https://github.com/sportsdataverse/fastRhockey/issues/117)).
- The DESCRIPTION title and description now cover every family the
  package wraps (NHL, PWHL, the CHL and AHL leagues, ESPN and Fox, the
  European leagues and college hockey), and the help pages are plain
  ASCII
  ([\#90](https://github.com/sportsdataverse/fastRhockey/issues/90)).
- Network examples whose hosts are slow from automated environments now
  run only interactively (`@examplesIf interactive()`):
  [`ha_games()`](https://fastRhockey.sportsdataverse.org/reference/ha_games.md),
  [`liiga_teams()`](https://fastRhockey.sportsdataverse.org/reference/liiga_teams.md),
  [`nhl_records_draft_prospect()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_draft_prospect.md),
  [`espn_nhl_standings_core()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_standings_core.md),
  [`load_nhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp.md),
  [`load_nhl_pbp_full()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_full.md)
  and nine VHL functions
  ([`vhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/vhl_schedule.md),
  [`vhl_game_info()`](https://fastRhockey.sportsdataverse.org/reference/vhl_game_info.md),
  [`vhl_goals()`](https://fastRhockey.sportsdataverse.org/reference/vhl_goals.md),
  [`vhl_penalties()`](https://fastRhockey.sportsdataverse.org/reference/vhl_penalties.md),
  [`vhl_player_box()`](https://fastRhockey.sportsdataverse.org/reference/vhl_player_box.md),
  [`vhl_goalie_box()`](https://fastRhockey.sportsdataverse.org/reference/vhl_goalie_box.md),
  [`vhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/vhl_pbp.md),
  [`vhl_skater_stats()`](https://fastRhockey.sportsdataverse.org/reference/vhl_skater_stats.md),
  [`vhl_goalie_stats()`](https://fastRhockey.sportsdataverse.org/reference/vhl_goalie_stats.md)).
  The functions are unchanged.
- The DESCRIPTION title no longer starts with “Functions to”, and the
  description spells out each league acronym and quotes the API and
  service names.
- The 17 `nl_*()` examples run only interactively, because
  nationalleague.ch’s robots.txt disallows `/api`. Five more examples
  that took over 5 s of CPU also run only interactively:
  [`icehl_league_part_player_stats()`](https://fastRhockey.sportsdataverse.org/reference/icehl_league_part_player_stats.md),
  [`icehl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/icehl_schedule.md),
  [`espn_nhl_player_splits()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_player_splits.md),
  [`espn_nhl_standings()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_standings.md)
  and
  [`ha_schedule()`](https://fastRhockey.sportsdataverse.org/reference/ha_schedule.md).
- The
  [`espn_mch_player_vs_player()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_player_vs_player.md)
  and
  [`espn_wch_player_vs_player()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_player_vs_player.md)
  examples pass `opp_id`, the argument’s actual name.
- The
  [`elh_scoreboard()`](https://fastRhockey.sportsdataverse.org/reference/elh_scoreboard.md)
  example uses a fixed past date with games instead of yesterday’s date.
- The defunct `phf_*()` and `load_phf_*()` functions no longer carry
  examples, which could only raise the defunct error.
- The internal play-by-play helpers in `nhl_game_feed.R` are no longer
  rendered as help pages.
- Each `espn_wch_*()` function now shares its help page with the
  matching `espn_mch_*()` function (same arguments, same columns), so
  the 121 pairs take 121 help pages instead of 242.
  [`?espn_wch_scoreboard`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_scoreboard.md)
  still works.
- The help pages of the seven largest families (ESPN NHL, ESPN MCH /
  WCH, SIHF, SHL, KHL, Liiga, National League) no longer list every
  other member of the family under “See also”; those lists grew with the
  square of the family size and made up most of the installed help. Each
  page links to one family index page instead
  ([`?family_espn_nhl`](https://fastRhockey.sportsdataverse.org/reference/family_espn_nhl.md),
  [`?family_espn_mch`](https://fastRhockey.sportsdataverse.org/reference/family_espn_mch.md),
  [`?family_sihf`](https://fastRhockey.sportsdataverse.org/reference/family_sihf.md),
  [`?family_shl`](https://fastRhockey.sportsdataverse.org/reference/family_shl.md),
  [`?family_khl`](https://fastRhockey.sportsdataverse.org/reference/family_khl.md),
  [`?family_liiga`](https://fastRhockey.sportsdataverse.org/reference/family_liiga.md),
  [`?family_national_league`](https://fastRhockey.sportsdataverse.org/reference/family_national_league.md)).
  With the change above, the installed size in a local Windows check
  dropped from 8.9 MB to 6.2 MB. The GitHub Actions and R-hub checks
  report 7.5 MB (Windows), 7.6 MB (Linux) and 8.0 to 8.7 MB (macOS).
- Help pages no longer name functions that do not exist: the
  [`espn_mch_teams_site()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_teams_site.md)
  and
  [`espn_mch_team_schedule()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_team_schedule.md)
  titles drop an “alias for” a function the package never had, and
  [`espn_nhl_game_scoringplays()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_game_scoringplays.md)
  /
  [`espn_mch_game_scoringplays()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_game_scoringplays.md)
  name
  [`espn_nhl_game_plays()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_game_plays.md)
  /
  [`espn_mch_game_plays()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_game_plays.md)
  (and
  [`espn_wch_game_plays()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_game_plays.md)
  for the women’s wrapper) as their fallback source.

## **fastRhockey 1.0.0**

CRAN release: 2026-08-25

#### **Breaking Changes**

- **Version 1.0.0** signals API stability for NHL and PWHL endpoints.
- All PHF functions are formally deprecated via `lifecycle`. The Premier
  Hockey Federation ceased operations; use PWHL functions instead.
  Functions will be removed in a future release.
- Consolidated new NHL API functions into existing NHL function names
  rather than creating `_v2` variants, since the original API endpoints
  were deprecated by the NHL. This means
  [`nhl_game_feed()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_feed.md),
  [`nhl_game_boxscore()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_boxscore.md),
  [`nhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/nhl_schedule.md),
  [`nhl_teams()`](https://fastRhockey.sportsdataverse.org/reference/nhl_teams.md),
  [`nhl_teams_roster()`](https://fastRhockey.sportsdataverse.org/reference/nhl_teams_roster.md),
  and
  [`nhl_player_info()`](https://fastRhockey.sportsdataverse.org/reference/nhl_player_info.md)
  now use the new `api-web.nhle.com` endpoints directly.

#### **New PWHL Functions**

- [`pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_pbp.md)
  – PWHL play-by-play data.
- [`pwhl_player_box()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_player_box.md)
  – PWHL player box scores (skaters and goalies).
- [`pwhl_game_info()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_game_info.md)
  – PWHL game information and metadata.
- [`pwhl_game_summary()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_game_summary.md)
  – Detailed game summary (scoring, penalties, shots by period, three
  stars).
- [`pwhl_standings()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_standings.md)
  – PWHL league standings.
- [`pwhl_stats()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_stats.md)
  – PWHL stat leaders (skaters and goalies).
- [`pwhl_leaders()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_leaders.md)
  – League leaders (top scorers and top goalies).
- [`pwhl_season_id()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_season_id.md)
  – PWHL season ID lookup (now API-driven with fallback).
- [`pwhl_player_info()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_player_info.md)
  – Player biographical and profile information.
- [`pwhl_player_game_log()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_player_game_log.md)
  – Per-game statistics for a player in a season.
- [`pwhl_player_stats()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_player_stats.md)
  – Career and season-by-season statistics for a player.
- [`pwhl_player_search()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_player_search.md)
  – Search for players by name.
- [`pwhl_transactions()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_transactions.md)
  – Player transactions for a season.
- [`pwhl_streaks()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_streaks.md)
  – Player streak data for a season.
- [`pwhl_playoff_bracket()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_playoff_bracket.md)
  – Playoff bracket / series data.
- [`pwhl_scorebar()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_scorebar.md)
  – Recent and upcoming game scores.
- [`most_recent_pwhl_season()`](https://fastRhockey.sportsdataverse.org/reference/most_recent_pwhl_season.md)
  – Utility to get the current PWHL season year.
- [`load_pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_pbp.md)
  – Load pre-scraped PWHL play-by-play data.
- [`load_pwhl_player_box()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_player_box.md)
  – Load pre-scraped PWHL player box scores.
- [`load_pwhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_schedule.md)
  – Load pre-scraped PWHL schedules.
- [`load_pwhl_rosters()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_rosters.md)
  – Load pre-scraped PWHL team rosters.
- [`update_pwhl_db()`](https://fastRhockey.sportsdataverse.org/reference/update_pwhl_db.md)
  – Update or create a PWHL play-by-play database.
- [`load_pwhl_shifts()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_shifts.md)
  and
  [`load_pwhl_xg_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_xg_pbp.md)
  — loaders for the two published PWHL release datasets that had no R
  access (per-player shift charts and xG-enriched play-by-play),
  completing coverage of every hockey tag on the sportsdataverse-data
  releases.

#### **New NHL Functions**

- [`nhl_where_to_watch()`](https://fastRhockey.sportsdataverse.org/reference/nhl_where_to_watch.md)
  – streaming/broadcast availability.
- [`nhl_partner_game_odds()`](https://fastRhockey.sportsdataverse.org/reference/nhl_partner_game_odds.md)
  – partner game odds by country.
- NHL API migration to `api-web.nhle.com`:
  [`nhl_game_feed()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_feed.md),
  [`nhl_game_boxscore()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_boxscore.md),
  [`nhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/nhl_schedule.md),
  [`nhl_teams()`](https://fastRhockey.sportsdataverse.org/reference/nhl_teams.md),
  [`nhl_teams_roster()`](https://fastRhockey.sportsdataverse.org/reference/nhl_teams_roster.md),
  [`nhl_player_info()`](https://fastRhockey.sportsdataverse.org/reference/nhl_player_info.md),
  [`nhl_player_game_log()`](https://fastRhockey.sportsdataverse.org/reference/nhl_player_game_log.md),
  [`nhl_stats_goalies()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_goalies.md),
  [`nhl_stats_skaters()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_skaters.md),
  [`nhl_stats_teams()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_teams.md),
  [`nhl_stats_misc()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_misc.md),
  [`nhl_gamecenter_landing()`](https://fastRhockey.sportsdataverse.org/reference/nhl_gamecenter_landing.md),
  [`nhl_gamecenter_right_rail()`](https://fastRhockey.sportsdataverse.org/reference/nhl_gamecenter_right_rail.md),
  [`nhl_scoreboard()`](https://fastRhockey.sportsdataverse.org/reference/nhl_scoreboard.md),
  [`nhl_scores()`](https://fastRhockey.sportsdataverse.org/reference/nhl_scores.md),
  [`nhl_seasons()`](https://fastRhockey.sportsdataverse.org/reference/nhl_seasons.md),
  [`nhl_tv_schedule()`](https://fastRhockey.sportsdataverse.org/reference/nhl_tv_schedule.md),
  [`nhl_game_story()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_story.md),
  [`nhl_game_content()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_content.md),
  [`nhl_game_shifts()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_shifts.md),
  [`nhl_playoff_bracket()`](https://fastRhockey.sportsdataverse.org/reference/nhl_playoff_bracket.md),
  [`nhl_playoff_schedule()`](https://fastRhockey.sportsdataverse.org/reference/nhl_playoff_schedule.md),
  [`nhl_playoff_carousel()`](https://fastRhockey.sportsdataverse.org/reference/nhl_playoff_carousel.md).
- xG model integration via
  [`helper_nhl_calculate_xg()`](https://fastRhockey.sportsdataverse.org/reference/helper_nhl_calculate_xg.md).
- [`nhl_game_shifts()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_shifts.md)
  gains a `detailed` argument: `detailed = TRUE` returns the per-player
  shift records (one row per player-shift with game-second on/off times)
  instead of the aggregated one-row-per-change frame
  ([\#26](https://github.com/sportsdataverse/fastRhockey/issues/26)).

#### **Bug Fixes**

- Fixed
  [`nhl_draft_year()`](https://fastRhockey.sportsdataverse.org/reference/nhl_draft_year.md)
  – NHL API removed the `/v1/draft/picks/{year}` endpoint. The function
  now iterates over rounds 1-7 using `/v1/draft/picks/{year}/{round}`.
- Fixed
  [`pwhl_stats()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_stats.md)
  – resolved “object ‘players’ not found” error when API calls failed.
  Fixed team ID resolution for skater stats.
- Fixed
  [`pwhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_schedule.md)
  – the `season` column was inadvertently dropped from the output. It is
  now included.
- Fixed
  [`refresh_xg_models()`](https://fastRhockey.sportsdataverse.org/reference/refresh_xg_models.md)
  – resolved “cannot change value of locked binding” error by storing xG
  models in a package environment (`.xg_env`) instead of top-level
  bindings.
- Fixed NAMESPACE: removed `import(tidyverse)` which violated CRAN
  policy. Individual packages (dplyr, tidyr, etc.) are already imported.
- [`pwhl_stats()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_stats.md)
  now resolves the `season` argument to the correct HockeyTech season id
  instead of always returning the inaugural 2024 season
  ([\#50](https://github.com/sportsdataverse/fastRhockey/issues/50)),
  and the `team` filter works for both positions and accepts a team code
  (`"OTT"`), label (`"Ottawa"`), or full name — an unknown team now
  errors informatively instead of silently returning the whole league
  ([\#49](https://github.com/sportsdataverse/fastRhockey/issues/49)).
- [`pwhl_stats()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_stats.md),
  [`pwhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_schedule.md),
  and
  [`pwhl_standings()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_standings.md)
  now strip the HockeyTech JSONP envelope through the shared
  `.hockeytech_api()` helper instead of per-function regexes that broke
  on payload-shape changes (empty results for 2025 onward).
- [`pwhl_stats()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_stats.md)
  skater results are resilient to the shootout stat block dropping out
  of the feed (absent after the inaugural season).
- **Fix:**
  [`pwhl_playoff_bracket()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_playoff_bracket.md)
  errored with `$ operator is invalid for atomic vectors` and returned
  `NULL`. The HockeyTech feed returns `team1`/`team2` as bare id strings
  (not nested objects) with wins in sibling `team1_wins`/`team2_wins`
  fields; the parser now reads these correctly.
- [`nhl_stats_players()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_players.md)
  now detects `data: []` empty-list responses (the API returns this when
  no `cayenne_exp` filter is supplied) and returns `NULL` with a
  friendly hint instead of crashing `clean_names()`.
- [`nhl_stats_skater_leaders()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_skater_leaders.md)
  and
  [`nhl_stats_goalie_leaders()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_goalie_leaders.md)
  no longer pass `start`/`limit` query parameters, which the
  `leaders/{skaters,goalies}/{attribute}` endpoint rejects with a 500
  Cayenne SQL error. Roxygen now documents the valid `attribute` values:
  skaters accept `assists`/`goals`/`points`; goalies accept
  `savePctg`/`gaa`/`shutouts`.
- `nhl_records_franchise(franchise_id = ...)` now translates the
  `franchise_id` argument into a `cayenneExp=id={id}` filter. The
  records API does not support a path-suffix `franchise/{id}` form
  (returns 404).
- [`nhl_records_award_details()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_award_details.md)
  – replaced the broken `franchise_id` argument with `season_id` (the
  `award-details` endpoint accepts `seasonId` filtering but rejects
  `franchiseId`).
- [`nhl_stats_content_module()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_content_module.md)
  now guards against unnamed CMS responses that previously crashed
  `clean_names()`.

#### **Deprecations**

- PHF functions:
  [`phf_schedule()`](https://fastRhockey.sportsdataverse.org/reference/phf_schedule.md),
  [`phf_standings()`](https://fastRhockey.sportsdataverse.org/reference/phf_standings.md),
  [`phf_pbp()`](https://fastRhockey.sportsdataverse.org/reference/phf_pbp.md),
  [`phf_player_box()`](https://fastRhockey.sportsdataverse.org/reference/phf_player_box.md),
  [`phf_team_box()`](https://fastRhockey.sportsdataverse.org/reference/phf_team_box.md),
  [`phf_team_roster()`](https://fastRhockey.sportsdataverse.org/reference/phf_team_roster.md),
  [`phf_team_stats()`](https://fastRhockey.sportsdataverse.org/reference/phf_team_stats.md),
  [`phf_player_stats()`](https://fastRhockey.sportsdataverse.org/reference/phf_player_stats.md),
  [`phf_leaders()`](https://fastRhockey.sportsdataverse.org/reference/phf_leaders.md),
  [`phf_league_info()`](https://fastRhockey.sportsdataverse.org/reference/phf_league_info.md),
  [`phf_game_all()`](https://fastRhockey.sportsdataverse.org/reference/phf_game_all.md),
  [`phf_game_raw()`](https://fastRhockey.sportsdataverse.org/reference/phf_game_raw.md),
  [`phf_game_details()`](https://fastRhockey.sportsdataverse.org/reference/phf_game_details.md),
  [`phf_game_summary()`](https://fastRhockey.sportsdataverse.org/reference/phf_game_summary.md).
- PHF loaders:
  [`load_phf_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_phf_pbp.md),
  [`load_phf_team_box()`](https://fastRhockey.sportsdataverse.org/reference/load_phf_team_box.md),
  [`load_phf_player_box()`](https://fastRhockey.sportsdataverse.org/reference/load_phf_player_box.md),
  [`load_phf_schedule()`](https://fastRhockey.sportsdataverse.org/reference/load_phf_schedule.md),
  [`load_phf_rosters()`](https://fastRhockey.sportsdataverse.org/reference/load_phf_rosters.md),
  [`update_phf_db()`](https://fastRhockey.sportsdataverse.org/reference/update_phf_db.md).
- Utility:
  [`most_recent_phf_season()`](https://fastRhockey.sportsdataverse.org/reference/most_recent_phf_season.md).
- **Deprecated:** nine NHL Edge “top-10” leaderboard wrappers whose
  upstream endpoints the NHL has removed (every request returns HTTP
  404):
  [`nhl_edge_goalie_5v5_top_10()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_goalie_5v5_top_10.md),
  [`nhl_edge_goalie_edge_save_pctg_top_10()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_goalie_edge_save_pctg_top_10.md),
  [`nhl_edge_goalie_shot_location_top_10()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_goalie_shot_location_top_10.md),
  [`nhl_edge_skater_shot_location_top_10()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_skater_shot_location_top_10.md),
  [`nhl_edge_skater_shot_speed_top_10()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_skater_shot_speed_top_10.md),
  [`nhl_edge_skater_speed_top_10()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_skater_speed_top_10.md),
  [`nhl_edge_skater_zone_time_top_10()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_skater_zone_time_top_10.md),
  [`nhl_edge_team_shot_location_top_10()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_team_shot_location_top_10.md),
  and
  [`nhl_edge_team_skating_speed_top_10()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_team_skating_speed_top_10.md).
  They now emit a
  [`lifecycle::deprecate_warn()`](https://lifecycle.r-lib.org/reference/deprecate_soft.html)
  and return `NULL`. The Edge “top-10” wrappers that remain live (skater
  distance, team skating-distance, team zone-time) are unaffected.

#### **Improvements**

- [`pwhl_season_id()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_season_id.md)
  now retrieves season data dynamically from the HockeyTech API instead
  of using a hardcoded lookup table. Falls back to hardcoded data when
  the API is unavailable.
- Added internal helpers `.pwhl_api()`, `.pwhl_modulekit_url()`,
  `.pwhl_gc_url()`, and `.pwhl_resolve_season_id()` to reduce JSONP
  parsing boilerplate across PWHL functions.
- Added `lifecycle` package for formal deprecation management.
- Updated `testthat` dependency to `>= 3.0.0`.
- Complete test coverage for all 95 exported functions (482 tests).
- Added environment-controlled test toggles (`RUN_NHL_TESTS`,
  `RUN_PHF_TESTS`, `RUN_PWHL_TESTS`) via `tests/testthat/helper-skip.R`.
- CI workflow environment variables now match `helper-skip.R` names.
- Updated test expectations to match current API responses.
- [`nhl_where_to_watch()`](https://fastRhockey.sportsdataverse.org/reference/nhl_where_to_watch.md)
  returns `NULL` gracefully when the NHL `/v1/where-to-watch` endpoint
  is unavailable.
- Updated `_pkgdown.yml` with reorganized reference sections and
  deprecated function categories.

#### **Documentation & Infrastructure**

- Updated `CONTRIBUTING.md` with naming conventions, testing environment
  variables, conventional commits guide, and deprecation process.
- Updated PR and issue templates.
- Updated `CLAUDE.md` and `.github/copilot-instructions.md` to reflect
  v1.0.0 changes and new PWHL endpoints.
- Added `data-raw/pr_devel.md` development scratchpad.
- Added `cran_comments.md` for CRAN submission.
- Updated `_pkgdown.yml` with reorganized PWHL reference sections.
- Added R CMD check CI workflow and pkgdown deployment workflow.

#### Housekeeping

- Documentation migrated to roxygen2 8.1.0; the full test suite now
  skips on CRAN (everything runs in CI on every push); `cph` role added
  to `Authors@R`; LICENSE year refreshed; R-hub workflow moved to the
  rolling `r-hub/actions@v1` tag (node24 runtime).

- Added read-only **Fox Sports “Bifrost”** NHL wrappers (`fox_nhl_*`)
  over `api.foxsports.com/bifrost/v1/nhl/*`, complementing the
  `espn_nhl_*` family:
  [`fox_nhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/fox_nhl_pbp.md)
  (period-based play-by-play),
  [`fox_nhl_boxscore()`](https://fastRhockey.sportsdataverse.org/reference/fox_nhl_boxscore.md),
  [`fox_nhl_odds()`](https://fastRhockey.sportsdataverse.org/reference/fox_nhl_odds.md),
  [`fox_nhl_team_roster()`](https://fastRhockey.sportsdataverse.org/reference/fox_nhl_team_roster.md),
  [`fox_nhl_team_stats()`](https://fastRhockey.sportsdataverse.org/reference/fox_nhl_team_stats.md),
  [`fox_nhl_team_gamelog()`](https://fastRhockey.sportsdataverse.org/reference/fox_nhl_team_gamelog.md),
  [`fox_nhl_standings()`](https://fastRhockey.sportsdataverse.org/reference/fox_nhl_standings.md),
  [`fox_nhl_league_leaders()`](https://fastRhockey.sportsdataverse.org/reference/fox_nhl_league_leaders.md).
  Flatten Fox’s layout JSON into tidy `fastRhockey_data` tibbles.
  Parallels the cfbfastR / hoopR / sportsdataverse-py `fox_*` families.

- Added live HockeyTech wrappers for **AHL**, **OHL**, **WHL**, and
  **QMJHL** (`<lg>_schedule()`, `<lg>_pbp()`, `<lg>_standings()`,
  `<lg>_teams()`, `<lg>_team_roster()`, `<lg>_player_stats()`,
  `<lg>_leaders()`, `<lg>_game_summary()`, `<lg>_season_id()`,
  `most_recent_<lg>_season()`).

- Added on-ice / Corsi-Fenwick / TOI analytics across all five
  HockeyTech leagues (`*_game_shifts()`, `*_player_toi()`,
  `*_game_corsi()`). Corsi/Fenwick are proxies — the feed has no
  missed-shot event (`corsi_includes_missed`).

- [`pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_pbp.md)
  now returns a superset: added `shot_distance`, `shot_angle`,
  `scoring_chance`, `on_ice_home`, `on_ice_away`, coordinate-transform +
  clock columns, and `blocked_shot`/`hit` events.

#### **ESPN NHL endpoints**

- Added a comprehensive family of **ESPN NHL endpoint wrappers**
  (`espn_nhl_*`, 125 functions) covering the full ESPN hockey API
  surface across the site, web, and core hosts — game data
  (`espn_nhl_pbp`, `espn_nhl_team_box`, `espn_nhl_player_box`,
  `espn_nhl_game_all`, `espn_nhl_summary`, `espn_nhl_scoreboard`,
  `espn_nhl_schedule`, `espn_nhl_standings`), athletes, leaders, season
  structure, event detail, and reference catalog. Each returns a wide,
  self-describing `fastRhockey_data` tibble with a documented column
  table, built on a shared league-generic helper layer. Endpoints ESPN
  does not populate for the NHL degrade gracefully to an empty frame
  with a warning.

#### **Data loaders**

- Added 13 naming-parity aliases for sportsdataverse-py compatibility:
  [`load_nhl_pbp_full()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_full.md)
  (parity alias of
  [`load_nhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp.md),
  which already serves the full `nhl_pbp_full` release),
  [`load_nhl_team_boxscore()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_boxscore.md),
  [`load_nhl_team_boxscores()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_boxscores.md),
  [`load_nhl_player_boxscore()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_player_boxscore.md),
  [`load_nhl_player_boxscores()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_player_boxscores.md),
  [`load_nhl_skater_boxscores()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_boxscores.md),
  [`load_nhl_goalie_boxscores()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_goalie_boxscores.md),
  [`load_nhl_schedules()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_schedules.md)
  (NHL), and
  [`load_pwhl_team_boxscores()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_team_boxscores.md),
  [`load_pwhl_player_boxscores()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_player_boxscores.md),
  [`load_pwhl_skater_boxscores()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_skater_boxscores.md),
  [`load_pwhl_goalie_boxscores()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_goalie_boxscores.md),
  [`load_pwhl_schedules()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_schedules.md)
  (PWHL). Each alias forwards all arguments to its canonical
  counterpart.

#### **Dependencies**

- Migrated the entire package from `httr` to `httr2` behind a single
  internal
  [`.retry_request()`](https://fastRhockey.sportsdataverse.org/reference/dot-retry_request.md)
  helper, and added session / environment / per-call **proxy support**
  via `options(fastRhockey.proxy = ...)` (documented in
  [`?fastRhockey`](https://fastRhockey.sportsdataverse.org/reference/fastRhockey-package.md)).
  Function outputs are unchanged.
- Raised the minimum R version to **4.1.0** (the new `httr2` request
  helpers use the native `|>` pipe).

#### **CI: NHL loader + xG tests, and two fixes**

- **Fix:** `nhl_schedule(include_data_flags = TRUE)` failed with
  `` `x` and `y` must share the same src `` and returned a schedule with
  no flag columns. `load_nhl_games()` returns a `data.table`, so the
  flag left-join was being routed through the dtplyr backend, and the
  data.table `[, <character>]` subset evaluated to the literal column
  names rather than selecting columns. The index is now coerced to a
  tibble before the join, so the 16 data-availability flag columns
  attach correctly.
- **Fix:** NHL Edge “top-10” leaderboard endpoints the NHL has removed
  return HTTP 404. The Edge fetch helper now passes `terminate_on` to
  [`httr::RETRY`](https://httr.r-lib.org/reference/RETRY.html) so
  permanent client errors (400/401/403/404/410/422) are not retried —
  the functions still return `NULL` gracefully, but without the wasteful
  retry loop and log noise. Transient 5xx/timeouts are still retried.
- **Test infrastructure:** `test-load_nhl.R` and `test-calculate_xg.R`
  no longer `skip_on_ci()`, so the NHL loaders and the xG pipeline are
  exercised on CI (`xgboost` is installed explicitly in the workflow).
  Loader tests now request seasons that are actually published per table
  and assert on the keys each release carries.

#### **Documentation: `@return` column tables for all working functions**

- Every working exported function (165 across the NHL, NHL Edge, NHL
  Records, PWHL, and loader families) now documents its return value
  with a `col_name | types | description` table, matching the convention
  used in `hoopR`, `wehoop`, and `cfbfastR`. Functions that return a
  named list of data frames get one table per frame. Column names and
  types were captured from live API responses, so the tables reflect the
  actual returned schema.

#### **`nhl_schedule()` gains a `game_type` parameter**

- [`nhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/nhl_schedule.md)
  gains a `game_type` parameter accepting `"both"` (default),
  `"regular"`, or `"playoffs"`. In season mode the function now returns
  regular-season and playoff games in a single tibble. Three new columns
  (`series_letter`, `playoff_round`, `series_game_number`) are appended
  to the output; they are `NA` on regular-season rows.
- **Behavior change:** `nhl_schedule(season = ...)` previously returned
  only what the `club-schedule-season` endpoint provided, which mixed
  preseason (`PR`), regular (`R`), and playoff (`P`) rows. With this
  release:
  - `game_type` defaults to `"both"`, so playoff games are now included
    by default. Pass `game_type = "regular"` to restore regular-only
    behavior.
  - Preseason (`PR`) rows are no longer returned by season-mode calls
    regardless of `game_type`. Use `nhl_schedule(day = ...)` to retrieve
    preseason game schedules.
- [`nhl_playoff_schedule()`](https://fastRhockey.sportsdataverse.org/reference/nhl_playoff_schedule.md)
  is unchanged in its public API; internally it now delegates its HTTP
  call to a new shared internal helper `.fetch_playoff_series()`.
- **Fix:**
  [`nhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/nhl_schedule.md)
  previously returned the same `home_team_name`, `away_team_name`,
  `home_score`, `away_score`, and `venue` value in every row regardless
  of the actual game. Root cause was an `ifelse(scalar, vec, NA)` guard
  in
  [`.parse_schedule_games()`](https://fastRhockey.sportsdataverse.org/reference/dot-parse_schedule_games.md)
  and
  [`.parse_club_schedule_games()`](https://fastRhockey.sportsdataverse.org/reference/dot-parse_club_schedule_games.md)
  that collapsed each vector to length 1, which `tibble` then recycled
  across all rows. Replaced with `if`/`else`, and added regression tests
  asserting per-row distinct values. `home_team_abbr`, `away_team_abbr`,
  and the other directly-assigned columns were not affected.
- **Hardening:**
  [`nhl_player_info()`](https://fastRhockey.sportsdataverse.org/reference/nhl_player_info.md)
  used the same `ifelse(scalar, vec, NA)` idiom across all 18 of its
  nullable fields. The function returns a 1-row tibble per player so the
  bug was masked today, but the latent shape was identical to the
  [`nhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/nhl_schedule.md)
  bug above. Replaced with `if`/`else` for consistency and to remove the
  foot-gun before it surfaces (e.g., if the function is ever refactored
  to handle multiple players).

#### **`pwhl_schedule()` defaults to combined regular season + playoffs**

- [`pwhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_schedule.md)
  gains a `game_type` parameter accepting `"both"` (default),
  `"regular"`, `"playoffs"`, or `"preseason"`. A new `game_type` column
  is appended labeling each row.
- **Behavior change:** `game_type` now defaults to `"both"`, so a call
  such as `pwhl_schedule(season = 2024)` returns regular-season **and**
  playoff games in a single, chronologically ordered data frame. Pass
  `game_type = "regular"` to restore the previous regular-only behavior.
  Preseason is excluded from `"both"`; request it with
  `game_type = "preseason"`.
- When a requested `game_type` does not yet exist for a season
  (e.g. playoffs for an in-progress season), it is skipped rather than
  erroring, so `"both"` still returns the regular-season games that do
  exist.
- The HockeyTech schedule feed exposes no machine-readable date, so rows
  are ordered by a date parsed locale-independently from the feed’s
  `"date_with_day"` display string.
- **Fix:**
  [`pwhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_schedule.md)’s
  `winner` column is now derived from `game_status` and an integer
  comparison of the goal counts. Previously the character goal counts
  were compared with `>`, so a double-digit score sorted lexically
  (`"10" < "9"`) and could name the wrong winner; games that have not
  been played now yield `winner = NA` (the prior code emitted a `"-"`
  placeholder). PWHL games cannot end in a regulation tie, so the former
  `"Tie"` branch is gone.

#### **`pwhl_player_game_log()` and `pwhl_streaks()` default to combined types**

- [`pwhl_player_game_log()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_player_game_log.md)
  and
  [`pwhl_streaks()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_streaks.md)
  gain the same `game_type` parameter (`"both"` default, plus
  `"regular"`, `"playoffs"`, `"preseason"`) and a `game_type` column
  labeling each row. With `"both"`, a player’s regular-season and
  playoff data are returned together. A game type the player/season has
  no data in (e.g. playoffs for a non-qualifying team) is skipped rather
  than erroring, so the call still returns the data that does exist.
- [`pwhl_transactions()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_transactions.md)
  is intentionally unchanged: transactions are not scoped to a game type
  (the playoff season feed carries none), so a combined view would add
  no information.

#### **PWHL parity: 3 new NHL loaders + datasets**

Three new season-level NHL loaders that bring NHL coverage in line with
PWHL. Each is backed by a new release tag on
[`sportsdataverse/sportsdataverse-data`](https://github.com/sportsdataverse/sportsdataverse-data)
and powered by new extractors in
`fastRhockey-nhl-raw/R/scrape_nhl_raw.R` and
`fastRhockey-nhl-data/R/nhl_data_creation.R`.

| function | release tag | rows per game |
|----|----|----|
| [`load_nhl_officials()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_officials.md) | `nhl_officials` | one per official (refs+lins) |
| [`load_nhl_shots_by_period()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_shots_by_period.md) | `nhl_shots_by_period` | one per team per period |
| [`load_nhl_shootout()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_shootout.md) | `nhl_shootout` | one per shootout attempt |

#### **`nhl_schedule()` data-availability flags**

[`nhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/nhl_schedule.md)
gained an `include_data_flags = FALSE` parameter. When `TRUE`, the live
schedule is left-joined against the cached `nhl_games_in_data_repo`
index from the data repo and gains 16 logical columns (`PBP`,
`team_box`, `player_box`, `skater_box`, `goalie_box`, `game_info`,
`game_rosters`, `scoring`, `penalties`, `scratches`, `linescore`,
`three_stars`, `shifts`, `officials`, `shots_by_period`, `shootout`)
telling you which pre-compiled datasets cover each game. The schedule
files in `fastRhockey-nhl-raw/nhl/schedules/` and the master schedule on
the data repo carry these same flags.

#### **Richer per-game JSON in `fastRhockey-nhl-raw`**

`scrape_nhl_raw.R` now writes four additional top-level keys into both
`nhl/json/raw/{game_id}.json` and `nhl/json/final/{game_id}.json`:

- `officials` — list of `{role, name}` (referees first, linesmen second)
- `shots_by_period` — long-form per-team-per-period shot totals
- `shootout` — per-attempt summary (NULL if game didn’t reach SO)
- `plays_by_period` — OLD-format index of `play_indices` per period
- `on_ice` / `on_ice_plus` / `penalty_box` (final-state reconstruction,
  derived from the processed PBP) — populated only in the `final/`
  variant since they need fastRhockey-enriched on-ice columns

#### **Refactor: NHL loaders consolidated into `R/nhl_loaders.R`**

All NHL season-level loaders and the shared `.nhl_release_loader()`
helper now live in `R/nhl_loaders.R`, mirroring the PWHL convention
(`R/pwhl_loaders.R`). The empty `R/nhl_pbp.R` file was removed since it
never contained an actual `nhl_pbp()` scraper — only loaders. Public
signatures and return types are unchanged.

#### **New NHL Edge Analytics (33 functions)**

Wraps the NHL Edge advanced-metrics endpoints under
`https://api-web.nhle.com/v1/edge/...`. Every wrapper accepts an
optional `season` argument (4-digit end year, e.g., `2025`) — when
omitted, the `/now` form is used to fetch the current season. All
wrappers share an internal `.nhl_edge_api()` helper in
`R/helpers_nhl_edge.R`.

| family | functions |
|----|----|
| Skater | [`nhl_edge_skater_detail()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_skater_detail.md), [`nhl_edge_skater_landing()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_skater_landing.md), [`nhl_edge_skater_comparison()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_skater_comparison.md), [`nhl_edge_skater_shot_location_detail()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_skater_shot_location_detail.md), [`nhl_edge_skater_shot_location_top_10()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_skater_shot_location_top_10.md), [`nhl_edge_skater_shot_speed_detail()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_skater_shot_speed_detail.md), [`nhl_edge_skater_shot_speed_top_10()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_skater_shot_speed_top_10.md), [`nhl_edge_skater_skating_speed_detail()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_skater_skating_speed_detail.md), [`nhl_edge_skater_speed_top_10()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_skater_speed_top_10.md), [`nhl_edge_skater_skating_distance_detail()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_skater_skating_distance_detail.md), [`nhl_edge_skater_distance_top_10()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_skater_distance_top_10.md), [`nhl_edge_skater_zone_time()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_skater_zone_time.md), [`nhl_edge_skater_zone_time_top_10()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_skater_zone_time_top_10.md), [`nhl_cat_edge_skater_detail()`](https://fastRhockey.sportsdataverse.org/reference/nhl_cat_edge_skater_detail.md) |
| Goalie | [`nhl_edge_goalie_detail()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_goalie_detail.md), [`nhl_edge_goalie_landing()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_goalie_landing.md), [`nhl_edge_goalie_comparison()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_goalie_comparison.md), [`nhl_edge_goalie_5v5_detail()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_goalie_5v5_detail.md), [`nhl_edge_goalie_5v5_top_10()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_goalie_5v5_top_10.md), [`nhl_edge_goalie_save_percentage_detail()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_goalie_save_percentage_detail.md), [`nhl_edge_goalie_edge_save_pctg_top_10()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_goalie_edge_save_pctg_top_10.md), [`nhl_edge_goalie_shot_location_detail()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_goalie_shot_location_detail.md), [`nhl_edge_goalie_shot_location_top_10()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_goalie_shot_location_top_10.md), [`nhl_cat_edge_goalie_detail()`](https://fastRhockey.sportsdataverse.org/reference/nhl_cat_edge_goalie_detail.md) |
| Team | [`nhl_edge_team_detail()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_team_detail.md), [`nhl_edge_team_landing()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_team_landing.md), [`nhl_edge_team_shot_location_detail()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_team_shot_location_detail.md), [`nhl_edge_team_shot_location_top_10()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_team_shot_location_top_10.md), [`nhl_edge_team_shot_speed_detail()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_team_shot_speed_detail.md), [`nhl_edge_team_skating_speed_detail()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_team_skating_speed_detail.md), [`nhl_edge_team_skating_speed_top_10()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_team_skating_speed_top_10.md), [`nhl_edge_team_skating_distance_detail()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_team_skating_distance_detail.md), [`nhl_edge_team_skating_distance_top_10()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_team_skating_distance_top_10.md), [`nhl_edge_team_zone_time_details()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_team_zone_time_details.md), [`nhl_edge_team_zone_time_top_10()`](https://fastRhockey.sportsdataverse.org/reference/nhl_edge_team_zone_time_top_10.md) |

#### **New NHL Records API integration (25 functions)**

First-time integration with `https://records.nhl.com/site/api/`. All
wrappers share an internal `.nhl_records_api()` helper in
`R/helpers_nhl_records.R` that supports `cayenneExp` filters,
`limit`/`start` pagination, and the records-API response shape
(`{data, total}`).

- Franchise:
  [`nhl_records_franchise()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_franchise.md),
  [`nhl_records_franchise_detail()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_franchise_detail.md),
  [`nhl_records_franchise_totals()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_franchise_totals.md),
  [`nhl_records_franchise_team_totals()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_franchise_team_totals.md),
  [`nhl_records_franchise_season_results()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_franchise_season_results.md),
  [`nhl_records_franchise_playoff_appearances()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_franchise_playoff_appearances.md)
- Player:
  [`nhl_records_player()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_player.md),
  [`nhl_records_player_byteam()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_player_byteam.md),
  [`nhl_records_player_stats()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_player_stats.md),
  [`nhl_records_skater_real_time_stats_season()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_skater_real_time_stats_season.md),
  [`nhl_records_skater_real_time_stats_career()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_skater_real_time_stats_career.md)
- Goalie:
  [`nhl_records_goalie_career_stats()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_goalie_career_stats.md),
  [`nhl_records_goalie_season_stats()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_goalie_season_stats.md),
  [`nhl_records_goalie_shutout_streak()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_goalie_shutout_streak.md)
- Draft:
  [`nhl_records_draft()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_draft.md),
  [`nhl_records_draft_lottery_odds()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_draft_lottery_odds.md),
  [`nhl_records_draft_lottery_picks()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_draft_lottery_picks.md),
  [`nhl_records_draft_prospect()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_draft_prospect.md)
- Awards / HOF:
  [`nhl_records_trophy()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_trophy.md),
  [`nhl_records_award_details()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_award_details.md),
  [`nhl_records_hof_players()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_hof_players.md)
- League:
  [`nhl_records_officials()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_officials.md),
  [`nhl_records_attendance()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_attendance.md),
  [`nhl_records_venue()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_venue.md),
  [`nhl_records_combine()`](https://fastRhockey.sportsdataverse.org/reference/nhl_records_combine.md)

#### **New NHL Stats REST wrappers (13 functions)**

Promotes endpoints that were previously only reachable via
[`nhl_stats_misc()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_misc.md)’s
generic dispatcher into discoverable, dedicated wrappers. Documentation
for
[`nhl_stats_misc()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_misc.md)
was also updated to enumerate every valid `endpoint` value.

- [`nhl_stats_franchise()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_franchise.md),
  [`nhl_stats_players()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_players.md),
  [`nhl_stats_glossary()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_glossary.md),
  [`nhl_stats_country()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_country.md),
  [`nhl_stats_config()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_config.md),
  [`nhl_stats_ping()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_ping.md)
- [`nhl_stats_skater_leaders()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_skater_leaders.md),
  [`nhl_stats_goalie_leaders()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_goalie_leaders.md),
  [`nhl_stats_skater_milestones()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_skater_milestones.md),
  [`nhl_stats_goalie_milestones()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_goalie_milestones.md)
- [`nhl_stats_team_listing()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_team_listing.md),
  [`nhl_stats_game_listing()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_game_listing.md),
  [`nhl_stats_content_module()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_content_module.md)

#### **New NHL api-web miscellaneous endpoints (6 functions + 3 in-place updates)**

- `nhl_wsc_pbp(game_id)` – narrative-format play-by-play from
  `wsc/play-by-play/{gameId}` (distinct from
  [`nhl_game_pbp()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_pbp.md)
  which uses `gamecenter/{id}/play-by-play`).
- [`nhl_draft_tracker()`](https://fastRhockey.sportsdataverse.org/reference/nhl_draft_tracker.md)
  – live draft tracker (`draft-tracker/picks/now`), distinct from
  [`nhl_draft()`](https://fastRhockey.sportsdataverse.org/reference/nhl_draft.md)
  which hits the static `draft/picks/now` endpoint.
- `nhl_ppt_replay(game_id, event_number)` – event-level replay metadata.
- `nhl_ppt_replay_goal(game_id, event_number)` – goal-specific replay
  metadata.
- `nhl_postal_lookup(postal_code)` – broadcast region lookup by postal
  code.
- `nhl_smartlinks(handle = NULL)` – NHL.com smart-link router.
- `nhl_scoreboard(date = NULL)` – now accepts an optional `date`
  argument so callers can fetch historical scoreboards (was hardcoded to
  `/now`).
- `nhl_meta(game_id = NULL, year = NULL, series_letter = NULL)` – added
  a third branch for `meta/playoff-series/{year}/{seriesLetter}`.
- `nhl_draft_year(year, round = NULL)` – when `round` is `NULL` or
  `"all"`, the function now hits the `/draft/picks/{year}/all` shortcut
  in a single request instead of looping per round.

#### **New helper aggregators inspired by `nhl-api-py` (6 functions)**

Convenience wrappers that orchestrate multiple endpoint calls into one
tidy data frame:

- `nhl_game_ids_by_season(season, game_types, team_abbr, sleep_rate)` –
  iterates every team’s season schedule and returns the deduplicated set
  of game IDs.
- `nhl_all_players_by_season(season, sleep_rate)` – iterates every
  team’s roster and flattens forwards/defensemen/goalies.
- `nhl_player_career_stats(player_id)` – combines `player/{id}/landing`
  with the season-by-season `seasonTotals` payload into a career frame.
- `nhl_team_summary_range(start_season, end_season)` – multi-season team
  summary loop over `nhl_stats_teams(report_type = "summary")`.
- `nhl_skater_summary_range(start_season, end_season)` – same for skater
  summary.
- `nhl_goalie_summary_range(start_season, end_season)` – same for goalie
  summary.

#### **Endpoint mapping + OpenAPI specs**

- `data-raw/nhl_missing_endpoint_function_mapping.md` – table of every
  documented NHL API endpoint and its proposed/implemented fastRhockey
  wrapper, sourced from
  [dpfle/nhl-api-docs](https://github.com/dpfle/nhl-api-docs),
  [RentoSaijo/nhlscraper](https://github.com/RentoSaijo/nhlscraper), and
  [coreyjs/nhl-api-py](https://github.com/coreyjs/nhl-api-py).
- `data-raw/nhl_api_web_openapi.{json,yaml}` – OpenAPI 3.0.3 spec for
  `api-web.nhle.com/v1/` (132 endpoints).
- `data-raw/nhl_stats_rest_openapi.{json,yaml}` – OpenAPI 3.0.3 spec for
  `api.nhle.com/stats/rest/{lang}/` (21 endpoints).
- `data-raw/nhl_records_openapi.{json,yaml}` – OpenAPI 3.0.3 spec for
  `records.nhl.com/site/api/` (442 endpoints).
- `data-raw/_gen_openapi.py` – regenerator script.

#### **New NHL Loaders**

Ten new season-level loaders that pull pre-compiled NHL datasets from
new release tags on
[`sportsdataverse/sportsdataverse-data`](https://github.com/sportsdataverse/sportsdataverse-data).
All accept a `seasons` vector (Min: `2011`) and return a
`fastRhockey_data` data frame, mirroring the existing `load_nhl_*()`
API:

| function | release tag | rows per game |
|----|----|----|
| [`load_nhl_skater_box()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_box.md) | `nhl_skater_boxscores` | one per skater |
| [`load_nhl_goalie_box()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_goalie_box.md) | `nhl_goalie_boxscores` | one per goalie |
| [`load_nhl_game_rosters()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_game_rosters.md) | `nhl_game_rosters` | one per dressed player |
| [`load_nhl_game_info()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_game_info.md) | `nhl_game_info` | one |
| [`load_nhl_scoring()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_scoring.md) | `nhl_scoring` | one per goal |
| [`load_nhl_penalties()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_penalties.md) | `nhl_penalties` | one per penalty |
| [`load_nhl_three_stars()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_three_stars.md) | `nhl_three_stars` | up to three |
| [`load_nhl_scratches()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_scratches.md) | `nhl_scratches` | one per scratched player |
| [`load_nhl_linescore()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_linescore.md) | `nhl_linescore` | one |
| [`load_nhl_shifts()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_shifts.md) | `nhl_shifts` | one per shift |

The six pre-existing loaders
([`load_nhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp.md),
[`load_nhl_pbp_lite()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_lite.md),
[`load_nhl_player_box()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_player_box.md),
[`load_nhl_team_box()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_box.md),
[`load_nhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_schedule.md),
[`load_nhl_rosters()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_rosters.md))
were refactored to share a single internal worker
(`.nhl_release_loader()`) without changing their public signatures or
return types.

#### **New PWHL Loaders**

Eleven new season-level loaders that pull pre-compiled PWHL datasets
from new release tags on
[`sportsdataverse/sportsdataverse-data`](https://github.com/sportsdataverse/sportsdataverse-data).
All accept a `seasons` vector (Min: `2024`) and return a
`fastRhockey_data` data frame, mirroring the existing `load_pwhl_*()`
API:

| function | release tag | rows per game |
|----|----|----|
| [`load_pwhl_skater_box()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_skater_box.md) | `pwhl_skater_boxscores` | one per skater |
| [`load_pwhl_goalie_box()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_goalie_box.md) | `pwhl_goalie_boxscores` | one per goalie |
| [`load_pwhl_team_box()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_team_box.md) | `pwhl_team_boxscores` | two (home/away) |
| [`load_pwhl_game_info()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_game_info.md) | `pwhl_game_info` | one |
| [`load_pwhl_scoring_summary()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_scoring_summary.md) | `pwhl_scoring_summary` | one per goal |
| [`load_pwhl_penalty_summary()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_penalty_summary.md) | `pwhl_penalty_summary` | one per penalty |
| [`load_pwhl_three_stars()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_three_stars.md) | `pwhl_three_stars` | up to three |
| [`load_pwhl_officials()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_officials.md) | `pwhl_officials` | one per official |
| [`load_pwhl_shots_by_period()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_shots_by_period.md) | `pwhl_shots_by_period` | one per period |
| [`load_pwhl_shootout()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_shootout.md) | `pwhl_shootout` | one per attempt |
| [`load_pwhl_game_rosters()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_game_rosters.md) | `pwhl_game_rosters` | one per dressed player |

The four pre-existing loaders
([`load_pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_pbp.md),
[`load_pwhl_player_box()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_player_box.md),
[`load_pwhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_schedule.md),
[`load_pwhl_rosters()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_rosters.md))
were refactored to share a single internal worker
(`.pwhl_release_loader()`) without changing their public signatures or
return types. \# **fastRhockey 0.7.0**

#### **PWHL functions added**

- [`pwhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_schedule.md)
  function added.
- [`pwhl_team_roster()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_team_roster.md)
  function added.
- [`pwhl_teams()`](https://fastRhockey.sportsdataverse.org/reference/pwhl_teams.md)
  function added.

## **fastRhockey 0.6.0**

- Improved resiliency for several PHF functions, updates under the hood.

## **fastRhockey 0.5.0**

- Major improvements to NHL Game PBP Data parsing with shifts in-line
  via
  [`nhl_game_pbp()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_pbp.md)
  function added to match [`hockeyR`](https://hockeyr.netlify.app).

## **fastRhockey 0.4.2**

- Fixing issues with
  [`phf_league_info()`](https://fastRhockey.sportsdataverse.org/reference/phf_league_info.md)
  function for team name inconsistency.

## **fastRhockey 0.4.1**

- Minor logic addition for pbp parsing.
- More under the hood changes to adapt to tidyselect new version
  guidelines.
- [`load_phf_rosters()`](https://fastRhockey.sportsdataverse.org/reference/load_phf_rosters.md)
  function added.
- [`load_nhl_rosters()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_rosters.md)
  function added.

## **fastRhockey 0.4.0**

CRAN release: 2022-10-25

- Updates logic to add Montreal Force to teams lists/parsing.
- Under the hood changes to adapt to tidyselect new version guidelines.

## **fastRhockey 0.3.1**

CRAN release: 2022-08-28

- Updates documentation per CRAN’s request.

## **fastRhockey 0.3.0**

CRAN release: 2022-03-25

- Add print method for all functions with a time stamp and description
  of the data.
- Add `phf_team_logos` dataset to package for reference.

## **fastRhockey 0.2.1**

- hotfix to `helper_phf_pbp_data()` penalty code.
- add [`try()`](https://rdrr.io/r/base/try.html) to function examples.

## **fastRhockey 0.2.0**

- [`espn_nhl_teams()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_teams.md)
  function added.

## **fastRhockey 0.1.0**

CRAN release: 2021-12-10

- Prepped for CRAN.

## **fastRhockey 0.0.4**

#### Loader functions for PHF

- [`load_phf_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_phf_pbp.md)
  function added.
- [`load_phf_team_box()`](https://fastRhockey.sportsdataverse.org/reference/load_phf_team_box.md)
  function added.
- [`load_phf_player_box()`](https://fastRhockey.sportsdataverse.org/reference/load_phf_player_box.md)
  function added.
- [`load_phf_schedule()`](https://fastRhockey.sportsdataverse.org/reference/load_phf_schedule.md)
  function added.
- [`update_phf_db()`](https://fastRhockey.sportsdataverse.org/reference/update_phf_db.md)
  function added.

#### Player and Team Stats, Leaderboards

- [`phf_leaders()`](https://fastRhockey.sportsdataverse.org/reference/phf_leaders.md)
  function added.
- [`phf_standings()`](https://fastRhockey.sportsdataverse.org/reference/phf_standings.md)
  function added.
- [`phf_player_stats()`](https://fastRhockey.sportsdataverse.org/reference/phf_player_stats.md)
  function added.
- [`phf_team_stats()`](https://fastRhockey.sportsdataverse.org/reference/phf_team_stats.md)
  function added.
- [`phf_team_roster()`](https://fastRhockey.sportsdataverse.org/reference/phf_team_roster.md)
  function added.

## **fastRhockey 0.0.3**

#### Function naming convention normalization

- `load_phf_game()` –\>
  [`phf_game_all()`](https://fastRhockey.sportsdataverse.org/reference/phf_game_all.md)
- [`load_phf_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_phf_pbp.md)
  –\>
  [`phf_pbp()`](https://fastRhockey.sportsdataverse.org/reference/phf_pbp.md)
- `load_phf_boxscore()` –\>
  [`phf_team_box()`](https://fastRhockey.sportsdataverse.org/reference/phf_team_box.md)
- `load_phf_raw_data()` –\>
  [`phf_game_raw()`](https://fastRhockey.sportsdataverse.org/reference/phf_game_raw.md)

## **fastRhockey 0.0.2**

- Added NHL functions from `powerplay` to `fastRhockey`.

## **fastRhockey 0.0.1**

- Added a `NEWS.md` file to track changes to the package.
