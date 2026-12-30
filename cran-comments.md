## Release summary

This is a minor release (1.1.0), an update to 1.0.0 (CRAN, 2026-08-25). It
adds 453 wrappers for 13 European leagues and ESPN men's and women's college
hockey, four NHL conference/division reference loaders and
`load_nhl_team_aliases()` (every CBS, Fox, NHL and Yahoo team id mapped to
ESPN's), `nhl_pbp_game_story()` and `pwhl_game_story()` (how the winner won
a game, from the released play-by-play and box scores; `arrow` and `bit64`
join Suggests), `nhl_goalie_gsax()` (goals saved above expected, a port of
sportsdataverse-py's), `nhl_skater_rapm()` and `nhl_build_stints()` (how much
each skater moves the expected goals), 21 more NHL value and forecasting
functions ported from sportsdataverse-py (such as `nhl_skater_war()`,
`nhl_team_ratings()` and `nhl_predict_games()`), another 33 for
on-ice, team and goalie tables, starting goalies, player projections and the
PWHL (such as `nhl_skater_games()`, `nhl_starting_goalies()` and
`pwhl_skater_war()`; one bundled model file, 245 KB), 14 loaders for the NHL and PWHL
analytics releases, five for the NHL EDGE season tables and pregame snapshots, a `season` argument for the ESPN injury functions, a `follow_links` argument for ESPN's lists of links, and several fixes; six
changes to returned output are listed under "Breaking changes" in NEWS.md.

## Test environments

The first two checks below ran on 1e3ec1d03 (2026-12-26). Repeat all of them,
the PDF manual included, on the commit to be submitted and update this section.

* R-hub v2, R-devel, `--as-cran --no-manual`, 2026-12-26
  (https://github.com/sportsdataverse/fastRhockey/actions/runs/51969214819):
  `Status: OK` on linux and windows, tests 0 failures, 0 warnings, 1,333
  skips, 1,169 passes on each; installed size 7.9 Mb on both, reported as INFO.
* Ubuntu 24.04, R 4.5.3, `R CMD check --as-cran --run-donttest --timings
  --no-manual` on the tarball built from `git archive` (3,076,272 bytes),
  NOT_CRAN unset, 2026-12-26: 0 errors, 0 warnings, 1 NOTE (links, below).
  Tests: 0 failures, 0 warnings, 1,333 skips, 1,169 passes.
* GitHub Actions R-CMD-check on 1e3ec1d03
  (https://github.com/sportsdataverse/fastRhockey/actions/runs/51880900014):
  macos-latest and ubuntu-latest (R release) both pass.
* Local Windows 10 x64, R 4.6.0 (ucrt), with the PDF and HTML manuals, on
  f9e146990 (2026-12-11, before the HockeyTech functions' ids became
  integers): `Status: OK`.
* win-builder: not used (unreachable since 2026-11-24).

## R CMD check results

0 errors | 0 warnings | 0 notes on R-hub (linux and windows, R-devel;
R-hub does not run `\donttest{}` examples). The Ubuntu check gave 1 NOTE:

* **Possibly invalid URLs.** GitHub and orcid.org links answered 403 to that
  machine's proxy. They open in a browser, and R-hub reports none of them.

The examples took 713 s with `--run-donttest`, 69 s of it CPU, and none used
5 s of CPU. Eleven `khl_*()` examples took 31 to 42 s elapsed each: the KHL's
data host (khl.api.webcaster.pro) refused that machine, and each request is
retried before it gives up inside `try()`. On 2026-12-11, from a home
connection, all examples took 463 s and none went over 5 s.

The examples NOTE of the 2026-12-11 check on 9ac7d8891 is gone: six Hockey
Allsvenskan statistics examples waited 60 to 75 s each on HTTP 502s from the
site's statistics API, and the game-story page used 11.9 s of CPU. Those
examples now run only in interactive sessions (see Examples).

There is one INFO:

* Installed package size:

  ```
  installed size is  6.3Mb
  sub-directories of 1Mb or more:
    help   3.5Mb
    R      2.3Mb
  ```

  R-hub reports 7.9 Mb on linux and windows, also as INFO, but
  the CRAN flavors may show the installed-size NOTE. The help pages document 895 exported functions, and 745 of them carry a table of the
  columns they return; those tables are most of the help. Since the
  2026-11-05 check the local size came down from 8.9 Mb: each `espn_wch_*()`
  function now shares its help page with its `espn_mch_*()` twin (121 pages
  instead of 242), and the seven largest families link to one family index
  page instead of listing every other member under "See also" (a list that
  grew with the square of the family size).

* Offline, at 31b80d376 (older): the tarball checked on R 4.6.0 with
  `--run-donttest --no-tests --no-manual` and the network blocked by a dead
  proxy (2026-11-24) gave `Status: OK`; every example that needs the network
  fails inside its `try()`. Not re-run since. Every network example added
  since then runs only in interactive sessions or inside `\donttest{}`, and
  wraps its calls in `try()`.

## Examples

* Every example that uses the network is in `\donttest{}` or runs only in
  interactive sessions, and is wrapped in `try()`, so it fails gracefully
  without network access. The only examples run unconditionally are
  `most_recent_nhl_season()`, `most_recent_nhl_season_api_param()` and
  `most_recent_pwhl_season()`, which compute a season from the date.
* 58 help pages have examples that run only in interactive sessions
  (`@examplesIf interactive()`; the older ones are also inside `\donttest{}`,
  and all wrap their calls in `try()`):
  * All 17 Swiss National League examples (`nl_*()`). The functions read
    www.nationalleague.ch/api, and that site's robots.txt disallows `/api`,
    so we do not want CRAN's automated checks to request it. The help pages
    say so, and users who call the functions do so knowingly.
  * Three loaders that download a full season of play-by-play:
    `load_nhl_pbp()`, `load_nhl_pbp_full()` and `load_nhl_pbp_lite()`.
  * 19 whose host is slow from automated environments or whose endpoint
    returns a season-wide payload it cannot narrow: `ha_games()`,
    `ha_schedule()`, `liiga_teams()`, `nhl_records_draft_prospect()`,
    `nhl_all_players_by_season()` (one request per team),
    `espn_nhl_standings_core()`, `espn_nhl_standings()`,
    `espn_nhl_player_splits()`, `icehl_league_part_player_stats()`,
    `icehl_schedule()` and nine `vhl_*()` examples (vhlru.ru). Re-timed one
    at a time from a home connection on 2026-11-09, the slowest were
    `ha_games()` (1.5 s CPU, 44.9 s elapsed), `espn_nhl_standings_core()`
    (15.5 s CPU, 16.6 s), `nhl_records_draft_prospect()` (8.1 s, 12.3 s),
    `liiga_teams()` (7.2 s, 10.5 s) and `icehl_league_part_player_stats()`
    (8.5 s, 9.5 s).
  * Six Hockey Allsvenskan statistics pages (`ha_standings()`,
    `ha_skater_stats()`, `ha_goalie_stats()`, `ha_team_stats()`,
    `ha_teams()`, `ha_leaders()`), joining `ha_games()` and
    `ha_schedule()`: on 2026-12-11 the site's statistics API answered
    HTTP 502 after its own 20 s upstream timeout, about 60 s per example
    with the retries, while `ha_game()`, `ha_pbp()` and `ha_players()`
    (still run under `--run-donttest`) answered at once.
  * The game-story functions (`nhl_pbp_game_story()`, `pwhl_game_story()`):
    their examples load a full season of play-by-play, schedules and box
    scores first, and took 11.9 s of CPU together (one help page) in the
    2026-12-11 local check on 9ac7d8891.
  * `nhl_skater_rapm()`, `nhl_build_stints()`, `nhl_skater_war()`,
    `nhl_special_teams_value()`, `nhl_unit_ratings()`, `nhl_shot_quality()`,
    `nhl_shot_features()`, `nhl_team_ratings()`, `nhl_predict_games()`,
    `nhl_game_total()`, `nhl_in_game_win_prob()`, `nhl_player_props()` and
    `nhl_goalie_saves()`: their examples load a season of play-by-play, box
    scores or ratings first, and some the xG models.
  * The later ports (the shot value, on-ice, team, goalie, starting-goalie and
    projection functions and every `pwhl_*` one of them): their examples load a
    season of play-by-play, shifts or box scores first.
  * The 13 NHL and PWHL analytics loaders (`load_nhl_goalie_gsax()` and
    the others listed in NEWS.md) and `nhl_goalie_gsax()`, which downloads
    a full season of play-by-play and the xG models.
* Three more help pages keep a `--run-donttest` call and put only their slow
  calls behind `@examplesIf interactive()`: the parsed calls of
  `nhl_game_feed()` and `nhl_game_pbp()` (the first parsed game downloads
  about 3 MB of xG models to the user cache, or to `tempdir()` under
  R CMD check; the `raw = TRUE` calls still run), and the playoff and
  data-index calls of `nhl_schedule()`.
* Three examples are in `\dontrun{}` because they cannot run unattended:
  `update_pwhl_db()` writes to a database, `refresh_xg_models()` downloads
  model files to the user cache, and `helper_nhl_calculate_xg()` needs the
  xgboost package and a play-by-play frame from a network call, and
  downloads the models on first use. `update_nhl_db()`, which downloads
  every season and writes it to a database, has no example.

## xG model files

`library(fastRhockey)` makes no network call; there is no `.onLoad()`. The
NHL xG models are downloaded on the first call that needs them
(`helper_nhl_calculate_xg()`, and so `nhl_game_pbp()` / `nhl_game_feed()`)
from a GitHub release, together with a small manifest (`xg_model_meta.json`)
that lists each file's sha256. Files are kept in
`tools::R_user_dir("fastRhockey", "cache")`, or in `tempdir()` when
`_R_CHECK_PACKAGE_NAME_` is set (under R CMD check). Each session re-reads the
manifest; a cached file that does not match it is replaced, and offline the
last manifest seen is used. A failed download makes
`helper_nhl_calculate_xg()` raise an informative error; `nhl_game_pbp()` /
`nhl_game_feed()` catch it, give a message and return `xg = NA`.
`nhl_shot_quality()`, and through it the player-impact functions, reads a
second set of six model files (about 11 MB) with its own manifest
(`xg_v2_meta.json`) from the same release, the same way.

`nhl_pbp_game_story()`, the microstat values and the ratings and forecasts
read their model constants the same way: four small JSON files that sync as
one set under their own manifest (`nhl_model_constants_meta.json`) from the
same release, cached with the xG models (so in `tempdir()` under R CMD
check). When neither the release nor a complete cached set can be used, the
game story and `nhl_in_game_win_prob()` use the constants bundled in the
package and say so in a message; the others raise the error.

## Defunct PHF functions

The Premier Hockey Federation ceased operations. Its 21 exported functions
(the 14 `phf_*()` scrapers, the five `load_phf_*()` loaders,
`update_phf_db()` and `most_recent_phf_season()`) were made defunct in 1.0.0:
each one's first line is `lifecycle::deprecate_stop()`, so a call raises a
`lifecycle_error_deprecated` error and never reaches the network. They have
no examples. They stay exported so that old code gets that informative error
instead of "could not find function"; the archived PHF data lives in the
fastRhockey-data GitHub repository.

## Tests

Every test that needs the network is skipped on CRAN (`skip_on_cran()` plus
an environment variable per source). The tests that run on CRAN read
committed fixtures and mock the HTTP layer.

## Reverse dependencies

There are no reverse dependencies on CRAN
(`tools::package_dependencies("fastRhockey", reverse = TRUE, which = "most", db = available.packages(repos = "https://cloud.r-project.org"))`
is empty, 2026-12-26).

## Internet resources

All functions that access internet resources (the NHL, PWHL and HockeyTech
APIs, ESPN, Fox Sports, the European league sites, and the pre-built season
datasets on GitHub release assets) fail gracefully with an informative
message or a classed condition when the resource is unavailable.
