## Release summary

This is a minor release (1.1.0), an update to 1.0.0 (CRAN, 2026-08-25). It
adds 453 wrappers for 13 European leagues and ESPN men's and women's college
hockey, four NHL conference/division reference loaders and
`load_nhl_team_aliases()` (every CBS, Fox, NHL and Yahoo team id mapped to
ESPN's), `nhl_pbp_game_story()` and `pwhl_game_story()` (how the winner won
a game, from the released play-by-play and box scores; `arrow` and `bit64`
join Suggests), `nhl_goalie_gsax()` (goals saved above expected, a port of
sportsdataverse-py's), nine loaders for the NHL and PWHL analytics releases,
a `season` argument for the ESPN injury functions, and several fixes; five
changes to returned output are listed under "Breaking changes" in NEWS.md.

## Test environments

The package files (R code, help pages, tests) are as at c89ed0184
(2026-11-30), which differs from the submitted commit only in this file.
Since 95e7a6bf7 (2026-11-26): the 2026-11-29 test fix (#112, four test
files: without xgboost, five offline tests now expect the "xgboost is not
installed" warning instead of leaving it unhandled, and the two of them that
run on CRAN no longer download the xG models from GitHub when xgboost is
installed); #113, which adds `nhl_pbp_game_story()` and `pwhl_game_story()`
with their tests; and c89ed0184, which makes the game-story tests skip on
CRAN. Each result below names the commit it ran on. The local
`R CMD check --as-cran` (R 4.6.0) will be re-run on the final commit before
upload.

* GitHub Actions R-CMD-check, `--as-cran --no-manual` with the examples run
  under `--run-donttest`:
  * Weekly run at 95e7a6bf7, 2026-11-27
    (https://github.com/sportsdataverse/fastRhockey/actions/runs/46070723859):
    `Status: OK` on ubuntu-latest (R 4.6.2 release), ubuntu-latest
    (R-devel), macos-latest (R 4.6.2 release) and windows-latest (R 4.6.2
    release).
  * Push run at 95e7a6bf7, 2026-11-26
    (https://github.com/sportsdataverse/fastRhockey/actions/runs/45903765505):
    `Status: OK` on ubuntu-latest and macos-latest (R 4.6.2 release).
  * Push run at c89ed0184, 2026-11-30
    (https://github.com/sportsdataverse/fastRhockey/actions/runs/46403388702):
    `Status: OK` on ubuntu-latest and macos-latest (R release).
* R-hub v2, R-devel, `--as-cran --no-manual`, at c89ed0184, 2026-11-30
  (https://github.com/sportsdataverse/fastRhockey/actions/runs/46404238614):
  `Status: OK` on linux, windows and macos. Tests on each: 0 failures, 0
  warnings, 1312 skips, 712 passes.
* Local Windows 10 x64, R 4.6.0 (ucrt), at ef32934d3: `R CMD check --as-cran
  --timings --run-donttest` on the tarball built from a clean `git archive`
  export (2026-11-25, an empty user .Renviron, NOT_CRAN unset): 1 NOTE
  (example timing, see below). Since then #108 changed the R code of
  `nhl_game_boxscore()` (it spaces unspaced player names, with a test), and
  #109 changed only comments, help pages and NEWS.md.
* win-builder: not used (unreachable since 2026-11-24).

## R CMD check results

0 errors | 0 warnings | 0 notes (GitHub Actions at 95e7a6bf7 and
c89ed0184; R-hub at c89ed0184)

0 errors | 0 warnings | 1 note (local R 4.6.0, ef32934d3)

R-hub runs the tests as CRAN does, with the network tests skipped: 712
pass, 1312 skip, 0 fail (eight more passes than the local check, from
the test #108 added). In the local check, the incoming feasibility check,
the tests (704 pass, 1311 skip, 0 fail), the PDF and HTML manuals and
everything else are OK. The NOTE:

```
* checking examples ... NOTE
Examples with CPU (user + system) or elapsed time > 5s
                user system elapsed
khl_game_header 0.14      0       6
```

`khl_game_header()` is a `\donttest{}` example that makes one request to
the KHL site. It used 0.14 s of CPU and spent the rest waiting on the
network. Re-run three times from the same machine just after the check, the
call took 2.4, 1.0 and 3.0 s elapsed (0.01 to 0.11 s CPU). The longest CPU
time of any example was `liiga_games()` (3.07 s CPU, 4.51 s elapsed).

There is one INFO:

* Installed package size:

  ```
  installed size is  6.2Mb
  sub-directories of 1Mb or more:
    R      2.1Mb
    help   3.6Mb
  ```

  Other checks report more. GitHub Actions run 46070723859 (95e7a6bf7)
  reports 7.5 Mb (Windows), 7.6 Mb (Ubuntu) and 8.0 Mb (macOS). R-hub run
  45794532346 (2ec872410) reports 7.5 Mb (Windows), 7.6 Mb (Linux), 8.3 Mb
  (macOS) and 8.7 Mb (macOS arm64). All of them show it as INFO, but the
  CRAN flavours may show the installed-size NOTE. The help
  pages document 880 exported functions, and 729 of them carry a table of the
  columns they return; those tables are most of the help. Since the
  2026-11-05 check the local size came down from 8.9 Mb: each `espn_wch_*()`
  function now shares its help page with its `espn_mch_*()` twin (121 pages
  instead of 242), and the seven largest families link to one family index
  page instead of listing every other member under "See also" (a list that
  grew with the square of the family size).

* Offline, at 31b80d376 (older): the tarball checked on R 4.6.0 with
  `--run-donttest --no-tests --no-manual` and the network blocked by a dead
  proxy (2026-11-24) gave `Status: OK`; every example that needs the network
  fails inside its `try()`. Not re-run at ef32934d3. The R changes since
  reject a missing ESPN id before any request, parse flat college rosters,
  re-raise a parsing warning (named for the function) instead of returning an
  empty result, name the HTTP status and URL in request errors, and space
  unspaced NHL box-score player names; none adds a request.

## Examples

* Every example that uses the network is in `\donttest{}` and wrapped in
  `try()`, so it fails gracefully without network access. The only examples
  outside `\donttest{}` are `most_recent_nhl_season()`,
  `most_recent_nhl_season_api_param()` and `most_recent_pwhl_season()`,
  which compute a season from the date.
* 59 help pages have examples that run only in interactive sessions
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
    scores first, and took 11.9 s of CPU together.
  * The nine NHL and PWHL analytics loaders (`load_nhl_goalie_gsax()` and
    the others listed in NEWS.md) and `nhl_goalie_gsax()`, which downloads
    a full season of play-by-play and the xG models.
* Three more examples keep a `--run-donttest` call and put only their slow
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
`nhl_goalie_gsax()` rescores shots with the same models.

`nhl_pbp_game_story()` reads its in-game win-probability model and
league constants the same way: four small JSON files under their own
manifest (`nhl_model_constants_meta.json`) from the same release, cached
with the xG models (so in `tempdir()` under R CMD check). When the release
cannot be read and nothing is cached, it uses the constants bundled in the
package and says so in a message.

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
is empty, 2026-12-11).

## Internet resources

All functions that access internet resources (the NHL, PWHL and HockeyTech
APIs, ESPN, Fox Sports, the European league sites, and the pre-built season
datasets on GitHub release assets) fail gracefully with an informative
message or a classed condition when the resource is unavailable.
