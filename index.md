# **fastRhockey**

[`fastRhockey`](https://github.com/sportsdataverse/fastRhockey) is an R
package for accessing hockey data via public web APIs: the **NHL**
(National Hockey League), the **PWHL** (Professional Women’s Hockey
League), the AHL and the three Canadian major-junior leagues (OHL, WHL,
QMJHL), thirteen European leagues, and NCAA men’s and women’s college
hockey through ESPN. It exports 953 functions that return structured
data frames of play-by-play, schedule, standings, roster, draft, player
stats, and team data. The package also includes integrated **expected
goals (xG)** models trained via XGBoost.

Part of the [SportsDataverse](https://sportsdataverse.org/) family of
R/Python packages for sports analytics.

### Key Features

- **NHL Data** – Game feeds, boxscores, play-by-play with shifts,
  schedules, standings, rosters, draft picks, player/team stats,
  playoffs, and broadcast information via `api-web.nhle.com` and
  `api.nhle.com/stats`
- **NHL Edge Analytics** (36 functions, including the two `/cat/edge`
  detail wrappers
  [`nhl_cat_edge_skater_detail()`](https://fastRhockey.sportsdataverse.org/reference/nhl_cat_edge_skater_detail.md)
  and
  [`nhl_cat_edge_goalie_detail()`](https://fastRhockey.sportsdataverse.org/reference/nhl_cat_edge_goalie_detail.md))
  – Skater, goalie, and team advanced metrics from
  `api-web.nhle.com/v1/edge/...` covering shot location, shot speed,
  skating speed, skating distance, zone time, comparisons, landing
  pages, and top-10 leaderboards. Each wrapper accepts an optional
  `season` argument and falls back to the current season via the `/now`
  form
- **NHL Records API** (25 functions) – First-time integration with
  `records.nhl.com/site/api/` for franchise totals, player/skater/goalie
  career and real-time stats, draft lottery, hall of fame, trophies,
  awards, attendance, venues, officials, and combine data
- **NHL Stats REST** (19 dedicated wrappers) –
  [`nhl_stats_franchise()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_franchise.md),
  [`nhl_stats_players()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_players.md),
  [`nhl_stats_glossary()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_glossary.md),
  [`nhl_stats_country()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_country.md),
  [`nhl_stats_skater_leaders()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_skater_leaders.md),
  [`nhl_stats_goalie_leaders()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_goalie_leaders.md),
  [`nhl_stats_skater_milestones()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_skater_milestones.md),
  [`nhl_stats_goalie_milestones()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_goalie_milestones.md),
  plus the original
  [`nhl_stats_skaters()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_skaters.md)
  /
  [`nhl_stats_goalies()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_goalies.md)
  /
  [`nhl_stats_teams()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_teams.md)
  /
  [`nhl_stats_draft()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_draft.md)
  /
  [`nhl_stats_seasons()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_seasons.md)
  /
  [`nhl_stats_misc()`](https://fastRhockey.sportsdataverse.org/reference/nhl_stats_misc.md)
  family
- **PWHL Data** – Schedules, standings, play-by-play, player box scores,
  team rosters, stat leaders, player profiles, game logs, career stats,
  player search, league leaders, transactions, streaks, playoff
  brackets, game summaries, and scorebar via the HockeyTech API
- **[ESPN
  NHL](https://fastRhockey.sportsdataverse.org/reference/index.html#espn-nhl)**
  (126 functions, `espn_nhl_*`) – Play-by-play, team and player box
  scores, scoreboards, schedules, standings, teams, rosters, athletes,
  odds, win probability, injuries, transactions and the draft from
  ESPN’s site, web and core APIs
- **[Fox Sports
  NHL](https://fastRhockey.sportsdataverse.org/reference/index.html#fox-sports-nhl-data)**
  (8 functions, `fox_nhl_*`) – Play-by-play, box scores, odds, team
  rosters, team stats, game logs, standings and league leaders from Fox
  Sports’ Bifrost API
- **[AHL](https://fastRhockey.sportsdataverse.org/reference/index.html#ahl-data),
  [OHL](https://fastRhockey.sportsdataverse.org/reference/index.html#ohl-data),
  [WHL](https://fastRhockey.sportsdataverse.org/reference/index.html#whl-data)
  and
  [QMJHL](https://fastRhockey.sportsdataverse.org/reference/index.html#qmjhl-data)**
  (48 functions, `ahl_*`, `ohl_*`, `whl_*`, `qmjhl_*`) – Schedules,
  play-by-play, standings, teams, rosters, player stats, leaders, game
  summaries and on-ice shift / TOI / Corsi analytics through the same
  HockeyTech API as the PWHL
- **[European
  leagues](https://fastRhockey.sportsdataverse.org/reference/index.html#european-hockey)**
  (211 functions) – Thirteen leagues: DEL (`del_*`), ICE Hockey League
  (`icehl_*`), EIHL (`eihl_*`), Metal Ligaen (`metal_*`), KHL (`khl_*`),
  VHL (`vhl_*`), SHL (`shl_*`), HockeyAllsvenskan (`ha_*`), Liiga
  (`liiga_*`), the Swiss federation (`sihf_*`) and National League
  (`nl_*`), the Czech Extraliga (`elh_*`) and Ligue Magnus (`magnus_*`).
  Seasons are end years (2027 = 2026-27), requests to one host are
  spaced at least a second apart, and failures raise classed conditions
  (`fastRhockey_no_data`, `fastRhockey_asset_fetch`,
  `fastRhockey_bad_request`)
- **[NCAA college
  hockey](https://fastRhockey.sportsdataverse.org/reference/index.html#espn-college-hockey)**
  (242 functions) – ESPN men’s (`espn_mch_*`) and women’s (`espn_wch_*`)
  college hockey: play-by-play, box scores, scoreboards, schedules,
  standings, teams, rosters, rankings and leaders
- **xG Models** – Expected goals predictions for NHL play-by-play data
  using XGBoost models (5v5, special teams, penalty shots)
- **Helper Aggregators** – Convenience functions inspired by
  `nhl-api-py` that combine multiple endpoint calls into a single tidy
  frame:
  [`nhl_game_ids_by_season()`](https://fastRhockey.sportsdataverse.org/reference/nhl_game_ids_by_season.md),
  [`nhl_all_players_by_season()`](https://fastRhockey.sportsdataverse.org/reference/nhl_all_players_by_season.md),
  [`nhl_player_career_stats()`](https://fastRhockey.sportsdataverse.org/reference/nhl_player_career_stats.md),
  [`nhl_team_summary_range()`](https://fastRhockey.sportsdataverse.org/reference/nhl_team_summary_range.md),
  [`nhl_skater_summary_range()`](https://fastRhockey.sportsdataverse.org/reference/nhl_skater_summary_range.md),
  [`nhl_goalie_summary_range()`](https://fastRhockey.sportsdataverse.org/reference/nhl_goalie_summary_range.md)
- **[Full Season
  Loaders](https://fastRhockey.sportsdataverse.org/reference/index.html#nhl-data-loaders)**
  – 39 NHL loaders covering play-by-play (full + lite), schedules,
  season + per-game rosters, player/skater/goalie/team boxscores, game
  info, scoring & penalty summaries, three stars, scratches, linescores,
  shifts, officials, shots-by-period, shootouts, player and team
  ratings, game predictions, player projections, NHL EDGE tracking,
  pregame goalie and injury snapshots, and conference / division /
  team-name reference tables
  ([`load_nhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp.md),
  [`load_nhl_pbp_lite()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pbp_lite.md),
  [`load_nhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_schedule.md),
  [`load_nhl_rosters()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_rosters.md),
  [`load_nhl_game_rosters()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_game_rosters.md),
  [`load_nhl_team_box()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_box.md),
  [`load_nhl_player_box()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_player_box.md),
  [`load_nhl_skater_box()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_box.md),
  [`load_nhl_goalie_box()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_goalie_box.md),
  [`load_nhl_game_info()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_game_info.md),
  [`load_nhl_scoring()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_scoring.md),
  [`load_nhl_penalties()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_penalties.md),
  [`load_nhl_three_stars()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_three_stars.md),
  [`load_nhl_scratches()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_scratches.md),
  [`load_nhl_linescore()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_linescore.md),
  [`load_nhl_shifts()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_shifts.md),
  [`load_nhl_officials()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_officials.md),
  [`load_nhl_shots_by_period()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_shots_by_period.md),
  [`load_nhl_shootout()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_shootout.md),
  [`load_nhl_goalie_gsax()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_goalie_gsax.md),
  [`load_nhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_special_teams_value.md),
  [`load_nhl_skater_rapm()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_rapm.md),
  [`load_nhl_unit_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_unit_ratings.md),
  [`load_nhl_skater_war()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_skater_war.md),
  [`load_nhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_ratings.md),
  [`load_nhl_game_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_game_predictions.md),
  [`load_nhl_score_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_score_distribution.md),
  [`load_nhl_total_goals_distribution()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_total_goals_distribution.md),
  [`load_nhl_player_props()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_player_props.md),
  [`load_nhl_edge_skater_season()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_skater_season.md),
  [`load_nhl_edge_goalie_season()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_goalie_season.md),
  [`load_nhl_edge_team_season()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_team_season.md),
  [`load_nhl_edge_skating_value()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_skating_value.md),
  [`load_nhl_pregame_snapshots()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_pregame_snapshots.md),
  [`load_nhl_groups()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_groups.md),
  [`load_nhl_group_seasons()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_group_seasons.md),
  [`load_nhl_group_aliases()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_group_aliases.md),
  [`load_nhl_team_group_seasons()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_group_seasons.md),
  [`load_nhl_team_aliases()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_team_aliases.md));
  for the
  [PWHL](https://fastRhockey.sportsdataverse.org/reference/index.html#pwhl-data-loaders),
  21 loaders covering play-by-play (plain and xG-enriched), schedules,
  season + per-game rosters, player/skater/goalie/team boxscores, game
  info, scoring & penalty summaries, three stars, officials,
  shots-by-period, shootouts, shifts, special-teams value, team ratings,
  game predictions, and forecasts of upcoming games
  ([`load_pwhl_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_pbp.md),
  [`load_pwhl_xg_pbp()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_xg_pbp.md),
  [`load_pwhl_schedule()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_schedule.md),
  [`load_pwhl_rosters()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_rosters.md),
  [`load_pwhl_game_rosters()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_game_rosters.md),
  [`load_pwhl_player_box()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_player_box.md),
  [`load_pwhl_skater_box()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_skater_box.md),
  [`load_pwhl_goalie_box()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_goalie_box.md),
  [`load_pwhl_team_box()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_team_box.md),
  [`load_pwhl_game_info()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_game_info.md),
  [`load_pwhl_scoring_summary()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_scoring_summary.md),
  [`load_pwhl_penalty_summary()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_penalty_summary.md),
  [`load_pwhl_three_stars()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_three_stars.md),
  [`load_pwhl_officials()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_officials.md),
  [`load_pwhl_shots_by_period()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_shots_by_period.md),
  [`load_pwhl_shootout()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_shootout.md),
  [`load_pwhl_shifts()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_shifts.md),
  [`load_pwhl_special_teams_value()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_special_teams_value.md),
  [`load_pwhl_team_ratings()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_team_ratings.md),
  [`load_pwhl_game_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_game_predictions.md),
  [`load_pwhl_upcoming_predictions()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_upcoming_predictions.md)).
  Both families also export aliases named to match
  [sportsdataverse-py](https://py.sportsdataverse.org/)
  ([`load_nhl_schedules()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_schedules.md),
  [`load_pwhl_team_boxscores()`](https://fastRhockey.sportsdataverse.org/reference/load_pwhl_team_boxscores.md),
  …).

> **Note:** PHF (Premier Hockey Federation) functions have been defunct
> since v1.0.0: they stop with an error. The league ceased operations;
> use PWHL functions instead.

![fastRhockey holographic logo
banner](https://raw.githubusercontent.com/sportsdataverse/fastRhockey/main/man/figures/fastRhockey_full_holographic_graphic.png)

------------------------------------------------------------------------

## **Data status**

The `load_nhl_*()` and `load_pwhl_*()` functions read release assets on
[sportsdataverse-data](https://github.com/sportsdataverse/sportsdataverse-data/releases).
The badges below are rebuilt nightly from each producer’s latest
workflow run and newest release files; idle means the sport is out of
season. Full detail:
[sportsdataverse.org/status](https://sportsdataverse.org/status).

| Dataset | Data updated | Through | Pipeline | Update workflows |
|:---|:---|:---|:---|:---|
| [NHL](https://github.com/sportsdataverse/fastRhockey-nhl-data) | [![fastRhockey-nhl-data data updated](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fsportsdataverse%2F.github%2Fmain%2Fstatus%2Fbadges%2FfastRhockey-nhl-data%2Fupdated.json)](https://github.com/sportsdataverse/sportsdataverse-data/releases) | [![fastRhockey-nhl-data through season](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fsportsdataverse%2F.github%2Fmain%2Fstatus%2Fbadges%2FfastRhockey-nhl-data%2Fthrough.json)](https://github.com/sportsdataverse/sportsdataverse-data/releases) | [![fastRhockey-nhl-data pipeline state](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fsportsdataverse%2F.github%2Fmain%2Fstatus%2Fbadges%2FfastRhockey-nhl-data%2Fstatus.json)](https://sportsdataverse.org/status#fastRhockey-nhl-data) | [![fastRhockey-nhl-data daily_nhl_python](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fsportsdataverse%2F.github%2Fmain%2Fstatus%2Fbadges%2FfastRhockey-nhl-data%2Fwf-daily_nhl_python.json)](https://github.com/sportsdataverse/fastRhockey-nhl-data/actions/workflows/daily_nhl_python.yml) [![fastRhockey-nhl-data nhl_model_pipeline](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fsportsdataverse%2F.github%2Fmain%2Fstatus%2Fbadges%2FfastRhockey-nhl-data%2Fwf-nhl_model_pipeline.json)](https://github.com/sportsdataverse/fastRhockey-nhl-data/actions/workflows/nhl_model_pipeline.yml) |
| [PWHL](https://github.com/sportsdataverse/fastRhockey-pwhl-data) | [![fastRhockey-pwhl-data data updated](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fsportsdataverse%2F.github%2Fmain%2Fstatus%2Fbadges%2FfastRhockey-pwhl-data%2Fupdated.json)](https://github.com/sportsdataverse/sportsdataverse-data/releases) | [![fastRhockey-pwhl-data through season](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fsportsdataverse%2F.github%2Fmain%2Fstatus%2Fbadges%2FfastRhockey-pwhl-data%2Fthrough.json)](https://github.com/sportsdataverse/sportsdataverse-data/releases) | [![fastRhockey-pwhl-data pipeline state](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fsportsdataverse%2F.github%2Fmain%2Fstatus%2Fbadges%2FfastRhockey-pwhl-data%2Fstatus.json)](https://sportsdataverse.org/status#fastRhockey-pwhl-data) | [![fastRhockey-pwhl-data daily_pwhl_python](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fsportsdataverse%2F.github%2Fmain%2Fstatus%2Fbadges%2FfastRhockey-pwhl-data%2Fwf-daily_pwhl_python.json)](https://github.com/sportsdataverse/fastRhockey-pwhl-data/actions/workflows/daily_pwhl_python.yml) [![fastRhockey-pwhl-data pwhl_xg_cron](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fsportsdataverse%2F.github%2Fmain%2Fstatus%2Fbadges%2FfastRhockey-pwhl-data%2Fwf-pwhl_xg_cron.json)](https://github.com/sportsdataverse/fastRhockey-pwhl-data/actions/workflows/pwhl_xg_cron.yml) |
| [Conference, division and ballpark reference](https://github.com/sportsdataverse/sdv-reference-data) | [![sdv-reference-data data updated](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fsportsdataverse%2F.github%2Fmain%2Fstatus%2Fbadges%2Fsdv-reference-data%2Fupdated.json)](https://github.com/sportsdataverse/sportsdataverse-data/releases) | [![sdv-reference-data through season](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fsportsdataverse%2F.github%2Fmain%2Fstatus%2Fbadges%2Fsdv-reference-data%2Fthrough.json)](https://github.com/sportsdataverse/sportsdataverse-data/releases) | [![sdv-reference-data pipeline state](https://img.shields.io/endpoint?url=https%3A%2F%2Fraw.githubusercontent.com%2Fsportsdataverse%2F.github%2Fmain%2Fstatus%2Fbadges%2Fsdv-reference-data%2Fstatus.json)](https://sportsdataverse.org/status#sdv-reference-data) | — |

## **Installation**

You can install the CRAN version of
[**`fastRhockey`**](https://CRAN.R-project.org/package=fastRhockey)
with:

``` r

install.packages("fastRhockey")
```

You can install the latest build from
[R-universe](https://sportsdataverse.r-universe.dev/fastRhockey) with:

``` r

install.packages("fastRhockey", repos = c("https://sportsdataverse.r-universe.dev", getOption("repos")))
```

You can install the development version of
[**`fastRhockey`**](https://github.com/sportsdataverse/fastRhockey/)
from GitHub with:

``` r

if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pak("sportsdataverse/fastRhockey")
# or, with remotes:
# if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
# remotes::install_github("sportsdataverse/fastRhockey")
```

------------------------------------------------------------------------

## **Quick start**

``` r

library(fastRhockey)

# NHL
nhl_schedule(season = 2025, team_abbr = "TOR")
nhl_standings(date = "2025-04-17")
nhl_game_feed(game_id = 2024020001)

# NHL Edge advanced metrics
nhl_edge_skater_detail(player_id = 8478402)               # Connor McDavid, current season
nhl_edge_goalie_save_percentage_detail(player_id = 8475883)
nhl_edge_team_zone_time_details(team_id = 10)             # Toronto Maple Leafs

# NHL Records API
nhl_records_franchise()
nhl_records_draft_lottery_odds()
nhl_records_skater_real_time_stats_career(limit = 50)

# Helper aggregators
nhl_game_ids_by_season(season = 2025, team_abbr = "TOR")
nhl_player_career_stats(player_id = 8478402)
nhl_team_summary_range(start_season = 2023, end_season = 2024)

# PWHL
pwhl_schedule(season = 2025)
pwhl_standings(season = 2025)
pwhl_pbp(game_id = 27)
pwhl_player_info(player_id = 28)
pwhl_leaders(position = "skaters", season = 2025)
pwhl_game_summary(game_id = 27)

# ESPN and Fox Sports NHL
espn_nhl_scoreboard(dates = 20250301)
fox_nhl_standings(team_id = "1")

# AHL, OHL, WHL and QMJHL (HockeyTech)
ahl_schedule(season = 2026)

# European leagues (seasons are end years: 2026 = 2025-26)
liiga_schedule(season = 2026)
khl_standings(season = 2026)

# NCAA men's and women's college hockey (ESPN)
espn_mch_scoreboard(dates = 20250301)
espn_wch_standings()

# Full season loaders
load_nhl_pbp(seasons = 2024)
load_nhl_schedule(seasons = 2024)
load_pwhl_pbp(seasons = 2024)
load_pwhl_schedule(seasons = 2024)
load_pwhl_team_box(seasons = 2024)
load_pwhl_skater_box(seasons = 2024)
load_pwhl_scoring_summary(seasons = 2024)
load_pwhl_penalty_summary(seasons = 2024)
load_pwhl_game_info(seasons = 2024)
```

------------------------------------------------------------------------

## **Documentation**

You can find the
[documentation](https://fastRhockey.sportsdataverse.org/) for
[**`fastRhockey`**](https://github.com/sportsdataverse/fastRhockey) on
[GitHub pages](https://fastRhockey.sportsdataverse.org/).

- [Function
  reference](https://fastRhockey.sportsdataverse.org/reference/index.html)
- Articles:
  - [Getting Started with fastRhockey: NHL, PWHL and Hockey Data in
    R](https://fastRhockey.sportsdataverse.org/articles/introduction.html)
  - [Corsi, Fenwick and PDO in R: Hockey Shot-Share Metrics with
    fastRhockey](https://fastRhockey.sportsdataverse.org/articles/hockey-advanced-metrics-corsi-fenwick.html)
  - [Hockey Shot Maps in R: NHL and PWHL Rink Plots with
    fastRhockey](https://fastRhockey.sportsdataverse.org/articles/nhl-pwhl-rink-plots-shot-maps.html)
  - [PWHL and College Hockey Data in R: Women’s Pro and NCAA Hockey with
    fastRhockey](https://fastRhockey.sportsdataverse.org/articles/pwhl-and-college-hockey.html)
  - [European Hockey Data in R: SHL, Liiga, DEL, KHL, National League
    and
    More](https://fastRhockey.sportsdataverse.org/articles/european-hockey-leagues.html)
  - [NHL Expected Goals (xG) in fastRhockey: How the Model
    Works](https://fastRhockey.sportsdataverse.org/articles/nhl-expected-goals-xg-model.html)
  - [PWHL Expected Goals (xG): How the Coordinate Model
    Works](https://fastRhockey.sportsdataverse.org/articles/pwhl-expected-goals-xg-model.html)
- [**Full News on
  Releases**](https://fastRhockey.sportsdataverse.org/news/index.html)

There is also a printable [**`fastRhockey` cheat sheet
(PDF)**](https://sportsdataverse.org/cheatsheets/fastRhockey.pdf), one
of [a set covering every SportsDataverse
package](https://sportsdataverse.org/cheatsheets).

You can view CSVs of historical boxscore and play-by-play on the
[**`fastRhockey`**](https://github.com/sportsdataverse/fastRhockey/)
[data repo](https://github.com/sportsdataverse/fastRhockey-data), as
well as the process for scraping that historical data.

------------------------------------------------------------------------

## **Companion packages**

- [**`sdvplotR`**](https://sdvplotR.sportsdataverse.org/)
  (`install.packages("sdvplotR")`) adds NHL team logos and colours to
  `ggplot2` charts and draws shot maps from the `fastRhockey` loaders;
  see its [NHL
  visualization](https://sdvplotR.sportsdataverse.org/articles/nhl-viz.html)
  and [NHL shot
  map](https://sdvplotR.sportsdataverse.org/articles/recipe-nhl-shot-map.html)
  articles.
- [**`sportyR`**](https://sportyR.sportsdataverse.org/)
  (`install.packages("sportyR")`) draws regulation rinks
  (`sportyR::geom_hockey("nhl")`) to plot the `x_coord_fixed` /
  `y_coord_fixed` play-by-play coordinates on.
- [**`hockeyR`**](https://github.com/danmorse314/hockeyR) (Daniel Morse)
  is the other NHL play-by-play package for R. The `fastRhockey` NHL xG
  feature pipeline is adapted from hockeyR’s.
- [**`sportsdataverse-py`**](https://py.sportsdataverse.org/) is the
  Python package; most `fastRhockey` functions have a Python twin of the
  same name.

------------------------------------------------------------------------

## **The SportsDataverse**

[**`fastRhockey`**](https://fastRhockey.sportsdataverse.org/) is part of
the [SportsDataverse](https://sportsdataverse.org/), a set of
open-source packages for sports data.

| Package | Sport / Scope |
|----|----|
| [**cfbfastR**](https://cfbfastR.sportsdataverse.org/) | College football |
| [**hoopR**](https://hoopR.sportsdataverse.org/) | Men’s basketball (NBA and NCAA) |
| [**wehoop**](https://wehoop.sportsdataverse.org/) | Women’s basketball (WNBA and NCAA) |
| [**fastRhockey**](https://fastRhockey.sportsdataverse.org/) | Hockey (NHL and PWHL) |
| [**baseballr**](https://billpetti.github.io/baseballr/) | Baseball (MLB, MiLB, NCAA) |
| [**softballR**](https://github.com/sportsdataverse/softballR) | College softball |
| [**oddsapiR**](https://oddsapiR.sportsdataverse.org/) | Sports betting odds |
| [**recruitR**](https://recruitR.sportsdataverse.org/) | College football recruiting |
| [**usfootballR**](https://usfootballR.sportsdataverse.org/) | US soccer |
| [**cfbseedR**](https://cfbseedR.sportsdataverse.org/) · [**cfb4th**](https://cfb4th.sportsdataverse.org/) | CFB playoff simulation · fourth-down decisions |
| [**cfbplotR**](https://cfbplotR.sportsdataverse.org/) · [**sdvplotR**](https://sdvplotR.sportsdataverse.org/) · [**sportyR**](https://sportyR.sportsdataverse.org/) | Logos, colors, tables · playing surfaces |
| [**sportsdataverse-R**](https://r.sportsdataverse.org/) | Umbrella R metapackage |
| [**sportsdataverse-py**](https://py.sportsdataverse.org/) · [**sportsdataverse.js**](https://js.sportsdataverse.org/) | Python and Node.js |

See the full ecosystem at
[sportsdataverse.org](https://sportsdataverse.org/).

## **Follow the [SportsDataverse](https://x.com/SportsDataverse) on X and star this repo**

[![X
Follow](https://img.shields.io/twitter/follow/SportsDataverse?color=blue&label=%40SportsDataverse&logo=x&style=for-the-badge)](https://x.com/SportsDataverse)

[![GitHub
stars](https://img.shields.io/github/stars/sportsdataverse/fastRhockey.svg?color=eee&logo=github&style=for-the-badge&label=Star%20fastRhockey&maxAge=2592000)](https://github.com/sportsdataverse/fastRhockey)

[![Star history of
sportsdataverse/fastRhockey](https://raw.githubusercontent.com/sportsdataverse/fastRhockey/star-history/star-history.png)](https://github.com/sportsdataverse/fastRhockey)

## **Our Authors**

- [Ben Howell](https://x.com/BenHowell71)
  [![@BenHowell71](https://img.shields.io/twitter/follow/BenHowell71?color=blue&label=%40BenHowell71&logo=x&style=for-the-badge)](https://x.com/BenHowell71)
  [![@BenHowell71](https://img.shields.io/github/followers/BenHowell71?color=eee&logo=Github&style=for-the-badge)](https://github.com/BenHowell71)

- [Saiem Gilani](https://x.com/saiemgilani)
  [![@saiemgilani](https://img.shields.io/twitter/follow/saiemgilani?color=blue&label=%40saiemgilani&logo=x&style=for-the-badge)](https://x.com/saiemgilani)
  [![@saiemgilani](https://img.shields.io/github/followers/saiemgilani?color=eee&logo=Github&style=for-the-badge)](https://github.com/saiemgilani)

## **Our Contributors (they’re awesome)**

- [Alyssa Longmuir](https://x.com/alyssastweeting)
  [![@alyssastweeting](https://img.shields.io/twitter/follow/alyssastweeting?color=blue&label=%40alyssastweeting&logo=x&style=for-the-badge)](https://x.com/alyssastweeting)
  [![@Aklongmuir](https://img.shields.io/github/followers/Aklongmuir?color=eee&logo=Github&style=for-the-badge)](https://github.com/Aklongmuir)
- [Tan Ho](https://x.com/_TanHo) [](https://x.com/_TanHo)
  [![@tanho63](https://img.shields.io/github/followers/tanho63?color=eee&logo=Github&style=for-the-badge)](https://github.com/tanho63)

## **Cheat sheet**

A printable one-page reference for **`fastRhockey`** — the function
families, the loaders, and what each one returns.

📄 **[Download the fastRhockey cheat sheet
(PDF)](https://sportsdataverse.org/cheatsheets/fastRhockey.pdf)**

Free to download, print and hand out; light and dark, US Letter
landscape. Every SportsDataverse package has one — browse them all at
**[sportsdataverse.org/cheatsheets](https://sportsdataverse.org/cheatsheets)**.

## **Code of Conduct**

Please note that the fastRhockey project is released with a [Contributor
Code of
Conduct](https://fastRhockey.sportsdataverse.org/CODE_OF_CONDUCT.html).
By contributing to this project, you agree to abide by its terms.

## **Citations**

To cite the
[**`fastRhockey`**](https://fastRhockey.sportsdataverse.org/) R package
in publications, use:

BibTeX Citation

``` bibtex
@Manual{howell_gilani_fastRhockey,
  author = {Ben Howell and Saiem Gilani},
  title = {fastRhockey: Access Hockey Play-by-Play Data and Statistics},
  note = {R package version 1.1.0},
  url = {https://fastRhockey.sportsdataverse.org/},
  doi = {10.32614/CRAN.package.fastRhockey},
  year = {2026}
}
```

## **License**

[**`fastRhockey`**](https://github.com/sportsdataverse/fastRhockey) is
released under the [MIT
License](https://github.com/sportsdataverse/fastRhockey/blob/main/LICENSE.md)
(`MIT + file LICENSE`).
