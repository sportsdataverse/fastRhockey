#' @name nhl_analytics_loaders
#' @aliases nhl_analytics_loaders
#' @title **NHL Analytics Loaders Overview**
#' @description
#' Loaders for the NHL analytics that sportsdataverse-py computes and
#' `fastRhockey-nhl-data` publishes to `sportsdataverse/sportsdataverse-data`,
#' one release tag per analytic, named after the sportsdataverse-py function.
#' Each season is `{tag}_{season}.{rds,csv,parquet}` (`season` is the end
#' year), and `{tag}_manifest.json` records the sportsdataverse-py commit, the
#' producer commit and each file's sha256. The loaders read the `.rds` files
#' through the same helper as [load_nhl_pbp()], so they share its season
#' checks, progress bar, database option and default-season fallback.
#'
#' @details
#'
#' ## **Loader catalog**
#'
#' | Function | Release tag | One row per | sportsdataverse-py |
#' |---|---|---|---|
#' | [load_nhl_goalie_gsax()]              | `nhl_goalie_gsax`              | goalie-season | `nhl_goalie_gsax()` |
#' | [load_nhl_special_teams_value()]      | `nhl_special_teams_value`      | skater-season | `nhl_special_teams_value()` |
#' | [load_nhl_team_ratings()]             | `nhl_team_ratings`             | team and game date (as of that date) | `nhl_team_ratings()` |
#' | [load_nhl_game_predictions()]         | `nhl_game_predictions`         | game (pregame) | `nhl_predict_games()` |
#' | [load_nhl_score_distribution()]       | `nhl_score_distribution`       | game and final score | `nhl_score_distribution()` |
#' | [load_nhl_total_goals_distribution()] | `nhl_total_goals_distribution` | game and total goals | `nhl_total_goals_distribution()` |
#' | [load_nhl_skater_rapm()]              | `nhl_skater_rapm`              | skater-season | `nhl_skater_rapm()` |
#' | [load_nhl_unit_ratings()]             | `nhl_unit_ratings`             | forward line or defense pair, team and season | `nhl_unit_ratings()` |
#' | [load_nhl_skater_war()]               | `nhl_skater_war`               | skater-season | `nhl_skater_war()` |
#' | [load_nhl_player_props()]             | `nhl_player_props`             | player, game and statistic (pregame) | `nhl_player_props()` |
#'
#' The pregame tables are as of each game date: the ratings for date `d` use
#' only games before `d`, and that date's predictions use only those ratings.
#' A season's first game date has no ratings, so its games have no prediction
#' rows. A player projection uses only that player's earlier games.
#'
#' @keywords NHL Loaders
#' @family NHL Analytics Loaders
NULL

.nhl_analytics_loader <- function(tag, seasons, default, dbConnection, tablename) {
  .nhl_release_loader(seasons, default = default,
    release_tag = tag, file_prefix = tag, min_season = 2010,
    dbConnection = dbConnection, tablename = tablename
  )
}

#' **Load NHL goalie GSAx from the SportsDataverse data repo**
#'
#' @description Loads season-level goals saved above expected per goalie,
#'   sportsdataverse-py's `nhl_goalie_gsax()` over the season's
#'   [load_nhl_pbp_full()] play-by-play, from the `nhl_goalie_gsax` release
#'   tag.
#' @param seasons A vector of 4-digit season-ending years (2010 onward), or
#'   `TRUE` for every published season.
#' @param ... Not used; kept so the signature matches the other `load_*`
#'   functions. The database write always appends.
#' @param dbConnection A `DBIConnection` object, as returned by [DBI::dbConnect()]
#' @param tablename The name of the data table within the database
#' @return A `fastRhockey_data` tibble, one row per goalie-season:
#'
#'    |col_name    |types     |description |
#'    |:-----------|:---------|:-----------|
#'    |season      |integer   |Season end year. |
#'    |player_id   |integer   |The goalie's NHL player id. |
#'    |goalie      |character |The goalie's name. |
#'    |shots       |integer   |Unblocked attempts with xG faced. |
#'    |xga         |double    |Expected goals against: the sum of those attempts' xG. |
#'    |ga          |integer   |Goals against among them. |
#'    |gsax        |double    |Goals saved above expected, `xga - ga`. |
#'    |gsax_per_60 |double    |`gsax` per 60 minutes of the goalie's first-to-last-event span, summed over games. |
#'
#' @family NHL Analytics Loaders
#' @export
#' @examplesIf interactive()
#' try(load_nhl_goalie_gsax(2024))
load_nhl_goalie_gsax <- function(seasons = most_recent_nhl_season(), ...,
                                 dbConnection = NULL, tablename = NULL) {
  .nhl_analytics_loader("nhl_goalie_gsax", seasons, missing(seasons), dbConnection, tablename)
}

#' **Load NHL special-teams value from the SportsDataverse data repo**
#'
#' @description Loads season-level power-play and penalty-kill value per
#'   skater, sportsdataverse-py's `nhl_special_teams_value()` over the
#'   season's [load_nhl_pbp_full()] and [load_nhl_shifts()], from the
#'   `nhl_special_teams_value` release tag.
#' @inheritParams load_nhl_goalie_gsax
#' @return A `fastRhockey_data` tibble, one row per skater-season:
#'
#'    |col_name       |types   |description |
#'    |:--------------|:-------|:-----------|
#'    |season         |integer |Season end year. |
#'    |player_id      |integer |The skater's NHL player id. |
#'    |pp_toi_minutes |double  |The skater's own power-play time on ice, in minutes. |
#'    |pk_toi_minutes |double  |The skater's own penalty-kill time on ice, in minutes. |
#'    |pp_value       |double  |Power-play goals above the league rate. Each skater carries an equal share of the unit's value (a fifth on a 5v4), so a unit's skaters sum to it. |
#'    |pk_value       |double  |Penalty-kill value against the league rate, shared the same way. |
#'
#' @family NHL Analytics Loaders
#' @export
#' @examplesIf interactive()
#' try(load_nhl_special_teams_value(2024))
load_nhl_special_teams_value <- function(seasons = most_recent_nhl_season(), ...,
                                         dbConnection = NULL, tablename = NULL) {
  .nhl_analytics_loader("nhl_special_teams_value", seasons, missing(seasons), dbConnection, tablename)
}

#' **Load NHL as-of team ratings from the SportsDataverse data repo**
#'
#' @description Loads the opponent-adjusted, shrunk even-strength team
#'   ratings each team carried into each game date, sportsdataverse-py's
#'   `nhl_team_ratings(season, as_of_date = d)` for every game date `d`, from
#'   the `nhl_team_ratings` release tag. A row for date `d` uses only games
#'   played before `d`.
#' @inheritParams load_nhl_goalie_gsax
#' @return A `fastRhockey_data` tibble, one row per team and game date:
#'
#'    |col_name   |types     |description |
#'    |:----------|:---------|:-----------|
#'    |season     |integer   |Season end year. |
#'    |as_of_date |Date      |The game date the ratings are for (games before it only). |
#'    |team       |character |Team abbreviation. |
#'    |adj_xgf    |double    |Opponent-adjusted even-strength xG for per game, shrunk toward the league mean by games played. |
#'    |adj_xga    |double    |Opponent-adjusted even-strength xG against per game, shrunk the same way. |
#'    |adj_xg_net |double    |`adj_xgf - adj_xga`. |
#'    |adj_gf     |double    |The same adjustment on even-strength goals for. |
#'    |adj_ga     |double    |The same adjustment on even-strength goals against. |
#'    |games      |integer   |Games played before `as_of_date`. |
#'    |off_rank   |integer   |Rank by `adj_xgf`, 1 = most. |
#'    |def_rank   |integer   |Rank by `adj_xga`, 1 = fewest. |
#'    |net_rank   |integer   |Rank by `adj_xg_net`, 1 = best. |
#'    |net_z      |double    |`adj_xg_net` standardized across the teams on that date (0 while every team's ratings are equal, early in a season). |
#'
#' @family NHL Analytics Loaders
#' @export
#' @examplesIf interactive()
#' try(load_nhl_team_ratings(2024))
load_nhl_team_ratings <- function(seasons = most_recent_nhl_season(), ...,
                                  dbConnection = NULL, tablename = NULL) {
  .nhl_analytics_loader("nhl_team_ratings", seasons, missing(seasons), dbConnection, tablename)
}

#' **Load NHL pregame game predictions from the SportsDataverse data repo**
#'
#' @description Loads pregame margin, win-probability and total predictions
#'   per game, sportsdataverse-py's `nhl_predict_games()` on each game date's
#'   [load_nhl_team_ratings()] snapshot, from the `nhl_game_predictions`
#'   release tag. A season's first game date has no ratings, so its games
#'   have no row. A later game whose home or away team has not played yet
#'   has a row with `NA` predictions.
#' @inheritParams load_nhl_goalie_gsax
#' @return A `fastRhockey_data` tibble, one row per game:
#'
#'    |col_name           |types     |description |
#'    |:------------------|:---------|:-----------|
#'    |season             |integer   |Season end year. |
#'    |game_id            |integer   |NHL game id. |
#'    |game_date          |Date      |Game date. |
#'    |as_of_date         |Date      |Date of the ratings snapshot used (the game date). |
#'    |home_team          |character |Home team abbreviation. |
#'    |away_team          |character |Away team abbreviation. |
#'    |neutral_site       |logical   |Always `FALSE`: the NHL schedule has no neutral-site flag. |
#'    |exp_margin         |double    |Expected home-minus-away goal margin. |
#'    |home_win_prob      |double    |Home win probability (overtime and shootout included). |
#'    |exp_total          |double    |Expected total goals. |
#'    |market_edge        |double    |Model minus market; `NA` without a market line (always, in the release). |
#'    |home_reg_win_prob  |double    |Home win probability after 60 minutes. |
#'    |reg_tie_prob       |double    |Probability of a tie after 60 minutes. |
#'    |away_reg_win_prob  |double    |Away win probability after 60 minutes. |
#'    |exp_home_reg_goals |double    |Expected home goals in regulation. |
#'    |exp_away_reg_goals |double    |Expected away goals in regulation. |
#'
#' @family NHL Analytics Loaders
#' @export
#' @examplesIf interactive()
#' try(load_nhl_game_predictions(2024))
load_nhl_game_predictions <- function(seasons = most_recent_nhl_season(), ...,
                                      dbConnection = NULL, tablename = NULL) {
  .nhl_analytics_loader("nhl_game_predictions", seasons, missing(seasons), dbConnection, tablename)
}

#' **Load NHL final-score distributions from the SportsDataverse data repo**
#'
#' @description Loads the most likely final scores per game,
#'   sportsdataverse-py's `nhl_score_distribution()` on the
#'   [load_nhl_game_predictions()] rows, from the `nhl_score_distribution`
#'   release tag.
#' @inheritParams load_nhl_goalie_gsax
#' @return A `fastRhockey_data` tibble, one row per game and final score (the
#'   ten most likely per game; games whose predictions are `NA` have none):
#'
#'    |col_name               |types   |description |
#'    |:----------------------|:-------|:-----------|
#'    |season                 |integer |Season end year. |
#'    |game_id                |integer |NHL game id. |
#'    |rank                   |integer |1 for the most likely score. |
#'    |home_goals             |integer |Home final goals. |
#'    |away_goals             |integer |Away final goals. |
#'    |prob                   |double  |Probability of this final score. |
#'    |prob_beyond_regulation |double  |The part of `prob` from games tied after 60 minutes (one-goal scores only). |
#'
#' @family NHL Analytics Loaders
#' @export
#' @examplesIf interactive()
#' try(load_nhl_score_distribution(2024))
load_nhl_score_distribution <- function(seasons = most_recent_nhl_season(), ...,
                                        dbConnection = NULL, tablename = NULL) {
  .nhl_analytics_loader("nhl_score_distribution", seasons, missing(seasons), dbConnection, tablename)
}

#' **Load NHL total-goals distributions from the SportsDataverse data repo**
#'
#' @description Loads the distribution of final total goals per game,
#'   sportsdataverse-py's `nhl_total_goals_distribution()` on the
#'   [load_nhl_game_predictions()] rows, from the
#'   `nhl_total_goals_distribution` release tag.
#' @inheritParams load_nhl_goalie_gsax
#' @return A `fastRhockey_data` tibble, one row per game and total (games
#'   whose predictions are `NA` have none):
#'
#'    |col_name    |types   |description |
#'    |:-----------|:-------|:-----------|
#'    |season      |integer |Season end year. |
#'    |game_id     |integer |NHL game id. |
#'    |total_goals |integer |Total goals in the final score. |
#'    |prob        |double  |Probability of that total. Per game they sum to 1, and their mean is the game's `exp_total`. |
#'    |prob_over   |double  |`P(total > total_goals)`: the over probability for a line of `total_goals + 0.5`. |
#'
#' @family NHL Analytics Loaders
#' @export
#' @examplesIf interactive()
#' try(load_nhl_total_goals_distribution(2024))
load_nhl_total_goals_distribution <- function(seasons = most_recent_nhl_season(), ...,
                                              dbConnection = NULL, tablename = NULL) {
  .nhl_analytics_loader("nhl_total_goals_distribution", seasons, missing(seasons), dbConnection, tablename)
}

#' **Load NHL skater RAPM from the SportsDataverse data repo**
#'
#' @description Loads regularized adjusted plus-minus per skater, in expected
#'   goals per 60 minutes at 5v5, sportsdataverse-py's `nhl_skater_rapm()` over
#'   the season's play-by-play and shifts, from the `nhl_skater_rapm` release
#'   tag.
#' @inheritParams load_nhl_goalie_gsax
#' @return A `fastRhockey_data` tibble, one row per skater-season:
#'
#'    |col_name    |types   |description |
#'    |:-----------|:-------|:-----------|
#'    |season      |integer |Season end year. |
#'    |player_id   |integer |The skater's NHL player id. |
#'    |xg_rapm_off |double  |Effect on the skater's own team's expected goals per 60 minutes at 5v5, with teammates and opponents held fixed. Higher is better. |
#'    |xg_rapm_def |double  |Effect on the opponent's expected goals per 60 minutes, with the sign turned round: positive means fewer allowed. |
#'    |xg_rapm     |double  |`xg_rapm_off + xg_rapm_def`. |
#'    |toi_minutes |double  |The skater's 5v5 minutes in the season. |
#'
#' @family NHL Analytics Loaders
#' @export
#' @examplesIf interactive()
#' try(load_nhl_skater_rapm(2024))
load_nhl_skater_rapm <- function(seasons = most_recent_nhl_season(), ...,
                                 dbConnection = NULL, tablename = NULL) {
  .nhl_analytics_loader("nhl_skater_rapm", seasons, missing(seasons), dbConnection, tablename)
}

#' **Load NHL forward line and defense pair ratings from the SportsDataverse data repo**
#'
#' @description Loads a rating for every forward line and defense pair with at
#'   least 20 minutes together at 5v5, sportsdataverse-py's
#'   `nhl_unit_ratings()`, from the `nhl_unit_ratings` release tag.
#' @inheritParams load_nhl_goalie_gsax
#' @return A `fastRhockey_data` tibble, one row per unit, team and season:
#'
#'    |col_name       |types     |description |
#'    |:--------------|:---------|:-----------|
#'    |season         |integer   |Season end year. |
#'    |unit_type      |character |`forward_line` (three forwards) or `defense_pair` (two defensemen). |
#'    |team           |character |Abbreviation of the team the unit played for. |
#'    |unit_ids       |character |The players' NHL ids, sorted and joined with hyphens. |
#'    |unit_players   |character |The players' last names in the order of `unit_ids`, joined with hyphens. |
#'    |toi_minutes    |double    |Minutes the unit was on the ice together at 5v5. |
#'    |on_ice_xgf     |double    |Expected goals for in those minutes. |
#'    |on_ice_xga     |double    |Expected goals against in those minutes. |
#'    |on_ice_xgf_pct |double    |`on_ice_xgf / (on_ice_xgf + on_ice_xga)`, from 0 to 1. |
#'    |summed_rapm    |double    |Sum of the players' `xg_rapm` in [load_nhl_skater_rapm()]. A player without a rating counts as 0. |
#'    |unit_value     |double    |`summed_rapm` pulled toward the average of the team's units of the same type (its forward lines or its defense pairs), more so for units with little ice time. |
#'
#' @family NHL Analytics Loaders
#' @export
#' @examplesIf interactive()
#' try(load_nhl_unit_ratings(2024))
load_nhl_unit_ratings <- function(seasons = most_recent_nhl_season(), ...,
                                  dbConnection = NULL, tablename = NULL) {
  .nhl_analytics_loader("nhl_unit_ratings", seasons, missing(seasons), dbConnection, tablename)
}

#' **Load NHL skater goals and wins above replacement from the SportsDataverse data repo**
#'
#' @description Loads goals and wins above replacement per skater, split by
#'   where they came from, sportsdataverse-py's `nhl_skater_war()`, from the
#'   `nhl_skater_war` release tag.
#' @inheritParams load_nhl_goalie_gsax
#' @return A `fastRhockey_data` tibble, one row per skater-season:
#'
#'    |col_name  |types   |description |
#'    |:---------|:-------|:-----------|
#'    |season    |integer |Season end year. |
#'    |player_id |integer |The skater's NHL player id. |
#'    |ev_off    |double  |Goals above replacement from even-strength offense. Read it with `ev_def`: their sum is more certain than the split. |
#'    |ev_def    |double  |Goals above replacement from even-strength defense. |
#'    |pp        |double  |Goals above replacement on the power play. |
#'    |pk        |double  |Goals above replacement on the penalty kill. |
#'    |pens      |double  |Goals above replacement from penalties drawn less penalties taken. |
#'    |faceoffs  |double  |Goals above replacement from faceoffs. |
#'    |gar       |double  |Goals above replacement, the sum of the six columns before it. |
#'    |war       |double  |Wins above replacement: `gar` divided by goals per win. |
#'
#' @family NHL Analytics Loaders
#' @export
#' @examplesIf interactive()
#' try(load_nhl_skater_war(2024))
load_nhl_skater_war <- function(seasons = most_recent_nhl_season(), ...,
                                dbConnection = NULL, tablename = NULL) {
  .nhl_analytics_loader("nhl_skater_war", seasons, missing(seasons), dbConnection, tablename)
}

#' **Load NHL player projections from the SportsDataverse data repo**
#'
#' @description Loads pregame projections of each player's shots on goal and
#'   points, sportsdataverse-py's `nhl_player_props()`, from the
#'   `nhl_player_props` release tag. No betting line is attached, so `p_over`
#'   and `line` are always `NA`.
#' @inheritParams load_nhl_goalie_gsax
#' @return A `fastRhockey_data` tibble, one row per player, game and statistic:
#'
#'    |col_name  |types     |description |
#'    |:---------|:---------|:-----------|
#'    |season    |integer   |Season end year. |
#'    |game_id   |integer   |NHL game id. |
#'    |player_id |integer   |The player's NHL player id. |
#'    |team      |character |The player's team. |
#'    |opp_team  |character |The opponent. |
#'    |stat      |character |`shots` (shots on goal) or `points`. |
#'    |proj_mean |double    |Projected count, from the player's earlier games, the opponent's defense and the team's expected scoring. |
#'    |proj_sd   |double    |Standard deviation of the projection, `sqrt(proj_mean)` (a Poisson count). |
#'    |p_over    |double    |Probability of going over `line`. Always `NA`. |
#'    |line      |double    |Betting line. Always `NA`. |
#'    |game_date |Date      |Date of the game. |
#'
#' @family NHL Analytics Loaders
#' @export
#' @examplesIf interactive()
#' try(load_nhl_player_props(2024))
load_nhl_player_props <- function(seasons = most_recent_nhl_season(), ...,
                                  dbConnection = NULL, tablename = NULL) {
  .nhl_analytics_loader("nhl_player_props", seasons, missing(seasons), dbConnection, tablename)
}
