#' @name pwhl_analytics_loaders
#' @aliases pwhl_analytics_loaders
#' @title **PWHL Analytics Loaders Overview**
#' @description
#' Loaders for the PWHL analytics that sportsdataverse-py computes and
#' `fastRhockey-pwhl-data` publishes to `sportsdataverse/sportsdataverse-data`,
#' one release tag per analytic, named after the sportsdataverse-py function.
#' Each season is `{tag}_{season}.{rds,csv,parquet}` (`season` is the end
#' year), and `{tag}_manifest.json` records the sportsdataverse-py commit, the
#' producer commit and each file's sha256. The loaders read the `.rds` files
#' through the same helper as [load_pwhl_pbp()].
#'
#' @details
#'
#' ## **Loader catalog**
#'
#' | Function | Release tag | One row per | sportsdataverse-py |
#' |---|---|---|---|
#' | [load_pwhl_special_teams_value()] | `pwhl_special_teams_value` | skater-season | `pwhl_special_teams_value()` |
#' | [load_pwhl_team_ratings()]        | `pwhl_team_ratings`        | team and game date (as of that date) | `pwhl_team_ratings()` |
#' | [load_pwhl_game_predictions()]    | `pwhl_game_predictions`    | game (pregame) | `pwhl_predict_games()` |
#' | [load_pwhl_upcoming_predictions()] | `pwhl_upcoming_predictions` | game still to be played | `pwhl_upcoming_predictions()` |
#'
#' The pregame tables are as of each game date: the ratings for date `d` use
#' only games before `d`, and that date's predictions use only those ratings.
#' A season's first game date has no ratings, so its games have no
#' prediction rows. The upcoming forecasts use the ratings of the day the file
#' was built. The PWHL has no xG model of its own: its ratings rest on
#' sportsdataverse-py's on-demand PWHL shot-quality fit.
#'
#' @keywords PWHL Loaders
#' @family PWHL Analytics Loaders
NULL

.pwhl_analytics_loader <- function(tag, seasons, default, dbConnection, tablename, first = 2024) {
  .pwhl_release_loader(seasons, default = default, first = first,
    release_tag = tag, file_prefix = tag,
    dbConnection = dbConnection, tablename = tablename
  )
}

#' **Load PWHL special-teams value from the SportsDataverse data repo**
#'
#' @description Loads season-level power-play and penalty-kill value per
#'   skater, sportsdataverse-py's `pwhl_special_teams_value()` over the
#'   season's [load_pwhl_pbp()] and [load_pwhl_shifts()], from the
#'   `pwhl_special_teams_value` release tag.
#' @param seasons A vector of 4-digit season-ending years (2024 onward), or
#'   `TRUE` for every published season.
#' @param ... Not used; kept so the signature matches the other `load_*`
#'   functions. The database write always appends.
#' @param dbConnection A `DBIConnection` object, as returned by [DBI::dbConnect()]
#' @param tablename The name of the data table within the database
#' @return A `fastRhockey_data` tibble, one row per skater-season:
#'
#'    |col_name       |types   |description |
#'    |:--------------|:-------|:-----------|
#'    |season         |integer |Season end year. |
#'    |player_id      |integer |The skater's HockeyTech player id. |
#'    |pp_toi_minutes |double  |The skater's own power-play time on ice, in minutes. |
#'    |pk_toi_minutes |double  |The skater's own penalty-kill time on ice, in minutes. |
#'    |pp_value       |double  |Power-play goals above the league rate. Each skater carries an equal share of the unit's value (a fifth on a 5v4), so a unit's skaters sum to it. |
#'    |pk_value       |double  |Penalty-kill value against the league rate, shared the same way. |
#'
#' @family PWHL Analytics Loaders
#' @export
#' @examplesIf interactive()
#' try(load_pwhl_special_teams_value(2025))
load_pwhl_special_teams_value <- function(seasons = most_recent_pwhl_season(), ...,
                                          dbConnection = NULL, tablename = NULL) {
  .pwhl_analytics_loader("pwhl_special_teams_value", seasons, missing(seasons), dbConnection, tablename)
}

#' **Load PWHL as-of team ratings from the SportsDataverse data repo**
#'
#' @description Loads the opponent-adjusted, shrunk team ratings each team
#'   carried into each game date, sportsdataverse-py's
#'   `pwhl_team_ratings(season, as_of_date = d)` for every game date `d`, from
#'   the `pwhl_team_ratings` release tag. A row for date `d` uses only games
#'   played before `d`.
#' @inheritParams load_pwhl_special_teams_value
#' @return A `fastRhockey_data` tibble, one row per team and game date:
#'
#'    |col_name   |types     |description |
#'    |:----------|:---------|:-----------|
#'    |season     |integer   |Season end year. |
#'    |as_of_date |Date      |The game date the ratings are for (games before it only). |
#'    |team       |character |Team name, spelled the same in every season (the 2024 schedule leaves out Montreal's accent). |
#'    |adj_xgf    |double    |Opponent-adjusted xG for per game, shrunk toward the league mean by games played. |
#'    |adj_xga    |double    |Opponent-adjusted xG against per game, shrunk the same way. |
#'    |adj_xg_net |double    |`adj_xgf - adj_xga`. |
#'    |adj_gf     |double    |The same adjustment on goals for. |
#'    |adj_ga     |double    |The same adjustment on goals against. |
#'    |games      |integer   |Games played before `as_of_date`. |
#'    |off_rank   |integer   |Rank by `adj_xgf`, 1 = most. |
#'    |def_rank   |integer   |Rank by `adj_xga`, 1 = fewest. |
#'    |net_rank   |integer   |Rank by `adj_xg_net`, 1 = best. |
#'    |net_z      |double    |`adj_xg_net` standardized across the teams on that date (0 while every team's ratings are equal, early in a season). |
#'
#' @family PWHL Analytics Loaders
#' @export
#' @examplesIf interactive()
#' try(load_pwhl_team_ratings(2025))
load_pwhl_team_ratings <- function(seasons = most_recent_pwhl_season(), ...,
                                   dbConnection = NULL, tablename = NULL) {
  .pwhl_analytics_loader("pwhl_team_ratings", seasons, missing(seasons), dbConnection, tablename)
}

#' **Load PWHL pregame game predictions from the SportsDataverse data repo**
#'
#' @description Loads pregame margin, win-probability and total predictions
#'   per game, sportsdataverse-py's `pwhl_predict_games()` on each game
#'   date's [load_pwhl_team_ratings()] snapshot, from the
#'   `pwhl_game_predictions` release tag. A season's first game date has no
#'   ratings, so its games have no row. A later game whose home or away team
#'   has not played yet has a row with `NA` predictions. Only played games are
#'   in the table; [load_pwhl_upcoming_predictions()] has the ones still to
#'   come. The win chances run from about 48% to 61%, so they say
#'   little beyond home ice.
#' @inheritParams load_pwhl_special_teams_value
#' @return A `fastRhockey_data` tibble, one row per game:
#'
#'    |col_name           |types     |description |
#'    |:------------------|:---------|:-----------|
#'    |season             |integer   |Season end year. |
#'    |game_id            |integer   |HockeyTech game id. |
#'    |game_date          |Date      |Game date. |
#'    |as_of_date         |Date      |Date of the ratings snapshot used (the game date). |
#'    |home_team          |character |Home team name. |
#'    |away_team          |character |Away team name. |
#'    |neutral_site       |logical   |Always `FALSE`: the build passes no neutral-site flag. |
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
#' @family PWHL Analytics Loaders
#' @export
#' @examplesIf interactive()
#' try(load_pwhl_game_predictions(2025))
load_pwhl_game_predictions <- function(seasons = most_recent_pwhl_season(), ...,
                                       dbConnection = NULL, tablename = NULL) {
  .pwhl_analytics_loader("pwhl_game_predictions", seasons, missing(seasons), dbConnection, tablename)
}

#' **Load forecasts of upcoming PWHL games from the SportsDataverse data repo**
#'
#' @description Loads the forecasts of the season's games still to be played,
#'   sportsdataverse-py's `pwhl_upcoming_predictions()`, from the
#'   `pwhl_upcoming_predictions` release tag. The file is built again after
#'   each daily PWHL build, and every game in it uses the ratings of that day
#'   (`as_of_date`), however far off it is. A game that has been played leaves
#'   the table and is then in [load_pwhl_game_predictions()]. A game of a team
#'   that has not played yet this season has `NA` predictions. When the season
#'   is over the table has no rows. Only the current file is kept, so read
#'   `as_of_date` to see how fresh it is.
#' @inheritParams load_pwhl_special_teams_value
#' @param seasons A vector of 4-digit season-ending years (2027 onward), or
#'   `TRUE` for every published season.
#' @return A `fastRhockey_data` tibble, one row per game still to be played:
#'
#'    |col_name           |types     |description |
#'    |:------------------|:---------|:-----------|
#'    |season             |integer   |Season end year. |
#'    |game_id            |integer   |HockeyTech game id. |
#'    |game_date          |Date      |Game date. |
#'    |as_of_date         |Date      |The day the file was built: the forecast uses only games before it. |
#'    |home_team          |character |Home team name. |
#'    |away_team          |character |Away team name. |
#'    |neutral_site       |logical   |Always `FALSE`: the league does not mark neutral-site games. |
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
#' @family PWHL Analytics Loaders
#' @export
#' @examplesIf interactive()
#' try(load_pwhl_upcoming_predictions())
load_pwhl_upcoming_predictions <- function(seasons = most_recent_pwhl_season(), ...,
                                           dbConnection = NULL, tablename = NULL) {
  .pwhl_analytics_loader("pwhl_upcoming_predictions", seasons, missing(seasons), dbConnection, tablename,
                         first = 2027)
}
