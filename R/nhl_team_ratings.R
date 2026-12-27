# nhl_team_ratings.R -- opponent-adjusted team ratings, a port of sportsdataverse-py's nhl_team_ratings.py. The home
# edge, the league averages and the shrinkage come from the `nhl_xg_models` release (nhl_prediction_constants.json).

.prediction_constants <- function(league = "nhl", call = rlang::caller_env()) {
  if (!(is.character(league) && length(league) == 1L && league %in% c("nhl", "pwhl"))) {
    cli::cli_abort("{.arg league} must be {.val nhl} or {.val pwhl}.", call = call)
  }
  .nhl_model_constants("nhl_prediction_constants.json")[["constants"]][[league]]
}

.ratings_empty <- function(history = FALSE) {
  tibble::as_tibble(c(
    list(season = integer()), if (history) list(as_of_date = as.Date(character())),
    list(team = character(), adj_xgf = double(), adj_xga = double(), adj_xg_net = double(), adj_gf = double(),
         adj_ga = double(), games = integer(), off_rank = integer(), def_rank = integer(), net_rank = integer(),
         net_z = double())
  ))
}

.as_day <- function(x, arg, call = rlang::caller_env()) {
  day <- tryCatch(as.Date(x), error = function(e) as.Date(NA))
  if (length(day) == 0 || anyNA(day)) {
    cli::cli_abort("{.arg {arg}} must be a date or {.val YYYY-MM-DD}.", call = call)
  }
  day
}

# sdv-py _season_game_rates() + team_game_xg_rates(): one row per team and played regular-season game, home rows then
# away rows, with its 5-on-5 xG and goals each way. A scheduled game with no plays is left out.
.team_game_rates <- function(pbp, schedule, seasons) {
  .need_columns(schedule, c("game_id", "game_type", "game_date", "season", "home_team_abbr", "away_team_abbr"),
                "schedule", "Pass {.fn load_nhl_schedule} output.")
  .need_columns(pbp, c("game_id", "event_type", "event_team_abbr", "home_skaters", "away_skaters", "home_goalie_in",
                       "away_goalie_in", "xg"), "pbp", "Pass {.fn load_nhl_pbp_full} output.")
  gid <- .as_num_id(pbp$game_id)
  s <- as.data.frame(schedule)
  s <- s[s$game_type %in% "R" & .as_num_id(s$season) %in% seasons & .as_num_id(s$game_id) %in% gid, , drop = FALSE]
  full <- pbp$home_skaters %in% 5 & pbp$away_skaters %in% 5 & pbp$home_goalie_in %in% 1 & pbp$away_goalie_in %in% 1
  shot <- !is.na(gid) & !is.na(pbp$xg) & full
  key <- paste(gid, pbp$event_team_abbr)
  xg <- rowsum(as.numeric(pbp$xg[shot]), key[shot])
  goals <- table(key[shot & pbp$event_type %in% "GOAL"])
  games <- .as_num_id(s$game_id)
  home <- as.character(s$home_team_abbr)
  away <- as.character(s$away_team_abbr)
  of <- function(totals, team) {
    v <- as.numeric(totals)[match(paste(c(games, games), team), rownames(totals))]
    ifelse(is.na(v), 0, v)
  }
  team <- c(home, away)
  opp <- c(away, home)
  data.frame(
    season = rep(.as_int_id(s$season), 2), date = rep(as.Date(as.character(s$game_date)), 2), team = team,
    opp_team = opp, is_home = rep(c(TRUE, FALSE), each = nrow(s)),
    xgf = of(xg, team), xga = of(xg, opp), gf = of(goals, team), ga = of(goals, opp)
  )
}

# A group number per team, the same for all teams a chain of games ties together. A season is one group after its first
# days, except 2012-13 (conferences never met) and 2020-21 (nor did divisions).
.linked_groups <- function(team, opponent, n) {
  group <- seq_len(n)
  repeat {
    met <- tapply(c(group[opponent], group[team]), factor(c(team, opponent), seq_len(n)), min)
    smallest <- pmin(group, as.integer(met), na.rm = TRUE)
    if (identical(smallest, group)) return(group)
    group <- smallest
  }
}

# sdv-py adjust_rate_opponent(): each team's rate for and against, corrected for who it played and where, centered on
# `avg` within each group of teams that games tie together, then pulled toward it as if it had `shrink_k` more games.
# Each pass moves half way to the new estimate: with full steps two teams that have only met each other, or most of a
# season's first week, swap between two answers and never settle.
.adjust_rates <- function(rates, for_col, against_col, hfa, avg, shrink_k) {
  teams <- sort(unique(rates$team), method = "radix")
  n <- length(teams)
  t <- match(rates$team, teams)
  o <- match(rates$opp_team, teams)
  games <- tabulate(t, nbins = n)
  side <- ifelse(rates$is_home, hfa / 2, -hfa / 2)
  group <- .linked_groups(t, o, n)[t]
  level <- stats::ave((rates[[for_col]] + rates[[against_col]]) / 2, group) - avg
  ours <- rates[[for_col]] - level - side + avg
  theirs <- rates[[against_col]] - level + side + avg
  mean_of <- function(v) rowsum(v, t)[, 1] / games
  off <- def <- rep(avg, n)
  for (i in seq_len(5000)) {
    new_off <- mean_of(ours - def[o])
    new_def <- mean_of(theirs - off[o])
    moved <- max(abs(new_off - off), abs(new_def - def))
    off <- (off + new_off) / 2
    def <- (def + new_def) / 2
    if (moved < 1e-4) break
  }
  shrink <- function(v) unname((games * v + shrink_k * avg) / (games + shrink_k))
  data.frame(team = teams, adj_for = shrink(off), adj_against = shrink(def), games = games)
}

.ratings_from_rates <- function(rates, const, season = rates$season[1]) {
  xg <- .adjust_rates(rates, "xgf", "xga", const$hfa, const$avg_xgf, const$shrink_k)
  goals <- .adjust_rates(rates, "gf", "ga", const$hfa, const$avg_total_goals / 2, const$shrink_k)
  net <- xg$adj_for - xg$adj_against
  spread <- stats::sd(net)
  place <- function(v) as.integer(rank(v, ties.method = "first"))
  tibble::tibble(
    season = rep(season, nrow(xg)), team = xg$team, adj_xgf = xg$adj_for, adj_xga = xg$adj_against,
    adj_xg_net = net, adj_gf = goals$adj_for, adj_ga = goals$adj_against, games = xg$games,
    off_rank = place(-xg$adj_for), def_rank = place(xg$adj_against), net_rank = place(-net),
    net_z = if (is.na(spread) || spread == 0) 0 else (net - mean(net)) / spread
  )
}

#' **NHL team ratings**
#'
#' @description Each team's expected goals for and against at 5-on-5, adjusted
#'   for its opponents and home ice and pulled toward the league average while
#'   it has played few games. A port of sportsdataverse-py's `nhl_team_ratings()`
#'   and `nhl_team_ratings_history()`.
#'
#'   `nhl_team_ratings()` gives one set of ratings, from all the games or only
#'   those before `as_of_date`. `nhl_team_ratings_history()` gives the ratings
#'   every team carried into each game day, from one download.
#'
#' @param seasons Seasons by the year they end (2024 is 2023-24). Several
#'   seasons are pooled into one set of ratings by `nhl_team_ratings()`, labeled
#'   with the first that has games; `nhl_team_ratings_history()` rates each on
#'   its own.
#' @param as_of_date Use only games before this date.
#' @param as_of_dates The days to rate. `NULL` is every scheduled game day up to
#'   the first one after the last game played.
#' @param pbp,schedule [load_nhl_pbp_full()] and [load_nhl_schedule()] frames of
#'   those seasons; `NULL` downloads them. Only played regular-season games
#'   count, and the shots' own `xg` is used as it is.
#'
#' @return A tibble, one row per team, by `team`. The history adds `as_of_date`
#'   after `season`; a day with no game before it has no rows.
#'
#'    |col_name   |type      |description |
#'    |:----------|:---------|:-----------|
#'    |season     |integer   |Season end year. |
#'    |team       |character |Team abbreviation. |
#'    |adj_xgf    |double    |Adjusted 5-on-5 expected goals for, per game. |
#'    |adj_xga    |double    |Adjusted 5-on-5 expected goals against, per game. |
#'    |adj_xg_net |double    |`adj_xgf - adj_xga`. |
#'    |adj_gf     |double    |The same for real goals scored. |
#'    |adj_ga     |double    |The same for real goals allowed. |
#'    |games      |integer   |Games rated. |
#'    |off_rank   |integer   |Rank by `adj_xgf`, 1 the highest. |
#'    |def_rank   |integer   |Rank by `adj_xga`, 1 the lowest. |
#'    |net_rank   |integer   |Rank by `adj_xg_net`. |
#'    |net_z      |double    |`adj_xg_net` in standard deviations from the mean. |
#'
#' @seealso [nhl_predict_games()], which turns two ratings into a forecast, and
#'   [load_nhl_team_ratings()] for the published history.
#' @export
#' @examplesIf interactive()
#' # Downloads a season of play-by-play and its schedule.
#' try({
#'   pbp <- load_nhl_pbp_full(2026)
#'   schedule <- load_nhl_schedule(2026)
#'   nhl_team_ratings(2026, as_of_date = "2026-01-01", pbp = pbp, schedule = schedule)
#'   nhl_team_ratings_history(2026, pbp = pbp, schedule = schedule)
#' })
nhl_team_ratings <- function(seasons, as_of_date = NULL, pbp = NULL, schedule = NULL) {
  seasons <- as.integer(seasons)
  cutoff <- if (!is.null(as_of_date)) .as_day(as_of_date, "as_of_date")
  rates <- .team_game_rates(pbp %||% load_nhl_pbp_full(seasons), schedule %||% load_nhl_schedule(seasons), seasons)
  if (!is.null(cutoff)) rates <- rates[!is.na(rates$date) & rates$date < cutoff, ]
  if (nrow(rates) == 0) {
    return(.ratings_empty())
  }
  .ratings_from_rates(rates, .prediction_constants(), intersect(seasons, rates$season)[1])
}

#' @rdname nhl_team_ratings
#' @export
nhl_team_ratings_history <- function(seasons, as_of_dates = NULL, pbp = NULL, schedule = NULL) {
  days <- if (!is.null(as_of_dates)) sort(unique(.as_day(as_of_dates, "as_of_dates")))
  out <- lapply(sort(unique(as.integer(seasons))), function(season) {
    sched <- schedule %||% load_nhl_schedule(season)
    rates <- .team_game_rates(pbp %||% load_nhl_pbp_full(season), sched, season)
    if (nrow(rates) == 0) return(NULL)
    if (is.null(days)) {
      on <- sort(unique(as.Date(as.character(sched$game_date[sched$game_type %in% "R" &
                                                               .as_num_id(sched$season) %in% season]))))
      last <- max(rates$date, na.rm = TRUE)
      days <- c(on[on <= last], utils::head(on[on > last], 1))
    }
    const <- .prediction_constants()
    lapply(seq_along(days), function(i) {
      before <- rates[!is.na(rates$date) & rates$date < days[i], ]
      if (nrow(before) == 0) return(NULL)
      r <- .ratings_from_rates(before, const)
      tibble::add_column(r, as_of_date = days[i], .after = "season")
    })
  })
  dplyr::bind_rows(c(list(.ratings_empty(TRUE)), unlist(out, recursive = FALSE)))
}
