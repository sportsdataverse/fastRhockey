# nhl_player_props.R -- pregame player projections: a port of sportsdataverse-py's nhl_player_props.py. The priors come
# from the `nhl_xg_models` release (nhl_prediction_constants.json).

.props_empty <- function() {
  tibble::tibble(
    season = integer(), game_id = integer(), player_id = integer(), team = character(), opp_team = character(),
    stat = character(), proj_mean = double(), proj_sd = double(), p_over = double(), line = double()
  )
}

# Running total of `v` over the rows before each one in its group, in row order.
.sum_before <- function(v, group) {
  v <- as.numeric(v)
  v[is.na(v)] <- 0
  stats::ave(v, group, FUN = cumsum) - v
}

#' **NHL skater shot and point projections**
#'
#' @description What each skater was expected to do in each game, shots on goal
#'   and points, from their earlier games, the opponent and the expected margin. A port of sportsdataverse-py's `nhl_player_props()`.
#'
#'   A skater's average over earlier games is pulled toward the average of their
#'   position, strongly at first. It is then scaled by the opponent's
#'   `adj_xga` against the league's, and lowered a little for the favorite.
#'
#' @param seasons Seasons by the year they end (2024 is 2023-24). With more than
#'   one, a skater's earlier games include those of the seasons before.
#' @param as_of_date Project only games before this date, with ratings from
#'   before it.
#' @param stats `"shots"`, `"points"` or both.
#' @param box [load_nhl_skater_boxscores()] output; `NULL` downloads it.
#' @param ratings [nhl_team_ratings()] output for the matchups; `NULL` rates the
#'   teams (a download of the season's play-by-play).
#'
#' @details The skater's own average only ever uses earlier games. The ratings
#'   are one set for every game: with no `as_of_date` they are the whole
#'   season's, which a real forecast would not have had. The opponent's part is
#'   small, but for a backtest pass `ratings` from before the games.
#'
#' @return A tibble, one row per skater, game and stat:
#'
#'    |col_name  |type      |description |
#'    |:---------|:---------|:-----------|
#'    |season    |integer   |Both years, as in the box score (`20252026`). |
#'    |game_id   |integer   |The game's id. |
#'    |player_id |integer   |NHL player id. |
#'    |team      |character |The skater's team. |
#'    |opp_team  |character |The opponent. |
#'    |stat      |character |`shots` or `points`. |
#'    |proj_mean |double    |Projected number. |
#'    |proj_sd   |double    |Its spread, the square root of the mean. |
#'    |p_over    |double    |`NA`: kept for a line, as in sportsdataverse-py. |
#'    |line      |double    |`NA`. |
#'
#'   For a line of 2.5 shots, the chance of the over is
#'   `ppois(2, proj_mean, lower.tail = FALSE)`.
#'
#' @seealso [nhl_goalie_saves()], [load_nhl_skater_boxscores()], and
#'   [load_nhl_player_props()] for the published seasons.
#' @export
#' @examplesIf interactive()
#' # Downloads the season's skater box scores and play-by-play.
#' try(head(nhl_player_props(2026, stats = "shots")))
nhl_player_props <- function(seasons, as_of_date = NULL, stats = c("shots", "points"), box = NULL, ratings = NULL) {
  .player_props(box %||% load_nhl_skater_boxscores(seasons), as_of_date, stats, .prediction_constants(),
                function() ratings %||% nhl_team_ratings(seasons, as_of_date = as_of_date))
}

.player_props <- function(box, as_of_date, stats, const, rate, call = rlang::caller_env()) {
  stat_column <- c(shots = "shots_on_goal", points = "points")
  if (!(is.character(stats) && length(stats) > 0 && all(stats %in% names(stat_column)))) {
    cli::cli_abort("{.arg stats} must be {.val shots}, {.val points} or both.", call = call)
  }
  cutoff <- if (!is.null(as_of_date)) .as_day(as_of_date, "as_of_date", call = call)
  box <- as.data.frame(box)
  .need_columns(box, c("game_id", "season", "game_date", "team_abbrev", "player_id", "position", stat_column[stats]),
                "box", "Pass {.fn load_nhl_skater_boxscores} output.", call = call)
  box$date <- as.Date(as.character(box$game_date))
  box <- box[!is.na(box$position) & box$position != "G", , drop = FALSE]
  if (!is.null(cutoff)) box <- box[!is.na(box$date) & box$date < cutoff, , drop = FALSE]
  if (nrow(box) == 0) {
    return(.props_empty())
  }
  box$game_id <- .as_int_id(box$game_id)
  box$player_id <- .as_int_id(box$player_id)
  box$team <- as.character(box$team_abbrev)
  sides <- unique(box[!is.na(box$team), c("game_id", "team")])
  sides <- merge(sides, sides, by = "game_id", suffixes = c("", "_opp"))
  sides <- sides[sides$team != sides$team_opp, ]
  box$opp_team <- sides$team_opp[match(paste(box$game_id, box$team), paste(sides$game_id, sides$team))]
  box <- box[order(box$player_id, box$date, na.last = FALSE), , drop = FALSE]

  ratings <- rate()
  .need_columns(ratings, c("team", "adj_xgf", "adj_xga"), "ratings", "Pass {.fn nhl_team_ratings} output.", call = call)
  # one rating a team, or with teams rated by season (the PWHL's) the one of the game's season,
  # known by its ending year: the NHL's box scores write both years
  by_season <- "season" %in% names(ratings) && anyDuplicated(ratings$team) > 0
  rated <- if (by_season) .as_int_id(ratings$season) %% 10000L else rep(0L, nrow(ratings))
  of <- if (by_season) .as_int_id(box$season) %% 10000L else rep(0L, nrow(box))
  own <- match(paste(of, box$team), paste(rated, ratings$team))
  opp <- match(paste(of, box$opp_team), paste(rated, ratings$team))
  avg_xga <- tapply(ratings$adj_xga, rated, mean)[as.character(of)]
  matchup <- ifelse(is.na(opp), 1, ratings$adj_xga[opp] / as.numeric(avg_xga))
  margin <- 0.5 * (ratings$adj_xgf[own] + ratings$adj_xga[opp]) - 0.5 * (ratings$adj_xgf[opp] + ratings$adj_xga[own])
  script <- ifelse(is.na(margin), 1, 1 - const$prop_team_volume_slope * margin)
  first <- match(box$player_id, box$player_id)
  position <- ifelse(box$position[first] == "D", "D", "F")
  before <- .sum_before(rep(1, nrow(box)), box$player_id)

  out <- lapply(stats, function(stat) {
    prior <- unname(unlist(const$pos_priors[[stat]])[position])
    kappa <- const$prop_kappa[[stat]]
    mean <- (.sum_before(box[[stat_column[[stat]]]], box$player_id) + kappa * prior) / (before + kappa) *
      matchup * script
    tibble::tibble(
      season = .as_int_id(box$season), game_id = box$game_id, player_id = box$player_id, team = box$team,
      opp_team = box$opp_team, stat = stat, proj_mean = mean, proj_sd = sqrt(pmax(mean, 1e-9)),
      p_over = NA_real_, line = NA_real_
    )
  })
  dplyr::bind_rows(out)
}

.saves_empty <- function() {
  tibble::tibble(
    season = integer(), game_id = integer(), game_date = as.Date(character()), player_id = integer(),
    team = character(), opp_team = character(), is_home = logical(), exp_shots_against = double(),
    exp_save_pct = double(), exp_saves = double(), saves_lo = integer(), saves_hi = integer(), coverage = double()
  )
}

# sdv-py _goalie_rows(): the goalie games played, plus `starters` as games still to play. A game in both keeps only the
# starters, so its own result never reaches its projection.
.goalie_rows <- function(box, starters) {
  rows <- data.frame(
    game_id = .as_int_id(box$game_id), date = as.Date(as.character(box$game_date)),
    team = as.character(box$team_abbrev), is_home = box$home_away == "home", player_id = .as_int_id(box$player_id),
    shots = as.numeric(box$shots_against), saves = as.numeric(box$saves),
    target = if (is.null(starters)) box$starter %in% TRUE else rep(FALSE, nrow(box))
  )
  if (!is.null(starters)) {
    .need_columns(starters, c("game_id", "game_date", "team", "is_home", "player_id"), "starters",
                  call = rlang::caller_env())
    pending <- data.frame(
      game_id = .as_int_id(starters$game_id), date = as.Date(as.character(starters$game_date)),
      team = as.character(starters$team), is_home = as.logical(starters$is_home),
      player_id = .as_int_id(starters$player_id), shots = NA_real_, saves = NA_real_, target = TRUE
    )
    if (any(tapply(pending$team, pending$game_id, function(t) length(unique(t))) != 2)) {
      cli::cli_abort("{.arg starters} must list both teams of every game, one starter each.",
                     call = rlang::caller_env())
    }
    rows <- rbind(rows[!rows$game_id %in% pending$game_id, , drop = FALSE], pending)
  }
  rows$season <- rows$game_id %/% 1000000L * 10001L + 1L
  rows[order(rows$player_id, rows$date), , drop = FALSE]
}

# sdv-py _team_shot_rates(): each team's shots against and for per game before each of its games, pulled toward the
# league's average of the season so far.
.team_shot_rates <- function(rows, const) {
  key <- paste(rows$game_id, rows$team)
  team <- rows[!duplicated(key), c("season", "game_id", "date", "team")]
  known <- !is.na(rows$shots)
  total <- rowsum(ifelse(known, rows$shots, 0), key)
  seen <- rowsum(as.numeric(known), key)
  at <- match(paste(team$game_id, team$team), rownames(total))
  team$sa <- ifelse(seen[at] > 0, total[at], NA)
  pair <- merge(team, team[, c("game_id", "team", "sa")], by = "game_id", suffixes = c("", "_opp"))
  names(pair)[names(pair) == "sa_opp"] <- "sf"
  team <- pair[pair$team != pair$team_opp, , drop = FALSE]
  team$played <- as.numeric(!is.na(team$sa))
  # the league's shots per team and game over the season's earlier days
  day <- paste(team$season, team$date)
  sums <- rowsum(cbind(sa = ifelse(is.na(team$sa), 0, team$sa), n = team$played), day)
  days <- team[!duplicated(day), c("season", "date")]
  days <- cbind(days, sums[match(paste(days$season, days$date), rownames(sums)), , drop = FALSE])
  days <- days[order(days$date), , drop = FALSE]
  k <- const$league_shots_k
  days$league <- (.sum_before(days$sa, days$season) + k * const$avg_shots_against) /
    (.sum_before(days$n, days$season) + k)
  team$league <- days$league[match(day, paste(days$season, days$date))]
  team <- team[order(team$team, team$date), , drop = FALSE]
  own <- paste(team$season, team$team)
  n <- .sum_before(team$played, own)
  rate <- function(v) (.sum_before(v, own) + const$shrink_k * team$league) / (n + const$shrink_k)
  team$sa_rate <- rate(team$sa)
  team$sf_rate <- rate(team$sf)
  team$opp_sf_rate <- team$sf_rate[match(paste(team$game_id, team$team_opp), paste(team$game_id, team$team))]
  team
}

#' **NHL goalie save projections**
#'
#' @description How many saves each starting goalie was expected to make, with a
#'   range. A port of sportsdataverse-py's `nhl_goalie_saves()`.
#'
#'   Expected shots average the team's shots against with the opponent's shots,
#'   over earlier games of the season pulled toward the league's average, then
#'   move for home ice and for goalies being replaced. The save percentage is
#'   the goalie's own over every earlier game in `seasons`, pulled hard toward
#'   the league's. Every row uses only games before its own.
#'
#' @param seasons Seasons by the year they end whose goalie box scores make the
#'   history.
#' @param starters Games still to play, one row per projected starter:
#'   `game_id`, `game_date`, `team`, `is_home` and `player_id`, both teams of
#'   every game. Only these are returned. A game already in the box scores is
#'   projected without its own result, and none of the games listed counts in
#'   another's history: ask for past days one at a time.
#' @param coverage The chance the range should hold, between 0 and 1.
#' @param box [load_nhl_goalie_boxscores()] output; `NULL` downloads it.
#'
#' @return A tibble, one row per starter and game (or per row of `starters`), by
#'   `game_id`, away side first:
#'
#'    |col_name          |type      |description |
#'    |:-----------------|:---------|:-----------|
#'    |season            |integer   |Both years (`20252026`). |
#'    |game_id           |integer   |The game's id. |
#'    |game_date         |Date      |Game date. |
#'    |player_id         |integer   |The goalie's NHL player id. |
#'    |team              |character |The goalie's team. |
#'    |opp_team          |character |The opponent. |
#'    |is_home           |logical   |The goalie's team is at home. |
#'    |exp_shots_against |double    |Expected shots on goal faced. |
#'    |exp_save_pct      |double    |Expected save percentage, 0 to 1. |
#'    |exp_saves         |double    |Expected saves. |
#'    |saves_lo          |integer   |Low end of the range. |
#'    |saves_hi          |integer   |High end. |
#'    |coverage          |double    |The `coverage` asked for. Saves are whole numbers, so the range holds at least that. |
#'
#' @seealso [nhl_player_props()] for skaters.
#' @export
#' @examplesIf interactive()
#' # Downloads the season's goalie box scores.
#' try(tail(nhl_goalie_saves(2026)))
nhl_goalie_saves <- function(seasons, starters = NULL, coverage = 0.8, box = NULL) {
  if (!(is.numeric(coverage) && length(coverage) == 1L && !is.na(coverage) && coverage > 0 && coverage < 1)) {
    cli::cli_abort("{.arg coverage} must be between 0 and 1.")
  }
  box <- as.data.frame(box %||% load_nhl_goalie_boxscores(seasons))
  .need_columns(box, c("game_id", "game_date", "home_away", "team_abbrev", "player_id", "starter", "shots_against",
                       "saves"), "box", "Pass {.fn load_nhl_goalie_boxscores} output.")
  if (if (is.null(starters)) nrow(box) == 0 else NROW(starters) == 0) {
    return(.saves_empty())
  }
  const <- .prediction_constants()
  rows <- .goalie_rows(box, starters)
  shots <- .sum_before(rows$shots, rows$player_id)
  saved <- .sum_before(rows$saves, rows$player_id)
  k <- const$save_pct_kappa
  rows$save_pct <- (saved + k * const$save_pct_prior) / (shots + k)
  rates <- .team_shot_rates(rows, const)
  rows <- rows[rows$target, , drop = FALSE]
  at <- match(paste(rows$game_id, rows$team), paste(rates$game_id, rates$team))
  side <- ifelse(rows$is_home %in% TRUE, -0.5, 0.5) * const$shots_hfa
  faced <- const$starter_shot_share * (0.5 * (rates$sa_rate[at] + rates$opp_sf_rate[at]) + side)
  mean <- faced * rows$save_pct
  tail <- (1 - coverage) / 2
  bound <- function(q) as.integer(ifelse(is.na(mean), NA, stats::qnbinom(q, size = const$shots_nb_size, mu = mean)))
  out <- tibble::tibble(
    season = rows$season, game_id = rows$game_id, game_date = rows$date, player_id = rows$player_id, team = rows$team,
    opp_team = rates$team_opp[at], is_home = rows$is_home, exp_shots_against = faced, exp_save_pct = rows$save_pct,
    exp_saves = mean, saves_lo = bound(tail), saves_hi = bound(1 - tail), coverage = coverage
  )
  out[order(out$game_id, out$is_home), ]
}
