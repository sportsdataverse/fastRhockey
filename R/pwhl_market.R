# pwhl_market.R -- PWHL team ratings, game forecasts, the live win probability and player props: a port of
# sportsdataverse-py's pwhl_team_ratings.py, pwhl_market.py and pwhl_player_props.py. The solver, the forecast and the
# projection are the NHL functions' with the PWHL's constants, on PWHL inputs.

# The league wrote the team's name without its accent in 2023-24 only; the team id never changed.
.pwhl_one_spelling <- function(frame, columns) {
  for (column in intersect(columns, names(frame))) {
    name <- as.character(frame[[column]]) # a factor has no level for the other spelling
    frame[[column]] <- replace(name, name %in% "Montreal", "Montr\u00e9al")
  }
  frame
}

.pwhl_schedule_sides <- function(schedule, game_info, call = rlang::caller_env()) {
  .need_columns(schedule, c("game_id", "season", "game_type", "home_team_id", "home_team", "away_team_id",
                            "away_team"), "schedule", "Pass {.fn load_pwhl_schedule} output.", call = call)
  .need_columns(game_info, c("game_id", "game_date_iso"), "game_info", "Pass {.fn load_pwhl_game_info} output.",
                call = call)
  s <- .pwhl_one_spelling(as.data.frame(schedule), c("home_team", "away_team"))
  # the schedule's own game_date has no year
  day <- as.Date(substr(as.character(game_info$game_date_iso), 1, 10), optional = TRUE)
  day <- day[match(.as_int_id(s$game_id), .as_int_id(game_info$game_id))]
  side <- function(us, them) {
    data.frame(
      season = as.integer(s$season), game_id = .as_int_id(s$game_id), date = day, regular = s$game_type %in% "regular",
      team_id = .as_int_id(s[[paste0(us, "_team_id")]]), team = as.character(s[[paste0(us, "_team")]]),
      opp_team_id = .as_int_id(s[[paste0(them, "_team_id")]]), opp_team = as.character(s[[paste0(them, "_team")]]),
      is_home = rep(us == "home", nrow(s))
    )
  }
  rbind(side("home", "away"), side("away", "home"))
}

# sdv-py pwhl_team_game_xg_rates(): one row per team and regular-season game, its even-strength expected and real goals
# each way. `sides` holds the games that have plays: one without a shot at even strength counts as 0 to 0.
.pwhl_game_rates <- function(shots, sides, model) {
  xg <- .px_predict(model, shots)
  key <- paste(.as_int_id(shots$game_id), .as_int_id(shots$team_id))
  sums <- rowsum(cbind(xg = xg, goals = as.numeric(shots$goal %in% TRUE)), key)
  sides <- sides[sides$regular, ]
  of <- function(team, column) {
    v <- sums[, column][match(paste(sides$game_id, team), rownames(sums))]
    ifelse(is.na(v), 0, unname(v))
  }
  data.frame(
    season = sides$season, date = sides$date, team = sides$team, opp_team = sides$opp_team, is_home = sides$is_home,
    xgf = of(sides$team_id, "xg"), xga = of(sides$opp_team_id, "xg"), gf = of(sides$team_id, "goals"),
    ga = of(sides$opp_team_id, "goals")
  )
}

#' **PWHL team ratings and game forecasts**
#'
#' @description `pwhl_team_ratings()` gives each team's even-strength expected
#'   goals for and against, adjusted for its opponents and home ice and pulled
#'   toward the league average while it has played few games.
#'   `pwhl_predict_games()` and `pwhl_game_total()` turn two ratings into a
#'   forecast. Ports of sportsdataverse-py's functions of the same names.
#'
#'   Read the forecasts as a start: fitted on one season and scored on the 107
#'   games of the next, they were no more than about one standard error better
#'   than a coin.
#'
#' @param seasons Seasons by the year they end, 2024 or later. Each is rated on
#'   its own.
#' @param as_of_date Use only games before this date, for the ratings and for the
#'   shot model.
#' @param xg_model A model from [pwhl_fit_shot_xg()]. `NULL` fits one: on each
#'   season's own play-by-play, or with `as_of_date` on the distance and angle of
#'   the shots before it.
#' @param pbp,schedule,game_info [load_pwhl_pbp()], [load_pwhl_schedule()] and
#'   [load_pwhl_game_info()] output for those seasons; `NULL` downloads them.
#'
#' @return `pwhl_team_ratings()`: a tibble, one row per season and team, with the
#'   columns of [nhl_team_ratings()]. `net_z` is over all the rows. The 2023-24
#'   schedule spells Montreal without its accent; these functions give it the
#'   accent in every season.
#'   `pwhl_predict_games()` and `pwhl_game_total()`: the columns of
#'   [nhl_predict_games()] and [nhl_game_total()].
#'
#' @seealso [load_pwhl_team_ratings()] and [load_pwhl_game_predictions()] for the
#'   published ones.
#' @export
#' @examplesIf interactive()
#' # Downloads a season of play-by-play and its schedule.
#' try({
#'   ratings <- pwhl_team_ratings(2026)
#'   pwhl_predict_games(
#'     data.frame(game_id = 1L, home_team = ratings$team[1], away_team = ratings$team[2], neutral_site = FALSE),
#'     ratings
#'   )
#' })
pwhl_team_ratings <- function(seasons, as_of_date = NULL, xg_model = NULL, pbp = NULL, schedule = NULL,
                              game_info = NULL) {
  seasons <- sort(unique(as.integer(seasons)))
  cutoff <- if (!is.null(as_of_date)) .as_day(as_of_date, "as_of_date")
  pbp <- as.data.frame(pbp %||% load_pwhl_pbp(seasons))
  sides <- .pwhl_schedule_sides(schedule %||% load_pwhl_schedule(seasons), game_info %||% load_pwhl_game_info(seasons))
  sides <- sides[sides$season %in% seasons, ]
  .need_pwhl(pbp, c(.pwhl_strength_source, "x_coord", "y_coord", "event_type", "sec_from_start"))
  at <- match(.as_int_id(pbp$game_id), sides$game_id)
  pbp <- pbp[!is.na(at), ]
  at <- at[!is.na(at)]
  if (nrow(pbp) == 0) {
    return(.ratings_empty())
  }
  if (!is.null(xg_model)) {
    xg_model <- .px_model(xg_model)
  } else if (!is.null(cutoff)) { # a forecast's shot model must not have seen the games it rates
    before <- (sides$date[at] < cutoff) %in% TRUE
    xg_model <- .px_fit(pbp[before, c("game_id", "event", "goal", "x_coord", "y_coord")])
  }
  const <- .prediction_constants("pwhl")
  out <- lapply(seasons, function(season) {
    mine <- pbp[sides$season[at] == season, ]
    if (nrow(mine) == 0) return(NULL)
    model <- xg_model %||% .px_fit(mine)
    shots <- .px_context(mine)
    even <- !(shots$strength_state_valid %in% TRUE & !shots$strength_state %in% .px_even)
    played <- sides$season == season & sides$game_id %in% .as_int_id(mine$game_id) # the schedule lists games to come
    rates <- .pwhl_game_rates(shots[shots$event %in% "shot" & even, ], sides[played, ], model)
    if (!is.null(cutoff)) rates <- rates[(rates$date < cutoff) %in% TRUE, ]
    if (nrow(rates)) .ratings_from_rates(rates, const, season)
  })
  out <- dplyr::bind_rows(c(list(.ratings_empty()), out))
  spread <- stats::sd(out$adj_xg_net)
  out$net_z <- if (is.na(spread) || spread == 0) rep(0, nrow(out)) else (out$adj_xg_net - mean(out$adj_xg_net)) / spread
  out
}

#' @rdname pwhl_team_ratings
#' @param games,ratings,odds As in [nhl_predict_games()], with
#'   `pwhl_team_ratings()` output for `ratings`.
#' @export
pwhl_predict_games <- function(games, ratings, odds = NULL) {
  games <- .pwhl_one_spelling(games, c("home_team", "away_team"))
  nhl_predict_games(games, .pwhl_one_spelling(ratings, "team"), odds = odds, league = "pwhl")
}

#' @rdname pwhl_team_ratings
#' @export
pwhl_game_total <- function(games, ratings) {
  games <- .pwhl_one_spelling(games, c("home_team", "away_team"))
  nhl_game_total(games, .pwhl_one_spelling(ratings, "team"), league = "pwhl")
}

#' **PWHL live win probability**
#'
#' @description The home side's chance of winning after every play. A port of
#'   sportsdataverse-py's `pwhl_in_game_win_prob()`.
#'
#'   The score is counted from the shots, and the skaters and goalies on the ice
#'   are replayed from the penalties and goalie changes. The model is the NHL's,
#'   unchanged: 187 PWHL games were too few to improve on it, and on 162 later
#'   ones it scored a log loss of 0.514, against 0.674 for the pregame number
#'   alone.
#'
#' @param pbp One game's plays from [pwhl_pbp()] or [load_pwhl_pbp()].
#' @param pregame_home_prob The home side's chance before the game, above 0 and
#'   below 1, such as [pwhl_predict_games()] gives.
#'
#' @return A tibble, one row per row of `pbp`, with `home_win_prob`. A shootout
#'   reads as tied overtime, so its last row is not 1 or 0.
#'
#' @seealso [nhl_in_game_win_prob()].
#' @export
#' @examplesIf interactive()
#' try(tail(pwhl_in_game_win_prob(pwhl_pbp(210), pregame_home_prob = 0.55)))
pwhl_in_game_win_prob <- function(pbp, pregame_home_prob) {
  .need_pwhl(pbp, c(.pwhl_strength_source, "away_team_id"))
  state <- if (nrow(pbp)) .pwhl_game_state(pbp) else {
    data.frame(period = integer(), game_seconds_remaining = integer(), home_score = integer(), away_score = integer(),
               home_skaters = integer(), away_skaters = integer(), home_goalie_in = integer(),
               away_goalie_in = integer())
  }
  nhl_in_game_win_prob(state, pregame_home_prob)
}

#' **PWHL skater shot and point projections**
#'
#' @description What each PWHL skater was expected to do in each game, from
#'   earlier games, the opponent and the expected margin: [nhl_player_props()]
#'   with the PWHL's averages. A port of sportsdataverse-py's
#'   `pwhl_player_props()`.
#'
#' @inheritParams nhl_player_props
#' @param seasons Seasons by the year they end, 2024 or later. With more than
#'   one, a skater's earlier games include those of the seasons before.
#' @param box,schedule,game_info [load_pwhl_skater_box()],
#'   [load_pwhl_schedule()] and [load_pwhl_game_info()] output for those seasons;
#'   `NULL` downloads them. A box row whose game or team is not in `schedule` is
#'   left out.
#' @param ratings [pwhl_team_ratings()] output for the matchups; `NULL` rates the
#'   teams.
#'
#' @return A tibble with the columns of [nhl_player_props()], one row per skater,
#'   game and stat. `team` is the schedule's team name and `season` the ending
#'   year.
#'
#' @export
#' @examplesIf interactive()
#' # Downloads the season's box scores, schedule and play-by-play.
#' try(head(pwhl_player_props(2026, stats = "shots")))
pwhl_player_props <- function(seasons, as_of_date = NULL, stats = c("shots", "points"), box = NULL, ratings = NULL,
                              schedule = NULL, game_info = NULL) {
  seasons <- as.integer(seasons)
  b <- as.data.frame(box %||% load_pwhl_skater_box(seasons))
  .need_columns(b, c("game_id", "team_id", "player_id", "position", "shots", "points"), "box",
                "Pass {.fn load_pwhl_skater_box} output.")
  schedule <- schedule %||% load_pwhl_schedule(seasons)
  game_info <- game_info %||% load_pwhl_game_info(seasons)
  sides <- .pwhl_schedule_sides(schedule, game_info)
  at <- match(paste(.as_int_id(b$game_id), .as_int_id(b$team_id)), paste(sides$game_id, sides$team_id))
  position <- as.character(b$position)
  box <- data.frame(
    game_id = .as_int_id(b$game_id), player_id = .as_int_id(b$player_id), game_date = sides$date[at],
    season = sides$season[at], position = ifelse(position %in% c("LD", "RD"), "D", position),
    team_abbrev = sides$team[at], shots_on_goal = as.integer(b$shots), points = as.integer(b$points)
  )[!is.na(at), ]
  .player_props(box, as_of_date, stats, .prediction_constants("pwhl"), function() {
    if (!is.null(ratings)) return(.pwhl_one_spelling(ratings, "team"))
    pwhl_team_ratings(seasons, as_of_date = as_of_date, schedule = schedule, game_info = game_info)
  })
}
