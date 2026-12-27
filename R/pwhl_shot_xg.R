# pwhl_shot_xg.R -- the PWHL's own expected-goals model, a port of sportsdataverse-py's pwhl/pwhl_xg_proxy.py: a
# logistic regression on shot coordinates and what the play-by-play says around the shot, fitted when asked for.

.px_plays <- c("faceoff", "shot", "blocked_shot", "hit", "penalty")
.px_last <- c(last_shot = "shot", last_faceoff = "faceoff", last_hit = "hit", last_blocked = "blocked_shot",
              last_penalty = "penalty")
.px_moves <- c(names(.px_last), "time_since_last", "distance_from_last", "last_x", "last_y")
.px_types <- c(is_wrist = "Wrist", is_snap = "Snap", is_slap = "Slap", is_backhand = "Backhand", is_tip = "Tip")
.px_min_shots <- 200 # fewer give a constant rate, or leave a strength without its own recalibration
.px_even <- c("5v5", "4v4", "3v3")

# The columns that describe what happened before each shot, from whole games. The feed repeats a goal in a row of its own,
# so only real plays count as "the play before": otherwise every goal would be preceded by itself.
.px_context <- function(pbp) {
  pbp <- as.data.frame(pbp)
  if (all(.px_moves %in% names(pbp)) ||
        !all(c("game_id", "sec_from_start", "event", "x_coord", "y_coord") %in% names(pbp))) return(pbp)
  play <- pbp$event %in% .px_plays
  if (!any(play & pbp$event != "shot")) return(pbp) # shots alone say nothing about what came before
  if (all(.pwhl_strength_source %in% names(pbp))) pbp <- .pwhl_strength(pbp)$plays
  at <- which(play)
  at <- at[order(.as_num_id(pbp$game_id)[at], as.numeric(pbp$sec_from_start)[at], na.last = FALSE)]
  game <- .as_num_id(pbp$game_id)[at]
  back <- function(v) .lag_within(v[at], game)
  put <- function(v) {
    out <- rep(NA_real_, nrow(pbp))
    out[at] <- v
    out
  }
  event <- back(as.character(pbp$event))
  x <- as.numeric(pbp$x_coord)
  y <- as.numeric(pbp$y_coord)
  sec <- as.numeric(pbp$sec_from_start)
  for (n in names(.px_last)) pbp[[n]] <- put(as.numeric(event %in% .px_last[[n]]))
  wait <- sec[at] - back(sec)
  far <- sqrt((x[at] - back(x))^2 + (y[at] - back(y))^2)
  or <- function(v, none) ifelse(is.na(v), none, v)
  pbp$time_since_last <- put(pmin(pmax(or(wait, 999), 0), 999)) # nothing happened recently
  pbp$distance_from_last <- put(or(far, 200)) # far from anything
  pbp$last_x <- put(or(back(x), 0))
  pbp$last_y <- put(or(back(y), 0))
  pbp
}

# Feet to the net and degrees off its line, the frame's own where it has them.
.px_geometry <- function(shots, call = rlang::caller_env()) {
  own <- c("shot_distance", "shot_angle")
  has <- all(own %in% names(shots))
  if (has && !anyNA(shots$shot_distance) && !anyNA(shots$shot_angle)) return(shots)
  far <- suppressWarnings(max(abs(as.numeric(shots$x_coord)), na.rm = TRUE))
  if (is.finite(far) && far > 115) {
    cli::cli_abort(c("{.field x_coord} reaches {round(far)}, past a rink's 100 feet.",
                     "i" = "These are the feed's raw coordinates: pass {.fn load_pwhl_pbp} rows."), call = call)
  }
  found <- hockeytech_shot_distance_angle(transform(shots, event = "shot"))
  for (c in own) shots[[c]] <- if (has) ifelse(is.na(shots[[c]]), found[[c]], as.numeric(shots[[c]])) else found[[c]]
  shots
}

# The inputs a frame of shots can give, or those of `want` with 0 where it can't.
.px_inputs <- function(shots, want = NULL, call = rlang::caller_env()) {
  f <- .px_geometry(as.data.frame(shots), call = call)
  has <- function(...) all(c(...) %in% names(f))
  out <- list(shot_distance = as.numeric(f$shot_distance), shot_angle = as.numeric(f$shot_angle))
  if (has("game_id", "sec_from_start")) {
    game <- .as_num_id(f$game_id)
    sec <- as.numeric(f$sec_from_start)
    o <- order(game, sec, na.last = FALSE)
    since <- numeric(nrow(f))
    since[o] <- sec[o] - .lag_within(sec[o], game[o])
    out$rebound <- .flag(since >= 0 & since <= 3)
  }
  home <- if (has("team_id", "home_team_id")) .as_num_id(f$team_id) == .as_num_id(f$home_team_id)
  if (!is.null(home)) out$is_home <- .flag(home)
  if (!is.null(home) && has("skaters_home", "skaters_away")) {
    ours <- ifelse(home %in% TRUE, f$skaters_home, f$skaters_away)
    theirs <- ifelse(home %in% TRUE, f$skaters_away, f$skaters_home)
    out$is_pp <- .flag(ours > theirs)
    out$is_sh <- .flag(ours < theirs)
    out$empty_net_for <- .flag(theirs >= 6) # six skaters: their goalie is on the bench
  }
  if (has("event_type")) for (n in names(.px_types)) out[[n]] <- .flag(f$event_type == .px_types[[n]])
  if (has(.px_moves)) out[.px_moves] <- lapply(f[.px_moves], as.numeric)
  bare <- is.na(out$shot_distance)
  if (!is.null(want)) out <- stats::setNames(lapply(want, function(n) out[[n]] %||% numeric(nrow(f))), want)
  x <- vapply(out, function(v) ifelse(is.na(v), 0, v), numeric(nrow(f)))
  list(x = matrix(x, nrow = nrow(f), dimnames = list(NULL, names(out))), bare = bare)
}

.px_strength <- function(x) {
  if (!all(c("is_pp", "is_sh") %in% colnames(x))) return(NULL)
  ifelse(x[, "is_pp"] == 1, "PP", ifelse(x[, "is_sh"] == 1, "SH", "EV"))
}

.px_logit <- function(p) {
  p <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  log(p / (1 - p))
}

# Fit on the shots of `pbp`; `context` is whether it is whole games.
.px_fit <- function(pbp, calibrate = TRUE) {
  constant <- function(rate) list(beta = NULL, features = c("shot_distance", "shot_angle"), rate = rate, calibration = NULL)
  if (NROW(pbp) == 0) return(constant(0))
  shots <- .px_context(pbp)
  shots <- shots[shots$event %in% "shot" & !is.na(shots$x_coord) & !is.na(shots$y_coord), ]
  goal <- as.numeric(shots$goal %in% TRUE)
  if (nrow(shots) < .px_min_shots || length(unique(goal)) < 2) {
    return(constant(if (nrow(shots)) mean(goal) else 0))
  }
  x <- .px_inputs(shots)$x
  beta <- .l2_logistic(x, goal)
  z <- .px_logit(.l2_predict(beta, x))
  strength <- if (calibrate) .px_strength(x)
  calibration <- list()
  for (s in unique(strength)) { # one slope and intercept per strength, on the model's own log odds
    at <- which(strength == s)
    if (length(at) >= .px_min_shots && length(unique(goal[at])) > 1) {
      calibration[[s]] <- .l2_logistic(cbind(z[at]), goal[at])
    }
  }
  list(beta = beta, features = colnames(x), rate = mean(goal), calibration = calibration)
}

.px_predict <- function(model, shots) {
  if (nrow(shots) == 0) return(double())
  if (is.null(model$beta)) return(rep(model$rate, nrow(shots)))
  d <- .px_inputs(shots, model$features)
  p <- .l2_predict(model$beta, d$x)
  z <- .px_logit(p)
  strength <- .px_strength(d$x)
  for (s in names(model$calibration)) {
    at <- which(strength == s)
    if (length(at)) p[at] <- .l2_predict(model$calibration[[s]], cbind(z[at]))
  }
  ifelse(d$bare, model$rate, p)
}

.px_model <- function(model, pbp, call = rlang::caller_env()) {
  if (is.null(model)) return(.px_fit(pbp))
  if (!inherits(model, "pwhl_shot_xg_model")) {
    cli::cli_abort("{.arg xg_model} must come from {.fn pwhl_fit_shot_xg}, or be {.code NULL}.", call = call)
  }
  model
}

# The xG of the `event == "shot"` rows, in their order.
.pwhl_score_shots <- function(pbp, model) {
  shots <- .px_context(pbp)
  .px_predict(model, shots[shots$event %in% "shot", ])
}

#' **PWHL expected goals**
#'
#' @description Expected goals for every PWHL shot on goal, from the league's
#'   own shots: a logistic regression on distance and angle, the shot type, the
#'   strength, rebounds, an empty net and the play before. Ports of
#'   sportsdataverse-py's `pwhl_shot_xg()` and `fit_pwhl_coord_xg()`.
#'
#'   `pwhl_fit_shot_xg()` fits the model and `pwhl_shot_xg()` scores with it. The
#'   NHL's models run about a third low on PWHL shots, so every PWHL function here
#'   scores with this one. Fitted on 2024-25 and scored on 2025-26 (7,438 shots)
#'   it had an AUC of 0.746.
#'
#' @param pbp [load_pwhl_pbp()] output, whole games: what came before a shot is
#'   read from the other plays.
#' @param xg_model A model from `pwhl_fit_shot_xg()`. `NULL` fits one on `pbp`,
#'   whose own goals then shape its `xg`; for a backtest, or for a few games,
#'   pass one fitted on earlier seasons.
#' @param calibrate Give even strength, power plays and short-handed shots a
#'   recalibration of their own, where a strength has 200 shots.
#'
#' @details The coefficients carry scikit-learn's default L2 penalty and are
#'   solved to rounding. sportsdataverse-py's solver stops a little earlier, so
#'   its `xg` differs in about the third decimal.
#'
#'   The skaters are counted from the penalties, the goals that end them and the
#'   goalie changes, not from the feed's strength, which lacks a skater on about
#'   a tenth of the shots. Fewer than 200 shots give a constant rate.
#'
#' @return `pwhl_shot_xg()`: a tibble, one row per shot on goal, in `pbp`'s
#'   order. A penalty shot is its own event in the feed and has no row.
#'
#'    |col_name       |type      |description |
#'    |:--------------|:---------|:-----------|
#'    |game_id        |integer   |The game's id. |
#'    |game_season    |integer   |Calendar year of the game. |
#'    |game_date      |character |Game date. |
#'    |team_id        |integer   |The shooting team's id. |
#'    |player_id      |integer   |The shooter's id. |
#'    |goalie_id      |integer   |The goalie's id. |
#'    |period_of_game |character |Period: `1`, `2`, `3`, `OT1`, ... |
#'    |sec_from_start |integer   |Seconds since the game began. |
#'    |clock          |character |Time on the clock. |
#'    |x_coord        |double    |Shot x, feet. |
#'    |y_coord        |double    |Shot y, feet. |
#'    |shot_distance  |double    |Feet to the net. |
#'    |shot_angle     |double    |Degrees off the line straight out from it. |
#'    |event_type     |character |Shot type. |
#'    |shot_quality   |character |The league's own quality label. |
#'    |power_play     |integer   |1 on the power play, by the feed. |
#'    |short_handed   |character |`1` short-handed, by the feed. |
#'    |empty_net      |character |`1` into an empty net; known for goals only. |
#'    |penalty_shot   |character |`1` for a penalty shot; known for goals only. |
#'    |goal           |logical   |Scored. |
#'    |xg             |double    |Expected goals. |
#'
#'   `pwhl_fit_shot_xg()`: an object of class `pwhl_shot_xg_model` to pass as
#'   `xg_model`: a list of the coefficients (`beta`, the intercept first), the
#'   `features` they go with, the goal `rate` used for a shot without a location,
#'   and the `calibration` of each strength.
#'
#' @seealso [load_pwhl_xg_pbp()] for the published values, scored by one model
#'   for every season.
#' @export
#' @examplesIf interactive()
#' # Downloads two seasons of play-by-play.
#' try({
#'   model <- pwhl_fit_shot_xg(load_pwhl_pbp(2025))
#'   shots <- pwhl_shot_xg(load_pwhl_pbp(2026), xg_model = model)
#'   mean(shots$goal) / mean(shots$xg)
#' })
pwhl_shot_xg <- function(pbp, xg_model = NULL) {
  columns <- c("game_id", "game_season", "game_date", "team_id", "player_id", "goalie_id", "period_of_game",
               "sec_from_start", "clock", "x_coord", "y_coord", "shot_distance", "shot_angle", "event_type",
               "shot_quality", "power_play", "short_handed", "empty_net", "penalty_shot", "goal")
  .need_pwhl(pbp, c(.pwhl_strength_source, setdiff(columns, c("shot_distance", "shot_angle"))))
  model <- .px_model(xg_model, pbp)
  d <- .px_context(pbp)
  # empty nets and penalty shots are flagged on the goal row that follows the scoring shot
  for (c in c("empty_net", "penalty_shot")) d[[c]] <- ifelse(is.na(d[[c]]), .from_goal_row(d, c), d[[c]])
  d <- d[d$event %in% "shot", ]
  xg <- .px_predict(model, d)
  d <- if (nrow(d)) .px_geometry(d) else transform(d, shot_distance = double(), shot_angle = double())
  d <- d[columns]
  whole <- c("game_id", "game_season", "team_id", "player_id", "goalie_id", "sec_from_start", "power_play")
  d[whole] <- lapply(d[whole], .as_int_id)
  text <- c("game_date", "period_of_game", "clock", "event_type", "shot_quality", "short_handed", "empty_net",
            "penalty_shot")
  d[text] <- lapply(d[text], as.character)
  d$xg <- xg
  tibble::as_tibble(d)
}

#' @rdname pwhl_shot_xg
#' @export
pwhl_fit_shot_xg <- function(pbp, calibrate = TRUE) {
  .need_pwhl(pbp, c(.pwhl_strength_source, "x_coord", "y_coord", "event_type", "sec_from_start"))
  structure(.px_fit(pbp, calibrate), class = "pwhl_shot_xg_model")
}
