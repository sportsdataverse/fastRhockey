# nhl_shot_value.R -- value columns built on expected goals, a port of sportsdataverse-py's nhl_shot_value.py: flurries,
# score and venue, danger, outcomes, finishing talent and "deserve to win". The fitted numbers are that package's.

.sv_attempts <- c(.shot_unblocked, "BLOCKED_SHOT")
# plays that end a flurry, and rows that are not plays (the puck stays where it was)
.sv_dead <- c("STOP", "FACEOFF", "PENALTY", "PERIOD_START", "PERIOD_END", "GAME_END")
.sv_not_plays <- c("CHANGE", "GOALIE_CHANGE", "DELAYED_PENALTY")
.BLUE_LINE_X <- 25
.AFTERMATH_SECONDS <- 3 # seconds in which the next play still belongs to a shot
.DANGER_CUTS <- c(0.08, 0.20)
.REBOUND_XG <- 0.116 # expected goals of the average rebound shot

# 5v5 weights at a home lead of -3 or worse, -2, ..., 3 or better: both teams' rate over this side's.
.SCORE_VENUE_WEIGHTS <- list(
  attempts = list(home = c(0.880, 0.895, 0.923, 0.975, 1.044, 1.081, 1.105),
                  away = c(1.158, 1.133, 1.091, 1.026, 0.960, 0.931, 0.913)),
  unblocked = list(home = c(0.898, 0.914, 0.935, 0.974, 1.027, 1.062, 1.073),
                   away = c(1.128, 1.103, 1.075, 1.028, 0.975, 0.945, 0.936)),
  xg = list(home = c(0.933, 0.934, 0.943, 0.967, 0.993, 1.011, 1.010),
            away = c(1.077, 1.076, 1.064, 1.036, 1.007, 0.990, 0.990))
)
# Finishing talent by position: expected goals of evidence the average is worth, and the average.
.TALENT_PRIORS <- list(F = c(62, 0.965), D = c(109, 1.010))
.PWHL_TALENT_PRIORS <- list(F = c(32.7, 0.941), D = c(28.5, 0.846))

.sv_chances <- c(paste0("x_", .shot_outcomes), "x_on_goal")
.sv_created <- c("created_xg", "score_venue_adjusted_created_xg", "flurry_score_venue_adjusted_created_xg")
.sv_required <- c(
  "game_id", "event_id", "season", "period", "period_type", "game_seconds", "event_type", "event_team_abbr",
  "home_abbr", "away_abbr", "x_fixed", "home_skaters", "away_skaters", "strength_state", "empty_net",
  "event_player_1_id", "home_goalie_id", "away_goalie_id"
)
.sv_columns <- c(
  "game_id", "event_id", "season", "period", "period_type", "game_seconds", "event_type", "team_abbr",
  "opponent_abbr", "is_home", "shooter_id", "goalie_id", "strength_state", "empty_net", "score_diff", "is_unblocked",
  "is_on_goal", "is_goal", "xg", "danger", "is_rebound", "outcome", "seconds_until_next_event", "flurry_id",
  "flurry_adjusted_xg", "attempt_weight", "unblocked_weight", "score_venue_adjusted_xg",
  "flurry_score_venue_adjusted_xg", .sv_chances, .sv_created, "rebound_xg_generated"
)

# ---- running values within a group, in the frame's order ----

# A function that applies `f(x, first)` to `x` laid out group by group, `first` marking where each group starts.
.within <- function(group) {
  g <- match(group, unique(group))
  o <- order(g, method = "radix")
  first <- !duplicated(g[o])
  function(x, f) {
    out <- x
    out[o] <- f(x[o], first)
    out
  }
}

.run_sum <- function(x, first) { # cumulative count: whole numbers only
  total <- cumsum(x)
  before <- (total - x)[first]
  total - before[cumsum(first)]
}

.run_fill <- function(x, first) { # the last known value
  at <- cummax(ifelse(is.na(x) & !first, 0L, seq_along(x)))
  x[at]
}

.lead_within <- function(x, group) .lag_within(x, group, -1L)

.as_flag <- function(x) !is.na(x) & as.logical(x)

# ---- the plays and the attempts ----

.sv_plays <- function(pbp) {
  p <- as.data.frame(pbp)
  for (c in setdiff(c("reason", "secondary_type"), names(p))) p[[c]] <- rep(NA_character_, nrow(p))
  for (c in setdiff(.sv_chances, names(p))) p[[c]] <- rep(NA_real_, nrow(p))
  p$lone <- .is_penalty_shot(p)
  keep <- !is.na(p$game_id) & !p$period_type %in% "SHOOTOUT"
  p <- p[keep, c(.sv_required, "xg", "reason", .sv_chances, "lone"), drop = FALSE]
  for (c in c("game_id", "event_id", "season", "period", "game_seconds", "home_skaters", "away_skaters",
              "event_player_1_id", "home_goalie_id", "away_goalie_id")) p[[c]] <- .as_int_id(p[[c]])
  for (c in c("xg", "x_fixed", .sv_chances)) p[[c]] <- as.numeric(p[[c]])
  p$half <- paste(p$game_id, p$period)
  # as the rows around it see it, a penalty shot is a whistle, though the feed lists it first
  p$seen_as <- ifelse(p$lone, "PENALTY", as.character(p$event_type))
  p$by_home <- as.character(p$event_team_abbr) == as.character(p$home_abbr)
  p$attack <- ifelse(p$by_home %in% TRUE, 1, -1)
  p$is_play <- !p$event_type %in% .sv_not_plays
  p$row <- seq_len(nrow(p))
  rownames(p) <- NULL
  p
}

# What the next play says happened to the puck after each unblocked shot.
.sv_outcomes <- function(p) {
  changes <- .within(p$game_id)(as.integer(p$event_type %in% "CHANGE"), .run_sum)[p$is_play]
  q <- p[p$is_play, ]
  ahead <- function(x) .lead_within(x, q$half)
  kind <- ahead(q$seen_as)
  wait <- ahead(q$game_seconds) - q$game_seconds
  # the next play with a location; a whistle has none
  x_next <- rev(.within(rev(q$half))(rev(ahead(q$x_fixed)), .run_fill)) * q$attack
  no_change <- (ahead(changes) - changes) == 0
  near <- wait <= .AFTERMATH_SECONDS
  over <- is.na(kind) | kind %in% c("PERIOD_END", "GAME_END")
  outcome <- rep("out_of_zone", nrow(q))
  put <- function(when, label) outcome[when %in% TRUE] <<- label # the first that holds is put last
  put(x_next > .BLUE_LINE_X & no_change, "in_zone")
  put(over | (kind %in% c("STOP", "PENALTY", "FACEOFF") & near), "stopped")
  put(kind == "STOP" & grepl("goalie-stopped|puck-frozen", ahead(q$reason)) & near, "frozen")
  put(kind %in% .shot_unblocked & ahead(as.character(q$event_team_abbr)) == q$event_team_abbr & near, "rebound")
  put(q$lone, "stopped")
  put(q$event_type == "GOAL", "goal")
  shot <- q$event_type %in% .shot_unblocked
  data.frame(row = q$row, outcome = outcome, wait = ifelse(wait >= 0, wait, NA),
             left = ifelse(outcome == "rebound", ahead(q$xg), 0))[shot, ]
}

# Each scored shot's flurry, one team's run of shots with the puck alive and in the zone, and the chance that nothing
# earlier in it had scored. A whistle, a goal, a penalty shot, the other team's shot or another play outside the
# attacking zone ends it; the team's own shot from out there does not.
.sv_flurries <- function(p) {
  q <- p[p$is_play, ]
  shot <- q$event_type %in% .shot_unblocked & !is.na(q$xg)
  run <- .within(q$half)
  side <- run(ifelse(shot, q$attack, NA), .run_fill)
  goal <- run(ifelse(shot, q$event_type == "GOAL", NA), .run_fill)
  last <- .lag_within(side, q$half)
  scored <- .lag_within(goal, q$half)
  gone <- !shot & (q$x_fixed * last < .BLUE_LINE_X) %in% TRUE
  # the other team's shot ends it also without an xG, which it lacks when the feed gives no location
  gone <- gone | (!shot & q$event_type %in% .shot_unblocked & q$attack != last) %in% TRUE
  breaks <- run(as.integer(q$seen_as %in% .sv_dead | gone), .run_sum)
  s <- q[shot, c("row", "half", "attack", "xg")]
  last <- last[shot]
  breaks <- breaks[shot]
  same <- !scored[shot] & last == s$attack & breaks == .lag_within(breaks, s$half)
  s$flurry <- cumsum(!(same %in% TRUE))
  miss <- log1p(-pmin(pmax(s$xg, 0), 1 - 1e-9))
  s$unscored <- exp(stats::ave(miss, s$flurry, FUN = cumsum) - miss)
  s
}

# Seconds since the same team's unblocked shot, when that was the last play.
.sv_since_shot <- function(p) {
  q <- p[p$is_play, ]
  back <- function(x) .lag_within(x, q$half)
  own <- !q$lone & back(q$seen_as) %in% c("SHOT", "MISSED_SHOT") &
    (back(as.character(q$event_team_abbr)) == q$event_team_abbr) %in% TRUE
  data.frame(row = q$row, since = ifelse(own, q$game_seconds - back(q$game_seconds), NA))
}

.sv_weight <- function(kind, five, home, lead) {
  w <- .SCORE_VENUE_WEIGHTS[[kind]]
  at <- pmin(pmax(lead, -3), 3) + 4
  ifelse(five, ifelse(home, w$home[at], w$away[at]), 1)
}

#' **NHL shot values**
#'
#' @description One row per shot attempt with the columns public hockey analysis
#'   builds on expected goals: flurry- and score-adjusted xG, danger, rebounds
#'   and what became of the puck. A port of sportsdataverse-py's
#'   `nhl_shot_value()`; every fitted number is that package's, from its own
#'   play-by-play.
#'
#' @details
#'   * `flurry_adjusted_xg` is the chance that this shot scores *and* nothing
#'     earlier in the same flurry did. Three rebounds in a row can score once, so
#'     their plain xG overstates the sequence.
#'   * `attempt_weight`, `unblocked_weight` and `score_venue_adjusted_xg` correct
#'     5v5 shots for score and venue: trailing teams and home teams shoot more,
#'     whoever they are. Other strengths and empty nets keep a weight of 1.
#'   * `created_xg` credits the player who earns a rebound instead of the one who
#'     taps it in: a rebound shot counts 0, and every shot adds its chance of a
#'     rebound times what the average rebound is worth.
#'
#'   Shootouts are left out. A penalty shot is its own flurry and never a
#'   rebound. A blocked shot has no xG and only the attempt columns.
#'
#' @param pbp A play-by-play frame shaped like [load_nhl_pbp_full()] output, in
#'   file order and whole games. Pass every row, line changes included:
#'   `outcome` reads them.
#' @param xg_scored `TRUE` when `pbp` already carries the shot `xg` to use, such
#'   as the published play-by-play's.
#' @param xg_model `"v1"` scores the shots with [helper_nhl_calculate_xg()],
#'   `"v2"` (what `NULL` means) with [nhl_shot_quality()].
#' @param players [load_nhl_rosters()] rows for the `"v2"` model: the shooters'
#'   positions and shooting sides.
#'
#' @return A tibble, one row per attempt, in file order:
#'
#'    |col_name                       |type      |description |
#'    |:------------------------------|:---------|:-----------|
#'    |game_id                        |integer   |The game's id. |
#'    |event_id                       |integer   |Event id, unique within a game. |
#'    |season                         |integer   |Season, both years (20252026). |
#'    |period                         |integer   |Period number. |
#'    |period_type                    |character |`REGULAR` or `OVERTIME`. |
#'    |game_seconds                   |integer   |Seconds played. |
#'    |event_type                     |character |`SHOT`, `MISSED_SHOT`, `GOAL` or `BLOCKED_SHOT`. |
#'    |team_abbr                      |character |The shooting team. |
#'    |opponent_abbr                  |character |The other team. |
#'    |is_home                        |logical   |The home team shot. |
#'    |shooter_id                     |integer   |The shooter's player id. |
#'    |goalie_id                      |integer   |The goalie in the other net. |
#'    |strength_state                 |character |Skaters, the shooting team's first. |
#'    |empty_net                      |logical   |The net was empty. |
#'    |score_diff                     |integer   |The shooting team's lead before the shot. |
#'    |is_unblocked                   |logical   |Not blocked. |
#'    |is_on_goal                     |logical   |A save or a goal. |
#'    |is_goal                        |logical   |A goal. |
#'    |xg                             |double    |Expected goals; `NA` for a blocked shot. |
#'    |danger                         |character |`low` below 8% xG, `high` from 20%, `medium` between. |
#'    |is_rebound                     |logical   |Within three seconds of the same team's shot, with no play between. |
#'    |outcome                        |character |`goal`, `rebound`, `frozen`, `stopped` (any other whistle within three seconds, or the period ends), `in_zone` (next play in the same end, no line change) or `out_of_zone`. |
#'    |seconds_until_next_event       |integer   |Seconds to the next play or the end of the period. |
#'    |flurry_id                      |integer   |The flurry's number in the frame. |
#'    |flurry_adjusted_xg             |double    |Chance this shot scores and nothing earlier in the flurry did. |
#'    |attempt_weight                 |double    |Score and venue weight of an attempt. |
#'    |unblocked_weight               |double    |Score and venue weight of an unblocked attempt. |
#'    |score_venue_adjusted_xg        |double    |`xg` with its score and venue weight. |
#'    |flurry_score_venue_adjusted_xg |double    |`flurry_adjusted_xg` with that weight. |
#'    |x_rebound to x_on_goal         |double    |[nhl_shot_quality()]'s six outcome chances, `NA` when another model scored the shots. |
#'    |created_xg                     |double    |Expected goals credited to whoever made the chance; `NA` without the outcome chances. |
#'    |score_venue_adjusted_created_xg |double   |`created_xg` with the score and venue weight. |
#'    |flurry_score_venue_adjusted_created_xg |double |The same, flurry-adjusted. |
#'    |rebound_xg_generated           |double    |xG of the rebound the shot left; 0 when it left none. |
#'
#' @seealso [nhl_shot_value_summary()] sums these rows, [nhl_skater_games()] and
#'   [nhl_team_games()] by who was on the ice; [nhl_shooting_talent()] and
#'   [nhl_deserve_to_win()] read them.
#' @export
#' @examplesIf interactive()
#' # Downloads a season of play-by-play.
#' try({
#'   shots <- nhl_shot_value(load_nhl_pbp_full(2026), xg_scored = TRUE)
#'   aggregate(flurry_adjusted_xg ~ team_abbr, shots, sum)
#' })
nhl_shot_value <- function(pbp, xg_scored = FALSE, xg_model = NULL, players = NULL) {
  xg_model <- .impact_shot_model(pbp, xg_scored, xg_model)
  if (NROW(pbp) == 0) {
    return(.shot_value_empty())
  }
  .shot_value(.impact_score_shots(pbp, xg_scored, xg_model, players))
}

.shot_value_empty <- function() {
  out <- stats::setNames(lapply(.sv_columns, function(c) double()), .sv_columns)
  int <- c("game_id", "event_id", "season", "period", "game_seconds", "shooter_id", "goalie_id", "score_diff",
           "seconds_until_next_event", "flurry_id")
  out[int] <- list(integer())
  out[c("period_type", "event_type", "team_abbr", "opponent_abbr", "strength_state", "danger", "outcome")] <-
    list(character())
  out[c("is_home", "empty_net", "is_unblocked", "is_on_goal", "is_goal", "is_rebound")] <- list(logical())
  tibble::as_tibble(out)
}

# The rows of nhl_shot_value() for plays that carry their `xg`.
.shot_value <- function(scored, call = rlang::caller_env()) {
  .need_columns(scored, c(.sv_required, "xg"), "pbp", "Pass a frame shaped like {.fn load_nhl_pbp_full} output.",
                call = call)
  p <- .sv_plays(.gsax_named_goalies(scored))
  goal <- as.integer(p$event_type %in% "GOAL") * as.integer(p$attack)
  p$lead <- .within(p$game_id)(goal, .run_sum) - goal
  s <- p[p$event_type %in% .sv_attempts & !is.na(p$event_team_abbr), ]
  if (nrow(s) == 0) {
    return(.shot_value_empty())
  }
  after <- .sv_outcomes(p)
  flurry <- .sv_flurries(p)
  since <- .sv_since_shot(p)
  after <- after[match(s$row, after$row), ]
  flurry <- flurry[match(s$row, flurry$row), ]
  since <- since$since[match(s$row, since$row)]

  # a block is logged to the blocker's team, so the other team shot; a teammate's block is the shooter's own
  blocked <- s$event_type == "BLOCKED_SHOT"
  home <- s$by_home != (blocked & !s$reason %in% "teammate-blocked")
  at_home <- home %in% TRUE
  pick <- function(mine, theirs) ifelse(at_home, as.character(s[[mine]]), as.character(s[[theirs]]))
  open <- !blocked
  empty_net <- .as_flag(s$empty_net)
  xg <- ifelse(open, s$xg, NA)
  ours <- ifelse(at_home, s$home_skaters, s$away_skaters)
  theirs <- ifelse(at_home, s$away_skaters, s$home_skaters)
  strength <- as.character(s$strength_state)
  # NHL files put the team the event is logged to first, the PWHL's the home team
  backwards <- !is.na(strength) & !is.na(ours) & !is.na(theirs) & strength == paste0(theirs, "v", ours)
  strength[backwards] <- paste0(ours, "v", theirs)[backwards]
  five <- strength %in% "5v5" & !empty_net & !s$lone
  weigh <- function(kind) .sv_weight(kind, five, at_home, s$lead)
  rebound <- (since <= .AFTERMATH_SECONDS) %in% TRUE
  xw <- weigh("xg")
  flurry_xg <- xg * flurry$unscored
  created <- ifelse(open & rebound, 0, xg) + s$x_rebound * .REBOUND_XG

  out <- list(
    game_id = s$game_id, event_id = s$event_id, season = s$season, period = s$period,
    period_type = as.character(s$period_type), game_seconds = s$game_seconds, event_type = as.character(s$event_type),
    team_abbr = pick("home_abbr", "away_abbr"), opponent_abbr = pick("away_abbr", "home_abbr"), is_home = home,
    shooter_id = s$event_player_1_id, goalie_id = ifelse(at_home, s$away_goalie_id, s$home_goalie_id),
    strength_state = strength, empty_net = empty_net, score_diff = ifelse(at_home, s$lead, -s$lead),
    is_unblocked = open, is_on_goal = s$event_type %in% c("SHOT", "GOAL"), is_goal = s$event_type == "GOAL",
    xg = xg,
    danger = ifelse(xg < .DANGER_CUTS[1], "low", ifelse(xg < .DANGER_CUTS[2], "medium", "high")),
    is_rebound = ifelse(open, rebound, NA), outcome = after$outcome,
    seconds_until_next_event = as.integer(after$wait), flurry_id = as.integer(flurry$flurry),
    flurry_adjusted_xg = flurry_xg, attempt_weight = weigh("attempts"),
    unblocked_weight = ifelse(open, weigh("unblocked"), NA), score_venue_adjusted_xg = xg * xw,
    flurry_score_venue_adjusted_xg = flurry_xg * xw
  )
  out[.sv_chances] <- s[.sv_chances]
  out$created_xg <- created
  out$score_venue_adjusted_created_xg <- created * xw
  out$flurry_score_venue_adjusted_created_xg <- created * xw * flurry$unscored
  out$rebound_xg_generated <- after$left
  tibble::as_tibble(out[.sv_columns])
}

# ---- sums ----

# What each shot adds to every column of nhl_shot_value_summary(), in its order. `NA` marks "nothing known", which only
# matters to the outcome chances: they stay missing for a group whose plays carry none.
.shot_parts <- function(shots) {
  is <- function(x) as.integer(x %in% TRUE)
  zero <- function(x) ifelse(is.na(x), 0, x)
  xg <- zero(shots$xg)
  out <- list(
    shot_attempts = rep(1L, nrow(shots)), unblocked_attempts = is(shots$is_unblocked),
    shots_on_goal = is(shots$is_on_goal), goals = is(shots$is_goal), xg = xg,
    flurry_adjusted_xg = zero(shots$flurry_adjusted_xg), score_venue_adjusted_xg = zero(shots$score_venue_adjusted_xg),
    flurry_score_venue_adjusted_xg = zero(shots$flurry_score_venue_adjusted_xg),
    score_venue_adjusted_attempts = zero(shots$attempt_weight),
    score_venue_adjusted_unblocked = zero(shots$unblocked_weight), rebound_shots = is(shots$is_rebound),
    rebound_goals = is(shots$is_rebound & shots$is_goal), rebound_xg = xg * is(shots$is_rebound),
    rebound_xg_generated = zero(shots$rebound_xg_generated)
  )
  for (d in c("low", "medium", "high")) {
    here <- is(shots$danger == d)
    out[[paste0(d, "_danger_shots")]] <- here
    out[[paste0(d, "_danger_xg")]] <- xg * here
    out[[paste0(d, "_danger_goals")]] <- here * is(shots$is_goal)
  }
  ends <- c(rebounds_generated = "rebound", shots_frozen = "frozen", shots_play_stopped = "stopped",
            shots_continued_in_zone = "in_zone", shots_continued_out_of_zone = "out_of_zone")
  for (n in names(ends)) out[[n]] <- is(shots$outcome == ends[[n]])
  out[c(.sv_chances, .sv_created)] <- lapply(shots[c(.sv_chances, .sv_created)], as.numeric)
  out
}

# Those parts summed over the rows `at` of the shots, by the groups `by` (a data frame, one row per element of `at`).
.sum_parts <- function(parts, at, by, prefix = "", only = names(parts)) {
  by <- data.table::as.data.table(by)
  g <- unique(by)
  size <- nrow(g)
  group <- if (size) g[by, on = names(by), which = TRUE] else integer()
  add <- function(v) {
    data.table::data.table(g = group, v = v)[, list(v = sum(v)), keyby = "g"]$v
  }
  out <- as.data.frame(g)
  for (n in only) {
    v <- parts[[n]][at]
    if (n %in% c(.sv_chances, .sv_created)) {
      known <- !is.na(v)
      total <- if (size) add(ifelse(known, v, 0)) else double()
      if (size) total[add(as.integer(known)) == 0] <- NA
    } else {
      total <- if (size) add(v) else v[0]
    }
    out[[paste0(prefix, n)]] <- total
  }
  out
}

#' **Sum NHL shot values by shooter, team, goalie or game**
#'
#' @description Adds up [nhl_shot_value()] rows. A port of sportsdataverse-py's
#'   `nhl_shot_value_summary()`.
#'
#' @param shots [nhl_shot_value()] output. Filter it first for one strength
#'   state or season type.
#' @param by Grouping columns, for example `"shooter_id"`,
#'   `c("season", "team_abbr")` or `"goalie_id"` (the totals are then what the
#'   goalie faced). Rows with an `NA` in the first column are dropped, so
#'   `"goalie_id"` leaves out empty nets.
#'
#' @return A tibble, one row per group, most `xg` first: the `by` columns, the
#'   counts `shot_attempts`, `unblocked_attempts`, `shots_on_goal` and `goals`,
#'   the sums of the xG columns, `score_venue_adjusted_attempts` and
#'   `score_venue_adjusted_unblocked`, `rebound_shots`, `rebound_goals`,
#'   `rebound_xg` and `rebound_xg_generated`, the shots, xG and goals in each
#'   danger band (`low_danger_shots`, ...), how the shots ended
#'   (`rebounds_generated`, `shots_frozen`, `shots_play_stopped`,
#'   `shots_continued_in_zone`, `shots_continued_out_of_zone`), and the sums of
#'   the outcome chances and of the `created_xg` columns, `NA` when the plays
#'   carry none.
#'
#' @export
#' @examplesIf interactive()
#' # Downloads a season of play-by-play.
#' try({
#'   shots <- nhl_shot_value(load_nhl_pbp_full(2026), xg_scored = TRUE)
#'   head(nhl_shot_value_summary(shots, c("season", "shooter_id")))
#' })
nhl_shot_value_summary <- function(shots, by = "shooter_id") {
  .need_columns(shots, .sv_columns, "shots", "Pass {.fn nhl_shot_value} output.")
  missing_keys <- setdiff(by, names(shots))
  if (length(by) == 0 || length(missing_keys) > 0) {
    cli::cli_abort("{.arg by} must name one or more columns of {.arg shots}, not {.val {missing_keys}}.")
  }
  summed <- intersect(by, c("xg", "flurry_adjusted_xg", "score_venue_adjusted_xg", "flurry_score_venue_adjusted_xg",
                            "rebound_xg_generated", .sv_created, .sv_chances))
  if (length(summed) > 0) {
    cli::cli_abort("{.val {summed}} is what gets summed: group by who, where or when instead.")
  }
  at <- which(!is.na(shots[[by[1]]]))
  out <- .sum_parts(.shot_parts(shots), at, as.data.frame(shots)[at, by, drop = FALSE])
  tibble::as_tibble(out[do.call(order, c(list(-out$xg), unname(out[by]), method = "radix")), ])
}

#' **NHL shooting talent**
#'
#' @description Each shooter's goals per expected goal, pulled toward the
#'   average of their position. A port of sportsdataverse-py's
#'   `nhl_shooting_talent()` (`pwhl_shooting_talent()` for the PWHL's own
#'   averages).
#'
#'   Goals are treated as Poisson with mean `talent * xg` and talent as Gamma
#'   around the position average, so `talent = (goals + k) / (xg + k / mean)`,
#'   where `k` is the expected goals of evidence the average is worth (62 for
#'   NHL forwards, 109 for defenders). A season is a fraction of that, so one
#'   hot year moves the number little. On seasons it had not seen, a forward's
#'   own talent predicted their goals better than the average forward's in two of
#'   three; a defender's never did, so read theirs as the average.
#'
#' @param shots [nhl_shot_value()] or [pwhl_shot_value()] output, ideally
#'   several seasons. Empty-net shots are left out.
#' @param positions A frame with `player_id` and `position` or `position_code`,
#'   such as [load_nhl_rosters()]. Goalies are dropped; a player it does not
#'   list, or everyone when `NULL`, uses the forward average.
#' @param priors `list(F = c(k, mean), D = c(k, mean))` to use instead of the
#'   fitted ones.
#'
#' @return A tibble, one row per shooter, best talent first:
#'
#'    |col_name             |type      |description |
#'    |:--------------------|:---------|:-----------|
#'    |shooter_id           |integer   |The shooter's player id. |
#'    |position_group       |character |`F` or `D`. |
#'    |unblocked_attempts   |integer   |Unblocked shots at a goalie. |
#'    |goals                |integer   |Goals. |
#'    |xg                   |double    |Expected goals. |
#'    |goals_above_expected |double    |`goals - xg`. |
#'    |talent               |double    |Goals per expected goal, pulled toward the average. |
#'    |talent_se            |double    |Its standard error. |
#'    |talent_adjusted_xg   |double    |`xg * talent`. |
#'
#' @export
#' @examplesIf interactive()
#' # Downloads three seasons of play-by-play.
#' try({
#'   shots <- nhl_shot_value(load_nhl_pbp_full(2024:2026), xg_scored = TRUE)
#'   head(nhl_shooting_talent(shots, load_nhl_rosters(2024:2026)), 10)
#' })
nhl_shooting_talent <- function(shots, positions = NULL, priors = NULL) {
  .shooting_talent(shots, positions, utils::modifyList(.TALENT_PRIORS, as.list(priors)))
}

.shooting_talent <- function(shots, positions, priors, call = rlang::caller_env()) {
  .need_columns(shots, c("shooter_id", "xg", "empty_net", "is_goal"), "shots", "Pass {.fn nhl_shot_value} output.",
                call = call)
  pos <- if (!is.null(positions)) .skater_positions(positions, arg = "positions", call = call)
  keep <- !is.na(shots$shooter_id) & !is.na(shots$xg) & shots$empty_net %in% FALSE
  id <- .as_int_id(shots$shooter_id[keep])
  sums <- rowsum(cbind(n = rep(1, sum(keep)), goals = as.numeric(shots$is_goal[keep]), xg = shots$xg[keep]), id)
  id <- as.integer(rownames(sums))
  group <- if (is.null(pos)) rep("F", length(id)) else unname(pos[as.character(id)])
  group[is.na(group)] <- "F"
  use <- group != "G"
  sums <- sums[use, , drop = FALSE]
  group <- group[use]
  k <- vapply(priors, `[`, numeric(1), 1L)[group]
  mean <- vapply(priors, `[`, numeric(1), 2L)[group]
  xg <- unname(sums[, "xg"])
  goals <- unname(sums[, "goals"])
  evidence <- unname(xg + k / mean)
  talent <- unname((goals + k) / evidence)
  out <- tibble::tibble(
    shooter_id = id[use], position_group = group, unblocked_attempts = as.integer(sums[, "n"]),
    goals = as.integer(goals), xg = xg, goals_above_expected = goals - xg, talent = talent,
    talent_se = unname(sqrt(goals + k) / evidence), talent_adjusted_xg = xg * talent
  )
  out[order(-out$talent, out$shooter_id), ]
}

#' **Deserve to win**
#'
#' @description How often each team would win a game if its shots were taken
#'   again. A port of sportsdataverse-py's `nhl_deserve_to_win()`.
#'
#'   Each flurry scores at most once, with the chance that any of its shots goes
#'   in, and a team's goals are the sum of those independent draws, so the score
#'   distribution is computed exactly, not simulated. Only regulation shots at a
#'   goalie count: empty-net and overtime shots depend on the score, not the
#'   other way round.
#'
#'   It describes the shots, not the future: over 2025-26 and 2026-27 to date the
#'   team above 50% won about 57% of games, because goaltending and trailing
#'   teams' extra shots are not in it.
#'
#' @param shots [nhl_shot_value()] or [pwhl_shot_value()] output, whole games.
#'
#' @return A tibble, one row per game with a shot, in the order they appear:
#'
#'    |col_name                |type      |description |
#'    |:-----------------------|:---------|:-----------|
#'    |game_id                 |integer   |The game's id. |
#'    |home_abbr               |character |The home team. |
#'    |away_abbr               |character |The visiting team. |
#'    |home_xg                 |double    |The home team's expected goals on those shots. |
#'    |away_xg                 |double    |The visitors'. |
#'    |home_flurry_adjusted_xg |double    |The home team's, flurry-adjusted. |
#'    |away_flurry_adjusted_xg |double    |The visitors'. |
#'    |home_goals              |integer   |Goals the home team scored, all of them. |
#'    |away_goals              |integer   |The visitors'. |
#'    |home_win_prob           |double    |Chance the home team leads after regulation. |
#'    |tie_prob                |double    |Chance of a tie. |
#'    |away_win_prob           |double    |Chance the visitors lead. |
#'    |home_deserve_to_win     |double    |`home_win_prob` and half of `tie_prob`. |
#'
#' @export
#' @examplesIf interactive()
#' # Downloads a season of play-by-play.
#' try({
#'   shots <- nhl_shot_value(load_nhl_pbp_full(2026), xg_scored = TRUE)
#'   nhl_deserve_to_win(shots)
#' })
nhl_deserve_to_win <- function(shots) {
  .need_columns(shots, c("game_id", "team_abbr", "opponent_abbr", "is_home", "xg", "flurry_adjusted_xg", "flurry_id",
                         "is_goal", "empty_net", "period"), "shots", "Pass {.fn nhl_shot_value} output.")
  use <- !is.na(shots$xg) & shots$empty_net %in% FALSE & shots$period %in% 1:3
  games <- lapply(split(seq_len(nrow(shots)), factor(shots$game_id, unique(shots$game_id))), function(rows) {
    side <- function(home) {
      mine <- rows[shots$is_home[rows] %in% home]
      q <- mine[use[mine]]
      missed <- tapply(1 - shots$xg[q], factor(shots$flurry_id[q], unique(shots$flurry_id[q])), prod)
      dist <- 1
      for (c in 1 - as.numeric(missed)) dist <- c(dist * (1 - c), 0) + c(0, dist * c)
      list(dist = dist, xg = sum(shots$xg[q]), flurry = sum(shots$flurry_adjusted_xg[q]),
           goals = sum(shots$is_goal[mine]))
    }
    h <- side(TRUE)
    a <- side(FALSE)
    joint <- outer(h$dist, a$dist)
    win <- sum(joint[row(joint) > col(joint)])
    tie <- sum(joint[row(joint) == col(joint)])
    first <- rows[1]
    teams <- c(shots$team_abbr[first], shots$opponent_abbr[first])
    if (!shots$is_home[first] %in% TRUE) teams <- rev(teams)
    list(
      game_id = .as_int_id(shots$game_id[first]), home_abbr = teams[1], away_abbr = teams[2], home_xg = h$xg,
      away_xg = a$xg, home_flurry_adjusted_xg = h$flurry, away_flurry_adjusted_xg = a$flurry,
      home_goals = as.integer(h$goals), away_goals = as.integer(a$goals), home_win_prob = win, tie_prob = tie,
      away_win_prob = sum(joint[row(joint) < col(joint)]), home_deserve_to_win = win + tie / 2
    )
  })
  if (length(games) == 0) {
    dbl <- double()
    return(tibble::tibble(
      game_id = integer(), home_abbr = character(), away_abbr = character(), home_xg = dbl, away_xg = dbl,
      home_flurry_adjusted_xg = dbl, away_flurry_adjusted_xg = dbl, home_goals = integer(), away_goals = integer(),
      home_win_prob = dbl, tie_prob = dbl, away_win_prob = dbl, home_deserve_to_win = dbl
    ))
  }
  dplyr::bind_rows(games)
}
