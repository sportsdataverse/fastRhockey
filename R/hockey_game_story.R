#' **How the winner won it: an NHL or PWHL game story in goals**
#'
#' @description
#' Turns the play-by-play, schedule and skater box scores of one or many games
#' into six tidy frames that explain the result: the winner's edges in goals,
#' the play that swung the game, the score by period, each side's longest
#' unanswered run and each side's points leader. `nhl_pbp_game_story()` reads
#' NHL games and `pwhl_game_story()` PWHL games. They return the same frames,
#' column for column, as sportsdataverse-py's `nhl_game_story()` and
#' `pwhl_game_story()` (the play id is character here), and a parity test
#' replays those functions' output on real games.
#'
#' `nhl_pbp_game_story()` is not [nhl_game_story()], which fetches the NHL
#' web service's own game-story recap for one game id.
#'
#' **Accounting** edges count every goal once, so the winner's less the
#' loser's add up to the margin exactly: `even_strength_goals`,
#' `power_play_goals`, `short_handed_goals`, `empty_net_goals`,
#' `penalty_shot_goals` and `shootout` (1 for the shootout winner: the goal
#' the official final credits it and no play carries). In the NHL a goal's
#' situation comes from the skaters on the ice, at most five a side (an extra
#' attacker for a pulled goalie is not a man advantage, so 6v5 is even
#' strength), `empty_net` and the `1v0` penalty-shot state; in the PWHL from
#' HockeyTech's goal flags.
#'
#' **Split** edges are in expected goals. NHL: `xg` (every unblocked shot's
#' `xg`), `xg_5v5`, `high_danger_xg` (shots within 20 feet of the goal line's
#' centre and 30 degrees of the net's axis) and `goaltending`, a side's goals
#' saved above expected: the opponent's xG on the side's goalie less the
#' goals he allowed (empty nets and the shootout left out). PWHL: `xg` and
#' `goaltending` from `xg_shots`, when given.
#'
#' The NHL moment is the play with the largest home win-probability change.
#' Each play's home win probability is a logistic of the score difference
#' over the square root of the regulation time left, the skater difference,
#' whether either goalie is pulled and a home-ice prior
#' `pnorm(hfa / margin_sd)` that fades with the clock and returns for
#' overtime (from overtime on, the regulation clock is spent; a tie at the end
#' of regulation scores as the overtime it goes to, and a play with no
#' regulation clock left and a side ahead, such as an overtime goal or a
#' decided end of regulation, scores 1 or 0): the
#' coefficients and prior of sportsdataverse-py's in-game model. They are
#' read from the sportsdataverse-data `nhl_xg_models` release
#' (`nhl_in_game_wp.json` and `nhl_prediction_constants.json`, checked
#' against the sha256s in their manifest `nhl_model_constants_meta.json`) on
#' the first game story of a session and cached with the xG models, so a
#' refit in sportsdataverse-py reaches installed copies without a fastRhockey
#' release. When the release cannot be read (offline or mid-update) the last
#' complete cached copy is used; a model this version cannot score with, or no
#' cache, uses the constants bundled in the package (the 2026-12-11 fit, a prior
#' of `pnorm(0.0296 / 0.5077)`, about 0.523), with a message; that choice
#' holds for the rest of the session. The first play's change is taken from
#' the prior. Shootout attempts are not
#' scored: one closing `Shootout` row carries the swing from the end of
#' overtime to the result. The PWHL has no in-game model, so its moment is
#' the deciding score: the winner's first goal after the last play it was
#' level or behind after (the shootout, when the game went to one).
#'
#' Periods are `P1`-`P3`, then `OT` (`OT2`, ... in the playoffs or a PWHL
#' game with more overtimes) and `SO`. The top performer is the side's points
#' leader (ties: goals, then the smaller id).
#'
#' xG from the NHL release's boosters runs high before 2024-25; both sides of
#' a game carry the same bias, so a difference is less affected than a sum.
#'
#' @param pbp The plays of one or many games. For `nhl_pbp_game_story()`, as
#'   returned by [load_nhl_pbp_full()] (the release with `xg`): needs
#'   `game_id`, `event_idx`, `period`, `period_type`, `period_time`,
#'   `game_seconds_remaining`, `event_type`, `event_team_type`, `description`,
#'   `home_score`, `away_score`, `home_skaters`, `away_skaters`,
#'   `strength_state`, `home_goalie_in`, `away_goalie_in`, `empty_net`, `xg`,
#'   `x_fixed` and `y`. For `pwhl_game_story()`, as returned by
#'   [load_pwhl_pbp()], in the release's game order: needs `game_id`, `event`,
#'   `team_id`, `period_of_game`, `time_of_period`, `player_name_first`,
#'   `player_name_last`, `empty_net`, `penalty_shot`, `power_play` and
#'   `short_handed`.
#' @param schedule The games' schedule rows, the official finals (a
#'   shootout's goal included). For `nhl_pbp_game_story()`, as returned by
#'   [load_nhl_schedules()]: needs `game_id`, `home_score` and `away_score`
#'   (filter `game_state` to `OFF` or `FINAL` for finished games). For
#'   `pwhl_game_story()`, as returned by [load_pwhl_schedules()]: needs
#'   `game_id`, `home_team_id`, `away_team_id`, `home_score`, `away_score` and
#'   `game_status` (a status containing `SO` marks a shootout).
#' @param skater_box The games' skater box scores. For `nhl_pbp_game_story()`,
#'   as returned by [load_nhl_skater_boxscores()]: needs `game_id`, `team_id`,
#'   `home_away` (it names each game's home and away team), `player_id`,
#'   `player_name`, `points` and `goals`. For `pwhl_game_story()`, as returned
#'   by [load_pwhl_skater_boxscores()]: needs `game_id`, `team_id`,
#'   `player_id`, `first_name`, `last_name`, `points` and `goals`.
#' @param xg_shots Optional: the games' shots with expected goals, as returned
#'   by [load_pwhl_xg_pbp()]. Needs `game_id`, `team_id`, `xg`, `goal` and
#'   `empty_net`. `NULL` (the default) leaves out the `xg` and `goaltending`
#'   edges.
#'
#' @return A named list of six tibbles, each sorted by `game_id`. An NHL game
#'   needs its schedule row, both skater-box sides and plays; a PWHL game its
#'   schedule row and plays. Rows of any input without a `game_id` are dropped
#'   with one warning that counts them. Ids are R integers except the play id,
#'   which is character.
#'
#'   `summary`: one row per game.
#'
#'    |col_name       |type      |description |
#'    |:--------------|:---------|:-----------|
#'    |game_id        |integer   |The game's id (NHL API or HockeyTech). |
#'    |home_team_id   |integer   |Home team's id. |
#'    |away_team_id   |integer   |Away team's id. |
#'    |home_score     |integer   |Home team's official final, a shootout's goal included. |
#'    |away_score     |integer   |Away team's official final. |
#'    |winner_team_id |integer   |Winning team's id; `NA` on a tie. |
#'    |loser_team_id  |integer   |Losing team's id; `NA` on a tie. |
#'    |margin         |integer   |Winner's final less the loser's. |
#'    |decided        |logical   |`TRUE` when the game has a winner. |
#'    |periods_agree  |logical   |`TRUE` when the period sums (from the running score) equal the official final. |
#'    |n_periods      |integer   |Periods played, overtimes and the shootout included. |
#'    |overtime       |logical   |`TRUE` when the game went past regulation. |
#'
#'   `edges`: one row per game and edge, ranked.
#'
#'    |col_name       |type      |description |
#'    |:--------------|:---------|:-----------|
#'    |game_id        |integer   |The game's id. |
#'    |winner_team_id |integer   |Winning team's id (`NA` on a tie: the home side's view). |
#'    |loser_team_id  |integer   |Losing team's id (`NA` on a tie). |
#'    |edge           |character |Edge name. Accounting: `even_strength_goals`, `power_play_goals`, `short_handed_goals`, `empty_net_goals`, `penalty_shot_goals`, `shootout`. Splits: `xg`, `xg_5v5`, `high_danger_xg` (NHL), `goaltending`. |
#'    |kind           |character |`accounting` for the goal counts that add up to the margin, `split` for the expected-goals cuts. |
#'    |unit           |character |Always `goals`. |
#'    |winner_value   |double    |Winner's goals (or expected goals) from the edge. |
#'    |loser_value    |double    |Loser's goals (or expected goals) from the edge. |
#'    |points_worth   |double    |The winner's value less the loser's. Positive favours the winner. |
#'    |rank           |integer   |Rank of the edge within the game by `points_worth`, 1 = largest; equal worths keep the edge list's order. |
#'
#'   `moment`: the play that swung each game.
#'
#'    |col_name   |type      |description |
#'    |:----------|:---------|:-----------|
#'    |game_id    |integer   |The game's id. |
#'    |play_id    |character |NHL: the play's `event_idx`. PWHL: the play's row number in `pbp` (after rows without a `game_id` are dropped), from 0. `NA` for the closing `Shootout` row. |
#'    |order      |integer   |The play's place in the game (the same numbers as `play_id`; the shootout row follows the last play). |
#'    |period     |integer   |Period of the play (overtimes and the shootout after regulation). |
#'    |clock      |character |Time into the period. |
#'    |team_id    |integer   |Team credited with the play. |
#'    |text       |character |NHL: the play's description. PWHL: the event and the player's name. `Shootout` for the shootout row. |
#'    |wpa        |double    |Home win probability after the play less before it (`NA` for a deciding score). |
#'    |winner_wpa |double    |The same change from the winner's side (`NA` on a tie). |
#'    |home_score |integer   |Home score after the play. |
#'    |away_score |integer   |Away score after the play. |
#'    |rule       |character |`max_abs_wpa`: the play with the largest absolute win-probability change (earliest on ties); `deciding_score`: the winner's first goal after it was last level or behind, so it leads from there to the end. |
#'
#'   `periods`: one row per game and period.
#'
#'    |col_name     |type      |description |
#'    |:------------|:---------|:-----------|
#'    |game_id      |integer   |The game's id. |
#'    |period       |integer   |Period number, from 1; overtimes and the shootout follow regulation. |
#'    |period_label |character |`P1`-`P3`, then `OT`, `OT2`, ... and `SO`. |
#'    |is_overtime  |logical   |`TRUE` for a period after regulation (the shootout included). |
#'    |home_pts     |integer   |Home goals in the period: its last running score less the previous period's. |
#'    |away_pts     |integer   |Away goals in the period. |
#'    |home_cum     |integer   |Home running score at the end of the period. |
#'    |away_cum     |integer   |Away running score at the end of the period. |
#'
#'   `runs`: each side's largest unanswered run (home first).
#'
#'    |col_name         |type    |description |
#'    |:----------------|:-------|:-----------|
#'    |game_id          |integer |The game's id. |
#'    |team_id          |integer |Team that made the run. |
#'    |points           |integer |Goals the side scored in a row with no goal by the other side (earliest on ties). |
#'    |start_order      |integer |Play order of the run's first goal. |
#'    |end_order        |integer |Play order of the run's last goal. |
#'    |start_period     |integer |Period of the run's first goal. |
#'    |end_period       |integer |Period of the run's last goal. |
#'    |home_score_after |integer |Home score at the end of the run. |
#'    |away_score_after |integer |Away score at the end of the run. |
#'
#'   `performers`: each side's points leader.
#'
#'    |col_name    |type      |description |
#'    |:-----------|:---------|:-----------|
#'    |game_id     |integer   |The game's id. |
#'    |team_id     |integer   |Team of the top performer. |
#'    |player_id   |integer   |The player's id. |
#'    |player_name |character |The player's name. |
#'    |metric      |character |Always `points`. |
#'    |value       |double    |The player's points. |
#'
#' @seealso [load_nhl_pbp_full()], [load_nhl_schedules()],
#'   [load_nhl_skater_boxscores()], [load_pwhl_pbp()], [load_pwhl_schedules()],
#'   [load_pwhl_skater_boxscores()] and [load_pwhl_xg_pbp()] for the inputs;
#'   [nhl_game_story()] for the NHL web service's recap of one game, a
#'   different thing.
#' @export
#' @examplesIf interactive()
#' \donttest{
#' # Downloads a season of play-by-play, schedules and box scores.
#' try({
#'   gid <- 2025020001
#'   one <- function(x) x[x$game_id == gid, ]
#'   story <- nhl_pbp_game_story(
#'     one(load_nhl_pbp_full(2026)), one(load_nhl_schedules(2026)),
#'     one(load_nhl_skater_boxscores(2026))
#'   )
#'   story$summary
#'   head(story$edges, 4)
#'   story$moment[, c("text", "rule")]
#' })
#' }
nhl_pbp_game_story <- function(pbp, schedule, skater_box) {
  inputs <- .hk_gs_check(
    list(pbp = pbp, schedule = schedule, skater_box = skater_box),
    list(pbp = .NHL_GS_PBP, schedule = .NHL_GS_SCHEDULE, skater_box = .NHL_GS_SKATER)
  )
  inputs <- .gs_drop_na_ids(inputs)
  x <- .nhl_gs_inputs(inputs$pbp, inputs$schedule, inputs$skater_box)
  .gs_core(x$games, x$edges, x$plays, x$players)
}

#' @rdname nhl_pbp_game_story
#' @export
#' @examplesIf interactive()
#' \donttest{
#' try({
#'   story <- pwhl_game_story(
#'     load_pwhl_pbp(2026), load_pwhl_schedules(2026),
#'     load_pwhl_skater_boxscores(2026), load_pwhl_xg_pbp(2026)
#'   )
#'   story$edges[story$edges$rank == 1, ]
#'   # every shootout
#'   story$periods[story$periods$period_label == "SO", ]
#' })
#' }
pwhl_game_story <- function(pbp, schedule, skater_box, xg_shots = NULL) {
  frames <- list(pbp = pbp, schedule = schedule, skater_box = skater_box)
  required <- list(pbp = .PWHL_GS_PBP, schedule = .PWHL_GS_SCHEDULE, skater_box = .PWHL_GS_SKATER)
  if (!is.null(xg_shots)) {
    frames$xg_shots <- xg_shots
    required$xg_shots <- .PWHL_GS_XG
  }
  inputs <- .gs_drop_na_ids(.hk_gs_check(frames, required))
  x <- .pwhl_gs_inputs(inputs$pbp, inputs$schedule, inputs$skater_box, inputs$xg_shots)
  .gs_core(x$games, x$edges, x$plays, x$players)
}

# ---- the hockey adapters: plays, finals and boxes onto the core's four inputs ----

.NHL_GS_PBP <- c(
  "game_id", "event_idx", "period", "period_type", "period_time", "game_seconds_remaining",
  "event_type", "event_team_type", "description", "home_score", "away_score", "home_skaters",
  "away_skaters", "strength_state", "home_goalie_in", "away_goalie_in", "empty_net", "xg",
  "x_fixed", "y"
)
.NHL_GS_SCHEDULE <- c("game_id", "home_score", "away_score")
.NHL_GS_SKATER <- c("game_id", "team_id", "home_away", "player_id", "player_name", "points", "goals")
.PWHL_GS_PBP <- c(
  "game_id", "event", "team_id", "period_of_game", "time_of_period", "player_name_first",
  "player_name_last", "empty_net", "penalty_shot", "power_play", "short_handed"
)
.PWHL_GS_SCHEDULE <- c("game_id", "home_team_id", "away_team_id", "home_score", "away_score", "game_status")
.PWHL_GS_SKATER <- c("game_id", "team_id", "player_id", "first_name", "last_name", "points", "goals")
.PWHL_GS_XG <- c("game_id", "team_id", "xg", "goal", "empty_net")

.HK_GS_REGULATION <- 3L
.HK_GS_ACCOUNTING <- c(
  "even_strength_goals", "power_play_goals", "short_handed_goals", "empty_net_goals",
  "penalty_shot_goals", "shootout"
)

# The NHL in-game win-probability logistic and its home-ice prior, as sportsdataverse-py ships them:
# coefficients and the time floor from sportsdataverse/nhl/models/nhl_in_game_wp.json (the 2026-12-11
# fit, on the 2010-11 to 2023-24 seasons), hfa and margin_sd from the 2026-12-27 pregame refit in
# sportsdataverse/nhl/nhl_prediction_constants.py (LEAGUE_CONSTANTS["nhl"]). Game stories score with
# the copy on the `nhl_xg_models` release (.nhl_gs_wp(), nhl_model_constants.R); these are its
# offline fallback.
.NHL_GS_WP <- list(
  coef = c(
    score_diff = -0.03841729881107541,
    score_diff_per_sqrt_time = 0.7173563570118762,
    strength_diff = 0.06311701006217123,
    home_goalie_pulled = 0.03396792645392122,
    away_goalie_pulled = -0.09415524513103787,
    pregame_logit_x_sqrt_time = 0.8790970555124211,
    sqrt_time = 0.06473221160580317,
    pregame_logit_x_overtime = 0.11229776753305382
  ),
  intercept = 0.01602914450755666,
  time_floor_sec = 120,
  hfa = 0.0296,
  margin_sd = 0.5077,
  version = "bundled"
)
# High-danger shots: within these feet of the goal line's centre (x = 89) and degrees of the net's axis,
# as sportsdataverse-py's nhl_xg.add_shot_geometry() rates them
.NHL_GS_HIGH_DANGER <- c(goal_x = 89, max_distance = 20, max_angle = 30)

#' The inputs as data frames, each with its required columns, or an error
#' naming the missing ones
#' @keywords internal
#' @noRd
.hk_gs_check <- function(frames, required, call = rlang::caller_env()) {
  frames <- lapply(frames, as.data.frame)
  for (k in names(required)) {
    absent <- setdiff(required[[k]], names(frames[[k]]))
    if (length(absent)) {
      cli::cli_abort(
        "{.arg {k}} is missing {length(absent)} column{?s}: {.field {absent}}.",
        call = call
      )
    }
  }
  frames
}

#' Not null in polars terms: a value, or NaN (which a null check keeps)
#' @keywords internal
#' @noRd
.hk_present <- function(x) !is.na(x) | is.nan(x)

#' A group's row count, as a double
#' @keywords internal
#' @noRd
.hk_gs_count <- function(x) as.double(length(x))

#' The edge rows for every side of every game: each edge, 0 where the side had
#' none of it, in the adapter's edge order
#' @keywords internal
#' @noRd
.hk_gs_grid <- function(games, found, edges, kinds) {
  teams <- data.frame(
    game_id = c(games$game_id, games$game_id),
    team_id = c(games$home_team_id, games$away_team_id)
  )
  n <- nrow(teams)
  grid <- data.frame(
    game_id = rep(teams$game_id, times = length(edges)),
    team_id = rep(teams$team_id, times = length(edges)),
    edge = rep(edges, each = n),
    edge_order = rep(seq_along(edges) - 1L, each = n),
    kind = rep(kinds, each = n),
    stringsAsFactors = FALSE
  )
  key <- function(d) paste(d$game_id, d$team_id, d$edge, sep = "\r")
  # a missing team id matches nothing, as a null join key in polars
  fk <- key(found)
  fk[is.na(found$team_id)] <- NA_character_
  value <- found$value[match(key(grid), fk, incomparables = NA)]
  value[is.na(grid$team_id)] <- NA_real_
  grid$value <- ifelse(is.na(value) & !is.nan(value), 0, value)
  grid$points <- grid$value
  grid$unit <- rep("goals", nrow(grid))
  grid
}

#' One row per group key (`game_id`, `team_id`, `edge`) with `f` of `x`
#' @keywords internal
#' @noRd
.hk_gs_sum <- function(game_id, team_id, edge, x, f = sum) {
  if (!length(game_id)) {
    return(data.frame(game_id = integer(), team_id = integer(), edge = character(), value = double()))
  }
  k <- paste(game_id, team_id, edge, sep = "\r")
  gi <- .gs_gid(k)
  first <- !duplicated(k)
  data.frame(
    game_id = game_id[first], team_id = team_id[first], edge = edge[first],
    value = .gs_agg(as.double(x), gi, f, double(1)),
    stringsAsFactors = FALSE
  )
}

#' Goals saved above expected per game and goalie's side: the xG faced less
#' the goals allowed (each summed over the side's shots faced)
#' @keywords internal
#' @noRd
.hk_gs_gsax <- function(game_id, team_id, xg, goal) {
  edge <- rep("goaltending", length(game_id))
  out <- .hk_gs_sum(game_id, team_id, edge, xg)
  out$value <- out$value - .hk_gs_sum(game_id, team_id, edge, as.double(goal))$value
  out
}

#' Running count within each run of equal `g`
#' @keywords internal
#' @noRd
.hk_gs_cumsum <- function(x, g) {
  if (!length(g)) return(integer())
  as.integer(stats::ave(as.integer(x), g, FUN = cumsum))
}

#' The shootout's goal (official final less the plays' last score) for its winner
#' @keywords internal
#' @noRd
.hk_gs_shootout <- function(games) {
  so <- games[games$so_goal, , drop = FALSE]
  data.frame(
    game_id = so$game_id,
    team_id = ifelse(so$home_score > so$away_score, so$home_team_id, so$away_team_id),
    edge = rep("shootout", nrow(so)),
    value = rep(1, nrow(so)),
    stringsAsFactors = FALSE
  )
}

#' One `Shootout` play per game that went to one, after its last play
#' @keywords internal
#' @noRd
.hk_gs_so_rows <- function(games, order, period, wpa) {
  so <- games$so_goal
  g <- games[so, , drop = FALSE]
  data.frame(
    game_id = g$game_id,
    play_id = rep(NA_character_, nrow(g)),
    order = as.integer(order[so] + 1L),
    period = as.integer(period[so]),
    clock = rep(NA_character_, nrow(g)),
    team_id = ifelse(g$home_score > g$away_score, g$home_team_id, g$away_team_id),
    text = rep("Shootout", nrow(g)),
    home_score = g$home_score,
    away_score = g$away_score,
    wpa = as.double(wpa[so]),
    period_label = rep("SO", nrow(g)),
    stringsAsFactors = FALSE
  )
}

#' Each player's points (ties: goals)
#' @keywords internal
#' @noRd
.hk_gs_players <- function(sb, player_id, player_name, int = .gs_int) {
  data.frame(
    game_id = int(sb$game_id),
    team_id = int(sb$team_id),
    player_id = player_id,
    player_name = player_name,
    metric = rep("points", nrow(sb)),
    value = as.double(sb$points),
    tiebreak = as.double(sb$goals),
    stringsAsFactors = FALSE
  )
}

# ---- NHL ----

#' The home-ice prior: `Phi(hfa / margin_sd)`
#' @keywords internal
#' @noRd
.nhl_gs_prior <- function(model) stats::pnorm(model$hfa / model$margin_sd)

#' Each play's home win probability from the in-game logistic (NaN where a
#' feature is missing, as the model's matrix product gives)
#' @keywords internal
#' @noRd
.nhl_gs_win_prob <- function(p, prior, model) {
  # the pbp marks each shootout attempt 1 skater against 0 with the shooter's goalie out: no power play, no pull
  so <- if (is.null(p[["period_type"]])) rep(FALSE, nrow(p)) else as.character(p[["period_type"]]) %in% "SHOOTOUT"
  pulled <- function(x) {
    x <- as.double(x)
    as.double(!is.na(x) & x == 0 & !so)
  }
  # regulation time left as a share of 60 minutes: 0 from overtime on (its clock restarts each period)
  period <- as.double(p$period)
  t <- ifelse(period <= 3, pmin(pmax(as.double(p$game_seconds_remaining), 0), 3600), 0) / 3600
  # a shootout starts tied; 2010-2020 pbp adds the winner's shootout goal to the score on some of its rows,
  # sometimes before the shootout is decided, so every shootout row reads as tied (NA * 0 stays NA)
  d <- (as.double(p$home_score) - as.double(p$away_score)) * !so
  logit <- log(prior / (1 - prior))
  x <- list(
    score_diff = d,
    score_diff_per_sqrt_time = d / sqrt(t + model$time_floor_sec / 3600),
    strength_diff = ifelse(so, 0, as.double(p$home_skaters) - as.double(p$away_skaters)),
    home_goalie_pulled = pulled(p$home_goalie_in),
    away_goalie_pulled = pulled(p$away_goalie_in),
    pregame_logit_x_sqrt_time = logit * sqrt(t),
    sqrt_time = sqrt(t),
    # no regulation clock left, not period > 3: a tie at 0:00 of the third scores as the overtime it goes to
    pregame_logit_x_overtime = logit * as.double(t == 0)
  )
  stopifnot(all(names(model$coef) %in% names(x))) # .wp_parse checks the features; an unknown one would empty z
  z <- model$intercept
  for (f in names(model$coef)) z <- z + model$coef[[f]] * x[[f]]
  wp <- 1 / (1 + exp(-z))
  # no regulation clock left and a side ahead: the game is over (overtime is sudden death)
  decided <- !is.na(t) & t == 0 & !is.na(d) & d != 0
  wp[decided] <- as.double(d[decided] > 0)
  wp[is.na(wp)] <- NaN
  unname(wp)
}

#' `game_id -> home_team_id, away_team_id` from the skater box
#' @keywords internal
#' @noRd
.nhl_gs_sides <- function(sb) {
  t <- data.frame(
    game_id = .gs_int(sb$game_id), team_id = .gs_int(sb$team_id),
    home_away = as.character(sb$home_away), stringsAsFactors = FALSE
  )
  t <- t[!duplicated(t), , drop = FALSE]
  home <- t[t$home_away %in% "home", , drop = FALSE]
  away <- t[t$home_away %in% "away", , drop = FALSE]
  home <- home[home$game_id %in% away$game_id & !duplicated(home$game_id), , drop = FALSE]
  data.frame(
    game_id = home$game_id,
    home_team_id = home$team_id,
    away_team_id = away$team_id[match(home$game_id, away$game_id)]
  )
}

#' The core's four inputs (games, edges, plays, players) for the NHL
#' @keywords internal
#' @noRd
.nhl_gs_inputs <- function(pbp, schedule, sb) {
  sides <- .nhl_gs_sides(sb)
  sg <- .gs_int(schedule$game_id)
  first <- !duplicated(sg)
  finals <- data.frame(
    game_id = sg[first],
    home_score = .gs_int(schedule$home_score)[first],
    away_score = .gs_int(schedule$away_score)[first]
  )
  # the plays of games with both sides and a schedule row, in event order
  gid <- .gs_int(pbp$game_id)
  keep <- gid %in% sides$game_id & gid %in% finals$game_id
  p <- pbp[keep, , drop = FALSE]
  gid <- gid[keep]
  idx <- .gs_int(p$event_idx)
  o <- order(gid, idx, na.last = FALSE)
  p <- p[o, , drop = FALSE]
  gid <- gid[o]
  idx <- idx[o]
  si <- match(gid, sides$game_id)
  home <- p$event_team_type %in% "home"
  away <- p$event_team_type %in% "away"
  team <- ifelse(home, sides$home_team_id[si], ifelse(away, sides$away_team_id[si], NA_integer_))
  opp <- ifelse(home, sides$away_team_id[si], ifelse(away, sides$home_team_id[si], NA_integer_))
  own_sk <- ifelse(home, .gs_int(p$home_skaters), .gs_int(p$away_skaters))
  opp_sk <- ifelse(home, .gs_int(p$away_skaters), .gs_int(p$home_skaters))
  so <- as.character(p$period_type) %in% "SHOOTOUT"
  period <- .gs_int(p$period)
  # the win probability after each play; shootout attempts (clock 0, the score level) are left unscored
  model <- .nhl_gs_wp()
  prior <- .nhl_gs_prior(model)
  wp <- .nhl_gs_win_prob(p, prior, model)
  wp[so] <- NA_real_
  before <- .gs_lag(wp, gid)
  before[is.na(before) & !is.nan(before)] <- prior
  wpa <- wp - before
  wpa[is.na(wp) & !is.nan(wp)] <- NA_real_

  ug <- unique(gid)
  gi <- .gs_gid(gid)
  last_present <- function(x) {
    x <- x[.hk_present(x)]
    if (length(x)) x[[length(x)]] else prior
  }
  max_or_na <- function(x) if (all(is.na(x))) NA_integer_ else max(x, na.rm = TRUE)
  last_wp <- .gs_agg(wp, gi, last_present, double(1))
  has_so <- .gs_agg(so, gi, any, logical(1))
  pmax_ <- .gs_agg(period, gi, max_or_na, integer(1))
  imax <- .gs_agg(idx, gi, max_or_na, integer(1))
  fi <- match(ug, finals$game_id)
  ui <- match(ug, sides$game_id)
  games <- data.frame(
    game_id = ug,
    home_team_id = sides$home_team_id[ui],
    away_team_id = sides$away_team_id[ui],
    home_score = finals$home_score[fi],
    away_score = finals$away_score[fi],
    regulation_periods = rep(.HK_GS_REGULATION, length(ug))
  )
  # a shootout (its attempts are in the plays) adds one goal to the final that no play carries
  games$so_goal <- has_so & (games$home_score != games$away_score) %in% TRUE

  so_wpa <- as.double(games$home_score > games$away_score) - last_wp
  plays <- rbind(
    data.frame(
      game_id = gid,
      play_id = as.character(idx),
      order = idx,
      period = period,
      clock = as.character(p$period_time),
      team_id = team,
      text = as.character(p$description),
      home_score = .gs_int(p$home_score),
      away_score = .gs_int(p$away_score),
      wpa = wpa,
      period_label = ifelse(so, "SO", NA_character_),
      stringsAsFactors = FALSE
    ),
    .hk_gs_so_rows(games, imax, pmax_, so_wpa)
  )
  ev <- list(
    game_id = gid, team_id = team, opp_team_id = opp, own = own_sk, opp = opp_sk, so = so,
    event_type = as.character(p$event_type), empty_net = as.logical(p$empty_net) %in% TRUE,
    strength_state = as.character(p$strength_state), xg = as.double(p$xg),
    x_fixed = as.double(p$x_fixed), y = as.double(p$y)
  )
  list(
    games = games,
    edges = .nhl_gs_edges(ev, games),
    plays = plays,
    players = .hk_gs_players(sb, .gs_int(sb$player_id), as.character(sb$player_name))
  )
}

#' The NHL edge rows: goals by situation, the shootout, xG splits, goaltending
#' @keywords internal
#' @noRd
.nhl_gs_edges <- function(ev, games) {
  ok <- !ev$so & !is.na(ev$team_id)
  g <- ok & ev$event_type %in% "GOAL"
  # a pulled goalie is not a man advantage: at most five skaters a side (6v5 is even strength)
  own <- pmin(ev$own[g], 5L, na.rm = TRUE)
  opp <- pmin(ev$opp[g], 5L, na.rm = TRUE)
  kind <- ifelse(
    ev$empty_net[g], "empty_net_goals",
    ifelse(ev$strength_state[g] %in% "1v0", "penalty_shot_goals",
      ifelse(own > opp, "power_play_goals", ifelse(own < opp, "short_handed_goals", "even_strength_goals"))
    )
  )
  goals <- .hk_gs_sum(ev$game_id[g], ev$team_id[g], kind, rep(1, sum(g)), .hk_gs_count)
  s <- ok & .hk_present(ev$xg)
  sg <- ev$game_id[s]
  st <- ev$team_id[s]
  xg <- ev$xg[s]
  dx <- abs(.NHL_GS_HIGH_DANGER[["goal_x"]] - abs(ev$x_fixed[s]))
  dy <- abs(ev$y[s])
  high <- (sqrt(dx^2 + dy^2) <= .NHL_GS_HIGH_DANGER[["max_distance"]] &
    atan2(dy, dx) * (180 / pi) <= .NHL_GS_HIGH_DANGER[["max_angle"]]) %in% TRUE
  five <- ev$strength_state[s] %in% "5v5"
  # goaltending: the shots a side's goalie faced (the opponent's, net not empty) -> xG less goals
  faced <- !ev$empty_net[s]
  found <- rbind(
    goals,
    .hk_gs_shootout(games),
    .hk_gs_sum(sg, st, rep("xg", length(sg)), xg),
    .hk_gs_sum(sg[five], st[five], rep("xg_5v5", sum(five)), xg[five]),
    .hk_gs_sum(sg[high], st[high], rep("high_danger_xg", sum(high)), xg[high]),
    .hk_gs_gsax(sg[faced], ev$opp_team_id[s][faced], xg[faced], ev$event_type[s][faced] %in% "GOAL")
  )
  edges <- c(.HK_GS_ACCOUNTING, "xg", "xg_5v5", "high_danger_xg", "goaltending")
  kinds <- rep(c("accounting", "split"), c(6L, 4L))
  .hk_gs_grid(games, found, edges, kinds)
}

# ---- PWHL ----

#' A HockeyTech `"1"` / `"0"` flag as a logical (`NA` as `FALSE`)
#' @keywords internal
#' @noRd
.pwhl_gs_flag <- function(x) as.character(x) %in% "1"

#' A string id or count as an integer, `NA` unless it is all digits
#' @keywords internal
#' @noRd
.pwhl_gs_int <- function(x) {
  if (!is.character(x)) return(.gs_int(x))
  out <- rep(NA_integer_, length(x))
  ok <- !is.na(x) & grepl("^[+-]?[0-9]+$", x)
  out[ok] <- as.integer(x[ok])
  out
}

#' `"1"`..`"3"` -> 1..3; `"OT1"` -> 4, `"OT2"` -> 5; later periods keep their number
#' @keywords internal
#' @noRd
.pwhl_gs_period <- function(x) {
  x <- as.character(x)
  ot <- startsWith(x, "OT") %in% TRUE
  n <- .pwhl_gs_int(ifelse(ot, sub("OT", "", x, fixed = TRUE), x))
  ifelse(ot, .HK_GS_REGULATION + n, n)
}

#' Two name parts joined by a space, a missing part left out (`""` for none)
#' @keywords internal
#' @noRd
.pwhl_gs_name <- function(first, last) {
  first <- as.character(first)
  last <- as.character(last)
  ifelse(is.na(first), ifelse(is.na(last), "", last), ifelse(is.na(last), first, paste(first, last)))
}

#' The core's four inputs (games, edges, plays, players) for the PWHL
#' @keywords internal
#' @noRd
.pwhl_gs_inputs <- function(pbp, schedule, sb, xg_shots) {
  sg <- .pwhl_gs_int(schedule$game_id)
  first <- !duplicated(sg)
  sched <- data.frame(
    game_id = sg[first],
    home_team_id = .pwhl_gs_int(schedule$home_team_id)[first],
    away_team_id = .pwhl_gs_int(schedule$away_team_id)[first],
    home_score = .pwhl_gs_int(schedule$home_score)[first],
    away_score = .pwhl_gs_int(schedule$away_score)[first],
    status = as.character(schedule$game_status)[first],
    stringsAsFactors = FALSE
  )
  # the plays in the release's order: their row number (from 0) is the play id and the order
  r <- seq_len(nrow(pbp)) - 1L
  gid <- .pwhl_gs_int(pbp$game_id)
  team <- .pwhl_gs_int(pbp$team_id)
  per <- .pwhl_gs_period(pbp$period_of_game)
  # the shootout's attempts carry no period; its goal is added below
  keep <- gid %in% sched$game_id & !is.na(per)
  o <- which(keep)[order(gid[keep], r[keep])]
  p <- pbp[o, , drop = FALSE]
  r <- r[o]
  gid <- gid[o]
  team <- team[o]
  per <- per[o]
  si <- match(gid, sched$game_id)
  goal <- p$event %in% "goal" & !is.na(team)
  hs <- .hk_gs_cumsum(.gs_same(team, sched$home_team_id[si]) & goal, gid)
  as_ <- .hk_gs_cumsum(.gs_same(team, sched$away_team_id[si]) & goal, gid)

  ug <- unique(gid)
  gi <- .gs_gid(gid)
  pmax_ <- .gs_agg(per, gi, max, integer(1))
  rmax <- .gs_agg(r, gi, max, integer(1))
  games <- sched[match(ug, sched$game_id), c("game_id", "home_team_id", "away_team_id", "home_score", "away_score")]
  games$regulation_periods <- rep(.HK_GS_REGULATION, length(ug))
  # the schedule says a game went to a shootout; the final credits its winner one goal no play carries
  status <- sched$status[match(ug, sched$game_id)]
  games$so_goal <- grepl("SO", status) & (games$home_score != games$away_score) %in% TRUE
  rownames(games) <- NULL

  plays <- rbind(
    data.frame(
      game_id = gid,
      play_id = as.character(r),
      order = r,
      period = as.integer(per),
      clock = as.character(p$time_of_period),
      team_id = team,
      text = ifelse(
        is.na(p$event), NA_character_,
        paste0(as.character(p$event), ": ", .pwhl_gs_name(p$player_name_first, p$player_name_last))
      ),
      home_score = hs,
      away_score = as_,
      wpa = rep(NA_real_, length(gid)),
      period_label = rep(NA_character_, length(gid)),
      stringsAsFactors = FALSE
    ),
    .hk_gs_so_rows(games, rmax, pmax_ + 1L, rep(NA_real_, length(ug)))
  )
  list(
    games = games,
    edges = .pwhl_gs_edges(p[goal, , drop = FALSE], gid[goal], team[goal], games, xg_shots),
    plays = plays,
    players = .hk_gs_players(
      sb, .pwhl_gs_int(sb$player_id), .pwhl_gs_name(sb$first_name, sb$last_name), .pwhl_gs_int
    )
  )
}

#' The PWHL edge rows: goals by HockeyTech's flags, the shootout, and with
#' `xg_shots` the xG and goaltending splits
#' @keywords internal
#' @noRd
.pwhl_gs_edges <- function(goals, gid, team, games, xg_shots) {
  f <- function(col) .pwhl_gs_flag(goals[[col]])
  kind <- ifelse(
    f("empty_net"), "empty_net_goals",
    ifelse(f("penalty_shot"), "penalty_shot_goals",
      ifelse(f("power_play"), "power_play_goals",
        ifelse(f("short_handed"), "short_handed_goals", "even_strength_goals")
      )
    )
  )
  found <- rbind(.hk_gs_sum(gid, team, kind, rep(1, length(gid)), .hk_gs_count), .hk_gs_shootout(games))
  edges <- .HK_GS_ACCOUNTING
  kinds <- rep("accounting", length(edges))
  if (!is.null(xg_shots)) {
    xgid <- .pwhl_gs_int(xg_shots$game_id)
    xg <- as.double(xg_shots$xg)
    s <- .hk_present(xg) & xgid %in% games$game_id
    xgid <- xgid[s]
    xt <- .pwhl_gs_int(xg_shots$team_id)[s]
    xg <- xg[s]
    scored <- as.logical(xg_shots$goal)[s] %in% TRUE
    en <- .pwhl_gs_flag(xg_shots$empty_net)[s]
    gi <- match(xgid, games$game_id)
    opp <- ifelse(.gs_same(xt, games$home_team_id[gi]), games$away_team_id[gi], games$home_team_id[gi])
    found <- rbind(
      found,
      .hk_gs_sum(xgid, xt, rep("xg", length(xgid)), xg),
      .hk_gs_gsax(xgid[!en], opp[!en], xg[!en], scored[!en])
    )
    edges <- c(edges, "xg", "goaltending")
    kinds <- c(kinds, "split", "split")
  }
  .hk_gs_grid(games, found, edges, kinds)
}
