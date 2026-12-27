# pwhl_player_impact.R -- the NHL player and team analytics on PWHL plays, a port of sportsdataverse-py's
# pwhl/pwhl_player_impact.py. The math is the NHL functions'; the plays and shifts are put in their shape
# (pwhl_impact_contract.R), scored with the PWHL's own shot model and measured against the league's own rates.

# No plays, or too few shift rows for a chart: give the empty result, and say so where there were plays.
.pwhl_no_chart <- function(pbp, shifts, call = rlang::caller_env()) {
  if (NROW(pbp) == 0) return(TRUE)
  .need_pwhl(pbp, call = call)
  thin <- NROW(shifts) < 10
  if (thin) {
    n <- NROW(shifts)
    cli::cli_warn("{.arg shifts} has {n} row{?s}: too few to say who was on the ice, so the result is empty.",
                  call = call)
  }
  thin
}

.pwhl_adapted <- function(pbp, shifts, xg_model, call = rlang::caller_env()) {
  .need_pwhl(pbp, call = call)
  .pwhl_inputs(pbp, shifts, .px_model(xg_model, pbp, call = call), call = call)
}

#' **PWHL player ratings, wins above replacement and goalies**
#'
#' @description The NHL player-impact functions for the PWHL, on
#'   [load_pwhl_pbp()] and [load_pwhl_shifts()] as they are published. Ports of
#'   sportsdataverse-py's functions of the same names.
#'
#'   * `pwhl_goalie_gsax()`: goals saved above expected ([nhl_goalie_gsax()]).
#'   * `pwhl_skater_rapm()`: 5-on-5 and other expected-goal ratings adjusted for
#'     who else was on the ice ([nhl_skater_rapm()]).
#'   * `pwhl_unit_ratings()`: forward lines and defense pairs
#'     ([nhl_unit_ratings()]).
#'   * `pwhl_special_teams_value()`: power play and penalty kill
#'     ([nhl_special_teams_value()]).
#'   * `pwhl_skater_war()`: goals and wins above replacement
#'     ([nhl_skater_war()]).
#'
#' @param pbp [load_pwhl_pbp()] output, whole games.
#' @param shifts The same games' [load_pwhl_shifts()] rows.
#' @param xg_model The shot model, from [pwhl_fit_shot_xg()]. `NULL` fits one on
#'   `pbp`, whose own goals then shape the expected goals the ratings are fitted
#'   to: for a backtest pass one fitted on earlier seasons.
#' @param lam,as_of,strength_states,lambda_grid As in [nhl_skater_rapm()].
#' @param unit_type,min_toi As in [nhl_unit_ratings()].
#' @param players [load_pwhl_rosters()] rows: a unit is then the three forwards
#'   or the two defenders on the ice, with their names. Without it a unit is any
#'   three (or two) skaters.
#'
#' @details What the league's feed cannot give:
#'
#'   * no missed shots, so attempts are shots on goal and blocked shots;
#'   * who drew a penalty is never named, so `pens` in the WAR only takes away
#'     and the league's `war` adds up to less than zero: compare players with one
#'     another, not with zero;
#'   * play-by-play parsed before the visiting faceoff taker was read has only
#'     the home one.
#'
#'   Skaters are counted from the penalties, the goals that end them and the
#'   goalie changes, because the shift chart lacks a skater on about a tenth of
#'   the shots. Three seasons are a thin record for any of these ratings.
#'
#' @return A tibble with the columns of the NHL function it is named after. With
#'   fewer than 10 shift rows, the ratings that need them warn and are empty.
#'
#'    |function                   |columns |
#'    |:--------------------------|:-------|
#'    |pwhl_goalie_gsax()         |`player_id`, `goalie`, `shots`, `xga`, `ga`, `gsax`, `gsax_per_60` |
#'    |pwhl_skater_rapm()         |`player_id`, `xg_rapm_off`, `xg_rapm_def`, `xg_rapm`, `toi_minutes` |
#'    |pwhl_unit_ratings()        |`team`, `unit_ids`, `unit_players`, `toi_minutes`, `on_ice_xgf`, `on_ice_xga`, `on_ice_xgf_pct`, `summed_rapm`, `unit_value` |
#'    |pwhl_special_teams_value() |`player_id`, `pp_toi_minutes`, `pk_toi_minutes`, `pp_value`, `pk_value` |
#'    |pwhl_skater_war()          |`player_id`, `ev_off`, `ev_def`, `pp`, `pk`, `pens`, `faceoffs`, `gar`, `war` |
#'
#' @seealso [pwhl_shot_value()] and [pwhl_skater_games()] for the tables,
#'   [load_pwhl_special_teams_value()] for a published season.
#' @name pwhl_player_impact
#' @examplesIf interactive()
#' # Downloads a season of play-by-play, shifts and rosters.
#' try({
#'   pbp <- load_pwhl_pbp(2025)
#'   shifts <- load_pwhl_shifts(2025)
#'   model <- pwhl_fit_shot_xg(pbp)
#'   head(pwhl_skater_war(pbp, shifts, xg_model = model))
#'   head(pwhl_unit_ratings(pbp, shifts, players = load_pwhl_rosters(2025), xg_model = model))
#' })
NULL

#' @rdname pwhl_player_impact
#' @export
pwhl_goalie_gsax <- function(pbp, shifts = NULL, xg_model = NULL) {
  .need_pwhl(pbp)
  plays <- .pwhl_plays(.pwhl_strength(pbp)$plays, .px_model(xg_model, pbp))
  nhl_goalie_gsax(plays, xg_scored = TRUE, xg_model = "v1")
}

#' @rdname pwhl_player_impact
#' @export
pwhl_skater_rapm <- function(pbp, shifts, lam = NULL, as_of = NULL, strength_states = NULL,
                             lambda_grid = c(100, 1000, 5000, 10000, 20000, 40000, 80000), xg_model = NULL) {
  if (.pwhl_no_chart(pbp, shifts)) return(.rapm_empty())
  d <- .pwhl_adapted(pbp, shifts, xg_model)
  nhl_skater_rapm(d$pbp, d$chart, lam = lam, as_of = as_of, strength_states = strength_states,
                  lambda_grid = lambda_grid, xg_scored = TRUE, xg_model = "v1")
}

#' @rdname pwhl_player_impact
#' @export
pwhl_unit_ratings <- function(pbp, shifts, unit_type = "forward_line", min_toi = 20, players = NULL,
                              strength_states = "5v5", xg_model = NULL) {
  if (.pwhl_no_chart(pbp, shifts)) return(.unit_empty())
  d <- .pwhl_adapted(pbp, shifts, xg_model)
  nhl_unit_ratings(d$pbp, d$chart, unit_type = unit_type, min_toi = min_toi, players = players,
                   strength_states = strength_states, xg_scored = TRUE, xg_model = "v1")
}

#' @rdname pwhl_player_impact
#' @export
pwhl_special_teams_value <- function(pbp, shifts, xg_model = NULL) {
  if (.pwhl_no_chart(pbp, shifts)) return(.special_teams_empty())
  d <- .pwhl_adapted(pbp, shifts, xg_model)
  .special_teams_from_stints(nhl_build_stints(d$chart, d$pbp), .PWHL_IMPACT)
}

#' @rdname pwhl_player_impact
#' @export
pwhl_skater_war <- function(pbp, shifts, xg_model = NULL) {
  if (.pwhl_no_chart(pbp, shifts)) return(.war_empty())
  d <- .pwhl_adapted(pbp, shifts, xg_model)
  .skater_war(d$pbp, d$chart, .PWHL_IMPACT)
}

#' **PWHL shot values**
#'
#' @description One row per PWHL shot on goal or blocked shot with danger,
#'   rebounds, what became of the puck, and flurry- and score-adjusted expected
#'   goals: [nhl_shot_value()] on [load_pwhl_pbp()] plays, and a port of
#'   sportsdataverse-py's `pwhl_shot_value()`. [nhl_shot_value_summary()] and
#'   [nhl_deserve_to_win()] read the rows as they are.
#'
#' @inheritParams pwhl_player_impact
#'
#' @details Three things differ from the NHL. The feed has no missed shots, so
#'   unblocked attempts are shots on goal. It has no whistles, so `outcome` is
#'   never `frozen`, and `stopped` is a faceoff or a penalty within three
#'   seconds. The score and venue weights are the NHL's: PWHL teams' share of
#'   attempts by score is within two standard errors of them.
#'
#' @return A tibble with the columns of [nhl_shot_value()], one row per attempt.
#'   The outcome chances and the `created_xg` columns are `NA`: only the NHL's
#'   second shot model gives them.
#'
#' @export
#' @examplesIf interactive()
#' # Downloads a season of play-by-play.
#' try({
#'   shots <- pwhl_shot_value(load_pwhl_pbp(2025))
#'   nhl_deserve_to_win(shots)
#' })
pwhl_shot_value <- function(pbp, xg_model = NULL) {
  if (NROW(pbp) == 0) return(.shot_value_empty())
  .need_pwhl(pbp)
  .shot_value(.pwhl_plays(.pwhl_strength(pbp)$plays, .px_model(xg_model, pbp)))
}

#' @rdname nhl_arena_adjusted_shots
#' @export
pwhl_arena_adjusted_shots <- function(pbp) {
  .need_pwhl(pbp)
  # the shot model does not touch the locations
  nhl_arena_adjusted_shots(.pwhl_plays(.pwhl_strength(pbp)$plays, .px_fit(NULL)))
}

#' @rdname nhl_shooting_talent
#' @export
pwhl_shooting_talent <- function(shots, positions = NULL, priors = NULL) {
  .shooting_talent(shots, positions, utils::modifyList(.PWHL_TALENT_PRIORS, as.list(priors)))
}

#' **PWHL skater, line, team and goalie games**
#'
#' @description The NHL game tables for the PWHL, on [load_pwhl_pbp()] and
#'   [load_pwhl_shifts()] as they are published. Ports of sportsdataverse-py's
#'   functions of the same names.
#'
#'   * `pwhl_skater_games()`: ice time, shifts, box counts, and the shots for and
#'     against with each skater on the ice and on the bench
#'     ([nhl_skater_games()]). Sum it with [nhl_skater_totals()].
#'   * `pwhl_line_games()`: forward trios and defense pairs at 5v5
#'     ([nhl_line_games()]).
#'   * `pwhl_team_games()`: each team's game by situation ([nhl_team_games()]).
#'   * `pwhl_goalie_games()`: time in goal, shots faced and goals saved
#'     ([nhl_goalie_games()]).
#'   * `pwhl_shot_shift_context()`: how long both sides had been out at each shot
#'     ([nhl_shot_shift_context()]).
#'
#' @inheritParams pwhl_player_impact
#' @param positions A frame with `player_id` and `position`, such as
#'   [load_pwhl_rosters()].
#'
#' @details Ice time, shifts, goals, assists, hits, blocks, faceoffs and penalty
#'   minutes match the league's own box scores, ice time to the second in 96% of
#'   player games. The feed has no giveaways, takeaways or missed shots: those
#'   columns are 0. Its shift chart leaves goalies out, so when a net is empty,
#'   and who is in it, is read from the play-by-play's goalie changes.
#'
#'   A short-handed goal frees the penalized player in the PWHL, and
#'   `pwhl_shot_shift_context()` knows it. The league's chart has the shooter off
#'   the ice at about one shot in nine: `shooter_time_on_ice` is `NA` there.
#'
#' @return A tibble with the columns of the NHL function it is named after. The
#'   outcome chances (`x_rebound` and the rest) and the `created_xg` columns are
#'   `NA`.
#'
#' @seealso [pwhl_shot_value()], [pwhl_skater_war()].
#' @name pwhl_game_tables
#' @examplesIf interactive()
#' # Downloads a season of play-by-play, shifts and rosters.
#' try({
#'   pbp <- load_pwhl_pbp(2025)
#'   shifts <- load_pwhl_shifts(2025)
#'   rosters <- load_pwhl_rosters(2025)
#'   head(nhl_skater_totals(pwhl_skater_games(pbp, shifts, rosters)))
#'   head(pwhl_line_games(pbp, shifts, rosters))
#' })
NULL

# The plays and line changes the game tables read, and the plays' shot values.
.pwhl_on_ice <- function(pbp, shifts, xg_model, call = rlang::caller_env()) {
  d <- .pwhl_adapted(pbp, shifts, xg_model, call = call)
  list(pbp = d$pbp, chart = .pwhl_stated_chart(d, pbp), shots = .shot_value(d$pbp))
}

#' @rdname pwhl_game_tables
#' @export
pwhl_skater_games <- function(pbp, shifts, positions = NULL, xg_model = NULL) {
  d <- .pwhl_on_ice(pbp, shifts, xg_model)
  nhl_skater_games(d$pbp, d$shots, positions = positions, shifts = d$chart)
}

#' @rdname pwhl_game_tables
#' @export
pwhl_line_games <- function(pbp, shifts, positions, xg_model = NULL) {
  d <- .pwhl_on_ice(pbp, shifts, xg_model)
  nhl_line_games(d$pbp, d$shots, positions, shifts = d$chart)
}

#' @rdname pwhl_game_tables
#' @export
pwhl_team_games <- function(pbp, shifts, xg_model = NULL) {
  d <- .pwhl_on_ice(pbp, shifts, xg_model)
  nhl_team_games(d$pbp, d$shots, shifts = d$chart)
}

#' @rdname pwhl_game_tables
#' @export
pwhl_goalie_games <- function(pbp, shifts, xg_model = NULL) {
  d <- .pwhl_on_ice(pbp, shifts, xg_model)
  nhl_goalie_games(d$pbp, d$shots, shifts = d$chart)
}

#' @rdname pwhl_game_tables
#' @export
pwhl_shot_shift_context <- function(pbp, shifts, positions, xg_model = NULL) {
  d <- .pwhl_on_ice(pbp, shifts, xg_model)
  .shot_shift_context(d$pbp, d$shots, positions, d$chart, jailbreak = TRUE)
}
