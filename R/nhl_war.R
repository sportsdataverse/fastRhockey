.war_empty <- function() {
  tibble::tibble(
    player_id = integer(), ev_off = double(), ev_def = double(), pp = double(), pk = double(),
    pens = double(), faceoffs = double(), gar = double(), war = double()
  )
}

# sdv-py _faceoff_penalty_components(): faceoffs won above half, and penalties drawn less taken, in goals.
.war_faceoffs_penalties <- function(pbp, cfg) {
  first <- .as_int_id(pbp$event_player_1_id)
  second <- .as_int_id(pbp$event_player_2_id)
  count <- function(id, type) {
    id <- id[pbp$event_type %in% type & !is.na(id)]
    table(factor(id, levels = unique(id)))
  }
  won <- count(first, "FACEOFF")
  lost <- count(second, "FACEOFF")
  taken <- count(first, "PENALTY")
  drawn <- count(second, "PENALTY")
  ids <- sort(as.integer(unique(c(names(won), names(lost), names(taken), names(drawn)))))
  of <- function(n) {
    v <- as.numeric(n[match(ids, as.integer(names(n)))])
    ifelse(is.na(v), 0, v)
  }
  data.frame(
    player_id = ids,
    faceoffs = (of(won) - 0.5 * (of(won) + of(lost))) * cfg$faceoff_goal_weight,
    pens = (of(drawn) - of(taken)) * cfg$penalty_goal_weight
  )
}

#' **NHL skater goals and wins above replacement**
#'
#' @description Per-skater goals above replacement (GAR) and wins above
#'   replacement (WAR), a port of sportsdataverse-py's `nhl_skater_war()`. It
#'   adds up, in goals:
#'
#'   * 5v5 offense and defense: the [nhl_skater_rapm()] rates at 5v5 above a
#'     replacement-level skater's, over the skater's 5v5 minutes;
#'   * power play and penalty kill: [nhl_special_teams_value()];
#'   * penalties drawn less taken, and faceoffs won above half.
#'
#' @inheritParams nhl_special_teams_value
#'
#' @details The replacement level, the league rates, the goals per win and the
#'   penalty and faceoff weights are sportsdataverse-py's fitted constants for
#'   each shot model. They come with the package, because a replacement level
#'   only means something beside ratings fitted at the same penalties.
#'
#'   Read `ev_off` and `ev_def` as a sum. The ridge pulls defense in so far that
#'   the average skater and the replacement pool are within 0.01 expected goals
#'   per 60 of each other, and `ev_def` alone adds up to less than zero over a
#'   league.
#'
#'   Ratings from a few games are mostly the ridge's prior: use a season.
#'
#' @return A tibble, one row per skater, in decreasing `war`:
#'
#'    |col_name  |type    |description |
#'    |:---------|:-------|:-----------|
#'    |player_id |integer |The skater's NHL player id. |
#'    |ev_off    |double  |Goals from 5v5 offense above replacement. |
#'    |ev_def    |double  |Goals from 5v5 defense above replacement. |
#'    |pp        |double  |Goals on the power play above the league rate. |
#'    |pk        |double  |Goals kept out on the penalty kill below the league rate. |
#'    |pens      |double  |Goals from penalties drawn less taken. |
#'    |faceoffs  |double  |Goals from faceoffs won above half. |
#'    |gar       |double  |The sum of the six. |
#'    |war       |double  |`gar` divided by the goals a win is worth. |
#'
#' @seealso [nhl_skater_rapm()], [nhl_special_teams_value()],
#'   [nhl_goalie_gsax()] for goalies, and [load_nhl_skater_war()] for the
#'   published seasons.
#' @export
#' @examplesIf interactive()
#' # Downloads a season of play-by-play, shifts and rosters, and the shot models.
#' try({
#'   war <- nhl_skater_war(load_nhl_pbp_full(2026), load_nhl_shifts(2026),
#'                         players = load_nhl_rosters(2026))
#'   head(war)
#' })
nhl_skater_war <- function(pbp, shifts, xg_scored = FALSE, xg_model = NULL, players = NULL) {
  xg_model <- .impact_shot_model(pbp, xg_scored, xg_model)
  if (NROW(pbp) == 0 || NROW(shifts) == 0) {
    return(.war_empty())
  }
  .need_columns(pbp, c("event_type", "event_player_1_id", "event_player_2_id"), "pbp",
                "Pass a frame shaped like {.fn load_nhl_pbp_full} output.")
  .skater_war(.impact_score_shots(pbp, xg_scored, xg_model, players), shifts, .NHL_IMPACT[[xg_model]])
}

# The composite from plays that carry their `xg`, against the rates of `cfg`.
.skater_war <- function(scored, shifts, cfg) {
  rlang::check_installed("Matrix", reason = "to fit the RAPM ridge.")
  empty <- .war_empty()
  # both parts read the same intervals, so the intervals are built once
  stints <- nhl_build_stints(shifts, .by_event_idx(scored))
  rapm <- .rapm_fit(stints, lam = NULL, strength_states = "5v5", lambda_grid = .RAPM_GRID)
  if (nrow(rapm) == 0) {
    return(empty)
  }
  special <- .special_teams_from_stints(stints, cfg)
  other <- .war_faceoffs_penalties(scored, cfg)
  ids <- sort(unique(c(rapm$player_id, special$player_id, other$player_id)))
  of <- function(d, col) {
    v <- d[[col]][match(ids, d$player_id)]
    ifelse(is.na(v), 0, v)
  }
  # the ratings are deviations from the league average of one skater in five, so the replacement level is too
  rep_off <- (cfg$replacement_ev_off - cfg$league_xg_rate_ev) / 5
  rep_def <- (cfg$league_xg_rate_ev - cfg$replacement_ev_def) / 5
  hours <- of(rapm, "toi_minutes") / 60
  out <- tibble::tibble(
    player_id = ids,
    ev_off = (of(rapm, "xg_rapm_off") - rep_off) * hours,
    ev_def = (of(rapm, "xg_rapm_def") - rep_def) * hours,
    pp = of(special, "pp_value"), pk = of(special, "pk_value"),
    pens = of(other, "pens"), faceoffs = of(other, "faceoffs")
  )
  out$gar <- out$ev_off + out$ev_def + out$pp + out$pk + out$pens + out$faceoffs
  out$war <- out$gar / cfg$goals_per_win
  out[order(-out$war, out$player_id), ]
}
