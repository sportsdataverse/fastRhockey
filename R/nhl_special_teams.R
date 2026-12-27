# The skater counts of a strength label: "5v4" -> 5, 4 (NA for anything else), home first.
.parse_strength <- function(x) {
  x <- as.character(x)
  x[!grepl("^\\s*-?[0-9]+\\s*v\\s*-?[0-9]+\\s*$", x)] <- NA
  list(home = as.integer(sub("v.*$", "", x)), away = as.integer(sub("^.*v", "", x)))
}

.special_teams_empty <- function() {
  tibble::tibble(
    player_id = integer(), pp_toi_minutes = double(), pk_toi_minutes = double(),
    pp_value = double(), pk_value = double()
  )
}

#' **NHL power-play and penalty-kill value**
#'
#' @description Per-skater share of power-play and penalty-kill value, in goals
#'   above or below the league rate. A port of sportsdataverse-py's
#'   `nhl_special_teams_value()`.
#'
#'   Each interval of [nhl_build_stints()] with unequal skater counts is a power
#'   play for the side with more. The unit's value is its expected goals above
#'   the league's power-play rate, and the other side's is what it kept below
#'   it. Every skater on the ice takes an equal share (a fifth on a 5v4 power
#'   play, a quarter on the kill), so a unit's skaters add up to its value. A
#'   pulled goalie (`6v5`) counts as a power play for the trailing team.
#'
#' @param pbp A play-by-play frame shaped like [load_nhl_pbp_full()] output.
#' @param shifts The same games' [load_nhl_shifts()] rows.
#' @param xg_scored `TRUE` when `pbp` already carries the shot `xg` to use, such
#'   as the published play-by-play's: it is not scored again.
#' @param xg_model `"v1"` scores the shots with [helper_nhl_calculate_xg()],
#'   `"v2"` with [nhl_shot_quality()]. The league rates the values are measured
#'   against are that model's. `NULL` is `"v2"`, as in sportsdataverse-py; with
#'   `xg_scored = TRUE` it is read off `pbp`: `"v2"` when [nhl_shot_quality()]
#'   scored it, else `"v1"` (the published play-by-play).
#' @param players [load_nhl_rosters()] rows for the `"v2"` model: the shooters'
#'   positions and shooting sides.
#'
#' @return A tibble, one row per skater, in decreasing `pp_value`:
#'
#'    |col_name       |type    |description |
#'    |:--------------|:-------|:-----------|
#'    |player_id      |integer |The skater's NHL player id. |
#'    |pp_toi_minutes |double  |Minutes on the power play. |
#'    |pk_toi_minutes |double  |Minutes on the penalty kill. |
#'    |pp_value       |double  |Share of the units' power-play goals above the league rate. |
#'    |pk_value       |double  |Share of the units' goals against kept below the league rate. |
#'
#' @seealso [nhl_skater_war()], which adds these to the 5v5 ratings, and
#'   [load_nhl_special_teams_value()] for the published seasons.
#' @export
#' @examplesIf interactive()
#' # Downloads a season of play-by-play, shifts and rosters, and the shot models.
#' try({
#'   pbp <- load_nhl_pbp_full(2026)
#'   shifts <- load_nhl_shifts(2026)
#'   games <- unique(pbp$game_id)[1:20]
#'   head(nhl_special_teams_value(pbp[pbp$game_id %in% games, ],
#'                                shifts[shifts$game_id %in% games, ],
#'                                players = load_nhl_rosters(2026)))
#' })
nhl_special_teams_value <- function(pbp, shifts, xg_scored = FALSE, xg_model = NULL, players = NULL) {
  xg_model <- .impact_shot_model(pbp, xg_scored, xg_model)
  if (NROW(pbp) == 0 || NROW(shifts) == 0) {
    return(.special_teams_empty())
  }
  scored <- .impact_score_shots(pbp, xg_scored, xg_model, players)
  .special_teams_from_stints(nhl_build_stints(shifts, .by_event_idx(scored)), .NHL_IMPACT[[xg_model]])
}

.special_teams_from_stints <- function(stints, cfg) {
  men <- .parse_strength(stints$strength_state)
  uneven <- !is.na(men$home) & men$home != men$away & stints$duration > 0
  if (!any(uneven)) {
    return(.special_teams_empty())
  }
  st <- stints[uneven, ]
  home_pp <- men$home[uneven] > men$away[uneven]
  xgf <- ifelse(home_pp, st$xgf_home, st$xgf_away)
  # each skater's seconds, and their 1/n share of the unit's seconds and xG
  shares <- function(ids) {
    n <- lengths(ids)
    who <- unlist(ids)
    if (length(who) == 0) {
      return(data.frame(player_id = integer(), toi = double(), share_s = double(), share_xg = double()))
    }
    each <- function(v) rep(v, n)
    sums <- rowsum(cbind(toi = each(st$duration), share_s = each(st$duration / n), share_xg = each(xgf / n)), who)
    data.frame(player_id = as.integer(rownames(sums)), sums)
  }
  pick <- function(home) {
    ids <- st$home_ids
    ids[!home] <- st$away_ids[!home]
    ids
  }
  pp <- shares(pick(home_pp))
  pk <- shares(pick(!home_pp))
  ids <- sort(union(pp$player_id, pk$player_id))
  if (length(ids) == 0) {
    return(.special_teams_empty())
  }
  of <- function(d, col) {
    v <- d[[col]][match(ids, d$player_id)]
    ifelse(is.na(v), 0, v)
  }
  out <- tibble::tibble(
    player_id = ids,
    pp_toi_minutes = of(pp, "toi") / 60,
    pk_toi_minutes = of(pk, "toi") / 60,
    pp_value = of(pp, "share_xg") - cfg$league_xg_rate_pp * of(pp, "share_s") / 3600,
    pk_value = cfg$league_xg_rate_pk * of(pk, "share_s") / 3600 - of(pk, "share_xg")
  )
  out[order(-out$pp_value, out$player_id), ]
}

# The plays in the feed's order, as nhl_skater_rapm() has always passed them on.
.by_event_idx <- function(scored) {
  if (!"event_idx" %in% names(scored)) return(scored)
  scored[order(scored$event_idx, na.last = FALSE, method = "radix"), , drop = FALSE]
}
