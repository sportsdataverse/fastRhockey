# nhl_microstats.R -- faceoff, penalty, passing and zone-entry value from the NHL's own play-by-play feed, and the
# EDGE skating value: ports of sportsdataverse-py's nhl_microstat_pbp.py, nhl_faceoff_value.py, nhl_penalty_value.py,
# nhl_expected_assists.py, nhl_zone_transitions.py and nhl_edge_value.py.
#
# They read the api-web feed's fields (zone code, situation code, penalty type), which the released play-by-play does
# not carry, so their input is nhl_microstat_pbp(), not load_nhl_pbp_full(). The goal values come from the
# `nhl_xg_models` release (nhl_microstat_constants.json).

# Output column -> where it sits in a play. Ids are integers here; sportsdataverse-py carries them as text.
.microstat_fields <- list(
  time_in_period = "timeInPeriod", type_desc_key = "typeDescKey",
  event_owner_team_id = c("details", "eventOwnerTeamId"), zone_code = c("details", "zoneCode"),
  x_coord = c("details", "xCoord"), y_coord = c("details", "yCoord"), situation_code = "situationCode",
  home_team_id = NA, home_team_defending_side = "homeTeamDefendingSide",
  winning_player_id = c("details", "winningPlayerId"), losing_player_id = c("details", "losingPlayerId"),
  scoring_player_id = c("details", "scoringPlayerId"), assist1_player_id = c("details", "assist1PlayerId"),
  assist2_player_id = c("details", "assist2PlayerId"), shooting_player_id = c("details", "shootingPlayerId"),
  committed_player_id = c("details", "committedByPlayerId"), drawn_player_id = c("details", "drawnByPlayerId"),
  penalty_type_code = c("details", "typeCode"), shot_type = c("details", "shotType")
)
.microstat_needed <- "Pass {.fn nhl_microstat_pbp} output."

.microstat_type <- function(name) {
  if (endsWith(name, "_id")) as.integer else if (endsWith(name, "_coord")) as.double else as.character
}

.microstat_empty <- function() {
  fields <- lapply(stats::setNames(names(.microstat_fields), names(.microstat_fields)),
                   function(n) .microstat_type(n)(character()))
  tibble::as_tibble(c(list(game_id = integer(), season = integer(), event_idx = integer(), period = integer()), fields))
}

.microstat_convert <- function(payload, require_final) {
  id <- payload[["id"]]
  state <- payload[["gameState"]] %||% NA_character_
  if (require_final && !(state %in% c("FINAL", "OFF"))) {
    cli::cli_abort(c(
      "Game {id %||% 'without an id'} is not final (its state is {.val {state}}), so its plays would be partial.",
      "i" = "Pass only finished games, or {.code require_final = FALSE}."
    ))
  }
  plays <- payload[["plays"]]
  if (is.null(id) || NROW(plays) == 0) {
    return(.microstat_empty())
  }
  if (!is.data.frame(plays)) { # read with simplifyVector = FALSE
    plays <- jsonlite::fromJSON(jsonlite::toJSON(plays, auto_unbox = TRUE, digits = NA, null = "null"))
  }
  n <- nrow(plays)
  pick <- function(path) {
    v <- plays[[path[1]]]
    if (length(path) == 2) v <- if (is.null(v)) NULL else v[[path[2]]]
    if (is.null(v)) rep(NA, n) else v
  }
  season <- as.character(payload[["season"]] %||% "")
  out <- list(
    game_id = rep(as.integer(id), n),
    # api-web's 20232024 -> 2024; an NHL game id leads with the season's start year
    season = rep(if (nchar(season) == 8) as.integer(substr(season, 5, 8)) else as.integer(id) %/% 1000000L + 1L, n),
    event_idx = seq_len(n) - 1L,
    period = as.integer(pick(c("periodDescriptor", "number")))
  )
  for (name in setdiff(names(.microstat_fields), "home_team_id")) {
    out[[name]] <- .microstat_type(name)(pick(.microstat_fields[[name]]))
  }
  out$home_team_id <- rep(as.integer(payload[["homeTeam"]][["id"]] %||% NA), n)
  tibble::as_tibble(out)[, names(.microstat_empty())]
}

#' **NHL play-by-play for the microstat values**
#'
#' @description The NHL's own play-by-play feed in the shape
#'   [nhl_faceoff_value()], [nhl_penalty_value()], [nhl_expected_assists()] and
#'   [nhl_zone_transitions()] read: one row per play, with the zone, the
#'   situation code, the penalty type and who took part. Ports of
#'   sportsdataverse-py's `nhl_microstat_pbp()` and `nhl_web_pbp_to_microstat()`.
#'
#'   `nhl_microstat_pbp()` requests each game from
#'   `api-web.nhle.com/v1/gamecenter/{game_id}/play-by-play`, one at a time.
#'   `nhl_web_pbp_to_microstat()` converts payloads you already have and makes
#'   no request. The released play-by-play ([load_nhl_pbp_full()]) has no zone,
#'   situation or penalty-type code, so it can't stand in.
#'
#' @param game_ids NHL game ids, such as `2023020001`. A season's are in
#'   [load_nhl_schedule()].
#' @param sleep_seconds Seconds to wait between two requests.
#' @param require_final Stop on a game that is not final, whose plays would be
#'   missing or partial. `FALSE` keeps what there is.
#' @param payloads One raw payload, or a list of them: the feed's JSON as
#'   [jsonlite::fromJSON()] reads it (unflattened).
#'
#' @details Ids are integers, so they join [load_nhl_schedule()] and
#'   [load_nhl_rosters()]; sportsdataverse-py's frame carries them as text. The
#'   goal values the four functions use were fitted on regular-season games.
#'
#' @return A tibble, one row per play, in the feed's order.
#'   `nhl_microstat_pbp()` returns `NULL` and says why when a game could not be
#'   read, never the games before it.
#'
#'    |col_name                 |type      |description |
#'    |:------------------------|:---------|:-----------|
#'    |game_id                  |integer   |The game's id. |
#'    |season                   |integer   |Season end year. |
#'    |event_idx                |integer   |The play's number in its game, from 0. |
#'    |period                   |integer   |Period number. |
#'    |time_in_period           |character |Time played in the period, `MM:SS`. |
#'    |type_desc_key            |character |Play type, such as `faceoff` or `shot-on-goal`. |
#'    |event_owner_team_id      |integer   |Team the play belongs to. |
#'    |zone_code                |character |`O`, `N` or `D`, from that team's side. |
#'    |x_coord                  |double    |Feet from center ice, along the rink. |
#'    |y_coord                  |double    |Feet from center ice, across it. |
#'    |situation_code           |character |Away goalie, away skaters, home skaters, home goalie, as four digits. |
#'    |home_team_id             |integer   |The home team. |
#'    |home_team_defending_side |character |`left` or `right`. |
#'    |winning_player_id        |integer   |Faceoff winner. |
#'    |losing_player_id         |integer   |Faceoff loser. |
#'    |scoring_player_id        |integer   |Goal scorer. |
#'    |assist1_player_id        |integer   |First assist. |
#'    |assist2_player_id        |integer   |Second assist. |
#'    |shooting_player_id       |integer   |Shooter of a shot that did not score. |
#'    |committed_player_id      |integer   |Who took the penalty. |
#'    |drawn_player_id          |integer   |Who drew it. |
#'    |penalty_type_code        |character |`MIN`, `MAJ`, `BEN`, ... |
#'    |shot_type                |character |Shot type, such as `wrist`. |
#'
#' @export
#' @examples
#' \donttest{
#'   try(nhl_microstat_pbp(2023020001))
#' }
nhl_microstat_pbp <- function(game_ids, sleep_seconds = 0.25, require_final = TRUE) {
  ids <- .as_num_id(game_ids)
  if (length(ids) == 0 || anyNA(ids)) {
    cli::cli_abort("{.arg game_ids} must be one or more NHL game ids.")
  }
  tryCatch(
    expr = .fastRhockey_with_warnings("nhl_microstat_pbp", {
      games <- lapply(seq_along(ids), function(i) {
        if (i > 1 && sleep_seconds > 0) Sys.sleep(sleep_seconds)
        res <- .retry_request(paste0("https://api-web.nhle.com/v1/gamecenter/", format(ids[i], scientific = FALSE),
                                     "/play-by-play"))
        check_status(res)
        .microstat_convert(jsonlite::fromJSON(.resp_text(res)), require_final)
      })
      dplyr::bind_rows(games)
    }),
    error = function(e) {
      message(glue::glue("{Sys.time()}: Error fetching the play-by-play for the microstat values: {conditionMessage(e)}"))
      NULL
    }
  )
}

#' @rdname nhl_microstat_pbp
#' @export
nhl_web_pbp_to_microstat <- function(payloads, require_final = TRUE) {
  if (!is.list(payloads)) {
    cli::cli_abort("{.arg payloads} must be a payload read with {.fn jsonlite::fromJSON}, or a list of them.")
  }
  if (any(c("plays", "gameState", "id") %in% names(payloads))) payloads <- list(payloads)
  dplyr::bind_rows(c(list(.microstat_empty()), lapply(payloads, .microstat_convert, require_final = require_final)))
}

.microstat_constants <- function() .nhl_model_constants("nhl_microstat_constants.json")[["constants"]][["nhl"]]

# L2-penalized logistic regression (scikit-learn's LogisticRegression at C = 1: half the squared coefficients plus
# the summed log loss, the intercept not penalized), solved to rounding by Newton steps with halving.
.l2_logistic <- function(x, y) {
  x <- cbind(1, x)
  penalty <- c(0, rep(1, ncol(x) - 1))
  loss <- function(b) {
    z <- as.numeric(x %*% b)
    sum(ifelse(z > 0, z + log1p(exp(-z)), log1p(exp(z))) - y * z) + sum(penalty * b^2) / 2
  }
  beta <- numeric(ncol(x))
  best <- loss(beta)
  for (i in seq_len(100)) {
    p <- stats::plogis(as.numeric(x %*% beta))
    gradient <- as.numeric(crossprod(x, p - y)) + penalty * beta
    step <- solve(crossprod(x, x * (p * (1 - p))) + diag(penalty, length(penalty)), gradient)
    size <- 1
    while (size > 1e-10 && loss(beta - size * step) > best + 1e-9) size <- size / 2
    beta <- beta - size * step
    best <- loss(beta)
    if (max(abs(size * step)) < 1e-12) break
  }
  beta
}

.l2_predict <- function(beta, x) stats::plogis(as.numeric(cbind(1, x) %*% beta))

.sum_by <- function(values, id) {
  sums <- rowsum(as.matrix(as.data.frame(values)), id)
  cbind(player_id = as.integer(rownames(sums)), as.data.frame(sums, row.names = FALSE))
}

# ---- faceoffs ----

.faceoff_empty <- function() {
  tibble::tibble(
    player_id = integer(), faceoffs_taken = integer(), faceoffs_won = integer(), fo_win_pct = double(),
    fo_win_pct_above_exp = double(), faceoff_value = double()
  )
}

# Two rows a faceoff, one per taker, each seen from the taker's side: the feed's zone is the winner's.
.faceoff_takers <- function(fo) {
  home_win <- fo$event_owner_team_id == fo$home_team_id
  code <- as.character(fo$situation_code)
  code[!grepl("^[0-9]{4}$", code)] <- NA
  away <- as.integer(substr(code, 2, 2))
  home <- as.integer(substr(code, 3, 3))
  own <- ifelse(home_win, home, away)
  other <- ifelse(home_win, away, home)
  strength <- ifelse(own == other, "even", ifelse(own > other, "pp", "pk"))
  flip <- function(v, a, b) ifelse(v %in% a, b, ifelse(v %in% b, a, v))
  out <- data.frame(
    player_id = c(fo$winning_player_id, fo$losing_player_id),
    zone = c(fo$zone_code, flip(fo$zone_code, "O", "D")),
    strength = c(strength, flip(strength, "pp", "pk")),
    is_home = as.numeric(c(home_win, !home_win)),
    won = rep(c(1, 0), each = nrow(fo))
  )
  out[!is.na(out$player_id), , drop = FALSE]
}

#' **NHL faceoff value**
#'
#' @description Each player's faceoff wins above what the zone, the skater
#'   counts and home ice would give, and what those wins are worth. A port of
#'   sportsdataverse-py's `nhl_faceoff_value()`.
#'
#'   The expectation is a logistic model of winning on the taker's zone,
#'   strength (`even`, `pp` or `pk`) and home ice, fitted on the faceoffs in
#'   `pbp` (0.5 for everyone below 20 rows). `faceoff_value` adds up wins above
#'   it, each weighted by the zone's value after a faceoff (offensive zone 1).
#'
#' @param pbp [nhl_microstat_pbp()] output.
#'
#' @details sportsdataverse-py stops its fit at scikit-learn's tolerance; this
#'   one is solved to rounding. On 60 games the two differ by at most 0.012 in
#'   `faceoff_value`.
#'
#'   The weights are read from the `nhl_xg_models` release (downloaded once and
#'   cached), as in the other microstat functions.
#'
#' @return A tibble, one row per player, in decreasing `faceoff_value`:
#'
#'    |col_name             |type    |description |
#'    |:--------------------|:-------|:-----------|
#'    |player_id            |integer |NHL player id. |
#'    |faceoffs_taken       |integer |Faceoffs taken. |
#'    |faceoffs_won         |integer |Faceoffs won. |
#'    |fo_win_pct           |double  |Share won, 0 to 1. |
#'    |fo_win_pct_above_exp |double  |Share won above the expected share. |
#'    |faceoff_value        |double  |Wins above expected, weighted by zone. |
#'
#' @seealso [nhl_penalty_value()], [nhl_expected_assists()], [nhl_zone_transitions()].
#' @export
#' @examples
#' \donttest{
#'   try(nhl_faceoff_value(nhl_microstat_pbp(2023020001:2023020005)))
#' }
nhl_faceoff_value <- function(pbp) {
  .need_columns(pbp, c("type_desc_key", "zone_code", "situation_code", "winning_player_id", "losing_player_id",
                       "event_owner_team_id", "home_team_id"), "pbp", .microstat_needed)
  fo <- pbp[pbp$type_desc_key %in% "faceoff", ]
  if (anyNA(fo$event_owner_team_id) || anyNA(fo$home_team_id)) {
    cli::cli_abort("Every faceoff in {.arg pbp} needs an {.field event_owner_team_id} and a {.field home_team_id}.")
  }
  takers <- .faceoff_takers(fo)
  if (nrow(takers) == 0) {
    return(.faceoff_empty())
  }
  expected <- rep(0.5, nrow(takers))
  if (nrow(takers) >= 20 && length(unique(takers$won)) == 2) {
    # one column per value seen; a missing zone or strength is in none
    dummies <- function(v) vapply(sort(unique(v)), function(u) as.numeric(v %in% u), numeric(length(v)))
    x <- cbind(takers$is_home, dummies(takers$zone), dummies(takers$strength))
    expected <- .l2_predict(.l2_logistic(x, takers$won), x)
  }
  weights <- unlist(.microstat_constants()$faceoff_zone_weights)
  weight <- unname(weights[takers$zone])
  weight[is.na(weight)] <- 0
  s <- .sum_by(list(taken = 1 + 0 * expected, won = takers$won, expected = expected,
                    value = (takers$won - expected) * weight), takers$player_id)
  out <- tibble::tibble(
    player_id = s$player_id, faceoffs_taken = as.integer(s$taken), faceoffs_won = as.integer(s$won),
    fo_win_pct = s$won / s$taken, fo_win_pct_above_exp = (s$won - s$expected) / s$taken, faceoff_value = s$value
  )
  out[order(-out$faceoff_value, out$player_id), ]
}

# ---- penalties ----

#' **NHL penalty value**
#'
#' @description Each player's penalties drawn and taken, and what the
#'   difference is worth in goals: the net minors times a minor's value plus
#'   the net majors times a major's. A port of sportsdataverse-py's
#'   `nhl_penalty_value()`.
#'
#' @inheritParams nhl_faceoff_value
#'
#' @details Minors are the feed's `MIN` and majors its `MAJ`, `MAJ-DBL` and
#'   `MATCH`; bench minors, misconducts and penalty shots count as neither. A
#'   penalty nobody is named for (many list no drawer) leaves that side out, so
#'   the league does not add up to zero.
#'
#' @return A tibble, one row per player, in decreasing `net_penalty_value`:
#'
#'    |col_name          |type    |description |
#'    |:-----------------|:-------|:-----------|
#'    |player_id         |integer |NHL player id. |
#'    |penalties_drawn   |integer |Minors and majors drawn. |
#'    |penalties_taken   |integer |Minors and majors taken. |
#'    |minors_drawn      |integer |Minors drawn. |
#'    |minors_taken      |integer |Minors taken. |
#'    |majors_drawn      |integer |Majors drawn. |
#'    |majors_taken      |integer |Majors taken. |
#'    |net_penalties     |integer |Drawn less taken. |
#'    |net_penalty_value |double  |Expected goals gained. |
#'
#' @seealso [nhl_faceoff_value()].
#' @export
#' @examples
#' \donttest{
#'   try(nhl_penalty_value(nhl_microstat_pbp(2023020001:2023020005)))
#' }
nhl_penalty_value <- function(pbp) {
  .need_columns(pbp, c("type_desc_key", "committed_player_id", "drawn_player_id", "penalty_type_code"), "pbp",
                .microstat_needed)
  pen <- pbp[pbp$type_desc_key %in% "penalty", ]
  minor <- as.numeric(pen$penalty_type_code %in% "MIN")
  major <- as.numeric(pen$penalty_type_code %in% c("MAJ", "MAJ-DBL", "MATCH"))
  who <- c(pen$committed_player_id, pen$drawn_player_id)
  taken <- rep(c(1, 0), each = nrow(pen))
  named <- !is.na(who)
  if (!any(named)) {
    return(tibble::tibble(
      player_id = integer(), penalties_drawn = integer(), penalties_taken = integer(), minors_drawn = integer(),
      minors_taken = integer(), majors_drawn = integer(), majors_taken = integer(), net_penalties = integer(),
      net_penalty_value = double()
    ))
  }
  s <- .sum_by(lapply(list(minors_drawn = minor * (1 - taken), minors_taken = minor * taken,
                           majors_drawn = major * (1 - taken), majors_taken = major * taken), `[`, named), who[named])
  value <- .microstat_constants()
  net <- (s$minors_drawn - s$minors_taken) * value$pp_goal_value +
    (s$majors_drawn - s$majors_taken) * value$major_penalty_value
  s[] <- lapply(s, as.integer)
  drawn <- s$minors_drawn + s$majors_drawn
  took <- s$minors_taken + s$majors_taken
  out <- tibble::tibble(
    player_id = s$player_id, penalties_drawn = drawn, penalties_taken = took, minors_drawn = s$minors_drawn,
    minors_taken = s$minors_taken, majors_drawn = s$majors_drawn, majors_taken = s$majors_taken,
    net_penalties = drawn - took, net_penalty_value = net
  )
  out[order(-out$net_penalty_value, out$player_id), ]
}

# ---- assists ----

.assist_shot_types <- c("wrist", "slap", "snap", "backhand", "tip-in", "wrap-around", "deflected")

.assist_features <- function(shots) {
  along <- 89 - abs(shots$x_coord)
  x <- cbind(sqrt(along^2 + shots$y_coord^2), atan2(abs(shots$y_coord), along),
             vapply(.assist_shot_types, function(t) as.numeric(shots$shot_type %in% t), numeric(nrow(shots))))
  x[is.na(x)] <- 0
  x
}

# sdv-py fit_shot_xg(): the chance each goal's shot had, from a distance, angle and shot-type model of the frame's own
# shots; the plain goal rate below 200 of them.
.assist_goal_xg <- function(pbp, goals) {
  shots <- pbp[pbp$type_desc_key %in% c("goal", "shot-on-goal", "missed-shot", "blocked-shot") &
                 !is.na(pbp$x_coord) & !is.na(pbp$y_coord), ]
  scored <- as.numeric(shots$type_desc_key == "goal")
  if (nrow(shots) < 200 || length(unique(scored)) < 2) {
    return(rep(sum(scored) / max(nrow(shots), 1), nrow(goals)))
  }
  .l2_predict(.l2_logistic(.assist_features(shots), scored), .assist_features(goals))
}

#' **NHL expected assists**
#'
#' @description Each player's first and second assists beside an expected
#'   number, where an assist on a more dangerous shot counts for more. A port of
#'   sportsdataverse-py's `nhl_expected_assists()`.
#'
#'   A goal's danger is its shot's expected goals divided by the average over
#'   the goals in `pbp`, from a logistic model of distance, angle and shot type
#'   fitted on the shots in `pbp`. So expected and real assists add up to about
#'   the same number. A positive `assists_above_expected` means the player's
#'   assisted goals came from less dangerous shots than the average goal.
#'
#' @inheritParams nhl_faceoff_value
#'
#' @details sportsdataverse-py stops its fit at scikit-learn's tolerance; this
#'   one is solved to rounding. On 60 games the two differ by at most 0.013 in
#'   each kind of expected assist.
#'
#' @return A tibble, one row per player with an assist, in decreasing
#'   `assists_above_expected`:
#'
#'    |col_name               |type    |description |
#'    |:----------------------|:-------|:-----------|
#'    |player_id              |integer |NHL player id. |
#'    |primary_assists        |integer |First assists. |
#'    |secondary_assists      |integer |Second assists. |
#'    |x_primary_assists      |double  |Expected first assists. |
#'    |x_secondary_assists    |double  |Expected second assists. |
#'    |assists_above_expected |double  |Assists less expected assists. |
#'    |primary_share          |double  |First assists as a share of all. |
#'
#' @seealso [nhl_faceoff_value()].
#' @export
#' @examples
#' \donttest{
#'   try(nhl_expected_assists(nhl_microstat_pbp(2023020001:2023020005)))
#' }
nhl_expected_assists <- function(pbp) {
  .need_columns(pbp, c("type_desc_key", "x_coord", "y_coord", "shot_type", "assist1_player_id", "assist2_player_id"),
                "pbp", .microstat_needed)
  goals <- pbp[pbp$type_desc_key %in% "goal", ]
  who <- c(goals$assist1_player_id, goals$assist2_player_id)
  named <- !is.na(who)
  if (!any(named)) {
    return(tibble::tibble(
      player_id = integer(), primary_assists = integer(), secondary_assists = integer(), x_primary_assists = double(),
      x_secondary_assists = double(), assists_above_expected = double(), primary_share = double()
    ))
  }
  danger <- .assist_goal_xg(pbp, goals)
  danger <- if (mean(danger) == 0) rep(1, length(danger)) else danger / mean(danger)
  first <- rep(c(1, 0), each = nrow(goals))
  s <- .sum_by(lapply(list(primary = first, secondary = 1 - first, x_primary = danger * first,
                           x_secondary = danger * (1 - first)), `[`, named), who[named])
  out <- tibble::tibble(
    player_id = s$player_id, primary_assists = as.integer(s$primary), secondary_assists = as.integer(s$secondary),
    x_primary_assists = s$x_primary, x_secondary_assists = s$x_secondary,
    assists_above_expected = s$primary + s$secondary - (s$x_primary + s$x_secondary),
    primary_share = s$primary / (s$primary + s$secondary)
  )
  out[order(-out$assists_above_expected, out$player_id), ]
}

# ---- zone entries and exits ----

# Mean expected goals in the eight seconds after each, from sportsdataverse-py. They come with the package because they
# only mean something beside the rule that finds the entries: a team's previous zone is looked up within the period.
.ZONE_VALUES <- c(controlled = 0.1103, dump = 0.0533, exit = 0.0077)

.possession_types <- c("faceoff", "shot-on-goal", "goal", "missed-shot", "takeaway", "giveaway")

# sdv-py infer_zone_transitions(): one row per entry or exit read off the possession plays.
.zone_events <- function(pbp, window, tags = NULL) {
  poss <- pbp[pbp$type_desc_key %in% .possession_types, ]
  poss <- poss[order(poss$game_id, poss$event_idx), ]
  clock <- strsplit(as.character(poss$time_in_period), ":", fixed = TRUE)
  secs <- vapply(clock, function(p) if (length(p) >= 2) as.numeric(p[1]) * 60 + as.numeric(p[2]) else NA_real_,
                 numeric(1))
  team <- poss$event_owner_team_id
  before <- .lag_within(poss$zone_code, paste(poss$game_id, poss$period, team))
  next_team <- .lag_within(team, poss$game_id, -1L)
  # the clock restarts each period: a step back is the next period, where nothing says who kept the puck
  wait <- .lag_within(secs, poss$game_id, -1L) - secs
  wait[!is.na(wait) & wait < 0] <- NA
  entry <- before %in% c("N", "D") & poss$zone_code %in% "O"
  exit <- before %in% "D" & poss$zone_code %in% "N"
  out <- tibble::tibble(
    game_id = poss$game_id, event_idx = as.integer(poss$event_idx),
    player_id = ifelse(poss$type_desc_key == "faceoff", poss$winning_player_id, poss$shooting_player_id),
    team_id = team, transition_type = ifelse(entry, "entry", "exit"),
    controlled = !is.na(wait) & wait <= window & next_team == team, seconds_to_next = wait
  )[entry | exit, ]
  if (NROW(tags) > 0) {
    .need_columns(tags, c("game_id", "event_idx", "controlled"), "tags")
    tag <- as.logical(tags$controlled)[match(paste(out$game_id, out$event_idx),
                                             paste(.as_num_id(tags$game_id), .as_num_id(tags$event_idx)))]
    out$controlled <- ifelse(is.na(tag), out$controlled, tag)
  }
  out
}

#' **NHL zone entries and exits**
#'
#' @description Each player's entries into the offensive zone, split into
#'   controlled and dumped in, exits from the defensive zone, and what they are
#'   worth in expected goals. A port of sportsdataverse-py's
#'   `nhl_zone_transitions()`.
#'
#'   The feed does not record entries, so these are read off the plays that show
#'   who has the puck. A team's play in the offensive zone after one of its own
#'   in the neutral or defensive zone is an entry; one in the neutral zone after
#'   the defensive zone is an exit. A team's first such play of a period is
#'   neither. An entry is controlled when the same team
#'   also makes the very next such play within four seconds. Treat the
#'   controlled share as an approximation, or pass `tags`.
#'
#' @inheritParams nhl_faceoff_value
#' @param tags Optional hand-tagged entries (`game_id`, `event_idx`,
#'   `controlled`), which replace the guess for the plays they name.
#'
#' @details A play with no faceoff winner or shooter (a goal, a giveaway or a
#'   takeaway) belongs to nobody here. sportsdataverse-py returns those in a row
#'   with no player; this function leaves that row out.
#'
#' @return A tibble, one row per player, in decreasing `entry_value`:
#'
#'    |col_name              |type    |description |
#'    |:---------------------|:-------|:-----------|
#'    |player_id             |integer |NHL player id. |
#'    |controlled_entries    |integer |Entries with the puck kept. |
#'    |dump_entries          |integer |Other entries. |
#'    |exits                 |integer |Exits from the defensive zone. |
#'    |controlled_entry_rate |double  |Controlled share of entries; `NaN` with none. |
#'    |entry_value           |double  |Expected goals from the entries. |
#'    |exit_value            |double  |Expected goals from the exits. |
#'
#' @seealso [nhl_faceoff_value()].
#' @export
#' @examples
#' \donttest{
#'   try(nhl_zone_transitions(nhl_microstat_pbp(2023020001:2023020005)))
#' }
nhl_zone_transitions <- function(pbp, tags = NULL) {
  .need_columns(pbp, c("game_id", "event_idx", "time_in_period", "type_desc_key", "event_owner_team_id", "zone_code",
                       "winning_player_id", "shooting_player_id", "period"), "pbp", .microstat_needed)
  window <- .microstat_constants()$controlled_window_s
  moves <- .zone_events(pbp, window, tags)
  moves <- moves[!is.na(moves$player_id), ]
  if (nrow(moves) == 0) {
    return(tibble::tibble(
      player_id = integer(), controlled_entries = integer(), dump_entries = integer(), exits = integer(),
      controlled_entry_rate = double(), entry_value = double(), exit_value = double()
    ))
  }
  entry <- moves$transition_type == "entry"
  s <- .sum_by(list(kept = as.numeric(entry & moves$controlled %in% TRUE),
                    dumped = as.numeric(entry & moves$controlled %in% FALSE), exits = as.numeric(!entry)),
               moves$player_id)
  out <- tibble::tibble(
    player_id = s$player_id, controlled_entries = as.integer(s$kept), dump_entries = as.integer(s$dumped),
    exits = as.integer(s$exits), controlled_entry_rate = s$kept / (s$kept + s$dumped),
    entry_value = s$kept * .ZONE_VALUES[["controlled"]] + s$dumped * .ZONE_VALUES[["dump"]],
    exit_value = s$exits * .ZONE_VALUES[["exit"]]
  )
  out[order(-out$entry_value, out$player_id), ]
}

# ---- EDGE skating ----

#' **NHL EDGE skating value**
#'
#' @description One number for a skater's tracked skating: top speed, distance,
#'   bursts of 20 to 22 mph and share of time in the offensive zone, each put on
#'   the scale of the skaters given and averaged. A port of sportsdataverse-py's
#'   `nhl_edge_skating_value()`.
#'
#' @param detail_frames The skaters to rank, one row each: `player_id`,
#'   `season`, `top_speed`, `distance_km`, `speed_bursts_20`, `oz_time_pct`, and
#'   `dz_time_pct` for `include_zone_balance`. The `nhl_edge_skater_*()`
#'   functions have them. Values are relative to the skaters in it, so pass a
#'   season, not one player.
#' @param method `"zscore"` averages standard scores; `"percentile"` averages
#'   percentile ranks, which one extreme value moves less.
#' @param include_zone_balance Adds a fifth part, offensive less defensive zone
#'   time.
#'
#' @details It has no adjustment for the team: a skater on a team that keeps the
#'   puck spends more time in the offensive zone whoever they are.
#'
#' @return A tibble, one row per skater, in the order given:
#'
#'    |col_name           |type    |description |
#'    |:------------------|:-------|:-----------|
#'    |player_id          |integer |NHL player id. |
#'    |season             |integer |Season end year. |
#'    |top_speed          |double  |Top speed, as given. |
#'    |distance_km        |double  |Distance, as given. |
#'    |speed_bursts_20    |double  |Bursts of 20 to 22 mph, as given. |
#'    |oz_time_pct        |double  |Offensive-zone share of time, as given. |
#'    |skating_value      |double  |The average. |
#'    |skating_value_rank |integer |1 is the highest. |
#'
#'   With `include_zone_balance` and a `dz_time_pct` column, also
#'   `oz_dz_time_balance`.
#'
#' @seealso [nhl_edge_skater_detail()].
#' @export
#' @examples
#' # Three skaters' 2023-24 EDGE pages.
#' skaters <- data.frame(
#'   player_id = c(8471218, 8473446, 8473449), season = 2024,
#'   top_speed = c(35.99, 34.142, 35.483), distance_km = c(170.204, 209.8773, 224.8889),
#'   speed_bursts_20 = c(69, 11, 41), oz_time_pct = c(0.42078722, 0.38063995, 0.42274787)
#' )
#' try(nhl_edge_skating_value(skaters))
nhl_edge_skating_value <- function(detail_frames, method = c("zscore", "percentile"), include_zone_balance = FALSE) {
  method <- rlang::arg_match(method)
  parts <- c("top_speed", "distance_km", "speed_bursts_20", "oz_time_pct")
  .need_columns(detail_frames, c("player_id", "season", parts), "detail_frames")
  d <- as.data.frame(detail_frames)
  out <- tibble::tibble(player_id = .as_int_id(d$player_id), season = .as_int_id(d$season))
  for (p in parts) out[[p]] <- as.numeric(d[[p]])
  values <- as.list(out[parts])
  if (include_zone_balance && "dz_time_pct" %in% names(d)) {
    values$oz_dz_time_balance <- out$oz_time_pct - as.numeric(d$dz_time_pct)
  }
  if (nrow(out) == 0) {
    out$skating_value <- double()
    out$skating_value_rank <- integer()
    return(out)
  }
  weight <- unlist(.microstat_constants()$edge_component_weights)[names(values)]
  scaled <- lapply(values, function(v) {
    if (method == "percentile") {
      if (length(v) == 1) return(0.5)
      return((rank(v, na.last = "keep") - 1) / (length(v) - 1))
    }
    s <- stats::sd(v, na.rm = TRUE)
    if (is.na(s) || s == 0) rep(0, length(v)) else (v - mean(v, na.rm = TRUE)) / s
  })
  out$skating_value <- as.numeric(Reduce(`+`, Map(`*`, scaled, weight))) / sum(weight)
  # rounded, so two skaters who tie do not swap places over the last bit
  out$skating_value_rank <- as.integer(rank(-round(out$skating_value, 12), ties.method = "first", na.last = "keep"))
  if (!is.null(values$oz_dz_time_balance)) out$oz_dz_time_balance <- values$oz_dz_time_balance
  out
}
