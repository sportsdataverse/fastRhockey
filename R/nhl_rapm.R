#' **Constant-personnel stints from NHL shift charts**
#'
#' @description Folds [load_nhl_shifts()] line changes into contiguous
#'   intervals with the same skaters on the ice, a port of sportsdataverse-py's
#'   `build_stints()` (`sportsdataverse.nhl.nhl_rapm`). It is the input to
#'   [nhl_skater_rapm()].
#'
#'   Per game, each shift row's team (`event_team`, a full name) is matched to
#'   the game's `home_abbr` / `away_abbr` from `scored`, and the `ids_on` /
#'   `ids_off` changes are applied in time order to a running on-ice set per
#'   side. A new interval starts at every distinct `game_seconds` in the shift
#'   chart; the last one ends one second after the game's last event.
#'
#' @param shifts A frame shaped like [load_nhl_shifts()] output (`game_id`,
#'   `game_seconds`, `period`, `event_team`, `ids_on`, `ids_off`). A
#'   `team_abbr` column, when present, names each row's team directly.
#' @param scored A play-by-play frame with xG, shaped like
#'   [load_nhl_pbp_full()] after [helper_nhl_calculate_xg()]: `game_id`,
#'   `game_seconds`, `home_abbr`, `away_abbr`, `event_team_abbr`, `xg`,
#'   `home_goalie_id`, `away_goalie_id`, `strength_state` and `event_type`.
#' @param as_of Optional `game_seconds` cutoff (the leakage boundary): events
#'   at or after it are dropped before any sum, intervals that start at or
#'   after it are dropped, and one that straddles it ends at it.
#'
#' @details These rules follow sportsdataverse-py exactly:
#'
#'   * A shot or goal at a change second counts for the interval that ends
#'     there (the players on the ice before the change). xG sums over
#'     `(start_s, end_s]` (the first interval also takes its own start second),
#'     while the goalies and `strength_state` come from the events in
#'     `[start_s, end_s)`, or from the xG window when that is empty.
#'   * The goalies and `strength_state` are each column's most common value in
#'     the interval (the smallest on a tie). An interval with no event keeps
#'     the latest earlier event's values, unless a goalie that the game's events
#'     name came on or went off at its start (then they are `NA` until the next
#'     event), and its `strength_state` is `NA` when its skater counts match
#'     neither the label nor the interval that set it.
#'   * Shift charts do not mark goalies, so `home_goalie` / `away_goalie` come
#'     from the events, or are the one goalie the chart has on that side. No
#'     goalie the game's events name stays in `home_ids` / `away_ids`.
#'   * The play-by-play's own line-change rows (`event_type` `CHANGE`) are not
#'     read as events, unless `shifts` has a `team_abbr` column.
#'
#' @return A tibble, one row per interval:
#'
#'    |col_name       |type      |description |
#'    |:--------------|:---------|:-----------|
#'    |game_id        |integer   |The game's id. |
#'    |period         |integer   |Period of the shift-chart change that starts the interval. |
#'    |start_s        |integer   |Interval start, in game seconds. |
#'    |end_s          |integer   |Interval end, in game seconds. |
#'    |duration       |integer   |`end_s - start_s`. |
#'    |home_ids       |list      |Home skater ids on the ice (integer vectors, ascending; goalie removed). |
#'    |away_ids       |list      |Away skater ids on the ice. |
#'    |home_goalie    |integer   |Home goalie on the ice, from the events. |
#'    |away_goalie    |integer   |Away goalie on the ice. |
#'    |strength_state |character |Strength label from the events, such as `5v5`. |
#'    |xgf_home       |double    |Home xG in the interval. |
#'    |xgf_away       |double    |Away xG in the interval. |
#'
#' @seealso [nhl_skater_rapm()].
#' @export
#' @examplesIf interactive()
#' # Downloads a season of play-by-play, shifts and the xG models.
#' try({
#'   gid <- 2025020001
#'   pbp <- load_nhl_pbp_full(2026)
#'   shifts <- load_nhl_shifts(2026)
#'   scored <- helper_nhl_calculate_xg(pbp[pbp$game_id == gid, ])
#'   head(nhl_build_stints(shifts[shifts$game_id == gid, ], scored))
#' })
nhl_build_stints <- function(shifts, scored, as_of = NULL) {
  empty <- .stints_empty()
  if (is.null(shifts) || nrow(shifts) == 0) {
    return(empty)
  }
  has_abbr <- "team_abbr" %in% names(shifts)
  shifts <- as.data.frame(shifts)
  scored <- as.data.frame(scored)

  # Each game's teams: the first event with a home_abbr.
  has_home <- which(!is.na(scored$home_abbr))
  first_row <- has_home[!duplicated(.as_num_id(scored$game_id[has_home]))]
  team_gid <- .as_num_id(scored$game_id[first_row])
  team_home <- as.character(scored$home_abbr[first_row])
  team_away <- as.character(scored$away_abbr[first_row])

  # The NHL play-by-play's line-change rows are not events: their goalie and
  # strength describe a moment mid-change. A chart that names `team_abbr` (the
  # PWHL's) comes with CHANGE rows that carry the last valid strength; keep them.
  if ("event_type" %in% names(scored) && !has_abbr) {
    scored <- scored[!(scored$event_type %in% "CHANGE"), , drop = FALSE]
  }
  if (!is.null(as_of) && nrow(scored) > 0) {
    keep <- !is.na(scored$game_seconds) & scored$game_seconds < as_of
    scored <- scored[keep, , drop = FALSE]
  }

  if (has_abbr) {
    team <- as.character(shifts$team_abbr)
  } else {
    full_name <- as.character(shifts$event_team)
    team <- .nhl_team_abbr(full_name)
    unknown <- sort(unique(full_name[is.na(team) & !is.na(full_name)]))
    if (length(unknown) > 0) {
      cli::cli_warn("No abbreviation for the shift-chart team{?s} {.val {unknown}}: the shifts are left out.")
    }
  }

  shift_gid <- .as_num_id(shifts$game_id)
  ord <- order(shift_gid, shifts$game_seconds, na.last = FALSE, method = "radix")
  ord <- ord[!is.na(shift_gid[ord]) & !is.na(shifts$game_seconds[ord])]
  if (length(ord) == 0) {
    return(empty)
  }
  shift_gid <- shift_gid[ord]
  chart <- list(sec = as.numeric(shifts$game_seconds[ord]), team = team[ord], period = shifts$period[ord],
                off = .parse_shift_ids(shifts$ids_off[ord]), on = .parse_shift_ids(shifts$ids_on[ord]))

  # Events in clock order, ties in the frame's own order, missing clocks first.
  ev_ord <- order(scored$game_seconds, na.last = FALSE, method = "radix")
  state_col <- function(col) {
    if (!col %in% names(scored)) return(rep(NA, length(ev_ord)))
    v <- scored[[col]][ev_ord]
    if (is.character(v)) v else .as_num_id(v)
  }
  events <- list(sec = as.numeric(scored$game_seconds)[ev_ord], team = as.character(scored$event_team_abbr)[ev_ord],
                 xg = as.numeric(scored$xg)[ev_ord], hg = state_col("home_goalie_id"),
                 ag = state_col("away_goalie_id"), st = as.character(state_col("strength_state")))

  chart_rows <- split(seq_along(shift_gid), shift_gid)
  event_rows <- split(seq_along(ev_ord), .as_num_id(scored$game_id)[ev_ord])
  gids <- unique(shift_gid)
  games <- lapply(seq_along(gids), function(g) {
    gid <- gids[g]
    hit <- match(gid, team_gid)
    .stints_one_game(
      gid,
      lapply(chart, `[`, chart_rows[[g]]),
      lapply(events, `[`, event_rows[[names(chart_rows)[g]]] %||% integer()),
      team_home[hit], team_away[hit]
    )
  })
  col <- function(name) unlist(lapply(games, `[[`, name), use.names = FALSE)
  ids <- function(name) do.call(c, lapply(games, `[[`, name))
  if (length(col("start_s")) == 0) {
    return(empty)
  }
  out <- tibble::tibble(
    game_id = as.integer(col("game_id")), period = as.integer(col("period")),
    start_s = as.integer(col("start_s")), end_s = as.integer(col("end_s")),
    duration = as.integer(col("end_s") - col("start_s")),
    home_ids = ids("home_ids"), away_ids = ids("away_ids"),
    home_goalie = as.integer(col("home_goalie")), away_goalie = as.integer(col("away_goalie")),
    strength_state = as.character(col("strength_state")),
    xgf_home = as.numeric(col("xgf_home")), xgf_away = as.numeric(col("xgf_away"))
  )
  if (!is.null(as_of)) {
    # a straddling stint keeps only its seconds before the cutoff
    out <- out[out$start_s < as_of, , drop = FALSE]
    out$end_s <- pmin(out$end_s, as.integer(as_of))
    out$duration <- out$end_s - out$start_s
  }
  out
}

.stints_empty <- function() {
  tibble::tibble(
    game_id = integer(), period = integer(), start_s = integer(),
    end_s = integer(), duration = integer(), home_ids = list(),
    away_ids = list(), home_goalie = integer(), away_goalie = integer(),
    strength_state = character(), xgf_home = double(), xgf_away = double()
  )
}

# "1, 2, 3" -> c(1L, 2L, 3L) for each string, dropping "0" and blanks (sdv-py _parse_ids).
.parse_shift_ids <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  lapply(strsplit(x, ", ", fixed = TRUE), function(p) {
    p <- trimws(p)
    as.integer(p[nzchar(p) & p != "0"])
  })
}

# The most common value, the smallest on a tie; strings compare bytewise, as
# Python sorts them (sdv-py _GameEvents.modal_state).
.stint_mode <- function(v) {
  v <- v[!is.na(v)]
  if (length(v) == 0) return(NA)
  u <- unique(v)
  if (length(u) == 1) return(u)
  n <- tabulate(match(v, u))
  sort(u[n == max(n)], method = "radix")[1]
}

# One game's intervals as plain vectors. A season has about 570,000 of them, so
# each interval's events are a range of positions in the game's sorted clock.
.stints_one_game <- function(gid, sub, ev, home_abbr, away_abbr) {
  change_at <- unique(sub$sec)
  boundaries <- change_at
  if (length(ev$sec) > 0 && any(!is.na(ev$sec))) {
    end_boundary <- max(ev$sec, na.rm = TRUE) + 1
    if (end_boundary > boundaries[length(boundaries)]) boundaries <- c(boundaries, end_boundary)
  }
  n_int <- length(boundaries) - 1L
  if (n_int < 1) {
    return(NULL)
  }

  # Running on-ice sets, kept after every change second.
  home <- integer()
  away <- integer()
  slot <- match(sub$sec, change_at)
  snap_home <- rep(list(integer()), length(boundaries))
  snap_away <- snap_home
  period_at <- rep(NA, length(boundaries))
  known <- rep(FALSE, length(boundaries))
  # Python's == on None: a row with no team matches a side with no team
  is_home <- if (is.na(home_abbr)) is.na(sub$team) else sub$team %in% home_abbr
  is_away <- !is_home & (if (is.na(away_abbr)) is.na(sub$team) else sub$team %in% away_abbr)
  for (r in seq_along(slot)) {
    if (is_home[r]) {
      home <- unique(c(home[!home %in% sub$off[[r]]], sub$on[[r]]))
    } else if (is_away[r]) {
      away <- unique(c(away[!away %in% sub$off[[r]]], sub$on[[r]]))
    }
    if (is_home[r] || is_away[r]) {
      period_at[slot[r]] <- sub$period[r]
      known[slot[r]] <- TRUE
    }
    snap_home[[slot[r]]] <- home
    snap_away[[slot[r]]] <- away
  }
  period <- period_at[seq_len(n_int)]
  period[!known[seq_len(n_int)]] <- if (known[1]) period_at[1] else 1L

  # Positions of each interval's events: [start, end) for the goalies and
  # strength, (start, end] for xG (the first interval keeps its start second).
  untimed <- sum(is.na(ev$sec))
  clock <- ev$sec[!is.na(ev$sec)]
  starts <- boundaries[seq_len(n_int)]
  ends <- boundaries[-1]
  before <- function(x) untimed + findInterval(x, clock, left.open = TRUE)
  through <- function(x) untimed + findInterval(x, clock)
  win_lo <- before(starts)
  win_hi <- before(ends)
  xg_lo <- through(c(starts[1] - 1, starts[-1]))
  xg_hi <- through(ends)
  use_xg <- win_lo == win_hi
  win_lo[use_xg] <- xg_lo[use_xg]
  win_hi[use_xg] <- xg_hi[use_xg]
  team_xg <- function(abbr) {
    out <- numeric(n_int)
    if (is.na(abbr)) return(out)
    shots <- which(ev$team == abbr & !is.na(ev$xg))
    if (length(shots) == 0) return(out)
    at <- findInterval(shots, xg_lo + 1)
    ok <- at > 0 & shots <= xg_hi[pmax(at, 1L)]
    sums <- rowsum(ev$xg[shots[ok]], at[ok])
    out[as.integer(rownames(sums))] <- sums[, 1]
    out
  }

  goalies <- unique(c(ev$hg, ev$ag))
  goalies <- as.integer(goalies[!is.na(goalies)])
  named <- function(v, pick, prev) {
    v <- v[!is.na(v)]
    if (length(v) == 0) prev else if (pick == "first") v[1] else v[length(v)]
  }
  last_hg <- named(ev$hg, "first", NA)
  last_ag <- named(ev$ag, "first", NA)
  last_st <- named(ev$st, "first", NA)
  last_on <- NULL
  last_counts <- c(-1L, -1L)
  hg <- ag <- rep(NA_real_, n_int)
  st <- rep(NA_character_, n_int)
  for (i in seq_len(n_int)) {
    h <- snap_home[[i]]
    a <- snap_away[[i]]
    h_goalie <- h %in% goalies
    a_goalie <- a %in% goalies
    on <- sort(unique(c(h[h_goalie], a[a_goalie])))
    if (!is.null(last_on) && !identical(on, last_on)) {
      # a goalie came on or off: the carried labels are stale until the next event
      last_hg <- last_ag <- last_st <- NA
    }
    last_on <- on
    counts <- c(sum(!h_goalie), sum(!a_goalie))
    if (win_lo[i] < win_hi[i]) {
      w <- (win_lo[i] + 1L):win_hi[i]
      hg[i] <- .stint_mode(ev$hg[w])
      ag[i] <- .stint_mode(ev$ag[w])
      st[i] <- .stint_mode(ev$st[w])
      last_hg <- named(ev$hg[w], "last", last_hg)
      last_ag <- named(ev$ag[w], "last", last_ag)
      last_st <- named(ev$st[w], "last", last_st)
      last_counts <- counts
    } else {
      hg[i] <- last_hg
      ag[i] <- last_ag
      # skaters changed without an event (an expired penalty): label unknown
      if (all(counts == last_counts) ||
          last_st %in% c(paste0(counts[1], "v", counts[2]), paste0(counts[2], "v", counts[1]))) {
        st[i] <- last_st
      }
    }
    # A goalie the events do not name is the one the chart has on that side.
    if (is.na(hg[i]) && sum(h_goalie) == 1) hg[i] <- h[h_goalie]
    if (is.na(ag[i]) && sum(a_goalie) == 1) ag[i] <- a[a_goalie]
    snap_home[[i]] <- sort(h[!h_goalie])
    snap_away[[i]] <- sort(a[!a_goalie])
  }
  list(
    game_id = rep(gid, n_int), period = period, start_s = starts, end_s = ends,
    home_ids = snap_home[seq_len(n_int)], away_ids = snap_away[seq_len(n_int)],
    home_goalie = hg, away_goalie = ag, strength_state = st,
    xgf_home = team_xg(home_abbr), xgf_away = team_xg(away_abbr)
  )
}

# sdv-py NHL_TEAM_FULLNAME_TO_ABBR (nhl_player_impact_constants.py): the shift
# chart's full team names to the pbp's abbreviations. A static lookup, not a
# fitted value.
.NHL_TEAM_FULLNAME_TO_ABBR <- c(
  "Anaheim Ducks" = "ANA",
  "Arizona Coyotes" = "ARI",
  "Boston Bruins" = "BOS",
  "Buffalo Sabres" = "BUF",
  "Calgary Flames" = "CGY",
  "Carolina Hurricanes" = "CAR",
  "Chicago Blackhawks" = "CHI",
  "Colorado Avalanche" = "COL",
  "Columbus Blue Jackets" = "CBJ",
  "Dallas Stars" = "DAL",
  "Detroit Red Wings" = "DET",
  "Edmonton Oilers" = "EDM",
  "Florida Panthers" = "FLA",
  "Los Angeles Kings" = "LAK",
  "Minnesota Wild" = "MIN",
  "Montreal Canadiens" = "MTL",
  "Canadiens Montreal" = "MTL", # 82 games of 2009-10
  "Nashville Predators" = "NSH",
  "New Jersey Devils" = "NJD",
  "New York Islanders" = "NYI",
  "New York Rangers" = "NYR",
  "Ottawa Senators" = "OTT",
  "Philadelphia Flyers" = "PHI",
  "Pittsburgh Penguins" = "PIT",
  "San Jose Sharks" = "SJS",
  "Seattle Kraken" = "SEA",
  "St. Louis Blues" = "STL",
  "St Louis Blues" = "STL",
  "Tampa Bay Lightning" = "TBL",
  "Toronto Maple Leafs" = "TOR",
  "Utah Hockey Club" = "UTA",
  "Utah Mammoth" = "UTA",
  "Vancouver Canucks" = "VAN",
  "Vegas Golden Knights" = "VGK",
  "Washington Capitals" = "WSH",
  "Winnipeg Jets" = "WPG",
  "Atlanta Thrashers" = "ATL",
  "Phoenix Coyotes" = "PHX"
)

# The accented Montreal name is compared as a string: as a vector name, R
# rewrites it in a C locale and it no longer matches.
.nhl_team_abbr <- function(full_name) {
  abbr <- unname(.NHL_TEAM_FULLNAME_TO_ABBR[full_name])
  abbr[full_name %in% "Montr\u00e9al Canadiens"] <- "MTL"
  abbr
}

#' **NHL skater xG RAPM**
#'
#' @description Per-skater regularized adjusted plus-minus on expected goals,
#'   per 60 minutes, a port of sportsdataverse-py's `nhl_skater_rapm()`.
#'   Each stint from [nhl_build_stints()] gives two rows, one per attacking
#'   team, whose response is that team's xG per 60 in the stint, weighted by
#'   its length. The features are `+1` for each attacking skater (offense),
#'   `+1` for each defending skater (defense), a home indicator and an
#'   intercept. The weighted ridge solves
#'   `(X'WX + lambda * I) beta = X'Wy` exactly, every coefficient (the home
#'   and intercept terms included) penalized.
#'
#'   Without `lam`, lambda is chosen from `lambda_grid` by cross-validation
#'   that holds out whole games: a row's fold is
#'   `(dense rank of its game_id - 1) mod k`, `k = min(5, games)`. With one
#'   game the stint is the unit instead. The first lambda with the smallest
#'   weighted out-of-fold squared error wins. No random numbers are used.
#'
#' @param pbp A play-by-play frame shaped like [load_nhl_pbp_full()] output.
#'   Its shots are scored with [nhl_shot_quality()] unless `xg_model` or
#'   `xg_scored` says otherwise (needs \pkg{xgboost} and the `nhl_xg_models`
#'   release).
#' @param shifts The same games' [load_nhl_shifts()] rows.
#' @param lam Optional ridge penalty; `NULL` selects it by cross-validation.
#' @param as_of Optional `game_seconds` cutoff, passed to
#'   [nhl_build_stints()].
#' @param strength_states Optional strength labels to keep (for example
#'   `"5v5"`); stints with another or no label are dropped before the fit.
#' @param lambda_grid Candidate penalties for the cross-validation, in order.
#'   The default is sportsdataverse-py's NHL grid. A full season at 5v5 picks
#'   40000 (2025-26). Not used when `lam` is given.
#' @inheritParams nhl_special_teams_value
#'
#' @return A tibble, one row per skater, by `player_id`:
#'
#'    |col_name    |type    |description |
#'    |:-----------|:-------|:-----------|
#'    |player_id   |integer |The skater's NHL player id. |
#'    |xg_rapm_off |double  |Offensive coefficient: xG for per 60 above average. |
#'    |xg_rapm_def |double  |Defensive coefficient, signed so that positive is suppression (xG against per 60 below average). |
#'    |xg_rapm     |double  |`xg_rapm_off + xg_rapm_def`. |
#'    |toi_minutes |double  |Minutes in the stints the fit saw. |
#'
#' @seealso [nhl_build_stints()], and [load_nhl_skater_rapm()] for the
#'   published seasons.
#' @export
#' @examplesIf interactive()
#' # Downloads a season of play-by-play, shifts and the xG models.
#' try({
#'   pbp <- load_nhl_pbp_full(2026)
#'   shifts <- load_nhl_shifts(2026)
#'   games <- unique(pbp$game_id)[1:20]
#'   rapm <- nhl_skater_rapm(pbp[pbp$game_id %in% games, ],
#'                           shifts[shifts$game_id %in% games, ],
#'                           players = load_nhl_rosters(2026))
#'   head(rapm[order(-rapm$xg_rapm), ])
#' })
nhl_skater_rapm <- function(pbp, shifts, lam = NULL, as_of = NULL,
                            strength_states = NULL,
                            lambda_grid = c(100, 1000, 5000, 10000, 20000, 40000, 80000),
                            xg_scored = FALSE, xg_model = NULL, players = NULL) {
  xg_model <- .impact_shot_model(pbp, xg_scored, xg_model)
  empty <- .rapm_empty()
  if (is.null(pbp) || is.null(shifts) || nrow(pbp) == 0 || nrow(shifts) == 0) {
    return(empty)
  }
  rlang::check_installed("Matrix", reason = "to fit the RAPM ridge.")
  scored <- .impact_score_shots(pbp, xg_scored, xg_model, players)
  stints <- nhl_build_stints(shifts, .by_event_idx(scored), as_of = as_of)
  .rapm_fit(stints, lam = lam, strength_states = strength_states, lambda_grid = lambda_grid)
}

.rapm_empty <- function() {
  tibble::tibble(
    player_id = integer(), xg_rapm_off = double(), xg_rapm_def = double(),
    xg_rapm = double(), toi_minutes = double()
  )
}

.rapm_fit <- function(stints, lam, strength_states, lambda_grid) {
  empty <- .rapm_empty()
  if (!is.null(strength_states) && nrow(stints) > 0) {
    keep <- !is.na(stints$strength_state) & stints$strength_state %in% strength_states
    stints <- stints[keep, , drop = FALSE]
  }
  if (nrow(stints) == 0) {
    return(empty)
  }
  d <- .rapm_design(stints)
  if (length(d$players) == 0) {
    return(empty)
  }
  best <- if (!is.null(lam)) lam else .rapm_cv_lambda(d, lambda_grid)
  beta <- .weighted_ridge(d$X, d$y, d$w, best)
  n <- length(d$players)
  ids <- c(stints$home_ids, stints$away_ids)
  at <- factor(unlist(ids), levels = d$players)
  toi <- as.numeric(tapply(rep(rep(as.numeric(stints$duration), 2), lengths(ids)), at, sum))
  out <- tibble::tibble(
    player_id = as.integer(d$players),
    xg_rapm_off = beta[seq_len(n)],
    xg_rapm_def = -beta[n + seq_len(n)],
    toi_minutes = toi / 60
  )
  out$xg_rapm <- out$xg_rapm_off + out$xg_rapm_def
  out[, c("player_id", "xg_rapm_off", "xg_rapm_def", "xg_rapm", "toi_minutes")]
}

# sdv-py build_design: two rows per stint with a positive duration (home
# attacking, then away); columns off_<player> | def_<player> | home | intercept.
.rapm_design <- function(stints) {
  players <- sort(unique(as.integer(unlist(c(stints$home_ids, stints$away_ids)))))
  n <- length(players)
  stints <- stints[stints$duration > 0, , drop = FALSE]
  m <- nrow(stints)
  home_row <- 2L * seq_len(m) - 1L
  away_row <- 2L * seq_len(m)
  h <- match(unlist(stints$home_ids), players)
  a <- match(unlist(stints$away_ids), players)
  h_home <- rep(home_row, lengths(stints$home_ids))
  h_away <- rep(away_row, lengths(stints$home_ids))
  a_home <- rep(home_row, lengths(stints$away_ids))
  a_away <- rep(away_row, lengths(stints$away_ids))
  X <- Matrix::sparseMatrix(
    i = c(h_home, a_home, a_away, h_away, home_row, seq_len(2L * m)),
    j = c(h, n + a, a, n + h, rep(2L * n + 1L, m), rep(2L * n + 2L, 2L * m)),
    x = 1, dims = c(2L * m, 2L * n + 2L)
  )
  xgf <- as.numeric(rbind(stints$xgf_home, stints$xgf_away))
  dur <- rep(as.numeric(stints$duration), each = 2)
  list(X = X, y = xgf * 3600 / dur, w = dur,
       groups = rep(.as_num_id(stints$game_id), each = 2), players = players)
}

# Exact weighted ridge on the normal equations, every coefficient penalized
# (sdv-py weighted_ridge): X'WX and X'Wy once, then one solve per penalty.
.ridge_normal <- function(X, y, w) {
  list(A = Matrix::crossprod(Matrix::Diagonal(x = sqrt(w)) %*% X), b = Matrix::crossprod(X, w * y))
}

.ridge_solve <- function(eq, lam) {
  beta <- as.numeric(Matrix::solve(eq$A + lam * Matrix::Diagonal(ncol(eq$A)), eq$b))
  if (!all(is.finite(beta))) {
    cli::cli_abort("The RAPM ridge has no finite solution at {.arg lam} = {lam}.")
  }
  beta
}

.weighted_ridge <- function(X, y, w, lam) .ridge_solve(.ridge_normal(X, y, w), lam)

# sdv-py _cv_folds: whole games held out; with one game the stint is the unit.
.rapm_cv_folds <- function(groups) {
  n <- length(groups)
  if (n < 2) return(list())
  unit <- match(groups, sort(unique(groups))) - 1L
  if (max(unit) < 1) unit <- (seq_len(n) - 1L) %/% 2L
  k <- min(5L, max(unit) + 1L)
  if (k < 2) return(list())
  fold_of <- unit %% k
  lapply(seq_len(k) - 1L, function(f) which(fold_of == f))
}

.rapm_cv_lambda <- function(d, grid) {
  folds <- .rapm_cv_folds(d$groups)
  if (length(folds) < 2) return(grid[1])
  err <- numeric(length(grid))
  for (te in folds) {
    eq <- .ridge_normal(d$X[-te, , drop = FALSE], d$y[-te], d$w[-te])
    X_te <- d$X[te, , drop = FALSE]
    err <- err + vapply(grid, function(lam) {
      sum((d$y[te] - as.numeric(X_te %*% .ridge_solve(eq, lam)))^2 * d$w[te])
    }, numeric(1))
  }
  grid[which.min(err)]
}
