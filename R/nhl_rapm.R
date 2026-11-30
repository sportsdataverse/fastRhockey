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
#'   `home_goalie_id`, `away_goalie_id` and `strength_state`.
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
#'     from the events and are taken out of `home_ids` / `away_ids`.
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
  shifts <- as.data.frame(shifts)
  scored <- as.data.frame(scored)
  if (!is.null(as_of) && nrow(scored) > 0) {
    keep <- !is.na(scored$game_seconds) & scored$game_seconds < as_of
    scored <- scored[keep, , drop = FALSE]
  }

  # Each game's teams: the first event with a home_abbr.
  has_home <- !is.na(scored$home_abbr)
  first_row <- !duplicated(scored$game_id[has_home])
  teams <- scored[has_home, , drop = FALSE][first_row, c("game_id", "home_abbr", "away_abbr"), drop = FALSE]

  team_abbr <- if ("team_abbr" %in% names(shifts)) {
    as.character(shifts$team_abbr)
  } else {
    unname(.NHL_TEAM_FULLNAME_TO_ABBR[as.character(shifts$event_team)])
  }
  shifts$team_abbr <- team_abbr
  shifts <- shifts[order(.as_num_id(shifts$game_id), shifts$game_seconds,
                         na.last = FALSE, method = "radix"), , drop = FALSE]

  shift_gid <- .as_num_id(shifts$game_id)
  scored_gid <- .as_num_id(scored$game_id)
  team_gid <- .as_num_id(teams$game_id)
  rows <- list()
  for (gid in unique(shift_gid)) {
    sub <- shifts[shift_gid %in% gid, , drop = FALSE]
    hit <- match(gid, team_gid)
    home_abbr <- if (is.na(hit)) NA_character_ else as.character(teams$home_abbr[hit])
    away_abbr <- if (is.na(hit)) NA_character_ else as.character(teams$away_abbr[hit])
    gs <- if (is.na(gid)) scored[0, , drop = FALSE] else
      scored[!is.na(scored_gid) & scored_gid == gid, , drop = FALSE]
    rows[[length(rows) + 1L]] <- .stints_one_game(gid, sub, gs, home_abbr, away_abbr)
  }
  out <- dplyr::bind_rows(rows)
  if (nrow(out) == 0) {
    return(empty)
  }
  if (!is.null(as_of)) {
    out <- out[out$start_s < as_of, , drop = FALSE]
    out$end_s <- pmin(out$end_s, as.integer(as_of))
    out$duration <- out$end_s - out$start_s
  }
  tibble::as_tibble(out)
}

.stints_empty <- function() {
  tibble::tibble(
    game_id = integer(), period = integer(), start_s = integer(),
    end_s = integer(), duration = integer(), home_ids = list(),
    away_ids = list(), home_goalie = integer(), away_goalie = integer(),
    strength_state = character(), xgf_home = double(), xgf_away = double()
  )
}

# "1, 2, 3" -> c(1L, 2L, 3L), dropping "0" and blanks (sdv-py _parse_ids).
.parse_shift_ids <- function(s) {
  if (length(s) == 0 || is.na(s) || !nzchar(s)) {
    return(integer())
  }
  parts <- strsplit(s, ", ", fixed = TRUE)[[1]]
  parts <- parts[nzchar(parts) & trimws(parts) != "0"]
  as.integer(trimws(parts))
}

# Python's == on two possibly-None scalars: None == None is TRUE.
.same <- function(a, b) {
  if (is.na(a) || is.na(b)) return(is.na(a) && is.na(b))
  a == b
}

.STATE_COLS <- c("home_goalie_id", "away_goalie_id", "strength_state")

.state_value <- function(x) {
  if (is.character(x)) x else .as_num_id(x)
}

# Each state column's value at the first (pick = "first") or latest event that
# names it, after a stable sort on game_seconds (missing first, as polars
# sorts); `prev` where the frame names none (sdv-py _state).
.stint_state <- function(frame, pick, prev) {
  ord <- order(frame$game_seconds, na.last = FALSE, method = "radix")
  lapply(seq_along(.STATE_COLS), function(k) {
    col <- .STATE_COLS[k]
    if (!col %in% names(frame)) return(prev[[k]])
    v <- .state_value(frame[[col]][ord])
    v <- v[!is.na(v)]
    if (length(v) == 0) return(prev[[k]])
    if (pick == "first") v[1] else v[length(v)]
  })
}

# Each state column's most common value, the smallest on a tie (sdv-py
# _modal_state); strings compare bytewise, as polars sorts them.
.stint_modal_state <- function(frame) {
  lapply(.STATE_COLS, function(col) {
    if (!col %in% names(frame)) return(NA)
    v <- .state_value(frame[[col]])
    v <- v[!is.na(v)]
    if (length(v) == 0) return(NA)
    tab <- table(v)
    top <- names(tab)[tab == max(tab)]
    if (is.character(v)) {
      sort(top, method = "radix")[1]
    } else {
      min(as.numeric(top))
    }
  })
}

.stints_one_game <- function(gid, sub, gs, home_abbr, away_abbr) {
  boundaries <- sort(unique(sub$game_seconds))
  if (nrow(gs) > 0) {
    end_boundary <- max(gs$game_seconds, na.rm = TRUE) + 1
    if (length(boundaries) == 0 || end_boundary > boundaries[length(boundaries)]) {
      boundaries <- c(boundaries, end_boundary)
    }
  }
  goalie_vals <- unlist(lapply(intersect(.STATE_COLS[1:2], names(gs)), function(col) .as_num_id(gs[[col]])))
  game_goalies <- unique(goalie_vals[!is.na(goalie_vals)])
  none <- list(NA, NA, NA)
  last_state <- if (nrow(gs) > 0) .stint_state(gs, "first", none) else none
  last_goalies_on <- NULL
  last_counts <- NULL

  # Running on-ice sets, snapshotted after every change second.
  home <- integer()
  away <- integer()
  period_at <- list()
  snap_home <- list()
  snap_away <- list()
  for (t in sort(unique(sub$game_seconds))) {
    at_t <- sub[!is.na(sub$game_seconds) & sub$game_seconds == t, , drop = FALSE]
    for (r in seq_len(nrow(at_t))) {
      ta <- at_t$team_abbr[r]
      side <- if (.same(ta, home_abbr)) "home" else if (.same(ta, away_abbr)) "away" else NA
      if (is.na(side)) next
      off <- .parse_shift_ids(at_t$ids_off[r])
      on <- .parse_shift_ids(at_t$ids_on[r])
      if (side == "home") {
        home <- union(setdiff(home, off), on)
      } else {
        away <- union(setdiff(away, off), on)
      }
      period_at[[as.character(t)]] <- at_t$period[r]
    }
    snap_home[[as.character(t)]] <- home
    snap_away[[as.character(t)]] <- away
  }

  gsec <- gs$game_seconds
  team <- as.character(gs$event_team_abbr)
  xg <- gs$xg
  sum_xg <- function(idx, abbr) {
    hit <- idx & !is.na(team) & !is.na(abbr) & team == abbr
    v <- xg[hit]
    sum(v[!(is.na(v) & !is.nan(v))])
  }
  n_int <- length(boundaries) - 1L
  if (n_int < 1) {
    return(NULL)
  }
  out <- vector("list", n_int)
  for (i in seq_len(n_int)) {
    start_s <- boundaries[i]
    end_s <- boundaries[i + 1L]
    key <- as.character(start_s)
    period <- period_at[[key]] %||% period_at[[as.character(boundaries[1])]] %||% 1L
    home_at_start <- snap_home[[key]] %||% integer()
    away_at_start <- snap_away[[key]] %||% integer()
    in_window <- !is.na(gsec) & gsec >= start_s & gsec < end_s
    xg_lo <- if (i == 1L) start_s - 1 else start_s
    in_xg <- !is.na(gsec) & gsec > xg_lo & gsec <= end_s
    if (!any(in_window)) in_window <- in_xg
    xgf_home <- sum_xg(in_xg, home_abbr)
    xgf_away <- sum_xg(in_xg, away_abbr)

    goalies_on <- intersect(union(home_at_start, away_at_start), game_goalies)
    if (!is.null(last_goalies_on) && !setequal(goalies_on, last_goalies_on)) {
      last_state <- none
    }
    last_goalies_on <- goalies_on
    state <- last_state
    counts <- c(length(setdiff(home_at_start, game_goalies)),
                length(setdiff(away_at_start, game_goalies)))
    if (any(in_window)) {
      window <- gs[in_window, , drop = FALSE]
      state <- .stint_modal_state(window)
      last_state <- .stint_state(window, "last", last_state)
      last_counts <- counts
    } else if ((is.null(last_counts) || !identical(counts, last_counts)) &&
               !(!is.na(state[[3]]) && state[[3]] %in%
                   c(paste0(counts[1], "v", counts[2]), paste0(counts[2], "v", counts[1])))) {
      state[3] <- list(NA)
    }
    hg <- state[[1]]
    ag <- state[[2]]
    drop_goalie <- function(ids, g) {
      ids <- if (!is.na(g) && g != 0) setdiff(ids, g) else ids
      sort(as.integer(ids))
    }
    out[[i]] <- tibble::tibble(
      game_id = as.integer(gid), period = as.integer(period),
      start_s = as.integer(start_s), end_s = as.integer(end_s),
      duration = as.integer(end_s - start_s),
      home_ids = list(drop_goalie(home_at_start, hg)),
      away_ids = list(drop_goalie(away_at_start, ag)),
      home_goalie = as.integer(hg), away_goalie = as.integer(ag),
      strength_state = as.character(state[[3]]),
      xgf_home = as.numeric(xgf_home), xgf_away = as.numeric(xgf_away)
    )
  }
  dplyr::bind_rows(out)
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
  "Montréal Canadiens" = "MTL",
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
#'   Its shots are rescored with [helper_nhl_calculate_xg()] (needs
#'   \pkg{xgboost} and the `nhl_xg_models` release).
#' @param shifts The same games' [load_nhl_shifts()] rows.
#' @param lam Optional ridge penalty; `NULL` selects it by cross-validation.
#' @param as_of Optional `game_seconds` cutoff, passed to
#'   [nhl_build_stints()].
#' @param strength_states Optional strength labels to keep (for example
#'   `"5v5"`); stints with another or no label are dropped before the fit.
#' @param lambda_grid Candidate penalties for the cross-validation, in order.
#'   `NULL` (the default) reads sportsdataverse-py's NHL grid
#'   (`rapm_lambda_grid`) from the `nhl_player_impact_constants.json` model
#'   constants on the `nhl_xg_models` release, downloaded once and cached
#'   with the xG models. Not used when `lam` is given.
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
#' @seealso [nhl_build_stints()].
#' @export
#' @examplesIf interactive()
#' # Downloads a season of play-by-play, shifts and the xG models.
#' try({
#'   pbp <- load_nhl_pbp_full(2026)
#'   shifts <- load_nhl_shifts(2026)
#'   games <- unique(pbp$game_id)[1:20]
#'   rapm <- nhl_skater_rapm(pbp[pbp$game_id %in% games, ],
#'                           shifts[shifts$game_id %in% games, ])
#'   head(rapm[order(-rapm$xg_rapm), ])
#' })
nhl_skater_rapm <- function(pbp, shifts, lam = NULL, as_of = NULL,
                            strength_states = NULL,
                            lambda_grid = NULL) {
  empty <- .rapm_empty()
  if (is.null(pbp) || is.null(shifts) || nrow(pbp) == 0 || nrow(shifts) == 0) {
    return(empty)
  }
  rlang::check_installed("Matrix", reason = "to fit the RAPM ridge.")
  pbp <- as.data.frame(pbp)
  scored <- helper_nhl_calculate_xg(pbp)
  if ("event_idx" %in% names(scored)) {
    scored <- scored[order(scored$event_idx, na.last = FALSE, method = "radix"), , drop = FALSE]
  }
  stints <- nhl_build_stints(shifts, scored, as_of = as_of)
  .rapm_fit(stints, lam = lam, strength_states = strength_states, lambda_grid = lambda_grid)
}

.rapm_empty <- function() {
  tibble::tibble(
    player_id = integer(), xg_rapm_off = double(), xg_rapm_def = double(),
    xg_rapm = double(), toi_minutes = double()
  )
}

.rapm_fit <- function(stints, lam = NULL, strength_states = NULL,
                      lambda_grid = NULL) {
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
  best <- if (!is.null(lam)) lam else .rapm_cv_lambda(d, lambda_grid %||% .rapm_lambda_grid())
  beta <- .weighted_ridge(d$X, d$y, d$w, best)
  n <- length(d$players)
  ids <- c(stints$home_ids, stints$away_ids)
  durs <- rep(as.numeric(stints$duration), 2)
  toi <- as.numeric(tapply(rep(durs, lengths(ids)),
                           factor(unlist(ids), levels = d$players), sum))
  toi[is.na(toi)] <- 0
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
  keep <- which(stints$duration > 0)
  m <- 2L * length(keep)
  ii <- vector("list", m)
  jj <- vector("list", m)
  xx <- vector("list", m)
  y <- numeric(m)
  w <- numeric(m)
  groups <- numeric(m)
  r <- 0L
  for (s in keep) {
    dur <- as.numeric(stints$duration[s])
    for (side in c("home", "away")) {
      home_att <- side == "home"
      att <- if (home_att) stints$home_ids[[s]] else stints$away_ids[[s]]
      def <- if (home_att) stints$away_ids[[s]] else stints$home_ids[[s]]
      xgf <- if (home_att) stints$xgf_home[s] else stints$xgf_away[s]
      if (is.na(xgf) && !is.nan(xgf)) xgf <- 0
      r <- r + 1L
      ii[[r]] <- rep(r, length(att) + length(def) + 2L)
      jj[[r]] <- c(match(att, players), n + match(def, players), 2L * n + 1L, 2L * n + 2L)
      xx[[r]] <- c(rep(1, length(att) + length(def)), if (home_att) 1 else 0, 1)
      y[r] <- xgf * 3600 / dur
      w[r] <- dur
      groups[r] <- .as_num_id(stints$game_id[s])
    }
  }
  X <- Matrix::sparseMatrix(i = unlist(ii), j = unlist(jj), x = unlist(xx),
                            dims = c(m, 2L * n + 2L))
  list(X = X, y = y, w = w, groups = groups, players = players)
}

# sdv-py ImpactConfig.rapm_lambda_grid, from the release's model constants.
.rapm_lambda_grid <- function() {
  grid <- .nhl_model_constants("nhl_player_impact_constants.json")$constants$nhl$rapm_lambda_grid
  if (!is.numeric(grid) || length(grid) == 0 || anyNA(grid)) {
    cli::cli_abort("The model constants carry no usable {.field rapm_lambda_grid}.")
  }
  as.numeric(grid)
}

# Exact weighted ridge on the normal equations, every coefficient penalized
# (sdv-py weighted_ridge).
.weighted_ridge <- function(X, y, w, lam) {
  A <- Matrix::crossprod(X, Matrix::Diagonal(x = w) %*% X) +
    lam * Matrix::Diagonal(ncol(X))
  b <- Matrix::crossprod(X, w * y)
  as.numeric(Matrix::solve(A, b))
}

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
  best <- grid[1]
  best_mse <- Inf
  for (lam in grid) {
    num <- 0
    den <- 0
    for (i in seq_along(folds)) {
      te <- folds[[i]]
      tr <- unlist(folds[-i])
      if (length(tr) == 0 || length(te) == 0) next
      beta <- .weighted_ridge(d$X[tr, , drop = FALSE], d$y[tr], d$w[tr], lam)
      pred <- as.numeric(d$X[te, , drop = FALSE] %*% beta)
      num <- num + sum((d$y[te] - pred)^2 * d$w[te])
      den <- den + sum(d$w[te])
    }
    mse <- if (den > 0) num / den else Inf
    if (mse < best_mse) {
      best_mse <- mse
      best <- lam
    }
  }
  best
}
