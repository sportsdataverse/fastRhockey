# nhl_shot_quality.R -- sportsdataverse-py's second NHL shot model (nhl_shot_quality.py)
#
# One model for every strength, scored on the shooter, the previous play and the skater counts, with
# the chance of each way a shot can end. Its boosters are the `xg_v2_*` files of the `nhl_xg_models`
# release, named with their sha256 in `xg_v2_meta.json`, and are cached beside the first model's.

.v2_env <- new.env(parent = emptyenv())
.v2_manifest_name <- "xg_v2_meta.json"
.v2_parts <- c("goal", "outcome", "on_goal")
.v2_files <- paste0("xg_v2_", rep(.v2_parts, each = 2), "_", c("early", "recent"), ".json")

.shot_unblocked <- c("SHOT", "MISSED_SHOT", "GOAL")
.shot_plays <- c("FACEOFF", "GIVEAWAY", "TAKEAWAY", "BLOCKED_SHOT", "HIT", .shot_unblocked, "STOP", "PENALTY")
.shot_types <- c("wrist", "snap", "slap", "backhand", "wrap", "tip", "deflect", "poke", "bat", "between", "cradle")
.shot_outcomes <- c("rebound", "frozen", "stopped", "in_zone", "out_of_zone")
.shot_scores <- c("xg", paste0("x_", .shot_outcomes), "x_on_goal")
.shot_recent_from <- 2024L # first season (end year) of the recent model

# The inputs in training order; `season_end` follows them in the matrix.
.shot_features <- c(
  "distance", "angle", "x_attack", "y_abs", "is_empty_net", "skaters_for", "skaters_against",
  paste0("type_", .shot_types),
  "seconds_since_last", "distance_from_last", "last_x_attack", "last_y_side", "last_same_team",
  "puck_speed", "angle_change", "own_rebound", "off_rush",
  paste0("last_", tolower(.shot_plays)),
  "shooter_is_defence", "shooter_shoots_right", "y_off_wing"
)

.shot_required <- c(
  "game_id", "event_id", "season", "period", "period_type", "game_seconds", "event_type", "secondary_type",
  "event_team_abbr", "home_abbr", "x_fixed", "y_fixed", "home_skaters", "away_skaters", "empty_net",
  "event_player_1_id"
)

# Stop when `frame` is not a data frame with these columns.
.need_columns <- function(frame, columns, arg, hint = NULL, call = rlang::caller_env()) {
  if (!is.data.frame(frame)) {
    cli::cli_abort("{.arg {arg}} must be a data frame, not {.obj_type_friendly {frame}}.", call = call)
  }
  missing_cols <- setdiff(columns, names(frame))
  if (length(missing_cols) > 0) {
    cli::cli_abort(c("{.arg {arg}} is missing column{?s} {.field {missing_cols}}.", "i" = hint), call = call)
  }
  invisible(frame)
}

# The value of `x` one row earlier within the same group, in the frame's order.
.lag_within <- function(x, group, n = 1L) {
  g <- match(group, unique(group))
  o <- order(g, method = "radix")
  from <- seq_along(o) - n
  ok <- from >= 1 & from <= length(o)
  ok[ok] <- g[o[from[ok]]] == g[o[ok]]
  src <- rep(NA_integer_, length(x))
  src[o[ok]] <- o[from[ok]]
  x[src]
}

.flag <- function(x) as.numeric(!is.na(x) & x)

# A penalty shot in play: the NHL feed marks one by its skaters alone, 1v0; other feeds name the shot type.
.is_penalty_shot <- function(pbp) {
  alone <- as.integer(pbp$home_skaters) + as.integer(pbp$away_skaters) == 1L
  named <- tolower(as.character(pbp$secondary_type)) == "penalty shot"
  pbp$event_type %in% .shot_unblocked & ((!is.na(alone) & alone) | (!is.na(named) & named))
}

# One row per player: plays defence, shoots right; NA where `players` does not say.
.shot_shooters <- function(players) {
  if (is.null(players)) {
    return(list(id = integer(), defence = numeric(), right = numeric()))
  }
  .need_columns(players, c("player_id", "position_code", "shoots_catches"), "players",
                "Pass {.fn load_nhl_rosters} output.")
  id <- .as_int_id(players$player_id)
  ids <- unique(id[!is.na(id)])
  last_known <- function(v) {
    v <- toupper(as.character(v))
    keep <- which(!is.na(v) & !is.na(id))
    keep <- keep[!duplicated(id[keep], fromLast = TRUE)]
    v[keep][match(ids, id[keep])]
  }
  position <- last_known(players$position_code)
  side <- last_known(players$shoots_catches)
  list(
    id = ids,
    defence = ifelse(is.na(position), NA_real_, as.numeric(position %in% c("D", "LD", "RD"))),
    right = ifelse(side %in% c("L", "R"), as.numeric(side == "R"), NA_real_)
  )
}

#' **NHL shot features for the all-situations xG model**
#'
#' @description The inputs of [nhl_shot_quality()]: one row per unblocked shot,
#'   with everything known before the puck left the stick. A port of
#'   sportsdataverse-py's `nhl_shot_features()`.
#'
#'   Shootout attempts and penalty shots are left out. Line changes,
#'   delayed-penalty rows and other rows that are not plays are skipped when
#'   looking for the previous play, and a previous play never crosses a period.
#'
#' @param pbp A play-by-play frame shaped like [load_nhl_pbp_full()] output, in
#'   event order.
#' @param players Optional: one row or more per player with `player_id`,
#'   `position_code` and `shoots_catches`, such as [load_nhl_rosters()].
#'   Without it, or for a player it does not list, the three shooter inputs are
#'   `NA` and the models use the branch they learned for an unknown shooter.
#'
#' @return A tibble, one row per shot: `game_id`, `event_id`, `season_end` and
#'   the 40 model inputs. An input the feed does not give is `NA`; the yes/no
#'   inputs are 0 when unknown, except the shooter's two, and `last_same_team` for
#'   the first play of a period, which are `NA`.
#'
#'    |col_name             |type    |description |
#'    |:--------------------|:-------|:-----------|
#'    |game_id              |integer |The game's id. |
#'    |event_id             |integer |Event id, unique within a game. |
#'    |season_end           |integer |Season as its end year. |
#'    |distance             |double  |Feet from the shot to the middle of the net. |
#'    |angle                |double  |Degrees off the line straight out from the net. |
#'    |x_attack             |double  |Shot x with the attacked net at x = 89. |
#'    |y_abs                |double  |Feet from the middle of the ice. |
#'    |is_empty_net         |double  |1 when the net was empty. |
#'    |skaters_for          |double  |Skaters on the shooting team. |
#'    |skaters_against      |double  |Skaters on the other team. |
#'    |type_*               |double  |1 for the shot's type (11 columns: `type_wrist`, `type_snap`, ...). |
#'    |seconds_since_last   |double  |Seconds since the previous play. |
#'    |distance_from_last   |double  |Feet from the previous play. |
#'    |last_x_attack        |double  |Previous play's x in the same frame. |
#'    |last_y_side          |double  |Previous play's y, positive on the side the shot came from. |
#'    |last_same_team       |double  |1 when the same team made the previous play. |
#'    |puck_speed           |double  |Feet a second between the previous play and the shot. |
#'    |angle_change         |double  |Degrees between the previous play and the shot, seen from the net. |
#'    |own_rebound          |double  |1 within three seconds of the same team's shot. |
#'    |off_rush             |double  |1 within four seconds of a play outside the zone. |
#'    |last_*               |double  |1 for the previous play's type (10 columns: `last_faceoff`, ...). |
#'    |shooter_is_defence   |double  |1 for a defender. |
#'    |shooter_shoots_right |double  |1 for a right shot. |
#'    |y_off_wing           |double  |Shot y, positive from the shooter's off wing. |
#'
#' @seealso [nhl_shot_quality()].
#' @export
#' @examplesIf interactive()
#' # Downloads a season of play-by-play and its rosters.
#' try({
#'   pbp <- load_nhl_pbp_full(2026)
#'   pbp <- pbp[pbp$game_id %in% unique(pbp$game_id)[1:5], ]
#'   head(nhl_shot_features(pbp, load_nhl_rosters(2026)))
#' })
nhl_shot_features <- function(pbp, players = NULL) {
  .need_columns(pbp, .shot_required, "pbp", "Pass a frame shaped like {.fn load_nhl_pbp_full} output.")
  shooters <- .shot_shooters(players)
  pbp <- as.data.frame(pbp)[, .shot_required]
  keep <- !(pbp$period_type %in% "SHOOTOUT") & pbp$event_type %in% .shot_plays & !.is_penalty_shot(pbp)
  p <- pbp[keep, , drop = FALSE]
  group <- paste(.as_num_id(p$game_id), .as_num_id(p$period))
  lag1 <- function(x) .lag_within(x, group)
  team <- as.character(p$event_team_abbr)
  home <- !is.na(team) & !is.na(p$home_abbr) & team == p$home_abbr
  own <- ifelse(home, 1, -1)
  x0 <- as.numeric(p$x_fixed)
  y0 <- as.numeric(p$y_fixed)
  clock <- as.numeric(p$game_seconds)
  last <- lag1(as.character(p$event_type))
  same <- lag1(team) == team
  dt <- clock - lag1(clock)
  x <- x0 * own
  y <- y0 * own
  lx <- lag1(x0) * own
  ly <- lag1(y0) * own
  kind <- tolower(as.character(p$secondary_type))
  moved <- sqrt((x - lx)^2 + (y - ly)^2)
  degrees <- function(across, along) atan2(across, 89 - along) * 180 / pi
  turn <- abs(degrees(y, x) - degrees(ly, lx))
  who <- match(.as_int_id(p$event_player_1_id), shooters$id)
  right <- shooters$right[who]
  season <- as.character(p$season)
  home_men <- as.numeric(p$home_skaters)
  away_men <- as.numeric(p$away_skaters)

  out <- list(
    game_id = .as_int_id(p$game_id), event_id = .as_int_id(p$event_id),
    season_end = as.integer(substr(season, nchar(season) - 3, nchar(season))),
    distance = sqrt((x - 89)^2 + y^2), angle = abs(degrees(y, x)), x_attack = x, y_abs = abs(y),
    is_empty_net = .flag(as.logical(p$empty_net)),
    skaters_for = ifelse(home, home_men, away_men), skaters_against = ifelse(home, away_men, home_men)
  )
  for (t in .shot_types) out[[paste0("type_", t)]] <- .flag(startsWith(kind, t))
  out <- c(out, list(
    seconds_since_last = dt, distance_from_last = moved, last_x_attack = lx,
    last_y_side = ifelse(!is.na(y) & y >= 0, ly, -ly),
    last_same_team = as.numeric(same),
    puck_speed = moved / pmax(dt, 0.5, na.rm = TRUE),
    angle_change = ifelse(!is.na(turn) & turn > 180, 360 - turn, turn),
    own_rebound = .flag(same & last %in% .shot_unblocked & dt <= 3),
    off_rush = .flag(lx < 25 & dt <= 4 & x > 25)
  ))
  for (e in .shot_plays) out[[paste0("last_", tolower(e))]] <- .flag(last == e)
  out$shooter_is_defence <- shooters$defence[who]
  out$shooter_shoots_right <- right
  out$y_off_wing <- ifelse(right == 1, y, -y)
  out <- tibble::as_tibble(out)
  out[p$event_type %in% .shot_unblocked, c("game_id", "event_id", "season_end", .shot_features)]
}

#' Read and check the second shot model's manifest
#' @keywords internal
#' @noRd
.v2_read_manifest <- function(path) {
  m <- jsonlite::fromJSON(path, simplifyVector = TRUE)
  pins <- if (is.list(m)) unlist(m[["files"]])
  ps <- if (is.list(m)) m[["xg_model_ps"]]
  ok <- is.numeric(ps) && length(ps) == 1L && is.finite(ps) && ps >= 0 && ps <= 1 &&
    is.character(pins) && all(.v2_files %in% names(pins)) && all(grepl("^[0-9a-f]{64}$", pins[.v2_files])) &&
    identical(as.character(m[["features"]]), .shot_features) &&
    identical(as.character(m[["outcomes"]]), .shot_outcomes)
  if (!isTRUE(ok)) {
    manifest <- .v2_manifest_name
    cli::cli_abort(c(
      "The {.val nhl_xg_models} release manifest {.file {manifest}} is not one this version of fastRhockey can score with.",
      "i" = "It must name every {.file xg_v2} booster's sha256, a penalty-shot chance, and the inputs {.fn nhl_shot_features} builds."
    ))
  }
  m[["files"]] <- pins[.v2_files]
  m
}

#' Load the second shot model, once per session
#'
#' Synced like the first model's files: the manifest is fetched, any booster
#' whose sha256 differs is staged, and the set is committed manifest last. A
#' failed sync uses the last complete cached set.
#'
#' @return `list(ps, boosters)`, `boosters` named `goal_early`, ...
#' @keywords internal
#' @noRd
.load_shot_quality_models <- function(refresh = FALSE) {
  if (!is.null(.v2_env$models)) return(.v2_env$models)
  cache_dir <- .xg_cache_dir()
  synced <- .v2_sync(cache_dir, refresh)
  boosters <- lapply(stats::setNames(.v2_files, sub("^xg_v2_(.*)\\.json$", "\\1", .v2_files)), function(f) {
    .xg_load_booster(.xg_verified_bytes(f, synced$files[[f]], cache_dir))
  })
  .v2_env$models <- list(ps = as.numeric(synced$xg_model_ps), boosters = boosters, version = synced$version)
  .v2_env$models
}

# `refresh`: the caller asked for the released files, so keeping the cached ones is worth a warning.
.v2_sync <- function(cache_dir, refresh = FALSE) {
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  dest <- file.path(cache_dir, .v2_manifest_name)
  tmp <- tempfile("xg_v2_meta-", tmpdir = cache_dir)
  staged <- list()
  on.exit(unlink(c(tmp, unlist(staged))), add = TRUE)
  tryCatch({
    .mc_quietly(utils::download.file(paste0(.xg_base_url, .v2_manifest_name), tmp, mode = "wb", quiet = TRUE))
    fetched <- .v2_read_manifest(tmp)
    for (f in .v2_files) {
      s <- .mc_quietly(.xg_stage_file(f, fetched$files[[f]], cache_dir))
      if (!is.null(s)) staged[[f]] <- s
    }
    pin <- cli::hash_file_sha256(tmp)
    if (length(staged) || !.xg_hash_is(dest, pin)) staged[[.v2_manifest_name]] <- tmp # committed last
    pins <- c(as.list(fetched$files), stats::setNames(list(pin), .v2_manifest_name))
    if (length(staged)) .xg_commit_set(staged, pins[names(staged)], cache_dir)
    fetched
  }, error = function(e) {
    # offline or mid-update: the last manifest seen, when every booster it names is cached
    m <- tryCatch(.v2_read_manifest(dest), error = function(e2) NULL)
    ok <- !is.null(m) && all(vapply(.v2_files, function(f) .xg_hash_is(file.path(cache_dir, f), m$files[[f]]),
                                    logical(1)))
    if (!ok) stop(e)
    if (refresh) {
      cli::cli_warn("The second shot model could not be downloaded; the cached one ({m$version}) stays in use.",
                    parent = e)
    }
    m
  })
}

#' **NHL all-situations expected goals and shot outcomes**
#'
#' @description Scores every unblocked shot that has a location: the chance it
#'   scores, and the chance of each thing that can happen when it does not. A
#'   port of sportsdataverse-py's `nhl_shot_quality()`, the shot model its
#'   player-impact functions use by default. `xg` and the five outcome chances
#'   add to 1.
#'
#'   Beside [helper_nhl_calculate_xg()], the first model: this is one model for
#'   every strength, told the skater counts, whether the net is empty, the
#'   shooter's position and shooting side, and the previous play's place and
#'   time. Seasons to 2022-23 and seasons from 2023-24 have their own fit.
#'
#'   Needs the \pkg{xgboost} package (3.1.0 or newer) and the `xg_v2` files of
#'   the `nhl_xg_models` release (about 11 MB, downloaded once, checked against
#'   the release manifest and cached). It stops when either is missing.
#'
#' @inheritParams nhl_shot_features
#'
#' @return `pbp` as a tibble in its own row order with these columns added,
#'   replacing any it carried. They are `NA` on rows that are not unblocked
#'   shots, on shootout attempts and on shots without a location. A penalty
#'   shot gets the constant chance that one scores, no `x_on_goal`, and the
#'   rest in `x_stopped`, because play stops after it.
#'
#'    |col_name      |type   |description |
#'    |:-------------|:------|:-----------|
#'    |xg            |double |Chance the shot scores. |
#'    |x_rebound     |double |Chance of a rebound shot by the same team within three seconds. |
#'    |x_frozen      |double |Chance the goalie covers it. |
#'    |x_stopped     |double |Chance of another whistle within three seconds. |
#'    |x_in_zone     |double |Chance play goes on in the attacking zone. |
#'    |x_out_of_zone |double |Chance play goes on outside it. |
#'    |x_on_goal     |double |Chance the shot is on goal. |
#'
#' @seealso [nhl_shot_features()] for the inputs.
#' @export
#' @examplesIf interactive()
#' # Downloads a season of play-by-play, its rosters and the shot models.
#' try({
#'   pbp <- load_nhl_pbp_full(2026)
#'   pbp <- pbp[pbp$game_id %in% unique(pbp$game_id)[1:5], ]
#'   shots <- nhl_shot_quality(pbp, load_nhl_rosters(2026))
#'   aggregate(xg ~ event_team_abbr, shots, sum)
#' })
nhl_shot_quality <- function(pbp, players = NULL) {
  feats <- nhl_shot_features(pbp, players)
  out <- tibble::as_tibble(as.data.frame(pbp))
  for (s in .shot_scores) out[[s]] <- rep(NA_real_, nrow(out))
  if (nrow(out) == 0) {
    return(out)
  }
  if (!.has_xgboost()) {
    min_xgb <- .XGB_MIN
    cli::cli_abort(c(
      "{.fn nhl_shot_quality} needs the {.pkg xgboost} package, {min_xgb} or newer.",
      "i" = "Install it with {.code install.packages(\"xgboost\")} and restart R."
    ))
  }
  models <- .load_shot_quality_models()
  feats <- feats[!is.na(feats$distance), ] # no location, no score
  key <- function(game, event) paste(.as_num_id(game), .as_num_id(event))
  shot_key <- key(feats$game_id, feats$event_id)
  if (anyDuplicated(shot_key)) {
    cli::cli_abort("{.arg pbp} has more than one shot with the same {.field game_id} and {.field event_id}.")
  }
  at <- match(key(out$game_id, out$event_id), shot_key)
  recent <- feats$season_end >= .shot_recent_from
  for (era in c("early", "recent")) {
    rows <- which(recent == (era == "recent"))
    if (length(rows) == 0) next
    scores <- .shot_scores_for(feats[rows, ], models$boosters, era)
    to <- which(at %in% rows)
    for (s in .shot_scores) out[[s]][to] <- scores[[s]][match(at[to], rows)]
  }
  # the whistle follows a penalty shot whatever happens, so all but the goal is "stopped"
  lone <- .is_penalty_shot(pbp) & !(pbp$period_type %in% "SHOOTOUT")
  for (s in paste0("x_", .shot_outcomes)) out[[s]][lone] <- 0
  out$xg[lone] <- models$ps
  out$x_stopped[lone] <- 1 - models$ps
  out
}

.shot_scores_for <- function(feats, boosters, era) {
  names <- c(.shot_features, "season_end")
  dm <- xgboost::xgb.DMatrix(data = as.matrix(as.data.frame(feats[, names])))
  score <- function(part) stats::predict(boosters[[paste0(part, "_", era)]], dm)
  goal <- as.numeric(score("goal"))
  rest <- matrix(score("outcome"), nrow = nrow(feats), ncol = length(.shot_outcomes))
  rest <- rest * ((1 - goal) / rowSums(rest))
  c(list(xg = goal), stats::setNames(lapply(seq_along(.shot_outcomes), function(i) rest[, i]),
                                     paste0("x_", .shot_outcomes)),
    list(x_on_goal = as.numeric(score("on_goal"))))
}

# ---- which shot model the player-impact functions score with ----

# sdv-py shot_model(): "v2" for the NHL unless the caller says otherwise. Shots that come scored are measured
# against the rates of the model that scored them, and only nhl_shot_quality() leaves `x_on_goal`.
.impact_shot_model <- function(pbp, xg_scored, xg_model, call = rlang::caller_env()) {
  if (is.null(xg_model)) {
    return(if (xg_scored && !"x_on_goal" %in% names(pbp)) "v1" else "v2")
  }
  if (!(is.character(xg_model) && length(xg_model) == 1L && xg_model %in% c("v1", "v2"))) {
    cli::cli_abort("{.arg xg_model} must be {.val v1}, {.val v2} or {.code NULL}.", call = call)
  }
  xg_model
}

# sdv-py score_shots(): `pbp` with the xG the caller asked for.
.impact_score_shots <- function(pbp, xg_scored, xg_model, players, call = rlang::caller_env()) {
  if (xg_scored) {
    return(as.data.frame(.need_columns(pbp, "xg", "pbp", "{.code xg_scored = TRUE} uses the {.field xg} it carries.",
                                       call = call)))
  }
  if (identical(xg_model, "v2")) {
    return(as.data.frame(nhl_shot_quality(pbp, players)))
  }
  helper_nhl_calculate_xg(as.data.frame(pbp))
}

# The rates the player-impact functions measure against, from sdv-py's nhl_player_impact_constants.py:
# goals per win, the replacement and league xG rates per 60 and the penalty and faceoff weights, with the RAPM
# penalties they were fitted at. A replacement level only means something beside the ratings of the same grid.
.NHL_IMPACT <- list(
  v1 = list(
    goals_per_win = 6.081, replacement_ev_off = 2.36, replacement_ev_def = 2.64, league_xg_rate_ev = 2.55,
    league_xg_rate_pp = 4.98, league_xg_rate_pk = 4.98, penalty_goal_weight = 0.18, faceoff_goal_weight = 0.02
  ),
  v2 = list(
    goals_per_win = 6.081, replacement_ev_off = 2.38, replacement_ev_def = 2.68, league_xg_rate_ev = 2.60,
    league_xg_rate_pp = 5.00, league_xg_rate_pk = 5.00, penalty_goal_weight = 0.18, faceoff_goal_weight = 0.02
  )
)
# The PWHL's own rates (sdv-py tools/fit_pwhl_impact_rates.py, 2024-25 and 2025-26), on its own shot model's scale.
.PWHL_IMPACT <- list(
  goals_per_win = 6, replacement_ev_off = 1.88, replacement_ev_def = 2.14, league_xg_rate_ev = 1.92,
  league_xg_rate_pp = 5.90, league_xg_rate_pk = 5.90, penalty_goal_weight = 0.18, faceoff_goal_weight = 0.02
)
.RAPM_GRID <- c(100, 1000, 5000, 10000, 20000, 40000, 80000)
