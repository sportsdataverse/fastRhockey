#' **NHL goalie goals saved above expected (GSAx)**
#'
#' @description Per-goalie goals saved above expected over the games in `pbp`,
#'   a port of sportsdataverse-py's `nhl_goalie_gsax()`. Every unblocked
#'   attempt (`SHOT`, `MISSED_SHOT`, `GOAL`) with an xG value is credited to
#'   the defending team's on-ice goalie (the one the league names on the shot,
#'   in `event_goalie_id`, when `pbp` has that column), then
#'   `gsax = xga - ga`, where `xga` is the sum of the attempts' xG and `ga`
#'   the goals among them. An attempt with no defending goalie (an empty net)
#'   counts for nobody.
#'
#'   The shots are scored with [nhl_shot_quality()] first, so any `xg` column
#'   already on `pbp` is replaced, as sportsdataverse-py does. That needs the
#'   \pkg{xgboost} package and the `nhl_xg_models` release (downloaded once and
#'   cached). `xg_model = "v1"` scores with [helper_nhl_calculate_xg()], the
#'   model behind the published play-by-play's `xg`, and `xg_scored = TRUE`
#'   keeps the `xg` that `pbp` carries, which needs neither.
#'
#'   It stops when `pbp` is not a data frame or lacks a column listed under
#'   `pbp`; sportsdataverse-py fails on those too, with polars' own error.
#'
#'   sportsdataverse-py's `league` and `model_dir` arguments are not ported:
#'   this is the NHL function, and fastRhockey manages the model cache.
#'
#' @param pbp A play-by-play frame shaped like [load_nhl_pbp_full()] output:
#'   it needs `game_id`, `event_id`, `event_type`, `event_team_abbr`,
#'   `home_abbr`, `home_goalie_id`, `away_goalie_id`, `home_goalie`,
#'   `away_goalie` and `game_seconds`, plus the columns the xG model reads.
#' @param shifts Accepted for the same signature as the other
#'   player-impact functions and sportsdataverse-py; not used.
#' @inheritParams nhl_special_teams_value
#'
#' @details Time on ice is the span between a goalie's first and last event
#'   in each game (`max(game_seconds) - min(game_seconds)` over the rows
#'   that list them as the home or away goalie), summed over games. It is
#'   not shift-chart TOI: time pulled for the extra attacker between a
#'   goalie's first and last events counts, and time after their last event
#'   does not. `gsax_per_60` is `NA` when that span is 0.
#'
#'   Rows come back in decreasing `gsax` (a `NaN`, from a `NaN` xG, first),
#'   ties by `player_id`. A goalie whose
#'   name is spelled two ways in `pbp` gets one row per spelling, as in
#'   sportsdataverse-py.
#'
#' @return A tibble, one row per goalie:
#'
#'    |col_name    |type      |description |
#'    |:-----------|:---------|:-----------|
#'    |player_id   |integer   |The goalie's NHL player id. |
#'    |goalie      |character |The goalie's name. |
#'    |shots       |integer   |Unblocked attempts with xG faced. |
#'    |xga         |double    |Expected goals against: the sum of those attempts' xG. |
#'    |ga          |integer   |Goals against among them. |
#'    |gsax        |double    |Goals saved above expected, `xga - ga`. |
#'    |gsax_per_60 |double    |`gsax` per 60 minutes of the time on ice in Details. |
#'
#' @seealso [load_nhl_pbp_full()] for the input, [nhl_shot_quality()] for the
#'   xG model and [load_nhl_goalie_gsax()] for the published seasons.
#' @export
#' @examplesIf interactive()
#' # Downloads a season of play-by-play and rosters, and the xG models.
#' try({
#'   pbp <- load_nhl_pbp_full(2026)
#'   pbp <- pbp[pbp$game_id %in% unique(pbp$game_id)[1:20], ]
#'   head(nhl_goalie_gsax(pbp, players = load_nhl_rosters(2026)))
#' })
nhl_goalie_gsax <- function(pbp, shifts = NULL, xg_scored = FALSE, xg_model = NULL, players = NULL) {
  empty <- .gsax_empty()
  if (is.null(pbp)) {
    return(empty)
  }
  if (!is.data.frame(pbp)) {
    cli::cli_abort("{.arg pbp} must be a data frame, not {.obj_type_friendly {pbp}}.")
  }
  if (nrow(pbp) == 0) {
    return(empty)
  }
  needed <- c(
    "game_id", "event_id", "event_type", "event_team_abbr", "home_abbr",
    "home_goalie_id", "away_goalie_id", "home_goalie", "away_goalie",
    "game_seconds"
  )
  missing_cols <- setdiff(needed, names(pbp))
  if (length(missing_cols) > 0) {
    cli::cli_abort(c(
      "{.arg pbp} is missing column{?s} {.field {missing_cols}}.",
      "i" = "Pass a frame shaped like {.fn load_nhl_pbp_full} output."
    ))
  }
  xg_model <- .impact_shot_model(pbp, xg_scored, xg_model)
  pbp <- as.data.frame(pbp)
  scored <- .impact_score_shots(pbp, xg_scored, xg_model, players)
  agg <- .gsax_aggregate(scored)
  if (nrow(agg) == 0) {
    return(empty)
  }
  toi <- .gsax_toi_seconds(pbp)
  out <- dplyr::left_join(agg, toi, by = "player_id")
  out$gsax_per_60 <- ifelse(
    !is.na(out$toi_seconds) & out$toi_seconds > 0,
    out$gsax * 3600 / out$toi_seconds,
    NA_real_
  )
  # polars' descending sort puts null and NaN first; ties go by player_id.
  out <- out[order(!is.na(out$gsax), -out$gsax, out$player_id), names(empty)]
  tibble::as_tibble(out)
}

.gsax_empty <- function() {
  tibble::tibble(
    player_id = integer(), goalie = character(), shots = integer(),
    xga = double(), ga = integer(), gsax = double(), gsax_per_60 = double()
  )
}

# sdv-py _named_goalies(): the goalie columns come from the shift chart, which misses a goalie on up to one shot in a
# hundred. `event_goalie_id` is the league's own answer for a shot on that net. The shootout is left alone.
.gsax_named_goalies <- function(pbp) {
  if (!"event_goalie_id" %in% names(pbp)) return(pbp)
  faced <- pbp$event_type %in% c("SHOT", "MISSED_SHOT", "GOAL")
  if ("period_type" %in% names(pbp)) faced <- faced & !pbp$period_type %in% "SHOOTOUT"
  by_home <- as.character(pbp$event_team_abbr) == as.character(pbp$home_abbr)
  named <- .as_num_id(pbp$event_goalie_id)
  for (side in c("home", "away")) {
    shot <- faced & !is.na(by_home) & by_home == (side == "away") & !is.na(named)
    id <- paste0(side, "_goalie_id")
    chart <- .as_num_id(pbp[[id]])
    if ("event_goalie_name" %in% names(pbp)) {
      name <- paste0(side, "_goalie")
      who <- as.character(pbp$event_goalie_name)
      use <- shot & !is.na(who) & (is.na(chart) | chart != named | is.na(pbp[[name]]))
      pbp[[name]] <- as.character(pbp[[name]])
      pbp[[name]][use] <- who[use]
    }
    chart[shot] <- named[shot]
    pbp[[id]] <- as.integer(chart)
  }
  pbp
}

# Credit each attempt to the defending team's goalie. A missing
# event_team_abbr or home_abbr is not "home shooting", so the attempt goes to
# the home goalie, as polars' when(null).otherwise() does in sdv-py.
.gsax_attribute <- function(scored) {
  scored <- .gsax_named_goalies(scored)
  home_shooting <- !is.na(scored$event_team_abbr) & !is.na(scored$home_abbr) &
    scored$event_team_abbr == scored$home_abbr
  scored$defending_goalie_id <- .as_int_id(ifelse(
    home_shooting, .as_num_id(scored$away_goalie_id),
    .as_num_id(scored$home_goalie_id)
  ))
  scored$defending_goalie_name <- ifelse(
    home_shooting, as.character(scored$away_goalie),
    as.character(scored$home_goalie)
  )
  scored
}

.gsax_aggregate <- function(scored) {
  att <- .gsax_attribute(scored)
  # polars is_not_null() keeps NaN; is.na() would not.
  has_xg <- !is.na(att$xg) | is.nan(att$xg)
  keep <- att$event_type %in% c("SHOT", "MISSED_SHOT", "GOAL") & has_xg &
    !is.na(att$defending_goalie_id)
  unblocked <- att[keep, , drop = FALSE]
  if (nrow(unblocked) == 0) {
    return(.gsax_empty()[, c("player_id", "goalie", "shots", "xga", "ga", "gsax")])
  }
  unblocked %>%
    dplyr::group_by(
      player_id = .data$defending_goalie_id,
      goalie = .data$defending_goalie_name
    ) %>%
    dplyr::summarise(
      shots = dplyr::n(),
      xga = sum(.data$xg),
      ga = sum(.data$event_type == "GOAL"),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      shots = as.integer(.data$shots),
      ga = as.integer(.data$ga),
      gsax = .data$xga - .data$ga
    )
}

# Each goalie's span of game_seconds per game, from the home and the away
# goalie columns separately, summed over games. A span over all-missing
# game_seconds is NA, and the sum skips it, as polars does.
.gsax_toi_seconds <- function(pbp) {
  span <- function(x) {
    x <- x[!is.na(x)]
    if (length(x) == 0) NA_real_ else as.numeric(max(x) - min(x))
  }
  parts <- lapply(c("home_goalie_id", "away_goalie_id"), function(col) {
    rows <- pbp[!is.na(pbp[[col]]), c("game_id", col, "game_seconds"), drop = FALSE]
    if (nrow(rows) == 0) {
      return(NULL)
    }
    names(rows)[2] <- "player_id"
    rows$player_id <- .as_int_id(rows$player_id)
    rows %>%
      dplyr::group_by(.data$game_id, .data$player_id) %>%
      dplyr::summarise(span = span(.data$game_seconds), .groups = "drop")
  })
  parts <- dplyr::bind_rows(parts)
  if (nrow(parts) == 0) {
    return(tibble::tibble(player_id = integer(), toi_seconds = double()))
  }
  parts %>%
    dplyr::group_by(.data$player_id) %>%
    dplyr::summarise(toi_seconds = sum(.data$span, na.rm = TRUE), .groups = "drop")
}

# Ids arrive as integer, double or bit64::integer64 depending on the reader.
.as_num_id <- function(x) {
  if (is.factor(x)) x <- as.character(x) # its labels, not its level codes
  if (inherits(x, "integer64")) as.numeric(as.character(x)) else as.numeric(x)
}
.as_int_id <- function(x) as.integer(.as_num_id(x))
