# nhl_player_projection.R -- a skater's next season from the last three, a port of sportsdataverse-py's
# nhl_player_projection.py. The weights are that package's, fitted on 2012-13 to 2021-22.

.pp_stats <- c("goals", "assists", "shots_on_goal", "hits", "blocked_shots")
# Weights of two and three seasons ago (last season is 1), and the hours (rates) or games (ice time a game) at the
# league average added to every skater.
.pp_rates <- list(
  F = list(goals = c(0.7, 0.5, 10), assists = c(0.6, 0.5, 5), shots_on_goal = c(0.5, 0.3, 3), hits = c(0.3, 0.3, 0.5),
           blocked_shots = c(0.6, 0.4, 5)),
  D = list(goals = c(0.8, 0.6, 20), assists = c(0.6, 0.6, 10), shots_on_goal = c(0.4, 0.2, 5), hits = c(0.3, 0.2, 1),
           blocked_shots = c(0.4, 0.3, 8))
)
.pp_toi <- list(F = c(0.1, 0.1, 3), D = c(0.1, 0.1, 5))
# Share of the schedule played: intercept, then the shares of last season, two ago and three ago.
.pp_games <- list(F = c(0.0757, 0.7586, 0.0856, -0.0660), D = c(0.0706, 0.7570, 0.1059, -0.0762))

# Regular-season games a team plays.
.scheduled_games <- function(season) {
  if (season == 2013L) 48 else if (season == 2021L) 56 else if (season >= 2027L) 84 else 82
}

# One row per skater and regular season: games, hours of ice time, share of the schedule, counts and position.
.skater_seasons <- function(box) {
  id <- .as_int_id(box$game_id)
  b <- box[(id %/% 10000L %% 100L) %in% 2L, , drop = FALSE]
  b <- b[order(.as_int_id(b$game_id)), , drop = FALSE]
  season <- .as_int_id(b$season) %% 10000L
  player <- .as_int_id(b$player_id)
  toi <- as.character(b$toi)
  good <- grepl("^[0-9]+:[0-9]+$", toi)
  hours <- rep(NA_real_, nrow(b))
  hours[good] <- (as.numeric(sub(":.*$", "", toi[good])) * 60 + as.numeric(sub("^.*:", "", toi[good]))) / 3600
  key <- paste(season, player)
  first <- !duplicated(key)
  last <- !duplicated(key, fromLast = TRUE)
  group <- match(key, key[first])
  total <- function(v) {
    v <- as.numeric(v)
    unname(rowsum(ifelse(is.na(v), 0, v), group)[, 1])
  }
  latest <- function(v) as.character(v)[which(last)[order(group[last])]]
  gp <- total(rep(1, nrow(b)))
  out <- data.frame(
    season = season[first], player_id = player[first], player_name = latest(b$player_name),
    team_abbrev = latest(b$team_abbrev), gp = gp, hours = total(hours)
  )
  known <- total(!is.na(b$position))
  out$position_group <- ifelse(known > 0 & total(b$position %in% "D") / known > 0.5, "D", "F")
  for (s in .pp_stats) out[[s]] <- total(b[[s]])
  # the mean over the league, because the season stopped at 68 to 71 games a team in 2019-20
  sides <- unique(data.frame(season = season, game = .as_int_id(b$game_id), team = .as_int_id(b$team_id)))
  seasons <- unique(season)
  team_games <- vapply(seasons, function(y) {
    of <- sides[sides$season == y, ]
    nrow(of) / length(unique(of$team))
  }, numeric(1))
  out$share <- pmin(pmax(out$gp / team_games[match(out$season, seasons)], 0), 1)
  out[order(out$season, out$player_id), ]
}

# The projection of one position's skaters from their last three seasons; `lag` is how many seasons ago each was.
.project_group <- function(history, group) {
  at <- history$lag
  by_lag <- function(v) tapply(v, factor(at, 1:3), sum)
  hours <- by_lag(history$hours)
  if (is.na(hours[1])) { # nobody at this position played last season
    return(NULL)
  }
  players <- unique(history$player_id[order(at)])
  who <- factor(history$player_id, players)
  weighted <- function(v, w) as.numeric(tapply(v * c(1, w[1:2])[at], who, sum))
  recent <- history[order(at), ]
  recent <- recent[match(players, recent$player_id), ]
  out <- data.frame(
    player_id = players, player_name = recent$player_name, team_abbrev = recent$team_abbrev, position_group = group,
    last_season = recent$season, prior_toi = as.numeric(tapply(history$hours, who, sum))
  )
  toi <- .pp_toi[[group]]
  league_toi <- (hours / by_lag(history$gp))[[1]]
  out$toi_per_game <- 60 * (weighted(history$hours, toi) + toi[3] * league_toi) / (weighted(history$gp, toi) + toi[3])
  coefficients <- .pp_games[[group]]
  share <- as.numeric(tapply(history$share * coefficients[-1][at], who, sum)) + coefficients[1]
  out$share <- pmin(pmax(share, 0), 1)
  for (s in .pp_stats) {
    w <- .pp_rates[[group]][[s]]
    league <- by_lag(history[[s]]) / hours
    # a count over the league's rate that season is in hours of league-average play, so seasons can be added up
    indexed <- history[[s]] / as.numeric(league)[at]
    out[[paste0(s, "_per_60")]] <- league[[1]] * (weighted(indexed, w) + w[3]) / (weighted(history$hours, w) + w[3])
  }
  out
}

#' **NHL player projections**
#'
#' @description What every NHL skater should do next regular season, from the
#'   last three. A port of sportsdataverse-py's `nhl_player_projection()`.
#'
#'   Goals, assists, shots, hits and blocked shots per 60 minutes are averaged
#'   over the three seasons, the latest counting most, and pulled toward the
#'   league rate at the skater's position; games and ice time are projected the
#'   same way. It is the simple forecast a better one has to beat: it does not
#'   know a player's age, new team or injury, and runs high for players past 28.
#'   Skaters with no NHL game in the three seasons have no row, and goalies are
#'   not projected.
#'
#' @param season Season to project, as the year it ends in (2027 is 2026-27);
#'   2013 or later.
#' @param box [load_nhl_skater_boxscores()] output for the three seasons before
#'   it; `NULL` downloads them.
#' @param season_games Games a team plays that season; `NULL` is the NHL
#'   schedule's length (84 from 2026-27, 82 before, 48 and 56 in the two
#'   shortened seasons).
#'
#' @return A tibble, one row per skater, most projected points first:
#'
#'    |col_name             |type      |description |
#'    |:--------------------|:---------|:-----------|
#'    |season               |integer   |Season projected, as the year it ends in. |
#'    |player_id            |integer   |NHL player id. |
#'    |player_name          |character |Player name. |
#'    |team_abbrev          |character |Team of the latest game, which may not be next season's. |
#'    |position_group       |character |`F` or `D`. |
#'    |last_season          |integer   |Latest season played in. |
#'    |prior_toi            |double    |Hours of ice time in the three seasons read: how much record there is. |
#'    |games                |double    |Games projected, with the chance of not playing counted in. |
#'    |toi_per_game         |double    |Minutes of ice time a game. |
#'    |toi                  |double    |Hours of ice time in the season. |
#'    |goals                |double    |Goals. |
#'    |assists              |double    |Assists. |
#'    |points               |double    |Goals plus assists. |
#'    |shots_on_goal        |double    |Shots on goal. |
#'    |hits                 |double    |Hits. |
#'    |blocked_shots        |double    |Blocked shots. |
#'    |goals_per_60         |double    |Goals per 60 minutes of ice time. |
#'    |assists_per_60       |double    |Assists per 60 minutes. |
#'    |points_per_60        |double    |Points per 60 minutes. |
#'    |shots_on_goal_per_60 |double    |Shots on goal per 60 minutes. |
#'    |hits_per_60          |double    |Hits per 60 minutes. |
#'    |blocked_shots_per_60 |double    |Blocked shots per 60 minutes. |
#'
#' @seealso [nhl_player_props()] for single games.
#' @export
#' @examplesIf interactive()
#' # Downloads three seasons of skater box scores.
#' try(head(nhl_player_projection(2027)[, c("player_name", "games", "goals", "assists", "points")]))
nhl_player_projection <- function(season, box = NULL, season_games = NULL) {
  season <- suppressWarnings(as.integer(season))
  if (length(season) != 1L || is.na(season) || season < 2013L) {
    cli::cli_abort("{.arg season} must be one season, 2013 or later: the box scores start in 2010 and three are read.")
  }
  box <- as.data.frame(box %||% load_nhl_skater_boxscores((season - 3L):(season - 1L)))
  .need_columns(box, c("game_id", "season", "team_id", "team_abbrev", "player_id", "player_name", "position", "toi",
                       .pp_stats), "box", "Pass {.fn load_nhl_skater_boxscores} output.")
  history <- .skater_seasons(box)
  if (!any(history$season == season - 1L)) {
    before <- season - 1L
    cli::cli_abort("{.arg box} has no regular-season game of {before}, the season before the one projected.")
  }
  history <- history[history$season >= season - 3L & history$season < season, ]
  history$lag <- season - history$season
  # a skater is one position throughout: the latest season's
  recent <- history[order(history$lag), ]
  history$position_group <- recent$position_group[match(history$player_id, recent$player_id)]
  parts <- lapply(c("D", "F"), function(g) {
    mine <- history[history$position_group == g, ]
    if (nrow(mine)) .project_group(mine, g)
  })
  d <- do.call(rbind, parts)
  d$games <- d$share * (season_games %||% .scheduled_games(season))
  d$toi <- d$games * d$toi_per_game / 60
  for (s in .pp_stats) d[[s]] <- d[[paste0(s, "_per_60")]] * d$toi
  d$points <- d$goals + d$assists
  d$points_per_60 <- d$goals_per_60 + d$assists_per_60
  d$season <- season
  counts <- c("goals", "assists", "points", .pp_stats[-(1:2)])
  d <- d[order(-d$points, d$player_id), c("season", "player_id", "player_name", "team_abbrev", "position_group",
                                          "last_season", "prior_toi", "games", "toi_per_game", "toi", counts,
                                          paste0(counts, "_per_60"))]
  tibble::as_tibble(d)
}
