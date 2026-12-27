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
# Log odds of a game of the schedule being played: intercept, share of last season's and of the season before's
# schedule, share of last season's final 30 days, ice time a game over the position's (latest season), whether they
# played last season, and tens of years from 26 (also taken when an age is not known) and their square.
.pp_games <- list(F = c(-5.177, 1.731, 0.698, 0.653, 2.628, 1.454, -1.223, 0.011),
                  D = c(-5.258, 2.124, 0.785, 0.297, 2.641, 1.403, -1.198, 0.001))
.pp_late_days <- 30
.pp_age <- 26

# Regular-season games a team plays.
.scheduled_games <- function(season) {
  if (season == 2013L) 48 else if (season == 2021L) 56 else if (season >= 2027L) 84 else 82
}

# One row per skater and regular season: games, ice time, shares of the schedule and its end, counts, position.
.skater_seasons <- function(box) {
  id <- .as_int_id(box$game_id)
  b <- box[(id %/% 10000L %% 100L) %in% 2L, , drop = FALSE]
  b <- b[order(as.Date(substr(as.character(b$game_date), 1, 10)), .as_int_id(b$game_id)), , drop = FALSE]
  season <- .as_int_id(b$season) %% 10000L
  player <- .as_int_id(b$player_id)
  toi <- as.character(b$toi)
  good <- grepl("^[0-9]+:[0-9]+$", toi)
  hours <- rep(NA_real_, nrow(b))
  hours[good] <- (as.numeric(sub(":.*$", "", toi[good])) * 60 + as.numeric(sub("^.*:", "", toi[good]))) / 3600
  key <- paste(season, player)
  day <- as.Date(substr(as.character(b$game_date), 1, 10))
  seasons <- unique(season)
  final <- vapply(seasons, function(y) max(as.numeric(day[season == y]), na.rm = TRUE), numeric(1))
  late <- (as.numeric(day) > final[match(season, seasons)] - .pp_late_days) %in% TRUE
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
    team_abbrev = latest(b$team_abbrev), gp = gp, hours = total(hours), late = total(late)
  )
  known <- total(!is.na(b$position))
  out$position_group <- ifelse(known > 0 & total(b$position %in% "D") / known > 0.5, "D", "F")
  for (s in .pp_stats) out[[s]] <- total(b[[s]])
  # the mean over the league, because the season stopped at 68 to 71 games a team in 2019-20
  sides <- data.frame(season = season, game = .as_int_id(b$game_id), team = .as_int_id(b$team_id))
  share <- function(played, sides) {
    sides <- unique(sides)
    team_games <- vapply(seasons, function(y) {
      of <- sides[sides$season == y, ]
      nrow(of) / length(unique(of$team))
    }, numeric(1))
    pmin(pmax(played / team_games[match(out$season, seasons)], 0), 1)
  }
  out$share <- share(out$gp, sides)
  out$late <- share(out$late, sides[late, ])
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
  league_tois <- hours / by_lag(history$gp)
  league_toi <- league_tois[[1]]
  out$toi_per_game <- 60 * (weighted(history$hours, toi) + toi[3] * league_toi) / (weighted(history$gp, toi) + toi[3])
  of_lag <- function(column, lag) as.numeric(tapply(ifelse(at == lag, history[[column]], 0), who, sum))
  age <- (ifelse(is.na(recent$age), .pp_age, recent$age) - .pp_age) / 10
  terms <- cbind(1, of_lag("share", 1), of_lag("share", 2), of_lag("late", 1),
                 recent$hours / recent$gp / as.numeric(league_tois)[recent$lag], recent$lag == 1, age, age^2)
  out$share <- stats::plogis(as.numeric(terms %*% .pp_games[[group]]))
  for (s in .pp_stats) {
    w <- .pp_rates[[group]][[s]]
    league <- by_lag(history[[s]]) / hours
    # a count over the league's rate that season is in hours of league-average play, so seasons can be added up
    indexed <- ifelse(history[[s]] == 0, 0, history[[s]] / as.numeric(league)[at])
    out[[paste0(s, "_per_60")]] <- league[[1]] * (weighted(indexed, w) + w[3]) / (weighted(history$hours, w) + w[3])
  }
  out
}

# Every skater of the seasons `first` to `last` in the NHL's bios report: player_id and birth_date, 100 a request.
.skater_births <- function(first, last) {
  # the host answers 400 unless the parameters and the season bounds come in this order
  seasons <- sprintf("gameTypeId=2 and seasonId<=%d%d and seasonId>=%d%d", last - 1L, last, first - 1L, first)
  sort <- "[{\"property\":\"playerId\",\"direction\":\"ASC\"}]"
  pages <- list()
  repeat {
    url <- paste0("https://api.nhle.com/stats/rest/en/skater/bios?isAggregate=true&isGame=false&start=",
                  100L * length(pages), "&limit=100&sort=", utils::URLencode(sort, reserved = TRUE), "&cayenneExp=",
                  utils::URLencode(seasons, reserved = TRUE))
    res <- .retry_request(url)
    check_status(res)
    d <- jsonlite::fromJSON(.resp_text(res))$data
    pages[[length(pages) + 1L]] <- if (NROW(d)) data.frame(player_id = d$playerId, birth_date = as.character(d$birthDate))
    if (NROW(d) < 100L) break
  }
  do.call(rbind, pages)
}

# Whole years on October 1 of the season that ends in `season`.
.age_on_opening <- function(birth, season) {
  birth <- as.POSIXlt(as.Date(as.character(birth)))
  not_yet <- birth$mon > 9 | (birth$mon == 9 & birth$mday > 1)
  as.integer(season - 1L - (birth$year + 1900L) - not_yet)
}

#' **NHL player projections**
#'
#' @description What every NHL skater should do next regular season, from the
#'   last three. A port of sportsdataverse-py's `nhl_player_projection()`.
#'
#'   Goals, assists, shots, hits and blocked shots per 60 minutes are averaged
#'   over the three seasons, the latest counting most, and pulled toward the
#'   league rate at the skater's position; ice time a game is projected the same
#'   way. Games come from how much they played in the last two seasons and in the
#'   last month of the latest, their ice time a game and their age. It is the
#'   simple forecast a better one has to beat: it does not know a new team, an
#'   injury or a retirement, and its rates do not know a player's age, so they
#'   run high past 28. Skaters with no NHL game in the three seasons have no
#'   row, and goalies are not projected.
#'
#' @param season Season to project, as the year it ends in (2027 is 2026-27);
#'   2013 or later.
#' @param box [load_nhl_skater_boxscores()] output for the three seasons before
#'   it; `NULL` downloads them.
#' @param births `player_id` and `birth_date` of the skaters. `NULL` reads the
#'   NHL's bios report, about 15 requests. A skater it lacks counts as 26.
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
#' # Downloads three seasons of skater box scores and the skaters' birth dates.
#' try(head(nhl_player_projection(2027)[, c("player_name", "games", "goals", "assists", "points")]))
nhl_player_projection <- function(season, box = NULL, births = NULL, season_games = NULL) {
  season <- suppressWarnings(as.integer(season))
  if (length(season) != 1L || is.na(season) || season < 2013L) {
    cli::cli_abort("{.arg season} must be one season, 2013 or later: the box scores start in 2010 and three are read.")
  }
  box <- as.data.frame(box %||% load_nhl_skater_boxscores((season - 3L):(season - 1L)))
  .need_columns(box, c("game_id", "game_date", "season", "team_id", "team_abbrev", "player_id", "player_name",
                       "position", "toi", .pp_stats), "box", "Pass {.fn load_nhl_skater_boxscores} output.")
  history <- .skater_seasons(box)
  if (!any(history$season == season - 1L)) {
    before <- season - 1L
    cli::cli_abort("{.arg box} has no regular-season game of {before}, the season before the one projected.")
  }
  history <- history[history$season >= season - 3L & history$season < season, ]
  history$lag <- season - history$season
  births <- births %||% .skater_births(season - 3L, season - 1L)
  .need_columns(births, c("player_id", "birth_date"), "births")
  history$age <- .age_on_opening(births$birth_date, season)[match(history$player_id, .as_int_id(births$player_id))]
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
