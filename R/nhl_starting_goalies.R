# nhl_starting_goalies.R -- who starts in goal, a port of sportsdataverse-py's nhl_starting_goalies.py. The booster is
# that package's nhl_starting_goalie.ubj, byte for byte, compressed in inst/extdata.

.sg_env <- new.env(parent = emptyenv())
.sg_history <- 3L # seasons before the one asked for that are read
.sg_first <- 2011L # the goalie box scores start the season before
.sg_features <- c(
  "last", "last2", "s3", "s10", "season_share", "recent_share", "prev_share", "prev2_share", "streak", "rest",
  "dressed_last", "dressed_share5", "dressed_games", "relief_last", "pulled", "last_save_pct", "last_win",
  "last_goals_against", "starts7", "starts14", "save_pct", "shots_seen", "played_yesterday", "plays_tomorrow",
  "played_two_days_ago", "plays_in_two_days", "team_rest", "opp_win_pct", "team_win_pct", "playoffs", "home",
  "team_games"
)
.sg_save_pct <- 0.905
.sg_kappa <- 600 # shots of the average added to a goalie's save percentage
.sg_game_decay <- 0.985 # of a goalie's earlier shots, per game played
.sg_share_decay <- 0.88 # of a team's earlier starts, per game

.sg_empty <- function() {
  tibble::tibble(
    season = integer(), game_id = integer(), game_date = as.Date(character()), team = character(),
    opp_team = character(), is_home = logical(), player_id = integer(), player_name = character(),
    start_prob = double(), started = logical()
  )
}

# Regular-season and playoff goalie rows in playing order; `season` is the year the season ends.
.sg_games <- function(box) {
  id <- .as_int_id(box$game_id)
  clock <- strsplit(as.character(box$toi), ":", fixed = TRUE)
  piece <- function(i) suppressWarnings(as.integer(vapply(clock, function(p) p[i], character(1))))
  seconds <- piece(1) * 60L + piece(2)
  zero <- function(v) ifelse(is.na(v), 0, as.numeric(v))
  g <- data.frame(
    game_id = id, season = id %/% 1000000L + 1L, kind = id %/% 10000L %% 100L, date = as.Date(as.character(box$game_date)),
    team = as.character(box$team_abbrev), player_id = .as_int_id(box$player_id),
    player_name = as.character(box$player_name), starter = box$starter %in% TRUE, seconds = zero(seconds),
    shots = zero(box$shots_against), goals = zero(box$goals_against), win = box$decision %in% "W"
  )
  g <- g[g$kind %in% 2:3, ]
  g[order(g$date, g$game_id, g$team, g$player_id, method = "radix"), ]
}

# One row per team and scheduled regular-season or playoff game.
.sg_calendar <- function(schedule) {
  id <- .as_int_id(schedule$game_id)
  side <- function(us, them) {
    data.frame(game_id = id, kind = id %/% 10000L %% 100L, date = as.Date(as.character(schedule$game_date)),
               team = as.character(schedule[[paste0(us, "_team_abbr")]]),
               opp_team = as.character(schedule[[paste0(them, "_team_abbr")]]), is_home = us == "home")
  }
  d <- rbind(side("home", "away"), side("away", "home"))
  d <- d[d$kind %in% 2:3 & stats::complete.cases(d), ]
  d[order(d$date, d$game_id, d$team, method = "radix"), ]
}

# The model's inputs, one row per goalie who could start each team-game: those the season's boxes hold, and each team's
# next one. Every row is what was known on the morning of the day.
.sg_inputs <- function(box, schedule, season) {
  rows <- .sg_games(box)
  rows <- rows[rows$season >= season - .sg_history & rows$season <= season, ]
  calendar <- .sg_calendar(schedule)
  now <- rows[rows$season == season, ]
  before <- rows[rows$season < season, ]
  ids <- sort(unique(rows$player_id))
  name_at <- match(ids, rev(rows$player_id))
  names <- rev(rows$player_name)[name_at]
  shots <- goals <- numeric(length(ids)) # each goalie's, earlier ones counting for less
  team_of <- rep(NA_character_, length(ids)) # the last team each dressed for
  dress <- function(p, team, s, g) {
    team_of[p] <<- team
    if (s != 0) {
      shots[p] <<- shots[p] * .sg_game_decay + s
      goals[p] <<- goals[p] * .sg_game_decay + g
    }
  }
  at <- match(before$player_id, ids)
  for (i in seq_len(nrow(before))) dress(at[i], before$team[i], before$shots[i], before$goals[i])
  # each past season's starts, and those over the games a team played in it
  past <- function(back) {
    b <- before[before$season == season - back, ]
    n <- tabulate(match(b$player_id[b$starter], ids), length(ids))
    team_games <- nrow(unique(b[c("game_id", "team")])) / length(unique(b$team))
    list(starts = n, share = if (nrow(b)) n / team_games else numeric(length(ids)))
  }
  last_season <- past(1L)
  two_ago <- past(2L)
  regulars <- which(last_season$starts >= 3L)

  played_on <- paste(calendar$team, calendar$date)
  sides <- split(seq_len(nrow(now)), paste(now$game_id, now$team))
  now_at <- match(now$player_id, ids)
  slate <- calendar[calendar$game_id %in% now$game_id, ]
  last_played <- tapply(as.numeric(now$date), now$team, max)
  ahead <- calendar[!calendar$game_id %in% now$game_id, ]
  since <- last_played[ahead$team]
  ahead <- ahead[is.na(since) | as.numeric(ahead$date) > since, ]
  ahead <- ahead[!duplicated(ahead$team), ]
  slate <- rbind(slate, ahead)
  slate <- slate[order(slate$date, slate$game_id, slate$team, method = "radix"), ]

  history <- new.env(parent = emptyenv()) # the season's finished games, per team
  games_of <- function(team) history[[team]] %||% list()
  win_pct <- function(h) { # share of the last 20 games won, with ten even games added
    wins <- vapply(utils::tail(h, 20), `[[`, logical(1), "win")
    (sum(wins) + 5) / (length(wins) + 10)
  }
  finish <- function(game, team, date) {
    r <- sides[[paste(game, team)]]
    first <- r[now$starter[r]][1]
    if (is.null(r) || is.na(first)) return(invisible())
    history[[team]] <- c(history[[team]], list(list(
      date = as.numeric(date), starter = now_at[first], who = now_at[r], seconds = now$seconds[r],
      pulled = now$seconds[first] < 0.8 * sum(now$seconds[r]),
      save_pct = (now$shots[first] - now$goals[first] + 30 * .sg_save_pct) / (now$shots[first] + 30),
      goals = now$goals[first], win = any(now$win[r])
    )))
    for (i in r) dress(now_at[i], team, now$shots[i], now$goals[i])
  }
  out <- vector("list", nrow(slate))
  days <- split(seq_len(nrow(slate)), as.numeric(slate$date))
  for (day in days[order(as.numeric(names(days)))]) {
    for (k in day) {
      team <- slate$team[k]
      date <- as.numeric(slate$date[k])
      h <- games_of(team)
      n <- length(h)
      pool <- unique(unlist(lapply(rev(utils::tail(h, 25)), `[[`, "who")))
      if (n < 5) pool <- union(pool, regulars) # early on, whoever was a regular somewhere last season
      pool <- pool[team_of[pool] %in% team]
      if (length(pool) == 0) next
      r <- sides[[paste(slate$game_id[k], team)]]
      started <- if (!is.null(r) && any(now$starter[r])) now_at[r[now$starter[r]][1]] else NA_integer_
      order_of <- vapply(h, `[[`, integer(1), "starter")
      dates <- vapply(h, `[[`, numeric(1), "date")
      sec <- vapply(h, function(q) q$seconds[match(pool, q$who)], numeric(length(pool)))
      sec <- matrix(sec, nrow = length(pool))
      on <- function(offset) paste(team, as.Date(date + offset, origin = "1970-01-01")) %in% played_on
      goalies <- lapply(seq_along(pool), function(i) .sg_goalie(pool[i], h, order_of, date - dates, sec[i, ]))
      goalies <- as.data.frame(data.table::rbindlist(goalies))
      seen <- shots[pool]
      out[[k]] <- cbind(
        data.frame(season = season, game_id = slate$game_id[k], game_date = slate$date[k], team = team,
                   opp_team = slate$opp_team[k], is_home = slate$is_home[k], player_id = ids[pool],
                   player_name = names[pool], started = if (is.na(started)) NA else pool == started),
        goalies,
        data.frame(prev_share = last_season$share[pool], prev2_share = two_ago$share[pool],
                   save_pct = (seen - goals[pool] + .sg_kappa * .sg_save_pct) / (seen + .sg_kappa), shots_seen = seen,
                   played_yesterday = on(-1), plays_tomorrow = on(1), played_two_days_ago = on(-2),
                   plays_in_two_days = on(2), team_rest = min(10, if (n) date - dates[n]),
                   opp_win_pct = win_pct(games_of(slate$opp_team[k])), team_win_pct = win_pct(h),
                   playoffs = slate$kind[k] == 3L, home = slate$is_home[k], team_games = n)
      )
    }
    for (k in day) finish(slate$game_id[k], slate$team[k], slate$date[k]) # only once the whole day is read
  }
  as.data.frame(data.table::rbindlist(out))
}

# The inputs that differ between a team's goalies: who started its games `starters`, how many days `ago` each was, and
# the seconds this one played in each (NA when not dressed).
.sg_goalie <- function(p, h, starters, ago, seconds) {
  n <- length(h)
  mine <- starters == p
  share <- function(v) if (length(v)) mean(v) else 0
  tail_of <- function(v, k) utils::tail(v, k)
  own <- which(mine)
  recent <- min(n, 40)
  weight <- .sg_share_decay^(seq_len(recent) - 1)
  dressed <- !is.na(seconds)
  q <- if (length(own)) h[[own[length(own)]]] else
    list(pulled = FALSE, save_pct = .sg_save_pct, win = 0.5, goals = 3)
  streak <- if (n) match(FALSE, rev(mine), nomatch = n + 1L) - 1L else 0L
  list(
    last = n > 0 && mine[n], last2 = n > 1 && mine[n - 1L], s3 = share(tail_of(mine, 3)), s10 = share(tail_of(mine, 10)),
    season_share = share(mine), recent_share = if (n) sum(weight[rev(mine)[seq_len(recent)]]) / sum(weight) else 0,
    streak = min(streak, 10), rest = min(30, if (length(own)) ago[own[length(own)]]),
    dressed_last = n > 0 && dressed[n], dressed_share5 = sum(tail_of(dressed, 5)) / max(min(n, 5), 1),
    dressed_games = sum(dressed), relief_last = n > 0 && !mine[n] && dressed[n] && seconds[n] > 0,
    pulled = q$pulled, last_save_pct = q$save_pct, last_win = as.numeric(q$win), last_goals_against = q$goals,
    starts7 = sum(ago[own] <= 7), starts14 = sum(ago[own] <= 14)
  )
}

.sg_model <- function() {
  if (is.null(.sg_env$model)) {
    path <- system.file("extdata", "nhl_starting_goalie.ubj.xz", package = "fastRhockey", mustWork = TRUE)
    .sg_env$model <- xgboost::xgb.load.raw(memDecompress(readBin(path, "raw", file.size(path)), "xz"))
  }
  .sg_env$model
}

#' **NHL starting goalies**
#'
#' @description The chance that each of a team's goalies starts, for every game
#'   played in a season and each team's next one. A port of
#'   sportsdataverse-py's `nhl_starting_goalies()`.
#'
#'   The candidates are the goalies the team dressed in its last 25 games of the
#'   season (plus, in its first five, those who started somewhere last season),
#'   less any who has since dressed for another team. A boosted choice model
#'   weighs them against each other, so a team's chances add up to one. It reads
#'   who started, who dressed, how the last start went, rest and the schedule on
#'   both sides of the game, all from before the day.
#'
#'   Nothing announced is read: a confirmed starter is a better guide. On
#'   2024-25 to December 2026, seasons the tested model was not fitted on, the
#'   likeliest goalie started 77% of the time, against 59% for the goalie with
#'   the most starts in the team's last ten games.
#'
#' @param season The year the season ends (2027 is 2026-27), 2011 or later.
#' @param box [load_nhl_goalie_boxscores()] output for `season` and up to three
#'   seasons before it; `NULL` downloads them.
#' @param schedule [load_nhl_schedule()] output for `season`; `NULL` downloads
#'   it.
#'
#' @return A tibble, one row per team-game and candidate, likeliest first. A
#'   goalie new to a team has no row before the first game they dress for.
#'
#'    |col_name    |type      |description |
#'    |:-----------|:---------|:-----------|
#'    |season      |integer   |Season end year. |
#'    |game_id     |integer   |The game's id. |
#'    |game_date   |Date      |Game date. |
#'    |team        |character |Team abbreviation. |
#'    |opp_team    |character |The opponent. |
#'    |is_home     |logical   |The team is at home. |
#'    |player_id   |integer   |The goalie's NHL player id. |
#'    |player_name |character |The goalie's name. |
#'    |start_prob  |double    |Chance of starting. |
#'    |started     |logical   |Did start; `NA` for a game not played yet. |
#'
#' @seealso [nhl_goalie_saves()], which takes projected starters.
#' @export
#' @examplesIf interactive()
#' # Downloads four seasons of goalie box scores and a schedule.
#' try({
#'   goalies <- nhl_starting_goalies(2027)
#'   goalies[is.na(goalies$started), ] # each team's next game
#' })
nhl_starting_goalies <- function(season, box = NULL, schedule = NULL) {
  season <- suppressWarnings(as.integer(season))
  if (length(season) != 1L || is.na(season) || season < .sg_first) {
    first <- .sg_first
    cli::cli_abort("{.arg season} must be one season, {first} or later.")
  }
  if (!.has_xgboost()) {
    min_xgb <- .XGB_MIN
    cli::cli_abort("{.fn nhl_starting_goalies} needs the {.pkg xgboost} package, {min_xgb} or newer.")
  }
  box <- as.data.frame(box %||% load_nhl_goalie_boxscores(max(season - .sg_history, .sg_first - 1L):season))
  schedule <- as.data.frame(schedule %||% load_nhl_schedule(season))
  .need_columns(box, c("game_id", "game_date", "team_abbrev", "player_id", "player_name", "starter", "toi",
                       "shots_against", "goals_against", "decision"), "box", "Pass {.fn load_nhl_goalie_boxscores} output.")
  .need_columns(schedule, c("game_id", "game_date", "home_team_abbr", "away_team_abbr"), "schedule",
                "Pass {.fn load_nhl_schedule} output.")
  if (nrow(box) == 0 || nrow(schedule) == 0) {
    return(.sg_empty())
  }
  d <- .sg_inputs(box, schedule, season)
  if (nrow(d) == 0) {
    return(.sg_empty())
  }
  x <- vapply(d[.sg_features], as.numeric, numeric(nrow(d)))
  x <- matrix(x, nrow = nrow(d), dimnames = list(NULL, .sg_features))
  margin <- as.numeric(stats::predict(.sg_model(), xgboost::xgb.DMatrix(x), outputmargin = TRUE))
  key <- paste(d$game_id, d$team)
  e <- exp(margin - stats::ave(margin, key, FUN = max))
  d$start_prob <- e / stats::ave(e, key, FUN = sum)
  d <- d[order(d$game_date, d$game_id, d$is_home, -d$start_prob, d$player_id, method = "radix"), names(.sg_empty())]
  tibble::as_tibble(d)
}
