# hockeytech_strength.R -- the skaters and the nets at every play of a HockeyTech game, a port of sportsdataverse-py's
# hockeytech/_strength.py. The feed says who was on the ice only at goals, and the PWHL's shift chart lacks skaters, so
# the strength of a play is replayed from the penalties, the goals that end them and the goalie changes.

.HK_PERIOD <- 1200L
.HK_REGULATION <- 3600L
.HK_OVERTIME <- 300L # a regular-season overtime
# Seconds between two shots of one team after which a whistle in between is likelier than not.
.HK_ALIVE <- 30L
.hk_plus <- paste0("plus_player_", c("one", "two", "three", "four", "five"), "_id")
.hk_minus <- sub("^plus", "minus", .hk_plus)

# A row's period number (`OT1` is 4) and the seconds played in it.
.hk_clock <- function(pbp) {
  raw <- as.character(pbp$period_of_game)
  ot <- startsWith(raw, "OT") & !is.na(raw)
  whole <- function(x) suppressWarnings(as.integer(x))
  period <- ifelse(ot, whole(substr(raw, 3, nchar(raw))) + 3L, whole(raw))
  time <- as.character(pbp$time_of_period)
  list(period = period, elapsed = whole(sub(":.*$", "", time)) * 60L + whole(sub("^[^:]*:([^:]*).*$", "\\1", time)))
}

# The plays but the shootout's, which leaves a mark on its game: `row` is each one's place in `pbp`.
.hk_plays <- function(pbp) {
  clock <- .hk_clock(pbp)
  id <- function(column) if (column %in% names(pbp)) .as_int_id(pbp[[column]]) else rep(NA_integer_, nrow(pbp))
  event <- as.character(pbp$event)
  minutes <- if ("penalty_length" %in% names(pbp)) {
    suppressWarnings(as.numeric(as.character(pbp$penalty_length)))
  } else {
    rep(NA_real_, nrow(pbp))
  }
  game <- .as_int_id(pbp$game_id)
  p <- data.frame(
    row = seq_len(nrow(pbp)), game_id = game, event = event, period = clock$period,
    t = (clock$period - 1L) * .HK_PERIOD + clock$elapsed, home = id("team_id") == id("home_team_id"),
    goal = as.logical(pbp$goal) %in% TRUE, who = id("player_two_id"), goalie = id("goalie_id"),
    leaving = id("goalie_out_id"), minutes = ifelse(minutes %in% 15, 5, minutes), # a match: the team is short for five
    shootout = game %in% unique(game[event %in% "shootout"])
  )
  p$power_play <- if ("power_play" %in% names(pbp)) as.character(pbp$power_play) else rep(NA_character_, nrow(pbp))
  p$season <- id("game_season_id")
  listed <- function(columns) {
    there <- intersect(columns, names(pbp))
    if (length(there)) as.integer(rowSums(!is.na(as.data.frame(pbp)[there]))) else rep(0L, nrow(pbp))
  }
  p$n_for <- listed(.hk_plus)
  p$n_against <- listed(.hk_minus)
  p[!is.na(event) & event != "shootout" & !is.na(p$t), ]
}

# The minors a penalty shot took the place of: the feed lists some of them, and nobody goes to the box.
.hk_not_served <- function(p) {
  at <- paste(p$game_id, p$t)
  shot <- p$event == "penaltyshot"
  by_home <- at %in% at[shot & p$home %in% TRUE]
  by_away <- at %in% at[shot & p$home %in% FALSE]
  p$event == "penalty" & ifelse(p$home %in% TRUE, by_away, by_home) & !p$power_play %in% "1"
}

# The games whose overtime was a playoff one: longer than the regular season's, or a goal at five a side. Playoff games
# have a season id of their own, so a longer overtime, or two games with such a goal, tell of all that share it.
.hk_five_a_side <- function(p, overtime) {
  calls <- p[p$event == "penalty" & (p$minutes <= 5) %in% TRUE & !is.na(p$home), c("game_id", "home", "t", "minutes")]
  side <- paste(calls$game_id, calls$home)
  latest <- .lag_within(stats::ave(calls$t + 60 * calls$minutes, side, FUN = cummax), side)
  second <- calls[(calls$t < latest) %in% TRUE, ] # called while another of that side's was running
  late <- p[(p$period > 3) %in% TRUE, ]
  if (nrow(late) == 0) return(integer())
  short_home <- late$home == (late$n_for < late$n_against)
  overlapping <- vapply(seq_len(nrow(late)), function(i) { # a major, and the wait for a whistle
    any(second$game_id == late$game_id[i] & second$home %in% short_home[i] & second$t <= late$t[i] &
          second$t >= late$t[i] - 420)
  }, logical(1))
  fewer <- pmin(late$n_for, late$n_against)
  # five against three is a regular-season power play, and so is five against four once the first of two overlapping
  # penalties has run out: the player comes back on before the next whistle takes one off
  full <- pmax(late$n_for, late$n_against) >= 5 & (fewer >= 5 | (fewer == 4 & !overlapping))
  long <- late$period > 4 | late$t - (late$period - 1L) * .HK_PERIOD > overtime
  games <- unique(late$game_id[long | full])
  sure <- unique(late$game_id[long])
  season <- unique(p[!is.na(p$season), c("game_id", "season")])
  found <- season[season$game_id %in% games, ]
  told <- unique(c(found$season[found$game_id %in% sure], found$season[duplicated(found$season)]))
  union(games, season$game_id[season$season %in% told])
}

# The second each game was over: 60:00 when regulation decided it, the overtime goal, or the end of the overtime.
.hk_game_ends <- function(p, overtime) {
  scored <- p$event %in% c("shot", "penaltyshot") & p$goal
  vapply(split(seq_len(nrow(p)), factor(p$game_id, unique(p$game_id))), function(r) {
    last <- max(p$t[r])
    if (max(p$period[r]) < 3) return(last)
    level <- sum(scored[r] & p$home[r] %in% TRUE) == sum(scored[r] & p$home[r] %in% FALSE)
    as.integer(max(last, .HK_REGULATION + if (level || p$shootout[r[1]]) overtime else 0L))
  }, integer(1))
}

# The plays of one game that is over at second `end` as changes, in the order they take effect: three steps to a period
# (nets at its start, plays, penalties), so 20:00 comes before the next 0:00.
.hk_changes <- function(q, end) {
  step <- 3 * q$period
  is_net <- q$event == "goalie_change" & !is.na(q$home)
  scored <- q$event == "shot" & q$goal # a goal on a penalty shot lets nobody out of the box
  called <- !is_net & !scored & q$event == "penalty" & !is.na(q$home) & (q$minutes > 0 & q$minutes <= 5) %in% TRUE
  # the faceoff after a penalty has its lines, though both have the second of the stoppage
  key <- paste(q$t, step)
  first_call <- match(key, key[called])
  after <- q$event == "faceoff" & !is.na(first_call) & which(called)[first_call] < seq_len(nrow(q))
  order_of <- ifelse(is_net, step + (q$t != (q$period - 1L) * .HK_PERIOD), step + 1 + (after %in% TRUE & !scored))
  kind <- ifelse(is_net, "net", ifelse(scored, "goal", ifelse(q$event == "faceoff", "whistle", "play")))
  out <- data.frame(t = q$t, order = order_of, row = q$row, kind = kind, home = q$home, goalie = q$goalie,
                    leaving = q$leaving)
  # a goalie called to the bench whom another has already replaced: a swap can be two plays of one second
  nets <- which(is_net)
  nets <- nets[order(out$t[nets], out$order[nets], out$row[nets])]
  now <- c(NA_integer_, NA_integer_)
  drop <- integer()
  for (i in nets) {
    side <- if (out$home[i]) 1L else 2L
    if (is.na(out$goalie[i]) && !is.na(out$leaving[i]) && !is.na(now[side]) && now[side] != out$leaving[i]) {
      drop <- c(drop, i)
    } else {
      now[side] <- out$goalie[i]
    }
  }
  extra <- function(t, order, kind) {
    data.frame(t = t, order = order, row = rep(-1L, length(t)), kind = rep(kind, length(t)), home = NA,
               goalie = NA_integer_, leaving = NA_integer_)
  }
  terms <- unique(data.frame(t = q$t[called], order = step[called] + 2))
  out <- rbind(if (length(drop)) out[-drop, ] else out, if (nrow(terms)) extra(terms$t, terms$order, "penalties"))
  if (end > .HK_REGULATION) {
    out <- rbind(out, extra(.HK_REGULATION, 12, "overtime"), .hk_whistles(q, end, extra))
  }
  list(changes = out[order(out$t, out$order, out$row), ], calls = q[called, c("t", "period", "home", "minutes", "who")])
}

# The stoppages of an overtime in a feed without faceoffs: 30 seconds after a last play. A faceoff is a play itself.
.hk_whistles <- function(q, end, extra) {
  late <- which(q$period > 3 & q$event != "goalie_change")
  if (length(late) == 0 || any(q$event == "faceoff")) return(NULL)
  n <- length(late)
  next_period <- c(q$period[late[-1]], q$period[late[n]])
  next_t <- c(q$t[late[-1]], end)
  use <- q$period[late] == next_period & next_t - q$t[late] > .HK_ALIVE
  if (any(use)) extra(q$t[late][use] + .HK_ALIVE, 3 * q$period[late][use] + 1, "whistle")
}

# Replay one game: the skaters and nets at every play, and the two sides' skaters from each second they change.
.hk_replay_game <- function(q, end, three_a_side, jailbreak) {
  todo <- .hk_changes(q, end)
  ch <- todo$changes
  boxes <- list(.penalty_box(), .penalty_box())
  nets <- c(NA_integer_, NA_integer_)
  lines <- NULL # skaters without the extra attacker in three-a-side overtime
  log_t <- integer()
  log_n <- list()
  serving <- function() c(length(boxes[[1]]$end), length(boxes[[2]]$end))
  skaters <- function() (if (is.null(lines)) pmax(5L - serving(), 3L) else lines) + is.na(nets)
  # three a side after a whistle, and a man more, not a man less, for the team with the power play
  line_up <- function() {
    n <- serving()
    lines <<- 3L + rev(n) - min(n)
  }
  note <- function(t) {
    k <- length(log_t)
    now <- skaters()
    if (k && log_t[k] == t) {
      log_n[[k]] <<- now
    } else if (k == 0 || !identical(log_n[[k]], now)) {
      log_t[k + 1L] <<- t
      log_n[[k + 1L]] <<- now
    }
  }
  until <- function(t) { # let every term that is over by `t` run out at its own second
    repeat {
      over <- c(boxes[[1]]$end, boxes[[2]]$end)
      over <- over[over <= t]
      if (length(over) == 0) break
      over <- min(over)
      for (side in 1:2) {
        # in overtime a man comes back on before the next whistle takes one off, but for coincident minors, which took
        # nobody off
        before <- sum(boxes[[side]]$ends)
        .box_until(boxes[[side]], over)
        if (!is.null(lines)) lines[side] <<- min(5L, lines[side] + max(0L, before - sum(boxes[[side]]$ends)))
      }
      note(over)
    }
  }
  apply_change <- function(i) {
    kind <- ch$kind[i]
    t <- ch$t[i]
    if (kind == "net") {
      nets[if (ch$home[i]) 1L else 2L] <<- ch$goalie[i]
    } else if (kind == "penalties") {
      mine <- todo$calls[todo$calls$t == t & 3 * todo$calls$period + 2 == ch$order[i], ]
      .boxes_call(boxes, t, .called_terms(mine$home, trunc(60 * mine$minutes), mine$who))
    } else if (kind == "goal") {
      up <- if (ch$home[i] %in% TRUE) 1L else 2L
      n <- serving()
      if (n[3L - up] > n[up]) {
        .box_scored_on(boxes[[3L - up]], t)
      } else if (jailbreak && n[up] > n[3L - up]) { # the PWHL's own rule: a short-handed goal frees the scoring team's
        .box_scored_on(boxes[[up]], t)
      }
    }
    if ((!is.null(lines) && kind %in% c("whistle", "penalties")) || (kind == "overtime" && three_a_side)) line_up()
    note(t)
  }
  at <- which(ch$row >= 0)
  state <- matrix(NA_integer_, length(at), 4)
  k <- 0L
  for (i in seq_len(nrow(ch))) {
    until(ch$t[i])
    shows <- ch$kind[i] %in% c("net", "whistle") # a new goalie is in the net, a faceoff has the new lines
    if (shows) apply_change(i)
    if (ch$row[i] >= 0) {
      k <- k + 1L
      state[k, ] <- c(skaters(), nets)
    }
    if (!shows) apply_change(i)
  }
  until(end)
  men <- do.call(rbind, log_n)
  moved <- c(TRUE, rowSums(men[-1, , drop = FALSE] != men[-nrow(men), , drop = FALSE]) > 0)
  list(
    plays = data.frame(row = ch$row[at], skaters_home = state[, 1], skaters_away = state[, 2], home_net = state[, 3],
                       away_net = state[, 4]),
    timeline = data.frame(game_id = q$game_id[1], game_seconds = as.integer(log_t[moved]),
                          home_skaters = as.integer(men[moved, 1]), away_skaters = as.integer(men[moved, 2]))
  )
}

# sdv-py game_strength(): `plays` has a row per row of `pbp` (NA where the replay says nothing), with the skaters of both
# sides, an extra attacker included, and the goalies in the nets as they were when the play happened.
.hk_strength <- function(pbp, overtime = .HK_OVERTIME, jailbreak = TRUE) {
  p <- .hk_plays(pbp)
  if (nrow(p) == 0) { # no play has a time
    none <- rep(NA_integer_, nrow(pbp))
    return(list(
      plays = data.frame(row = seq_len(nrow(pbp)), skaters_home = none, skaters_away = none, home_net = none,
                         away_net = none, period = none, t = none),
      timeline = data.frame(game_id = integer(), game_seconds = integer(), home_skaters = integer(),
                            away_skaters = integer())
    ))
  }
  five <- .hk_five_a_side(p, overtime)
  p$minutes[.hk_not_served(p)] <- NA
  ends <- .hk_game_ends(p, overtime)
  games <- split(p, factor(p$game_id, unique(p$game_id)))
  found <- lapply(names(games), function(g) {
    .hk_replay_game(games[[g]], ends[[g]], !as.integer(g) %in% five, jailbreak)
  })
  state <- as.data.frame(data.table::rbindlist(lapply(found, `[[`, "plays")))
  plays <- data.frame(row = seq_len(nrow(pbp)))
  at <- match(plays$row, state$row)
  for (c in c("skaters_home", "skaters_away", "home_net", "away_net")) plays[[c]] <- as.integer(state[[c]][at])
  own <- match(plays$row, p$row)
  plays$period <- p$period[own]
  plays$t <- p$t[own]
  list(plays = plays, timeline = as.data.frame(data.table::rbindlist(lapply(found, `[[`, "timeline"))))
}
