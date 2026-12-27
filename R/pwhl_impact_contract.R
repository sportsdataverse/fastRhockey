# pwhl_impact_contract.R -- PWHL plays and shifts in the shape the NHL analytics read, a port of sportsdataverse-py's
# pwhl/_impact_contract.py. What the HockeyTech feed lacks (missed shots, who drew a penalty, giveaways and takeaways)
# stays absent; its goal-summary rows lend the scoring shot its assists and empty-net flag and are dropped.

.pwhl_strength_source <- c("game_id", "event", "team_id", "period_of_game", "time_of_period", "goal", "goalie_id",
                           "player_two_id", "penalty_length", "home_team", "home_team_id", "away_team")
.pwhl_source <- c(
  .pwhl_strength_source, "event_type", "x_coord", "y_coord", "x_coord_fixed", "y_coord_fixed", "player_id", "home_win",
  "empty_net", "game_season", "away_team_id"
)
.pwhl_replayed <- c("skaters_home", "skaters_away", "strength_state", "strength_state_valid")
.pwhl_ps_xg <- 0.3202197 # chance a penalty shot scores, as in the first NHL model
.OPEN_SHIFT_MAX <- 90L # seconds; 95% of closed shifts are shorter than 86

.need_pwhl <- function(pbp, columns = .pwhl_source, call = rlang::caller_env()) {
  .need_columns(pbp, columns, "pbp", "Pass {.fn load_pwhl_pbp} output.", call = call)
}

# The plays with the skaters the penalties leave each side in place of the feed's count, which reads a shift chart that
# lacks skaters; and those counts at each change of either.
.pwhl_strength <- function(pbp) {
  pbp <- as.data.frame(pbp)
  found <- .hk_strength(pbp)
  pbp$skaters_home <- found$plays$skaters_home
  pbp$skaters_away <- found$plays$skaters_away
  valid <- !is.na(pbp$skaters_home) & !is.na(pbp$skaters_away)
  pbp$strength_state <- ifelse(valid, paste(pbp$skaters_home, pbp$skaters_away, sep = "v"), NA)
  pbp$strength_state_valid <- valid
  line <- found$timeline
  line$strength_state <- paste(line$home_skaters, line$away_skaters, sep = "v")
  list(plays = pbp, timeline = line)
}

# The value of `x` on the next row of the game, where that is the goal summary of a scoring shot.
.from_goal_row <- function(pbp, column) {
  if (!column %in% names(pbp)) return(rep(NA, nrow(pbp)))
  game <- .as_int_id(pbp$game_id)
  ifelse(.lead_within(as.character(pbp$event), game) %in% "goal", .lead_within(pbp[[column]], game), NA)
}

# sdv-py adapt_pwhl_pbp(): plays that have their .pwhl_strength() on the NHL contract, `xg` from the PWHL shot model.
.pwhl_plays <- function(pbp, model) {
  pbp <- as.data.frame(pbp)
  xg <- rep(NA_real_, nrow(pbp))
  on_net <- pbp$event %in% "shot"
  xg[on_net] <- .pwhl_score_shots(pbp, model)
  event <- as.character(pbp$event)
  clock <- .hk_clock(pbp)
  id <- function(column) .as_int_id(pbp[[column]])
  known <- function(v) ifelse(v %in% 0L, NA_integer_, v) # 0 is nobody
  season <- as.integer(pbp$game_season) # the calendar year of the game: read the season off the date where there is one
  if ("game_date" %in% names(pbp)) {
    day <- as.character(pbp$game_date)
    year <- suppressWarnings(as.integer(substr(day, 1, 4)) + (as.integer(substr(day, 6, 7)) >= 9))
    season <- as.integer(ifelse(is.na(year), season, year))
  }
  team <- id("team_id")
  is_home <- team == id("home_team_id")
  at_home <- is_home %in% TRUE
  home_team <- as.character(pbp$home_team)
  away_team <- as.character(pbp$away_team)
  shot <- event %in% c("shot", "penaltyshot")
  lone <- event %in% "penaltyshot"
  empty_net <- .from_goal_row(pbp, "empty_net") %in% "1"
  first_assist <- known(.as_int_id(.from_goal_row(pbp, "player_two_id")))
  second_assist <- known(.as_int_id(.from_goal_row(pbp, "player_three_id")))
  won <- as.character(pbp$home_win) == "1"
  faceoff <- event %in% "faceoff"
  player <- id("player_id")
  second <- known(id("player_two_id"))
  faced <- shot & !empty_net
  valid <- pbp$strength_state_valid %in% TRUE
  goalie <- if (all(c("goalie_first", "goalie_last") %in% names(pbp))) {
    ifelse(is.na(pbp$goalie_first) | is.na(pbp$goalie_last), NA, paste(pbp$goalie_first, pbp$goalie_last))
  } else {
    rep(NA_character_, nrow(pbp))
  }
  kinds <- c(faceoff = "FACEOFF", hit = "HIT", blocked_shot = "BLOCKED_SHOT", penalty = "PENALTY",
             goalie_change = "GOALIE_CHANGE")
  # HockeyTech shot types in the NHL feed's spellings
  types <- c(Wrist = "wrist", Snap = "snap", Slap = "slap", Backhand = "backhand", Tip = "tip-in")
  own_team <- ifelse(at_home, home_team, away_team)
  other_team <- ifelse(at_home, away_team, home_team)
  minutes <- suppressWarnings(as.integer(as.numeric(as.character(pbp$penalty_length))))
  out <- data.frame(
    game_id = id("game_id"), season = (season - 1L) * 10000L + season, period = clock$period,
    period_type = ifelse(clock$period <= 3, "REGULAR", "OVERTIME"),
    game_seconds = (clock$period - 1L) * .HK_PERIOD + clock$elapsed,
    event_type = ifelse(shot, ifelse(as.logical(pbp$goal) %in% TRUE, "GOAL", "SHOT"), unname(kinds[event])),
    secondary_type = ifelse(lone, "Penalty Shot", ifelse(shot, unname(types[as.character(pbp$event_type)]), NA)),
    event_team_abbr = ifelse(
      faceoff, ifelse(won, home_team, away_team),
      # HockeyTech names the shooter's team on a block; the NHL's plays name the blocker's
      ifelse(is.na(team), NA, ifelse(event %in% "blocked_shot", other_team, own_team))
    ),
    home_abbr = home_team, away_abbr = away_team, x = as.numeric(pbp$x_coord), y = as.numeric(pbp$y_coord),
    x_fixed = as.numeric(pbp$x_coord_fixed), y_fixed = as.numeric(pbp$y_coord_fixed),
    xg = ifelse(lone & is.na(xg), .pwhl_ps_xg, xg), empty_net = empty_net,
    strength_state = ifelse(valid, pbp$strength_state, NA),
    home_skaters = ifelse(valid, as.integer(pbp$skaters_home), NA),
    away_skaters = ifelse(valid, as.integer(pbp$skaters_away), NA),
    # faceoff: winner and loser; penalty: who took it; block: shooter and blocker; goal: scorer and assists
    event_player_1_id = ifelse(faceoff, ifelse(won, player, second), ifelse(event %in% "penalty", second, player)),
    event_player_2_id = ifelse(faceoff, ifelse(won, second, player),
                               ifelse(event %in% "blocked_shot", second, first_assist)),
    event_player_3_id = second_assist, penalty_minutes = ifelse(event %in% "penalty", minutes, NA),
    home_goalie_id = ifelse(faced & is_home %in% FALSE, id("goalie_id"), NA),
    away_goalie_id = ifelse(faced & at_home, id("goalie_id"), NA),
    home_goalie = ifelse(faced & is_home %in% FALSE, goalie, NA), away_goalie = ifelse(faced & at_home, goalie, NA)
  )
  out <- out[!event %in% c("goal", "shootout"), ]
  .pwhl_numbered(out)
}

.pwhl_numbered <- function(p) {
  rownames(p) <- NULL
  p$event_idx <- seq_len(nrow(p)) - 1L
  p$event_id <- .within(p$game_id)(rep(1L, nrow(p)), .run_sum) - 1L
  p
}

# ---- shifts ----

# sdv-py adapt_pwhl_shifts(): the league's per-player shifts as line changes, one row per second and team. Goalies are
# left out. A shift the feed never closed is dropped, but for the ones .pwhl_open_shifts() keeps and an overtime goal,
# where it ends.
.pwhl_chart <- function(shifts, pbp, call = rlang::caller_env()) {
  .need_columns(shifts, c("game_id", "player_id", "home", "period", "start_s", "end_s"), "shifts",
                "Pass {.fn load_pwhl_shifts} output.", call = call)
  game <- .as_int_id(pbp$game_id)
  clock <- .hk_clock(pbp)
  first <- !duplicated(game)
  s <- data.frame(game_id = .as_int_id(shifts$game_id), player_id = .as_int_id(shifts$player_id),
                  home = as.integer(shifts$home), period = as.integer(shifts$period),
                  start = as.integer(shifts$start_s), end = as.integer(shifts$end_s))
  in_goal <- !is.na(pbp$goalie_id)
  goalies <- unique(paste(game, .as_int_id(pbp$goalie_id))[in_goal])
  s <- s[!paste(s$game_id, s$player_id) %in% goalies, ]
  # an overtime's length is its longest shift clock
  overtime <- tapply(s$start, paste(s$game_id, s$period), max)
  length <- ifelse(s$period <= 3, .HK_PERIOD, as.integer(overtime[paste(s$game_id, s$period)]))
  base <- (s$period - 1L) * .HK_PERIOD + length
  at <- match(s$game_id, game[first])
  s$team <- ifelse(s$home %in% 1L, as.character(pbp$home_team)[first][at], as.character(pbp$away_team)[first][at])
  s$on <- base - s$start
  s$off <- base - s$end
  # the feed often leaves the shifts of an overtime winner's group open, and they end at the goal
  goal <- which(pbp$event %in% "goal" & clock$period > 3)
  won_at <- clock$elapsed[goal][match(paste(s$game_id, s$period), paste(game, clock$period)[goal])]
  open <- is.na(s$off)
  s$off[open] <- ((s$period - 1L) * .HK_PERIOD + won_at)[open]
  s <- s[!is.na(at), c("game_id", "period", "player_id", "team", "on", "off")]
  s <- rbind(s[(s$on < s$off) %in% TRUE, ], .pwhl_open_shifts(s, pbp, clock))
  n <- nrow(s)
  ev <- data.table::data.table(
    game_id = rep(s$game_id, 2), game_seconds = c(s$on, s$off), team_abbr = rep(s$team, 2), period = rep(s$period, 2),
    on = c(as.character(s$player_id), rep(NA, n)), off = c(rep(NA, n), as.character(s$player_id))
  )
  known <- function(v) paste(v[!is.na(v)], collapse = ", ")
  out <- as.data.frame(ev[, list(period = period[which.max(period)], ids_on = known(on), ids_off = known(off)),
                          by = c("game_id", "game_seconds", "team_abbr")])
  out[order(out$game_id, out$game_seconds, method = "radix"), ]
}

# The never-closed regulation shifts that were really skated, each with the second it ended. Most are not ice time. Two
# kinds are, and are kept while the team is short of five charted skaters: a shift dated the last second of a period, the
# group that opens the next one; and a shift in which the player shoots, hits, blocks or takes a faceoff, which ends at
# the last such act.
.pwhl_open_shifts <- function(s, pbp, clock) {
  s <- s[s$period <= 3, ]
  lost <- s[is.na(s$off), ]
  if (nrow(lost) == 0) return(NULL)
  acted <- pbp$event %in% c("shot", "hit", "blocked_shot", "faceoff")
  acts <- do.call(rbind, lapply(intersect(c("player_id", "player_two_id"), names(pbp)), function(c) {
    data.frame(game_id = .as_int_id(pbp$game_id), period = clock$period, player_id = .as_int_id(pbp[[c]]),
               at = (clock$period - 1L) * .HK_PERIOD + clock$elapsed)[acted, ]
  }))
  acts <- split(acts$at, paste(acts$game_id, acts$period, acts$player_id))
  closed <- s[(s$on < s$off) %in% TRUE, ]
  closed <- split(closed, paste(closed$game_id, closed$period, closed$team))
  lost <- lost[order(lost$game_id, lost$period, lost$on, lost$player_id), ]
  lost$opens <- lost$on == lost$period * .HK_PERIOD
  lost$period <- lost$period + lost$opens
  lost <- lost[lost$period <= 3, ]
  do.call(rbind, lapply(split(lost, paste(lost$game_id, lost$period, lost$team)), function(r) {
    chart <- closed[[paste(r$game_id[1], r$period[1], r$team[1])]]
    if (is.null(chart)) chart <- s[0, ]
    r$until <- vapply(seq_len(nrow(r)), function(i) {
      mine <- chart$on[chart$player_id == r$player_id[i] & chart$on >= r$on[i]]
      as.integer(min(mine, r$on[i] + .OPEN_SHIFT_MAX, r$period[i] * .HK_PERIOD))
    }, integer(1))
    did <- lapply(seq_len(nrow(r)), function(i) {
      at <- acts[[paste(r$game_id[i], r$period[i], r$player_id[i])]]
      at[at >= r$on[i] & at <= r$until[i]]
    })
    keep <- which(r$until > r$on & (r$opens | lengths(did) > 0))
    keep <- keep[order(r$until[keep], r$player_id[keep])] # the first with a next shift left first
    if (length(keep) == 0) return(NULL)
    r <- r[keep, ]
    did <- did[keep]
    for (at in min(r$on):max(r$until)) {
      charted <- sum(chart$on <= at & at < chart$off)
      for (i in which(is.na(r$off) & r$on <= at)) {
        if (at >= r$until[i] || charted + sum(is.na(r$off) & r$on <= at) > 5) r$off[i] <- at
      }
    }
    for (i in which(!r$opens)) {
      at <- did[[i]][did[[i]] <= r$off[i]]
      r$off[i] <- if (length(at)) max(at) else r$on[i]
    }
    r[r$on < r$off, c("game_id", "period", "player_id", "team", "on", "off")]
  }))
}

# The `goalie_change` plays as line changes: who went in goal, who came out.
.pwhl_goalie_changes <- function(pbp) {
  clock <- .hk_clock(pbp)
  use <- which(pbp$event %in% "goalie_change")
  came_in <- .as_int_id(pbp$goalie_id)[use]
  side <- paste(.as_int_id(pbp$game_id), .as_int_id(pbp$team_id))[use]
  t <- ((clock$period - 1L) * .HK_PERIOD + clock$elapsed)[use]
  if ("goalie_out_id" %in% names(pbp)) {
    came_out <- .as_int_id(pbp$goalie_out_id)[use]
  } else { # the one who went in at that team's change before; a swap can take two rows of one second
    when <- paste(side, clock$period[use], clock$elapsed[use])
    now <- came_in[order(came_in, decreasing = TRUE, na.last = TRUE)][match(when, when[order(came_in, decreasing = TRUE, na.last = TRUE)])]
    o <- order(t)
    before <- rep(NA_integer_, length(use))
    before[o] <- .lag_within(now[o], side[o])
    came_out <- ifelse(duplicated(when), NA, before)
  }
  text <- function(v) ifelse(is.na(v), "", as.character(v))
  data.frame(
    game_id = .as_int_id(pbp$game_id)[use], game_seconds = t,
    team_abbr = ifelse((pbp$team_id == pbp$home_team_id)[use] %in% TRUE, as.character(pbp$home_team)[use],
                       as.character(pbp$away_team)[use]),
    period = clock$period[use], ids_on = text(came_in), ids_off = text(came_out), is_goalie = rep(TRUE, length(use))
  )
}

# The latest strength at each second: `timeline` rows by game and time.
.strength_at <- function(timeline, game, seconds) {
  tl <- data.table::as.data.table(timeline)
  data.table::setorderv(tl, c("game_id", "game_seconds"))
  as.data.frame(tl[list(game, seconds), on = c("game_id", "game_seconds"), roll = TRUE, mult = "last"])
}

# sdv-py adapt_pwhl_impact_inputs(): the plays on the NHL contract with a CHANGE row at every line change carrying the
# strength from that second on, and the chart.
.pwhl_inputs <- function(pbp, shifts, model, call = rlang::caller_env()) {
  .need_pwhl(pbp, call = call)
  pbp <- as.data.frame(pbp)
  strength <- .pwhl_strength(pbp)
  plays <- .pwhl_plays(strength$plays, model)
  chart <- .pwhl_chart(shifts, pbp, call = call)
  games <- plays[!duplicated(plays$game_id), ]
  ch <- chart[chart$game_id %in% games$game_id, ]
  at <- match(ch$game_id, games$game_id)
  state <- .strength_at(strength$timeline, ch$game_id, ch$game_seconds)
  moves <- plays[rep(NA_integer_, nrow(ch)), ]
  moves$game_id <- ch$game_id
  moves$season <- games$season[at]
  moves$period <- ch$period
  moves$period_type <- ifelse(ch$period <= 3, "REGULAR", "OVERTIME")
  moves$game_seconds <- ch$game_seconds
  moves$event_type <- rep("CHANGE", nrow(ch))
  moves$event_team_abbr <- ch$team_abbr
  moves$home_abbr <- games$home_abbr[at]
  moves$away_abbr <- games$away_abbr[at]
  moves$empty_net <- rep(FALSE, nrow(ch))
  for (c in c("strength_state", "home_skaters", "away_skaters")) moves[[c]] <- state[[c]]
  all <- rbind(plays, moves)
  all <- .pwhl_numbered(all[order(all$game_id, all$game_seconds, method = "radix"), ])
  list(pbp = all, chart = chart, timeline = strength$timeline)
}

# The line changes with the goalies' and how many skaters each side has from each second on. A second where only the
# count changes gets a row of its own, with nobody coming or going.
.pwhl_stated_chart <- function(inputs, pbp) {
  chart <- inputs$chart
  chart$is_goalie <- rep(FALSE, nrow(chart))
  columns <- c("game_id", "game_seconds", "team_abbr", "ids_on", "ids_off", "is_goalie")
  only <- inputs$timeline[c("game_id", "game_seconds")]
  for (c in c("team_abbr", "ids_on", "ids_off")) only[[c]] <- rep(NA_character_, nrow(only))
  only$is_goalie <- rep(NA, nrow(only))
  chart <- rbind(chart[columns], .pwhl_goalie_changes(as.data.frame(pbp))[columns], only[columns])
  chart <- chart[order(chart$game_id, chart$game_seconds, method = "radix"), ]
  state <- .strength_at(inputs$timeline, chart$game_id, chart$game_seconds)
  chart$home_skaters <- state$home_skaters
  chart$away_skaters <- state$away_skaters
  chart
}

# sdv-py pwhl_game_state(): every play as the game state the live win probability reads. The score counts each scoring
# shot once and includes the play itself. A shootout row carries the score after overtime.
.pwhl_game_state <- function(pbp) {
  pbp <- as.data.frame(pbp)
  s <- .hk_strength(pbp)$plays
  game <- .as_int_id(pbp$game_id)
  known <- !is.na(s$skaters_home)
  s$home_in <- ifelse(known, as.integer(!is.na(s$home_net)), NA)
  s$away_in <- ifelse(known, as.integer(!is.na(s$away_net)), NA)
  run <- .within(game)
  ice <- c("skaters_home", "skaters_away", "home_in", "away_in")
  # the two goalies who start a game, or swap, are plays of one second: the first of them does not empty a net
  swap <- pbp$event %in% "goalie_change"
  now <- paste(game, s$period, s$t)
  settled <- length(now) + 1L - match(now, rev(now))
  for (c in ice) {
    v <- run(s[[c]], .run_fill)
    s[[c]] <- ifelse(swap, v[settled], v)
  }
  shootout <- pbp$event %in% "shootout"
  last <- stats::ave(ifelse(is.na(s$period), 0L, s$period), game, FUN = max)
  scored <- pbp$event %in% c("shot", "penaltyshot") & as.logical(pbp$goal) %in% TRUE
  team <- .as_int_id(pbp$team_id)
  goals <- function(side) {
    run(as.integer(scored & (team == .as_int_id(pbp[[paste0(side, "_team_id")]])) %in% TRUE), .run_sum)
  }
  over <- (s$period > 3) %in% TRUE
  data.frame(
    game_id = game, period = ifelse(shootout, pmax(last, 4L) + 1L, s$period),
    period_type = ifelse(shootout, "SHOOTOUT", ifelse(over, "OVERTIME", ifelse(is.na(s$period), NA, "REGULAR"))),
    game_seconds_remaining = ifelse(shootout | over, 0L, .HK_REGULATION - s$t),
    home_score = goals("home"), away_score = goals("away"),
    home_skaters = ifelse(shootout, 3L, s$skaters_home), away_skaters = ifelse(shootout, 3L, s$skaters_away),
    home_goalie_in = ifelse(shootout, 1L, s$home_in), away_goalie_in = ifelse(shootout, 1L, s$away_in)
  )
}
