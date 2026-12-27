# nhl_team_goalie_games.R -- team and goalie game tables, and how long everyone had been out for each shot: a port of
# sportsdataverse-py's nhl_team_goalie_games.py, on the charts of nhl_on_ice.R.

.oi_named <- function(out, p) {
  info <- .first_known(p, c("season", "home_abbr", "away_abbr"))[match(out$game_id, unique(p$game_id)), ]
  out$season <- info$season
  out$team_abbr <- ifelse(out$home, info$home_abbr, info$away_abbr)
  out$opponent_abbr <- ifelse(out$home, info$away_abbr, info$home_abbr)
  out$is_home <- out$home
  out$home <- NULL
  out
}

#' **NHL team games**
#'
#' @description One row per team, game and situation: time played, every
#'   [nhl_shot_value_summary()] column for and against, and the box counts both
#'   ways. A port of sportsdataverse-py's `nhl_team_games()`.
#'
#' @details `situation` is read from the team's side as in [nhl_skater_games()]:
#'   `all`, `5v5`, `5v4` (this team on the power play), `4v5` or `other`. The
#'   four add up to `all`. A bench penalty counts here though no player took it.
#'
#' @inheritParams nhl_skater_games
#'
#' @return A tibble, five rows per team and game, zeros where a situation never
#'   came up. Games without line changes are absent.
#'
#'    |col_name      |type      |description |
#'    |:-------------|:---------|:-----------|
#'    |season        |integer   |Season, both years (20252026). |
#'    |game_id       |integer   |The game's id. |
#'    |team_abbr     |character |The team. |
#'    |opponent_abbr |character |The other team. |
#'    |is_home       |logical   |The team is at home. |
#'    |situation     |character |`all`, `5v5`, `5v4`, `4v5` or `other`. |
#'    |ice_time      |integer   |Seconds played in it. |
#'    |attempt_share, unblocked_share, goal_share, xg_share |double |The team's part of both teams' total. Work it out again after summing games. |
#'    |for_*, against_* |double |[nhl_shot_value_summary()] of the team's shots and the opponent's. |
#'    |for_hits to against_penalty_minutes |integer |Each side's hits, takeaways, giveaways (in the defensive zone too), faceoffs won, blocks, penalties and penalty minutes. |
#'
#' @seealso [nhl_goalie_games()], [nhl_skater_games()].
#' @export
#' @examplesIf interactive()
#' # Downloads a season of play-by-play.
#' try({
#'   pbp <- load_nhl_pbp_full(2026)
#'   pbp <- pbp[pbp$game_id %in% unique(pbp$game_id)[1:20], ]
#'   teams <- nhl_team_games(pbp, nhl_shot_value(pbp, xg_scored = TRUE))
#'   teams[teams$situation == "5v5", c("team_abbr", "ice_time", "for_xg", "against_xg")]
#' })
nhl_team_games <- function(pbp, shots, shifts = NULL) {
  .need_columns(shots, .sv_columns, "shots", "Pass {.fn nhl_shot_value} output.")
  prep <- .oi_prepare(pbp, shifts)
  if (nrow(prep$p) == 0) return(.on_ice_empty(nhl_team_games))
  pass <- .oi_pass(prep, function(chart) {
    seconds <- vapply(chart$clock, colSums, numeric(4))
    seconds <- rbind(colSums(seconds), seconds)
    data.frame(game_id = chart$game, home = rep(c(TRUE, FALSE), each = 5), situation = rep(1:5, 2),
               ice_time = as.integer(seconds))
  })
  key <- c("game_id", "home", "situation")
  out <- as.data.frame(data.table::rbindlist(pass$parts))
  p <- pass$p
  att <- .oi_attempts(pass, shots, prep$listed)
  a <- att$a
  box <- .oi_box_by(p, "home")[c(key, .oi_team_box)]
  theirs <- box
  theirs$home <- !theirs$home
  theirs$situation <- c(1L, 2L, 4L, 3L, 5L)[theirs$situation]
  for (d in c("for", "against")) {
    home <- (a$is_home %in% TRUE) == (d == "for")
    sums <- .oi_sums(att, seq_len(nrow(a)), list(game_id = a$game_id, home = home), a[[paste0("sit_", d)]],
                     paste0(d, "_"))
    out <- .add_from(out, sums, key)
    counts <- if (d == "for") box else theirs
    names(counts) <- c(key, paste0(d, "_", .oi_team_box))
    out <- .add_from(out, counts, key)
  }
  out <- .oi_named(.oi_filled(out), p)
  shares <- c(shot_attempts = "attempt_share", unblocked_attempts = "unblocked_share", goals = "goal_share",
              xg = "xg_share")
  for (m in names(shares)) {
    both <- out[[paste0("for_", m)]] + out[[paste0("against_", m)]]
    out[[shares[[m]]]] <- ifelse(both > 0, out[[paste0("for_", m)]] / both, NA_real_)
  }
  lead <- c("season", "game_id", "team_abbr", "opponent_abbr", "is_home", "situation", "ice_time", unname(shares))
  out <- out[order(out$game_id, out$is_home, out$situation, method = "radix"), c(lead, setdiff(names(out), lead))]
  out$situation <- .SITUATIONS[out$situation]
  tibble::as_tibble(out)
}

# ---- goalies ----

# Seconds in goal per goalie and situation, each side's starter, and the stretches the chart had wrong. `named` is the
# goalie on each play, `faced` the one the league names on a shot: where the chart lists somebody else than the shots
# do, or two goalies in one net, the shots decide.
.oi_goalie_time <- function(chart, named, faced) {
  size <- chart$end + 1L
  back <- list()
  time <- list(data.frame(game_id = integer(), player_id = integer(), home = logical(), situation = integer(),
                          ice_time = integer()))
  starters <- integer()
  for (home in c(TRUE, FALSE)) {
    rows <- which(chart$goalie & chart$home == home)
    net <- lapply(rows, function(r) chart$on[r, ])
    names(net) <- as.character(chart$id[rows])
    put <- function(id, start, stop) { # seconds `start` up to but not at `stop`
      who <- as.character(id)
      if (is.null(net[[who]])) net[[who]] <<- rep(FALSE, size)
      if (stop > start) net[[who]][(start + 1L):stop] <<- TRUE
      back[[length(back) + 1L]] <<- data.frame(game_id = chart$game, home = home, start = start, stop = stop, id = id)
    }
    # stretches whose goalie the chart forgot go to the goalie most plays inside them name
    gaps <- chart$filled[chart$filled$home == home, , drop = FALSE]
    for (g in seq_len(NROW(gaps))) {
      who <- named$id[named$home == home & named$t > gaps$start[g] & named$t < gaps$stop[g]]
      if (length(who)) put(.most_common(who), gaps$start[g], gaps$stop[g])
    }
    shots <- faced[faced$home == home, ]
    shots <- shots[order(shots$t, shots$id), ]
    if (length(net) && nrow(shots)) {
      lists <- do.call(rbind, net)
      ids <- as.integer(names(net))
      edge <- which(colSums(lists[, -1L, drop = FALSE] != lists[, -size, drop = FALSE]) > 0)
      starts <- c(0L, edge)
      stops <- c(edge, size)
      for (s in seq_along(starts)) {
        there <- ids[lists[, starts[s] + 1L]]
        # a shot belongs to the second before it, as for the skaters
        by <- shots[shots$t > starts[s] & shots$t <= stops[s], ]
        if (length(there) == 0 || (length(there) == 1 && all(by$id == there))) next
        if (nrow(by) == 0) {
          before <- which(shots$t <= starts[s])
          by <- shots[if (length(before)) max(before) else 1L, ]
        }
        for (i in there) net[[as.character(i)]][(starts[s] + 1L):stops[s]] <- FALSE
        runs <- .goalie_runs(starts[s], stops[s], by$t, by$id)
        for (r in seq_along(runs$id)) put(runs$id[r], runs$start[r], runs$stop[r])
      }
    }
    if (length(net) == 0) next
    on <- do.call(rbind, net)
    sec <- (on + 0) %*% chart$clock[[if (home) "home" else "away"]]
    id <- as.integer(names(net))
    time[[length(time) + 1L]] <- data.frame(
      game_id = chart$game, player_id = rep(id, 4), home = home, situation = rep(2:5, each = length(id)),
      ice_time = as.integer(sec)
    )
    entered <- ifelse(rowSums(on) > 0, max.col(on + 0, ties.method = "first"), NA)
    if (any(!is.na(entered))) starters <- c(starters, id[order(entered, id)[1]])
  }
  list(time = data.table::rbindlist(time), back = data.table::rbindlist(back),
       started = data.frame(game_id = rep(chart$game, length(starters)), player_id = starters))
}

.most_common <- function(x) {
  n <- table(x)
  as.integer(names(n)[which.max(n)])
}

# One goalie takes over from another at the period break between their shots or, without one, right after the last shot
# the first of them faced.
.goalie_runs <- function(start, stop, t, id) {
  turn <- which(id[-1] != id[-length(id)])
  whistle <- ((t[turn] + 1199L) %/% 1200L) * 1200L
  change <- ifelse(whistle < t[turn + 1L], whistle, t[turn])
  list(id = id[c(turn, length(id))], start = c(start, change), stop = c(change, stop))
}

#' **NHL goalie games**
#'
#' @description One row per goalie, game and situation: time in goal, shots and
#'   expected goals faced, and goals saved. A port of sportsdataverse-py's
#'   `nhl_goalie_games()`.
#'
#' @details `situation` is read from the goalie's side: `5v4` means their own
#'   team has the power play. Shots into an empty net belong to nobody, and
#'   neither does a shot the plays name no goalie for. A goal whose shot has no
#'   `xg` is in `goals` but not in `goals_saved_above_expected`.
#'
#' @inheritParams nhl_skater_games
#'
#' @return A tibble, one row per goalie, game and situation played, plus `all`.
#'   Games without line changes are absent.
#'
#'    |col_name                   |type      |description |
#'    |:--------------------------|:---------|:-----------|
#'    |season                     |integer   |Season, both years (20252026). |
#'    |game_id                    |integer   |The game's id. |
#'    |player_id                  |integer   |The goalie's player id. |
#'    |team_abbr                  |character |The goalie's team. |
#'    |opponent_abbr              |character |The other team. |
#'    |is_home                    |logical   |The goalie's team is at home. |
#'    |started                    |logical   |In net when the game began. |
#'    |situation                  |character |`all`, `5v5`, `5v4`, `4v5` or `other`. |
#'    |ice_time                   |integer   |Seconds in goal. |
#'    |goals_saved_above_expected |double    |`xg` less `goals`, unadjusted; [nhl_goalie_gsax()] rates goalies from it. |
#'    |saves                      |integer   |Shots on goal stopped. |
#'    |shot_attempts to flurry_score_venue_adjusted_created_xg |double |[nhl_shot_value_summary()] of the shots faced. |
#'    |penalties_taken, penalty_minutes |integer |The goalie's own penalties. |
#'
#' @seealso [nhl_team_games()], [nhl_goalie_gsax()].
#' @export
#' @examplesIf interactive()
#' # Downloads a season of play-by-play.
#' try({
#'   pbp <- load_nhl_pbp_full(2026)
#'   pbp <- pbp[pbp$game_id %in% unique(pbp$game_id)[1:20], ]
#'   goalies <- nhl_goalie_games(pbp, nhl_shot_value(pbp, xg_scored = TRUE))
#'   goalies[goalies$situation == "all", c("player_id", "ice_time", "saves", "goals_saved_above_expected")]
#' })
nhl_goalie_games <- function(pbp, shots, shifts = NULL) {
  .need_columns(shots, .sv_columns, "shots", "Pass {.fn nhl_shot_value} output.")
  prep <- .oi_prepare(pbp, shifts)
  p <- prep$p
  if (nrow(p) == 0) return(.on_ice_empty(nhl_goalie_games))
  play <- !p$event_type %in% "CHANGE" & !is.na(p$game_seconds)
  net <- function(side) {
    id <- p[[paste0(side, "_goalie_id")]]
    use <- play & !is.na(id)
    data.frame(game_id = p$game_id[use], t = p$game_seconds[use], home = rep(side == "home", sum(use)), id = id[use])
  }
  named <- rbind(net("home"), net("away"))
  faced <- named[0, ]
  if ("event_goalie_id" %in% names(p)) {
    by_home <- p$event_team_abbr == p$home_abbr
    use <- which(p$event_type %in% .shot_unblocked & !is.na(by_home) & !is.na(p$event_goalie_id) & !is.na(p$game_seconds))
    faced <- data.frame(game_id = p$game_id[use], t = p$game_seconds[use], home = !by_home[use],
                        id = p$event_goalie_id[use])
  }
  named <- split(named, named$game_id)
  faced <- split(faced, faced$game_id)
  none <- data.frame(t = integer(), home = logical(), id = integer())
  pass <- .oi_pass(prep, function(chart) {
    game <- as.character(chart$game)
    .oi_goalie_time(chart, named[[game]] %||% none, faced[[game]] %||% none)
  })
  part <- function(name) as.data.frame(data.table::rbindlist(lapply(pass$parts, `[[`, name)))
  key <- c("game_id", "player_id", "home", "situation")
  time <- part("time")
  all <- time
  all$situation <- rep(1L, nrow(all))
  out <- as.data.frame(data.table::rbindlist(list(all, time))[, list(ice_time = sum(ice_time)), by = key])
  p <- pass$p
  att <- .oi_attempts(pass, shots, prep$listed)
  a <- att$a
  # a blocked shot names no goalie, so where the chart had the wrong one or none it takes the goalie put there
  home <- !a$is_home %in% TRUE
  lost <- rep(NA_integer_, nrow(a))
  back <- part("back")
  if (nrow(back)) {
    open <- data.table::data.table(shot = seq_len(nrow(a)), game_id = a$game_id, home = home, t = a$game_seconds)
    hit <- open[data.table::as.data.table(back), on = c("game_id", "home", "t>start", "t<=stop"), nomatch = NULL,
                list(shot = x.shot, id = i.id)]
    hit <- hit[!duplicated(hit$shot), ]
    lost[hit$shot] <- hit$id
  }
  first <- function(...) Reduce(function(x, y) ifelse(is.na(x), y, x), list(...))
  behind <- ifelse(home, p$home_goalie_id[a$play], p$away_goalie_id[a$play])
  goalie <- first(ifelse(a$is_unblocked %in% TRUE, a$goalie_id, NA),
                  ifelse(a$empty_net %in% FALSE, first(lost, a$goalie_id, behind), NA))
  at <- which(!is.na(goalie) & a$game_id %in% pass$games)
  by <- list(game_id = a$game_id[at], player_id = as.integer(goalie[at]), home = home[at])
  sums <- .oi_sums(att, at, by, a$sit_against[at])
  out <- .oi_full_join(out, sums, key)
  # a goal without an xG says nothing about the goalie
  known <- !is.na(a$xg[at])
  att$parts$rated <- as.integer(a$is_goal %in% TRUE)
  out <- .add_from(out, .oi_sums(att, at[known], lapply(by, `[`, known), a$sit_against[at[known]], only = "rated"), key)
  box <- .oi_box_by(p, "id")[c("game_id", "id", "situation", "penalties_taken", "penalty_minutes")]
  names(box)[2] <- "player_id"
  if (!"penalty_minutes" %in% names(p)) box$penalty_minutes <- NULL
  out <- .add_from(out, box, c("game_id", "player_id", "situation"))
  out <- .oi_filled(out)
  out <- out[out$ice_time > 0 | out$shot_attempts > 0, ]
  out <- .oi_named(out, p)
  started <- part("started")
  out$started <- paste(out$game_id, out$player_id) %in% paste(started$game_id, started$player_id)
  out$saves <- out$shots_on_goal - out$goals
  out$goals_saved_above_expected <- out$xg - out$rated
  out$rated <- NULL
  lead <- c("season", "game_id", "player_id", "team_abbr", "opponent_abbr", "is_home", "started", "situation",
            "ice_time", "goals_saved_above_expected", "saves")
  out <- out[order(out$game_id, out$is_home, out$player_id, out$situation, method = "radix"),
             c(lead, setdiff(names(out), lead))]
  out$situation <- .SITUATIONS[out$situation]
  tibble::as_tibble(out)
}

# ---- the penalty box ----

# One side's penalty box: at most two terms run at once, one per player, and the rest wait their turn.
.penalty_box <- function() {
  box <- new.env(parent = emptyenv())
  box$start <- box$end <- box$length <- double()
  box$player <- integer()
  box$ends <- logical() # whether a goal can end it
  box$waiting <- list()
  box
}

.box_fill <- function(box, t) {
  keep <- rep(TRUE, length(box$waiting))
  for (i in seq_along(box$waiting)) {
    term <- box$waiting[[i]]
    if (length(box$end) < 2 && (is.na(term$player) || !term$player %in% box$player)) {
      keep[i] <- FALSE
      box$start <- c(box$start, t)
      box$end <- c(box$end, t + term$length)
      box$length <- c(box$length, term$length)
      box$player <- c(box$player, term$player)
      box$ends <- c(box$ends, term$ends)
    }
  }
  box$waiting <- box$waiting[keep]
}

# Let out everyone whose term is over by second `t`, and start the terms that waited for them.
.box_until <- function(box, t) {
  while (length(box$end) && min(box$end) <= t) {
    i <- which.min(box$end)
    over <- box$end[i]
    for (f in c("start", "end", "length", "player", "ends")) box[[f]] <- box[[f]][-i]
    if (length(box$waiting)) .box_fill(box, over)
  }
}

.box_add <- function(box, t, length, player, ends) {
  box$waiting <- c(box$waiting, list(list(length = length, player = player, ends = ends)))
  .box_fill(box, t)
}

# A goal ends the minor that would end first, or the half of a double minor being served.
.box_scored_on <- function(box, t) {
  minors <- which(box$ends & box$length %in% c(120, 240))
  if (length(minors) == 0) return(invisible())
  i <- minors[which.min(box$end[minors])]
  box$end[i] <- if (box$length[i] == 240 && box$end[i] - t > 120) t + 120 else t
  .box_until(box, t)
}

# The length and the seconds left of the term that ends first, 0 and 0 for an empty box.
.box_first <- function(box, t) {
  on <- which(box$start <= t)
  if (length(on) == 0) return(c(0, 0))
  i <- on[which.min(box$end[on])]
  c(box$length[i], box$end[i] - t)
}

# What is left of each side's terms (data frames of `length` and `player`) once equal ones called together cancel. Two
# minutes against a double minor cancel one of its halves.
.uneven_terms <- function(called) {
  left <- called
  drop_first <- function(d, i) d[-i, , drop = FALSE]
  for (r in seq_len(nrow(called[[1]]))) {
    twin <- match(called[[1]]$length[r], left[[2]]$length)
    if (is.na(twin)) next
    mine <- which(left[[1]]$length == called[[1]]$length[r] & .same(left[[1]]$player, called[[1]]$player[r]))[1]
    left[[1]] <- drop_first(left[[1]], mine)
    left[[2]] <- drop_first(left[[2]], twin)
  }
  for (own in 1:2) {
    other <- 3 - own
    minors <- left[[own]][left[[own]]$length == 120, , drop = FALSE]
    for (r in seq_len(nrow(minors))) {
      against <- match(240, left[[other]]$length)
      if (is.na(against)) against <- match(120, left[[other]]$length)
      if (is.na(against)) next
      met <- left[[other]][against, , drop = FALSE]
      left[[own]] <- drop_first(left[[own]], which(left[[own]]$length == 120 & .same(left[[own]]$player, minors$player[r]))[1])
      left[[other]] <- drop_first(left[[other]], against)
      if (met$length == 240) left[[other]] <- rbind(left[[other]], data.frame(length = 120, player = met$player))
    }
  }
  left
}

.same <- function(x, y) if (is.na(y)) is.na(x) else !is.na(x) & x == y

# Carry one second's penalties, a list of the home side's terms and the visitors', into the two boxes.
.boxes_call <- function(boxes, t, called) {
  # a lone minor each with nobody in either box is played four a side, and no goal ends those
  even <- nrow(called[[1]]) == 1 && nrow(called[[2]]) == 1 && called[[1]]$length == 120 && called[[2]]$length == 120 &&
    length(boxes[[1]]$end) == 0 && length(boxes[[2]]$end) == 0
  if (!even) called <- .uneven_terms(called)
  for (side in 1:2) {
    for (r in seq_len(nrow(called[[side]]))) {
      .box_add(boxes[[side]], t, called[[side]]$length[r], called[[side]]$player[r], !even)
    }
  }
}

# Each side's terms of one second from its penalties, in the plays' order.
.called_terms <- function(home, length, player) {
  side <- function(h) data.frame(length = as.numeric(length[home == h]), player = player[home == h])
  list(side(TRUE), side(FALSE))
}

# By shot (`game`, `t`): the length and time left of the penalty that ends first, the home side's then the visitors'.
.penalty_clock <- function(p, shots, jailbreak) {
  out <- matrix(NA_real_, nrow(shots), 4)
  if (!"penalty_minutes" %in% names(p)) return(out)
  men <- function(side) { # the sixth skater of an empty net hides a man short
    flag <- p[[paste0(side, "_goalie_in")]]
    p[[paste0(side, "_skaters")]] - if (is.null(flag)) 0L else as.integer(flag %in% 0L)
  }
  # a match penalty is logged as 5, 10 or 15 minutes by season; the team is short for five
  minutes <- as.numeric(p$penalty_minutes)
  if ("penalty_severity" %in% names(p)) minutes[p$penalty_severity %in% "Match"] <- 5
  home <- p$event_team_abbr == p$home_abbr
  ev <- data.frame(row = seq_len(nrow(p)), game_id = p$game_id, t = p$game_seconds,
                   goal = p$event_type %in% "GOAL", home = home, own = men("home"), other = men("away"),
                   length = trunc(60 * minutes), player = p$event_player_1_id)
  ev <- ev[p$event_type %in% c("GOAL", "PENALTY") & !is.na(ev$t) & !is.na(home), ]
  # a misconduct costs a player, not a skater on the ice
  ev <- ev[ev$goal | (!is.na(ev$length) & ev$length > 0 & ev$length <= 300), ]
  events <- split(ev, ev$game_id)
  for (game in unique(shots$game_id)) {
    mine <- which(shots$game_id == game & !is.na(shots$t))
    e <- events[[as.character(game)]]
    if (is.null(e)) {
      out[mine, ] <- 0
      next
    }
    goals <- e[e$goal, ]
    calls <- e[!e$goal, ]
    boxes <- list(.penalty_box(), .penalty_box())
    # what stood when the shot was taken: a shot comes before the goal, and the goal before the penalty
    for (t in sort(unique(c(shots$t[mine], e$t)))) {
      for (box in boxes) if (length(box$end)) .box_until(box, t)
      now <- mine[shots$t[mine] == t]
      if (length(now)) out[now, ] <- rep(c(.box_first(boxes[[1]], t), .box_first(boxes[[2]], t)), each = length(now))
      for (g in which(goals$t == t)) {
        own <- goals$own[g]
        other <- goals$other[g]
        if (is.na(own) || is.na(other) || own == other) next
        short <- if (own < other) 1L else 2L
        if (jailbreak || (short == 1L) != goals$home[g]) .box_scored_on(boxes[[short]], t)
      }
      called <- which(calls$t == t)
      if (length(called)) {
        .boxes_call(boxes, t, .called_terms(calls$home[called], calls$length[called], calls$player[called]))
      }
    }
  }
  out
}

# ---- how long everyone had been out ----

.sc_groups <- c("", "forwards_", "defence_")
.sc_times <- c("average_time_on_ice", "max_time_on_ice", "min_time_on_ice")

#' **How long both sides had been out at each NHL shot**
#'
#' @description One row per shot: how long the shooter and both groups of
#'   skaters had been on the ice, and how long their penalties had left. A port
#'   of sportsdataverse-py's `nhl_shot_shift_context()`.
#'
#'   Describe with these, don't predict with them. The league edits its shift
#'   charts after goals, so who is listed at a goal, and since when, already
#'   depends on the goal. For that reason no expected-goals model here reads
#'   them.
#'
#' @details Times are seconds since the player came on. The `*_since_faceoff`
#'   twin of each counts from the last faceoff when that is later: a player who
#'   took a breather through a whistle is fresher than their shift says.
#'
#'   A power-play goal ends a minor. Equal penalties called together cancel,
#'   except a lone minor each with nobody else in the box, which is played four
#'   a side and which no goal ends. Two minutes against a double minor leave
#'   two. A player's second penalty waits for the first, a team's third for a
#'   place in the box, and misconducts don't count.
#'
#' @inheritParams nhl_line_games
#'
#' @return A tibble, one row per shot of `shots` in a game with line changes.
#'   Times are `NA` where the chart names nobody.
#'
#'    |col_name                           |type    |description |
#'    |:----------------------------------|:-------|:-----------|
#'    |game_id                            |integer |The game's id. |
#'    |event_id                           |integer |Event id, unique within a game. |
#'    |shooter_time_on_ice                |integer |Seconds since the shooter came on. |
#'    |time_since_faceoff                 |integer |Seconds since the last faceoff. |
#'    |for_forwards, for_defence, against_forwards, against_defence |integer |Skaters of each kind on the ice. |
#'    |for_*_time_on_ice, against_*_time_on_ice |double |The `average`, `max` and `min` over the side's skaters, all together and for `forwards` and `defence` apart. |
#'    |*_since_faceoff                    |double  |The same counted from the last faceoff. |
#'    |for_penalty_length, for_penalty_time_left |integer |Seconds of the penalty the shooting side is serving that ends first, and what is left of it; 0 when it serves none. |
#'    |against_penalty_length, against_penalty_time_left |integer |The other side's. |
#'    |rest_difference                    |double  |The shooting side's average since the faceoff less the other side's: below zero, the defense is the more tired. |
#'    |change_difference                  |integer |The two sides' freshest skaters compared the same way. |
#'
#' @seealso [nhl_shot_value()].
#' @export
#' @examplesIf interactive()
#' # Downloads a season of play-by-play and its rosters.
#' try({
#'   pbp <- load_nhl_pbp_full(2026)
#'   pbp <- pbp[pbp$game_id %in% unique(pbp$game_id)[1:20], ]
#'   nhl_shot_shift_context(pbp, nhl_shot_value(pbp, xg_scored = TRUE), load_nhl_rosters(2026))
#' })
nhl_shot_shift_context <- function(pbp, shots, positions, shifts = NULL) {
  .shot_shift_context(pbp, shots, positions, shifts, jailbreak = FALSE)
}

.shot_shift_context <- function(pbp, shots, positions, shifts, jailbreak, call = rlang::caller_env()) {
  .need_columns(shots, .sv_columns, "shots", "Pass {.fn nhl_shot_value} output.", call = call)
  prep <- .oi_prepare(pbp, shifts, positions, call = call)
  if (nrow(prep$p) == 0 || all(is.na(shots$game_seconds))) return(.on_ice_empty(nhl_shot_shift_context))
  p <- prep$p
  # by row order, not the clock: the faceoff after a goal is dropped at the same second as the goal
  drop <- .within(p$game_id)(ifelse(p$event_type %in% "FACEOFF", p$game_seconds, NA), .run_fill)
  key <- c("game_id", "event_id")
  s <- as.data.frame(shots)[, c(key, "game_seconds", "is_home", "shooter_id")]
  names(s)[3] <- "t"
  s$drop <- drop[.row_of(p[key], s, key)]
  s$row <- seq_len(nrow(s))
  taken <- split(s[!is.na(s$t), ], s$game_id[!is.na(s$t)])
  pass <- .oi_pass(prep, function(chart) {
    list(fives = .oi_fives(chart),
         since = .oi_since(chart, taken[[as.character(chart$game)]]))
  })
  fives <- lapply(pass$parts, `[[`, "fives")
  played <- unique(unlist(lapply(fives, `[[`, "skaters")))
  pos <- .place_fives(prep$pos, c(unlist(lapply(fives, `[[`, "ids"), recursive = FALSE), as.list(played)),
                      c(unlist(lapply(fives, `[[`, "seconds")), rep(0, length(played))), "positions")
  rows <- as.data.frame(data.table::rbindlist(lapply(pass$parts, function(x) .oi_spread(x$since, pos))))
  clock <- .penalty_clock(pass$p, s[c("game_id", "t")], jailbreak)[rows$row, , drop = FALSE]
  home <- rows$is_home %in% TRUE
  mine <- ifelse(home, 1L, 3L)
  yours <- ifelse(home, 3L, 1L)
  at <- seq_len(nrow(rows))
  left <- function(column) as.integer(clock[cbind(at, column)])
  names <- as.vector(outer(.sc_times, as.vector(outer(.sc_groups, c("for_", "against_"), function(k, d) paste0(d, k))),
                           function(t, d) paste0(d, t)))
  out <- c(
    as.list(rows[c("game_id", "event_id", "shooter_time_on_ice", "time_since_faceoff", "for_forwards", "for_defence",
                   "against_forwards", "against_defence", names, "shooter_time_on_ice_since_faceoff",
                   paste0(names, "_since_faceoff"))]),
    list(for_penalty_length = left(mine), for_penalty_time_left = left(mine + 1L),
         against_penalty_length = left(yours), against_penalty_time_left = left(yours + 1L),
         rest_difference = rows$for_average_time_on_ice_since_faceoff - rows$against_average_time_on_ice_since_faceoff,
         change_difference = rows$for_min_time_on_ice_since_faceoff - rows$against_min_time_on_ice_since_faceoff)
  )
  tibble::as_tibble(out)
}

# Seconds each skater had been out at each of a game's shots, NA for those on the bench.
.oi_since <- function(chart, shots) {
  if (NROW(shots) == 0) return(NULL)
  began <- matrix(NA_integer_, length(chart$id), chart$end + 1L)
  long <- chart$shifts$stop - chart$shifts$start
  began[sequence(long, chart$shifts$start) * nrow(began) + rep(chart$shifts$row, long)] <- rep(chart$shifts$start, long)
  # the chart's second before the shot, as for the on-ice lists
  at <- pmax(pmin(shots$t, chart$end) - 1L, 0L) + 1L
  out <- rep(shots$t, each = nrow(began)) - began[, at, drop = FALSE]
  list(shots = shots, out = matrix(out, nrow(began)), id = chart$id, home = chart$home, goalie = chart$goalie)
}

.oi_spread <- function(x, pos) {
  if (is.null(x)) return(NULL)
  s <- x$shots
  kind <- unname(pos[as.character(x$id)])
  kind[is.na(kind)] <- "F"
  kind[x$goalie] <- "G"
  whistle <- s$t - s$drop
  shooter <- match(s$shooter_id, x$id)
  own <- x$out[cbind(shooter, seq_len(nrow(s)))]
  fewer <- function(v) pmin(v, whistle, na.rm = TRUE) # no faceoff yet leaves the time as it is
  capped <- function(v) replace(fewer(v), is.na(v), NA)
  home <- s$is_home %in% TRUE
  out <- list(game_id = s$game_id, event_id = s$event_id, row = s$row, is_home = s$is_home, shooter_time_on_ice = own,
              time_since_faceoff = whistle, shooter_time_on_ice_since_faceoff = capped(own))
  for (d in c("for", "against")) {
    for (k in seq_along(.sc_groups)) {
      stat <- function(at_home) {
        who <- which(x$home == at_home & switch(k, kind != "G", kind == "F", kind == "D"))
        .spread_of(x$out[who, , drop = FALSE], whistle)
      }
      a <- stat(TRUE)
      b <- stat(FALSE)
      use <- if (d == "for") home else !home
      pick <- function(n) ifelse(use, a[[n]], b[[n]])
      base <- paste0(d, "_", .sc_groups[k])
      if (k > 1) out[[sub("_$", "", base)]] <- pick("n")
      for (t in .sc_times) {
        out[[paste0(base, t)]] <- pick(t)
        out[[paste0(base, t, "_since_faceoff")]] <- pick(paste0(t, "_since_faceoff"))
      }
    }
  }
  out
}

# Average, longest and shortest over the rows of `v` for each column, as they are and since the last faceoff.
.spread_of <- function(v, whistle) {
  n <- as.integer(colSums(!is.na(v)))
  one <- function(v) {
    total <- colSums(v, na.rm = TRUE)
    high <- low <- rep(NA_integer_, ncol(v))
    for (i in seq_len(nrow(v))) {
      high <- pmax(high, v[i, ], na.rm = TRUE)
      low <- pmin(low, v[i, ], na.rm = TRUE)
    }
    list(ifelse(n > 0, total / n, NA_real_), high, low)
  }
  cap <- rep(whistle, each = nrow(v))
  late <- v
  over <- !is.na(cap) & !is.na(v) & v > cap
  late[over] <- cap[over]
  c(list(n = n), stats::setNames(one(v), .sc_times), stats::setNames(one(late), paste0(.sc_times, "_since_faceoff")))
}
