# nhl_on_ice.R -- ice time, shifts and on-ice results from the play-by-play's own line changes, a port of
# sportsdataverse-py's nhl_on_ice.py. The chart of a game is a matrix of its players by the second; everything asked of
# it is asked one game at a time (`.oi_pass()`), so a season never holds more than one.

.SITUATIONS <- c("all", "5v5", "5v4", "4v5", "other") # skaters for, skaters against, both goalies in
.AFTER_SHIFT <- 5L # seconds after a change on the fly that still belong to the player who left
.oi_zones <- c("offensive", "defensive", "neutral", "fly")
.oi_off <- c("shot_attempts", "unblocked_attempts", "goals", "xg")
.oi_after <- c("shot_attempts", "unblocked_attempts", "xg")
.oi_on <- list(home = paste0("home_on_", 1:7, "_id"), away = paste0("away_on_", 1:7, "_id"))
# Game Score (Dom Luszczyszyn, 2016): the weights are part of the public definition.
.GAME_SCORE <- c(
  goals = 0.75, primary_assists = 0.7, secondary_assists = 0.55, shots_on_goal = 0.075, blocks = 0.05,
  penalties_drawn = 0.15, penalties_taken = -0.15, faceoffs_won = 0.01, faceoffs_lost = -0.01,
  on_for_shot_attempts = 0.05, on_against_shot_attempts = -0.05, on_for_goals = 0.15, on_against_goals = -0.15
)
.oi_box <- c("hits", "takeaways", "giveaways", "defensive_zone_giveaways", "faceoffs_won", "faceoffs_lost",
             "primary_assists", "secondary_assists", "blocks", "penalties_taken", "penalties_drawn",
             "penalty_minutes", "penalty_minutes_drawn")
# The counts a side has as a side: the ones about the other team's half of the same play say nothing new.
.oi_team_box <- c("hits", "takeaways", "giveaways", "defensive_zone_giveaways", "faceoffs_won", "blocks",
                  "penalties_taken", "penalty_minutes")
.oi_required <- c(
  "game_id", "event_type", "game_seconds", "period", "period_type", "event_team_abbr", "home_abbr", "away_abbr",
  "x_fixed", "home_skaters", "away_skaters", "home_goalie_id", "away_goalie_id", "event_id", "season",
  "event_player_1_id", "event_player_2_id"
)

# ---- small table tools ----

# The row of `tab` that holds each row of `x` by the columns `on`, NA for none.
.row_of <- function(tab, x, on) {
  if (nrow(tab) == 0) return(rep(NA_integer_, nrow(x)))
  data.table::as.data.table(tab[on])[data.table::as.data.table(x[on]), on = on, which = TRUE, mult = "first"]
}

# `x` with the columns of `tab` that are not keys, NA where it has no row.
.add_from <- function(x, tab, on) {
  at <- .row_of(tab, x, on)
  for (c in setdiff(names(tab), on)) x[[c]] <- tab[[c]][at]
  x
}

.first_known <- function(p, columns) {
  games <- unique(p$game_id)
  out <- data.frame(game_id = games)
  for (c in columns) {
    v <- p[[c]]
    known <- which(!is.na(v))
    out[[c]] <- v[known][match(games, p$game_id[known])]
  }
  out
}

# Missing sums as 0. The outcome chances stay missing in a game whose plays carry none.
.oi_filled <- function(out, columns = names(out)) {
  for (c in columns) {
    v <- out[[c]]
    if (!is.numeric(v) || !anyNA(v)) next
    if (startsWith(c, "x_") || grepl("_x_", c, fixed = TRUE) || endsWith(c, "created_xg")) {
      known <- out$game_id %in% unique(out$game_id[!is.na(v)])
      v[is.na(v) & known] <- 0
    } else {
      v[is.na(v)] <- 0L
    }
    out[[c]] <- v
  }
  out
}

# "8478402, 8479318" -> the player ids in it, and the element each came from.
.split_ids <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  parts <- strsplit(x, ",", fixed = TRUE)
  id <- trimws(unlist(parts))
  id[!grepl("^[0-9]+$", id)] <- "0"
  id <- as.numeric(id)
  from <- rep(seq_along(x), lengths(parts))
  list(id = as.integer(id[id > 0]), from = from[id > 0])
}

# What the table function `f` gives for no plays: its columns, and no rows. Read off three made-up plays, so the
# columns are written down once, where the table is made.
.on_ice_empty <- function(f) {
  fives <- c(11:15, 21:25)
  p <- data.frame(
    game_id = 1L, event_id = 1:3, season = 1L, period = 1L, period_type = "REGULAR", game_seconds = c(0L, 9L, 20L),
    event_type = c("CHANGE", "SHOT", "CHANGE"), event_team_abbr = "H", home_abbr = "H", away_abbr = "A", x_fixed = 80,
    y_fixed = 0, home_skaters = 5L, away_skaters = 5L, strength_state = "5v5", home_goalie_id = 1L, away_goalie_id = 2L,
    event_player_1_id = 11L, event_player_2_id = NA_integer_, event_player_3_id = NA_integer_,
    penalty_minutes = NA_integer_,
    ids_on = c(paste(c(1:2, fives), collapse = ", "), NA, NA), ids_off = NA_character_, empty_net = FALSE, xg = 0.1
  )
  p[c(.oi_on$home[1:5], .oi_on$away[1:5])] <- rep(fives, each = 3)
  skaters <- data.frame(player_id = fives, position = c("C", "C", "C", "D", "D"))
  args <- list(p, .shot_value(p), positions = skaters)
  do.call(f, args[c(TRUE, TRUE, "positions" %in% names(formals(f)))])[0, ]
}

# ---- the plays, the line changes and the goalies ----

.oi_prepare <- function(pbp, shifts = NULL, positions = NULL, call = rlang::caller_env()) {
  .need_columns(pbp, c(.oi_required, if (is.null(shifts)) c("ids_on", "ids_off")), "pbp",
                "Pass {.fn load_nhl_pbp_full} output, line changes included.", call = call)
  optional <- c("event_idx", "home_goalie_in", "away_goalie_in", unlist(.oi_on, use.names = FALSE), "secondary_type",
                "reason", "event_player_3_id", "penalty_minutes", "penalty_severity", "event_goalie_id",
                "event_goalie_name", "ids_on", "ids_off")
  p <- as.data.frame(pbp)[, intersect(c(.oi_required, optional), names(pbp)), drop = FALSE]
  p$event_goalie_name <- NULL
  p <- .gsax_named_goalies(p)
  p <- p[!is.na(p$game_id) & !p$period_type %in% "SHOOTOUT", , drop = FALSE]
  whole <- c("game_id", "event_id", "season", "period", "game_seconds", "home_skaters", "away_skaters",
             "home_goalie_id", "away_goalie_id", "home_goalie_in", "away_goalie_in", unlist(.oi_on),
             paste0("event_player_", 1:3, "_id"), "event_goalie_id")
  for (c in intersect(whole, names(p))) p[[c]] <- .as_int_id(p[[c]])
  for (c in c("event_type", "event_team_abbr", "home_abbr", "away_abbr")) p[[c]] <- as.character(p[[c]])
  p$x_fixed <- as.numeric(p$x_fixed)
  if (!"secondary_type" %in% names(p)) p$secondary_type <- rep(NA_character_, nrow(p))
  if ("event_idx" %in% names(p)) { # "the last faceoff" and the like need the plays in the order they happened
    p <- p[order(p$game_id, .as_num_id(p$event_idx), method = "radix"), , drop = FALSE]
  }
  rownames(p) <- NULL
  from_shifts <- integer()
  if (is.null(shifts)) {
    ch <- p[p$event_type %in% "CHANGE", c("game_id", "game_seconds", "ids_on", "ids_off")]
    ch$home <- rep(NA, nrow(ch))
  } else {
    .need_columns(shifts, c("game_id", "game_seconds", "team_abbr", "ids_on", "ids_off"), "shifts", call = call)
    teams <- .first_known(p, "home_abbr")
    ch <- as.data.frame(shifts)
    ch$game_id <- .as_int_id(ch$game_id)
    ch$game_seconds <- .as_int_id(ch$game_seconds)
    ch <- ch[ch$game_id %in% teams$game_id, , drop = FALSE]
    ch$home <- as.character(ch$team_abbr) == teams$home_abbr[match(ch$game_id, teams$game_id)]
    if ("is_goalie" %in% names(ch)) { # a goalie who faced nobody is named only by the change that sent them in
      sent <- ch[ch$is_goalie %in% TRUE, ]
      both <- .split_ids(c(sent$ids_on, sent$ids_off))
      from_shifts <- paste(rep(sent$game_id, 2)[both$from], both$id)
    }
    ch <- ch[, intersect(c("game_id", "game_seconds", "ids_on", "ids_off", "home", "home_skaters", "away_skaters"),
                         names(ch)), drop = FALSE]
  }
  ch <- ch[!is.na(ch$game_seconds), , drop = FALSE]
  ch <- ch[order(ch$game_id, ch$game_seconds, method = "radix"), , drop = FALSE]
  if (nrow(p) && !any(nzchar(c(ch$ids_on, ch$ids_off), keepNA = TRUE), na.rm = TRUE)) {
    cli::cli_abort("{.arg {if (is.null(shifts)) 'pbp' else 'shifts'}} has no line changes to say who was on the ice.",
                   call = call)
  }
  pos <- if (!is.null(positions)) .skater_positions(positions, arg = "positions", call = call)
  list(
    p = p, changes = ch, pos = pos,
    goalie_keys = unique(c(paste(p$game_id, p$home_goalie_id)[!is.na(p$home_goalie_id)],
                           paste(p$game_id, p$away_goalie_id)[!is.na(p$away_goalie_id)], from_shifts)),
    listed = any(unlist(.oi_on) %in% names(p)), # the plays list who was on the ice
    flagged = "home_goalie_in" %in% names(p)
  )
}

# Which side every player of a game is on: the plays say, then the line changes of a chart that names its teams.
.oi_sides <- function(p, long) {
  from <- function(column, home) {
    id <- p[[column]]
    known <- !is.na(id)
    list(game_id = p$game_id[known], id = id[known], home = rep(home, sum(known)))
  }
  seen <- c(lapply(intersect(c(.oi_on$home, "home_goalie_id"), names(p)), from, home = TRUE),
            lapply(intersect(c(.oi_on$away, "away_goalie_id"), names(p)), from, home = FALSE),
            list(as.list(long[!is.na(long$home), c("game_id", "id", "home")])))
  seen <- unique(data.table::rbindlist(seen, use.names = TRUE))
  as.data.frame(seen[!duplicated(seen, by = c("game_id", "id"))])
}

# Every stint on the ice (`start` up to but not at `stop`), and every player a line change names.
.oi_shifts <- function(prep) {
  ch <- prep$changes
  on <- .split_ids(ch$ids_on)
  off <- .split_ids(ch$ids_off)
  from <- c(on$from, off$from)
  long <- data.frame(game_id = ch$game_id[from], id = c(on$id, off$id), t = ch$game_seconds[from],
                     k = rep(c(1L, 0L), c(length(on$id), length(off$id))), home = ch$home[from])
  sides <- .oi_sides(prep$p, long[order(from), ])
  long$home <- sides$home[.row_of(sides, long, c("game_id", "id"))]
  long <- long[!is.na(long$home), ]
  # off before on within a second: a player whose shifts meet there left before coming back
  long <- long[order(long$game_id, long$id, long$t, long$k, method = "radix"), ]
  first <- c(TRUE, long$game_id[-1] != long$game_id[-nrow(long)] | long$id[-1] != long$id[-nrow(long)])[seq_len(nrow(long))]
  was_on <- !first & c(0L, long$k[-nrow(long)])[seq_len(nrow(long))] == 1L
  turn <- (long$k == 1L) != was_on # an "on" when off, or an "off" when on
  m <- long[turn, ]
  n <- nrow(m)
  begins <- which(m$k == 1L)
  closes <- begins + 1L
  closed <- closes <= n
  closed[closed] <- m$k[closes[closed]] == 0L
  s <- m[begins, c("game_id", "id", "home")]
  s$start <- m$t[begins]
  s$stop <- ifelse(closed, m$t[ifelse(closed, closes, NA)], NA)
  list(shifts = s, players = long[first, c("game_id", "id", "home")])
}

# One game's chart: who was on the ice at every second, and each side's situation at it.
.oi_chart <- function(game, players, shifts, goalie, end, seen, stated) {
  n <- nrow(players)
  shifts$stop <- ifelse(is.na(shifts$stop), end, pmin(shifts$stop, end))
  shifts <- shifts[shifts$stop > shifts$start, , drop = FALSE]
  shifts$row <- match(shifts$id, players$id)
  size <- end + 1L
  on <- matrix(FALSE, n, size)
  long <- shifts$stop - shifts$start
  on[(sequence(long, shifts$start)) * n + rep(shifts$row, long)] <- TRUE
  home <- players$home
  sum_on <- function(rows) if (length(rows)) as.integer(colSums(on[rows, , drop = FALSE])) else integer(size)
  count <- list(home = sum_on(which(!goalie & home)), away = sum_on(which(!goalie & !home)))
  net <- list(home = sum_on(which(goalie & home)) > 0, away = sum_on(which(goalie & !home)) > 0)
  filled <- NULL
  for (side in c("home", "away")) {
    # a goalie the chart forgot, where the plays say one was in; a pulled one nearly always means a sixth skater
    gap <- which(!net[[side]] & count[[side]] > 0 & count[[side]] < 6)
    if (length(gap) == 0 || is.null(seen)) next
    start <- gap[c(TRUE, diff(gap) > 1)] - 1L
    stop <- gap[c(diff(gap) > 1, TRUE)]
    for (i in seq_along(start)) {
      said <- seen[[side]][seen$t > start[i] & seen$t < stop[i]]
      said <- said[!is.na(said)]
      if (length(said) && all(said)) {
        net[[side]][(start[i] + 1L):stop[i]] <- TRUE
        filled <- rbind(filled, data.frame(home = side == "home", start = start[i], stop = stop[i]))
      }
    }
  }
  full <- if (any(goalie)) net$home & net$away else rep(TRUE, size) # a chart without goalies can't show an empty net
  men <- if (is.null(stated)) count else {
    at <- pmax(findInterval(seq_len(size) - 1L, stated$t), 1L)
    list(home = stated$home[at], away = stated$away[at])
  }
  charted <- count$home + count$away > 0
  # 5 stands for "other", also where the chart has nobody; `clock` counts the seconds that belong to a situation
  label <- function(own, other) {
    s <- rep(5L, size)
    s[(full & own == 5 & other == 5) %in% TRUE] <- 2L
    s[(full & own == 5 & other == 4) %in% TRUE] <- 3L
    s[(full & own == 4 & other == 5) %in% TRUE] <- 4L
    s
  }
  sit <- list(home = label(men$home, men$away), away = label(men$away, men$home))
  clock <- lapply(sit, function(s) {
    m <- outer(s, 2:5, `==`) & charted
    m[size, 4] <- FALSE # nobody plays the second the game ends on
    m
  })
  label_at <- lapply(sit, function(s) ifelse(charted, s, 5L))
  list(game = game, id = players$id, home = home, goalie = goalie, on = on, shifts = shifts, end = end, filled = filled,
       sit = label_at, clock = clock)
}

# Build every game's chart and keep what `ask(chart)` makes of it. For plays that don't list who was on the ice, `p`
# comes back with the goalies the chart had in net, and `present` with the skaters at each play.
.oi_pass <- function(prep, ask) {
  p <- prep$p
  found <- .oi_shifts(prep)
  games <- unique(prep$changes$game_id)
  rows <- function(x) split(seq_len(nrow(x)), factor(x$game_id, games))
  shift_rows <- rows(found$shifts)
  player_rows <- rows(found$players)
  play_rows <- rows(p)
  change_rows <- rows(prep$changes)
  is_goalie <- paste(found$players$game_id, found$players$id) %in% prep$goalie_keys
  if (!is.null(prep$pos)) is_goalie <- is_goalie | prep$pos[as.character(found$players$id)] %in% "G"
  look <- !prep$listed
  both_flags <- all(c("home_goalie_in", "away_goalie_in") %in% names(p))
  looks <- list()
  out <- lapply(seq_along(games), function(g) {
    plays <- play_rows[[g]]
    who <- player_rows[[g]]
    ch <- prep$changes[change_rows[[g]], , drop = FALSE]
    seen <- if (both_flags) {
      real <- plays[!p$event_type[plays] %in% "CHANGE"]
      list(t = p$game_seconds[real], home = p$home_goalie_in[real] == 1L, away = p$away_goalie_in[real] == 1L)
    }
    stated <- if ("home_skaters" %in% names(ch) && any(!is.na(ch$home_skaters))) {
      ch <- ch[!is.na(ch$home_skaters), ]
      list(t = ch$game_seconds, home = ch$home_skaters, away = ch$away_skaters)
    }
    clock <- p$game_seconds[plays]
    if (all(is.na(clock))) clock <- ch$game_seconds # plays without a clock: the shifts say how long the game was
    chart <- .oi_chart(games[g], found$players[who, ], found$shifts[shift_rows[[g]], ], is_goalie[who],
                       max(clock, na.rm = TRUE), seen, stated)
    if (look) looks[[g]] <<- .oi_look(chart, plays, p$game_seconds[plays], p$event_type[plays])
    ask(chart)
  })
  present <- NULL
  if (look) {
    present <- data.table::rbindlist(lapply(looks, `[[`, "present"))
    nets <- as.data.frame(data.table::rbindlist(lapply(looks, `[[`, "nets")))
    if (!prep$flagged && nrow(nets) && any(!is.na(nets$home_in))) {
      p$home_goalie_in <- p$away_goalie_in <- NA_integer_
      for (side in c("home", "away")) {
        id <- paste0(side, "_goalie_id")
        inn <- paste0(side, "_goalie_in")
        p[[inn]][nets$play] <- nets[[paste0(side, "_in")]]
        p[[inn]][!is.na(p[[id]])] <- 1L
        gap <- is.na(p[[id]][nets$play])
        p[[id]][nets$play[gap]] <- nets[[paste0(side, "_who")]][gap]
      }
    }
  }
  list(p = p, present = present, games = games, parts = out)
}

# The second of the chart that shows who was on for a play: the one before it, since a line change logged at the play's
# own second came after it. A faceoff is the other way round, taken by the players who just came on.
.oi_second <- function(chart, t, kind) {
  ifelse(kind %in% "FACEOFF", pmin(t, chart$end - 1L), pmax(pmin(t, chart$end) - 1L, 0L))
}

.oi_look <- function(chart, plays, t, kind) {
  timed <- !is.na(t)
  plays <- plays[timed]
  at <- .oi_second(chart, t[timed], kind[timed]) + 1L
  there <- chart$on[, at, drop = FALSE]
  skaters <- which(there & !chart$goalie, arr.ind = TRUE)
  in_net <- function(home) {
    who <- which(chart$goalie & chart$home == home)
    m <- there[who, , drop = FALSE]
    first <- if (length(who)) max.col(t(m), ties.method = "first") else rep(NA_integer_, length(at))
    ifelse(length(who) > 0 & colSums(m) > 0, chart$id[who][first], NA_integer_)
  }
  known <- any(chart$goalie)
  nets <- data.frame(play = plays, home_who = in_net(TRUE), away_who = in_net(FALSE))
  nets$home_in <- if (known) as.integer(!is.na(nets$home_who)) else NA_integer_
  nets$away_in <- if (known) as.integer(!is.na(nets$away_who)) else NA_integer_
  list(nets = nets, present = data.frame(play = plays[skaters[, 2]], id = chart$id[skaters[, 1]],
                                         home = chart$home[skaters[, 1]]))
}

# ---- who was on for the plays, and the situation of each side ----

# Skaters on the ice at the plays `at` (rows of `p`): one row each.
.oi_present <- function(pass, at, listed) {
  if (!listed) {
    known <- pass$present
    return(as.data.frame(known[known$play %in% at, ]))
  }
  p <- pass$p
  one <- function(column, home) {
    if (!column %in% names(p)) return(NULL)
    id <- p[[column]][at]
    list(play = at[!is.na(id)], id = id[!is.na(id)], home = rep(home, sum(!is.na(id))))
  }
  as.data.frame(data.table::rbindlist(c(lapply(.oi_on$home, one, home = TRUE), lapply(.oi_on$away, one, home = FALSE))))
}

# Whether a side's goalie is in the net at a play: the feed's own flag, else that a goalie is charted.
.oi_in_goal <- function(p, side) {
  charted <- !is.na(p[[paste0(side, "_goalie_id")]])
  flag <- p[[paste0(side, "_goalie_in")]]
  if (is.null(flag)) charted else ifelse(is.na(flag), charted, flag == 1L)
}

.oi_both_nets <- function(p) {
  if (!any(c("home_goalie_in", unlist(.oi_on)) %in% names(p))) return(rep(TRUE, nrow(p)))
  .oi_in_goal(p, "home") & .oi_in_goal(p, "away")
}

# 2 for 5v5, 3 for 5v4, 4 for 4v5, 5 for anything else.
.oi_situation <- function(own, other, nets) {
  s <- rep(5L, length(own))
  s[(nets & own == 5 & other == 5) %in% TRUE] <- 2L
  s[(nets & own == 5 & other == 4) %in% TRUE] <- 3L
  s[(nets & own == 4 & other == 5) %in% TRUE] <- 4L
  s
}

# The shots found among the plays, with each side's situation and who was on the ice for either.
.oi_attempts <- function(pass, shots, listed) {
  p <- pass$p
  here <- which(p$event_type %in% .sv_attempts)
  here <- here[!duplicated(p[here, c("game_id", "event_id")])]
  shots <- as.data.frame(shots)
  shots$play <- here[.row_of(p[here, c("game_id", "event_id")], shots, c("game_id", "event_id"))]
  a <- shots[!is.na(shots$play), , drop = FALSE]
  rownames(a) <- NULL
  # a penalty shot is the shooter against the goalie, whatever strength the feed names around it
  alone <- .is_penalty_shot(p[a$play, ])
  nets <- .oi_both_nets(p)[a$play] & !alone
  home <- a$is_home %in% TRUE
  own <- ifelse(home, p$home_skaters[a$play], p$away_skaters[a$play])
  other <- ifelse(home, p$away_skaters[a$play], p$home_skaters[a$play])
  a$sit_for <- .oi_situation(own, other, nets)
  a$sit_against <- .oi_situation(other, own, nets)
  on <- .oi_present(pass, a$play[!alone], listed)
  on$shot <- match(on$play, a$play)
  mine <- on$home == home[on$shot]
  lone <- which(alone & !is.na(a$shooter_id))
  list(
    a = a, parts = .shot_parts(a),
    ice = list("for" = data.frame(shot = c(on$shot[mine], lone), id = c(on$id[mine], a$shooter_id[lone])),
               against = data.frame(shot = on$shot[!mine], id = on$id[!mine]))
  )
}

# Sums of the shots `at` by `by` (which gains `situation`), under their own situation and under "all" (1).
.oi_sums <- function(att, at, by, sit, prefix = "", only = names(att$parts)) {
  by <- data.frame(lapply(by, function(v) c(v, v)), situation = c(sit, rep(1L, length(at))))
  .sum_parts(att$parts, c(at, at), by, prefix, only)
}

.oi_full_join <- function(x, y, on) {
  keys <- unique(rbind(x[on], y[on]))
  .add_from(.add_from(keys, x, on), y, on)
}

# ---- counts that come from the play itself ----

# One row for every time a play adds to a count: the side and player it belongs to and that side's situation.
.oi_box_events <- function(p) {
  kind <- p$event_type
  by_home <- p$event_team_abbr == p$home_abbr
  own_x <- p$x_fixed * ifelse(by_home %in% TRUE, 1, -1)
  one <- p$event_player_1_id
  two <- p$event_player_2_id
  is <- function(k) kind %in% k
  blocked <- is("BLOCKED_SHOT") # a teammate's block helps nobody, so only the other team's blockers count
  if ("reason" %in% names(p)) blocked <- blocked & !p$reason %in% "teammate-blocked"
  minutes <- if ("penalty_minutes" %in% names(p)) as.integer(as.numeric(p$penalty_minutes))
  ones <- rep(1L, nrow(p))
  parts <- list(
    hits = list(is("HIT"), one, TRUE, ones), takeaways = list(is("TAKEAWAY"), one, TRUE, ones),
    giveaways = list(is("GIVEAWAY"), one, TRUE, ones),
    defensive_zone_giveaways = list(is("GIVEAWAY") & (own_x < -.BLUE_LINE_X) %in% TRUE, one, TRUE, ones),
    faceoffs_won = list(is("FACEOFF"), one, TRUE, ones), faceoffs_lost = list(is("FACEOFF"), two, FALSE, ones),
    primary_assists = list(is("GOAL"), two, TRUE, ones), blocks = list(blocked, two, TRUE, ones),
    secondary_assists = if ("event_player_3_id" %in% names(p)) list(is("GOAL"), p$event_player_3_id, TRUE, ones),
    penalties_taken = list(is("PENALTY"), one, TRUE, ones), penalties_drawn = list(is("PENALTY"), two, FALSE, ones),
    penalty_minutes = if (!is.null(minutes)) list(is("PENALTY"), one, TRUE, minutes),
    penalty_minutes_drawn = if (!is.null(minutes)) list(is("PENALTY"), two, FALSE, minutes)
  )
  # The team about to get a power play pulls its goalie for the delay, so the call itself finds six skaters: read it as
  # the five-a-side play it was. Six on the penalized team is a team that had pulled its goalie to chase the game.
  nets <- .oi_both_nets(p)
  men <- list(home = p$home_skaters, away = p$away_skaters)
  for (side in c("home", "away")) {
    delay <- (is("PENALTY") & p$event_team_abbr != p[[paste0(side, "_abbr")]] & men[[side]] == 6 &
                !.oi_in_goal(p, side)) %in% TRUE
    nets <- nets | delay
    men[[side]][delay] <- 5L
  }
  parts <- parts[!vapply(parts, is.null, logical(1))]
  long <- lapply(names(parts), function(name) {
    x <- parts[[name]]
    at <- which(x[[1]])
    home <- if (x[[3]]) by_home[at] else !by_home[at]
    mine <- home %in% TRUE
    list(play = at, game_id = p$game_id[at], id = x[[2]][at], home = home,
         situation = .oi_situation(ifelse(mine, men$home[at], men$away[at]), ifelse(mine, men$away[at], men$home[at]),
                                   nets[at]),
         stat = rep(name, length(at)), n = x[[4]][at])
  })
  as.data.frame(data.table::rbindlist(long))
}

# Those counts by the columns `by`, one column per name in `names`.
.oi_counted <- function(events, by, names, prefix = "") {
  keys <- unique(events[by])
  rownames(keys) <- NULL
  group <- .row_of(keys, events, by)
  for (name in names) {
    use <- events$stat == name & !is.na(events$n)
    total <- integer(nrow(keys))
    if (any(use)) {
      s <- rowsum(events$n[use], group[use])
      total[as.integer(rownames(s))] <- s[, 1]
    }
    keys[[paste0(prefix, name)]] <- total
  }
  keys
}

.oi_box_by <- function(p, who) {
  events <- .oi_box_events(p)
  events <- events[!is.na(events[[who]]), ]
  all <- events
  all$situation <- rep(1L, nrow(all))
  .oi_counted(rbind(events, all), c("game_id", who, "situation"), .oi_box)
}

# ---- skaters ----

#' **NHL skater games: ice time, shifts and on-ice results**
#'
#' @description One row per skater, game and situation: ice time, where shifts
#'   began and ended, box-score counts, the skater's own shots, and everything
#'   for and against while they were on the ice, while they were on the bench and
#'   in the five seconds after they left on the fly. `nhl_skater_totals()` sums
#'   those rows over a season or any other grouping and adds the shares. Ports of
#'   sportsdataverse-py's `nhl_skater_games()` and `nhl_skater_totals()`.
#'
#' @details `situation` is `all`, `5v5`, `5v4` (the skater's team is on the
#'   power play), `4v5` or `other` (anything else, and any time a net is empty).
#'   The four add up to `all`. A penalty called while the other team has its
#'   goalie off for the delay counts as if that goalie were in.
#'
#'   A stretch the feed has no line changes for adds nothing to ice time, bench
#'   time or on-ice totals; what a skater did in it still counts in their own
#'   columns.
#'
#' @param pbp The [load_nhl_pbp_full()]-shaped frame `shots` came from, line
#'   changes included.
#' @param shots [nhl_shot_value()] output for the same games.
#' @param positions A frame with `player_id` and `position` or `position_code`,
#'   such as [load_nhl_rosters()]. `ice_time_rank` then ranks forwards and
#'   defenders apart, and goalies the feed never names in net are left out.
#' @param shifts Line changes as `game_id`, `game_seconds`, `team_abbr`,
#'   `ids_on` and `ids_off`, for plays that carry none of their own.
#'
#' @return `nhl_skater_games()` returns a tibble, one row per skater, game and
#'   situation. Games without line changes are absent.
#'
#'    |col_name                  |type      |description |
#'    |:-------------------------|:---------|:-----------|
#'    |season                    |integer   |Season, both years (20252026). |
#'    |game_id                   |integer   |The game's id. |
#'    |player_id                 |integer   |The skater's player id. |
#'    |position                  |character |`F` or `D`; `NA` without `positions`. |
#'    |team_abbr                 |character |The skater's team. |
#'    |opponent_abbr             |character |The other team. |
#'    |is_home                   |logical   |The skater's team is at home. |
#'    |situation                 |character |`all`, `5v5`, `5v4`, `4v5` or `other`. |
#'    |ice_time                  |integer   |Seconds on the ice. |
#'    |bench_time                |integer   |Seconds of the situation spent on the bench. |
#'    |ice_time_rank             |integer   |Rank in the team, 1 the most ice time. |
#'    |game_score                |double    |Dom Luszczyszyn's Game Score, on `all` rows. |
#'    |shifts                    |integer   |Shifts that began in the situation. |
#'    |shift_starts_*, shift_ends_* |integer |Shifts by the faceoff they began or ended on, from the skater's side: `offensive`, `defensive`, `neutral`, or `fly` for a change with no faceoff in that second. |
#'    |hits to penalty_minutes_drawn |integer |The skater's box-score counts. |
#'    |shot_attempts to flurry_score_venue_adjusted_created_xg |double |[nhl_shot_value_summary()] of the skater's own shots. |
#'    |on_for_*, on_against_*    |double    |The same of both teams' shots while they were on the ice. |
#'    |after_shift_for_*, after_shift_against_* |double |Attempts, unblocked attempts and xG in the five seconds after the skater left on the fly. |
#'    |bench_for_*, bench_against_* |double |Attempts, unblocked attempts, goals and xG while they were on the bench. |
#'
#'   `nhl_skater_totals()` returns a tibble, one row per group, most ice time
#'   first: the `by` columns, `games_played`, `ice_time`, `bench_time`, the mean
#'   `ice_time_rank`, `game_score`, eight shares (`on_ice_attempt_share`,
#'   `on_ice_unblocked_share`, `on_ice_goal_share`, `on_ice_xg_share` and the
#'   same for `bench`), and every other count summed.
#'
#' @seealso [nhl_line_games()], [nhl_team_games()], [nhl_goalie_games()].
#' @export
#' @examplesIf interactive()
#' # Downloads a season of play-by-play and its rosters.
#' try({
#'   pbp <- load_nhl_pbp_full(2026)
#'   pbp <- pbp[pbp$game_id %in% unique(pbp$game_id)[1:20], ]
#'   shots <- nhl_shot_value(pbp, xg_scored = TRUE)
#'   games <- nhl_skater_games(pbp, shots, load_nhl_rosters(2026))
#'   totals <- nhl_skater_totals(games)
#'   head(totals[totals$situation == "5v5", ])
#' })
nhl_skater_games <- function(pbp, shots, positions = NULL, shifts = NULL) {
  .need_columns(shots, .sv_columns, "shots", "Pass {.fn nhl_shot_value} output.")
  prep <- .oi_prepare(pbp, shifts, positions)
  if (nrow(prep$p) == 0) return(.on_ice_empty(nhl_skater_games))
  drops <- .oi_faceoffs(prep$p)
  pass <- .oi_pass(prep, function(chart) .oi_skater_time(chart, drops[[as.character(chart$game)]]))
  part <- function(name) as.data.frame(data.table::rbindlist(lapply(pass$parts, `[[`, name)))
  key <- c("game_id", "player_id", "situation")
  ice <- part("time")
  if (nrow(ice) == 0) return(.on_ice_empty(nhl_skater_games))
  everywhere <- ice
  everywhere$situation <- 1L
  out <- as.data.frame(data.table::rbindlist(list(everywhere, ice))[
    , list(ice_time = sum(ice_time), bench_time = sum(bench_time)),
    by = c("game_id", "player_id", "home", "situation")])
  sh <- part("shifts")
  for (end in 1:2) {
    sit <- sh[[c("sit0", "sit1")[end]]]
    zone <- sh[[c("z0", "z1")[end]]]
    d <- data.frame(game_id = rep(sh$game_id, 2), player_id = rep(sh$player_id, 2), situation = c(sit, rep(1L, length(sit))))
    cnt <- d[!duplicated(d), ]
    group <- .row_of(cnt, d, key)
    if (end == 1) cnt$shifts <- tabulate(group, nrow(cnt))
    for (z in seq_along(.oi_zones)) {
      cnt[[paste0("shift_", c("starts", "ends")[end], "_", .oi_zones[z])]] <-
        tabulate(group[rep(zone, 2) == z], nrow(cnt))
    }
    out <- .add_from(out, cnt, key)
  }
  p <- pass$p
  att <- .oi_attempts(pass, shots, prep$listed)
  a <- att$a
  box <- .oi_box_by(p, "id")
  names(box)[2] <- "player_id"
  out <- .add_from(out, box, key)
  own <- which(!is.na(a$shooter_id))
  out <- .add_from(out, .oi_sums(att, own, list(game_id = a$game_id[own], player_id = a$shooter_id[own]), a$sit_for[own]),
                   key)
  for (d in c("for", "against")) {
    i <- att$ice[[d]]
    sums <- .oi_sums(att, i$shot, list(game_id = a$game_id[i$shot], player_id = i$id), a[[paste0("sit_", d)]][i$shot],
                     paste0("on_", d, "_"))
    out <- .add_from(out, sums, key)
  }
  hits <- .oi_after_shifts(sh, p, a)
  for (d in c("for", "against")) {
    i <- hits[hits$mine == (d == "for"), ]
    sums <- .oi_sums(att, i$shot, list(game_id = a$game_id[i$shot], player_id = i$player_id),
                     a[[paste0("sit_", d)]][i$shot], paste0("after_shift_", d, "_"), .oi_after)
    out <- .add_from(out, sums, key)
  }
  # a shot nobody is charted for says nothing about who was on the bench
  told <- sort(unique(c(att$ice[["for"]]$shot, att$ice$against$shot)))
  for (d in c("for", "against")) {
    home <- (a$is_home[told] %in% TRUE) == (d == "for")
    sums <- .oi_sums(att, told, list(game_id = a$game_id[told], home = home), a[[paste0("sit_", d)]][told],
                     paste0("team_", d, "_"), .oi_off)
    out <- .add_from(out, sums, c("game_id", "home", "situation"))
  }
  out <- .oi_filled(out)
  .oi_finished_skaters(out, p, prep$pos)
}

# By game: the x of the faceoff taken at each second (the last one listed); the home team attacks positive x.
.oi_faceoffs <- function(p) {
  f <- p[p$event_type %in% "FACEOFF", c("game_id", "game_seconds", "x_fixed")]
  f$x_fixed[is.na(f$x_fixed)] <- 0
  f <- f[!duplicated(f[c("game_id", "game_seconds")], fromLast = TRUE), ]
  split(f, f$game_id)
}

.oi_skater_time <- function(chart, drops) {
  time <- lapply(c(home = "home", away = "away"), function(side) {
    rows <- which(!chart$goalie & chart$home == (side == "home"))
    clock <- chart$clock[[side]]
    sec <- (chart$on[rows, , drop = FALSE] + 0) %*% clock
    team <- as.integer(colSums(clock))
    list(game_id = rep(chart$game, length(sec)), player_id = rep(chart$id[rows], 4),
         home = rep(side == "home", length(sec)), situation = rep(2:5, each = length(rows)),
         ice_time = as.integer(sec), bench_time = rep(team, each = length(rows)) - as.integer(sec))
  })
  s <- chart$shifts[!chart$goalie[chart$shifts$row], ]
  zone <- function(t) { # 4 is no faceoff in that second: a change on the fly
    x <- drops$x_fixed[match(t, drops$game_seconds)] * ifelse(s$home, 1, -1)
    ifelse(is.na(x), 4L, ifelse(x > .BLUE_LINE_X, 1L, ifelse(x < -.BLUE_LINE_X, 2L, 3L)))
  }
  if (is.null(drops)) drops <- list(x_fixed = double(), game_seconds = integer())
  sit <- function(t) ifelse(s$home, chart$sit$home[t + 1L], chart$sit$away[t + 1L])
  list(time = data.table::rbindlist(time),
       shifts = list(game_id = rep(chart$game, nrow(s)), player_id = s$id, home = s$home, t0 = s$start, t1 = s$stop,
                     sit0 = sit(s$start), sit1 = sit(s$stop - 1L), z0 = zone(s$start), z1 = zone(s$stop)))
}

# Shots by either team in the five seconds after each shift that ended on the fly, in the same period.
.oi_after_shifts <- function(sh, p, a) {
  fly <- sh[sh$z1 == 4L, c("game_id", "player_id", "home", "t1")]
  half <- data.table::as.data.table(p[!is.na(p$game_seconds) & !is.na(p$period), c("game_id", "period", "game_seconds")])
  if (nrow(half) == 0) return(data.frame(shot = integer(), player_id = integer(), mine = logical()))
  half <- half[, list(start = min(game_seconds)), by = c("game_id", "period")]
  data.table::setorderv(half, c("game_id", "start"))
  # the shift ended in the period its last second belongs to
  fly$last <- fly$t1 - 1L
  fly$period <- half[fly, on = c("game_id", start = "last"), roll = TRUE, mult = "last"]$period
  n <- nrow(fly)
  late <- data.table::as.data.table(fly[rep(seq_len(n), each = .AFTER_SHIFT), ])
  late$game_seconds <- late$t1 + rep(seq_len(.AFTER_SHIFT), n)
  when <- data.table::data.table(shot = seq_len(nrow(a)), game_id = a$game_id, period = a$period,
                                 game_seconds = a$game_seconds, is_home = a$is_home)
  hit <- when[late, on = c("game_id", "period", "game_seconds"), nomatch = NULL, allow.cartesian = TRUE]
  data.frame(shot = hit$shot, player_id = hit$player_id, mine = hit$home == hit$is_home)
}

.oi_finished_skaters <- function(out, p, pos) {
  for (d in c("for", "against")) {
    for (m in .oi_off) {
      out[[paste("bench", d, m, sep = "_")]] <- out[[paste("team", d, m, sep = "_")]] - out[[paste("on", d, m, sep = "_")]]
    }
  }
  out$position <- if (is.null(pos)) rep(NA_character_, nrow(out)) else unname(pos[as.character(out$player_id)])
  info <- .first_known(p, c("season", "home_abbr", "away_abbr"))[match(out$game_id, unique(p$game_id)), ]
  out$season <- info$season
  out$team_abbr <- ifelse(out$home, info$home_abbr, info$away_abbr)
  out$opponent_abbr <- ifelse(out$home, info$away_abbr, info$home_abbr)
  out$is_home <- out$home
  who <- c("game_id", "player_id")
  five <- out[out$situation == 2L, ]
  at <- .row_of(five, out, who)
  score <- 0
  for (c in names(.GAME_SCORE)) {
    v <- if (startsWith(c, "on_")) five[[c]][at] else out[[c]]
    score <- score + ifelse(is.na(v), 0, v) * .GAME_SCORE[[c]]
  }
  out$game_score <- ifelse(out$situation == 1L, score, NA)
  out$ice_time_rank <- .rank_down(out$ice_time, list(out$game_id, out$home, out$situation,
                                                     ifelse(is.na(out$position), "", out$position)))
  all <- out[out$situation == 1L, ]
  out <- out[all$ice_time[.row_of(all, out, who)] > 0, ]
  lead <- c("season", "game_id", "player_id", "position", "team_abbr", "opponent_abbr", "is_home", "situation",
            "ice_time", "bench_time", "ice_time_rank", "game_score", "shifts",
            paste0("shift_starts_", .oi_zones), paste0("shift_ends_", .oi_zones), .oi_box)
  rest <- setdiff(names(out), c(lead, "home"))
  out <- out[order(out$game_id, out$player_id, out$situation, method = "radix"),
             c(lead, rest[!startsWith(rest, "team_")])]
  out$situation <- .SITUATIONS[out$situation]
  tibble::as_tibble(out)
}

# Rank within groups, 1 the largest; ties share the best rank.
.rank_down <- function(v, groups) {
  d <- list(v = -v, g = do.call(paste, groups))
  at <- order(d$g, d$v, method = "radix")
  first <- !duplicated(d$g[at])
  place <- seq_along(at) - which(first)[cumsum(first)] + 1L
  fresh <- first | c(TRUE, d$v[at][-1] != d$v[at][-length(at)])[seq_along(at)]
  out <- integer(length(at))
  out[at] <- place[which(fresh)[cumsum(fresh)]]
  out
}

#' @rdname nhl_skater_games
#' @param games [nhl_skater_games()] output, filtered first for one season type
#'   if you want one.
#' @param by Grouping columns. Keep `situation` among them: `all` already
#'   contains the other four.
#' @export
nhl_skater_totals <- function(games, by = c("season", "player_id", "situation")) {
  .need_columns(games, c("game_id", "situation", "ice_time", "bench_time", "ice_time_rank", "game_score",
                         outer(c("on_for_", "on_against_", "bench_for_", "bench_against_"), .oi_off, paste0)), "games",
                "Pass {.fn nhl_skater_games} output.")
  missing_keys <- setdiff(by, names(games))
  if (length(by) == 0 || length(missing_keys) > 0) {
    cli::cli_abort("{.arg by} must name one or more columns of {.arg games}, not {.val {missing_keys}}.")
  }
  if (!"situation" %in% by && length(unique(games$situation)) > 1) {
    cli::cli_abort("Group by {.field situation} or filter to one: {.val all} already contains the others.")
  }
  d <- as.data.frame(games)
  numeric_columns <- names(d)[vapply(d, is.numeric, logical(1))]
  sums <- setdiff(numeric_columns, c(by, "season", "game_id", "player_id", "ice_time_rank"))
  dt <- data.table::as.data.table(d)
  first <- dt[, list(games_played = data.table::uniqueN(game_id), ice_time_rank = mean(ice_time_rank)), by = by]
  # all missing means "not in these plays"; a sum of nothing would read as 0
  total <- function(v) if (all(is.na(v))) v[NA_integer_] else sum(v, na.rm = TRUE)
  out <- cbind(as.data.frame(first), as.data.frame(dt[, lapply(.SD, total), by = by, .SDcols = sums])[sums])
  shares <- character()
  for (side in c("on", "bench")) {
    for (m in c(shot_attempts = "attempt", unblocked_attempts = "unblocked", goals = "goal", xg = "xg")) {
      col <- c(attempt = "shot_attempts", unblocked = "unblocked_attempts", goal = "goals", xg = "xg")[[m]]
      ours <- out[[paste0(side, "_for_", col)]]
      both <- ours + out[[paste0(side, "_against_", col)]]
      name <- paste0(if (side == "on") "on_ice" else "bench", "_", m, "_share")
      out[[name]] <- ifelse(both > 0, ours / both, NA_real_)
      shares <- c(shares, name)
    }
  }
  lead <- c(by, "games_played", "ice_time", "bench_time", "ice_time_rank", "game_score")
  out <- out[do.call(order, c(list(-out$ice_time), unname(out[by]), method = "radix")),
             c(lead, shares, setdiff(sums, lead))]
  tibble::as_tibble(out)
}

# ---- lines ----

#' **NHL line and pair games**
#'
#' @description Forward trios and defense pairs at 5v5: ice time together, and
#'   shots and box-score counts for and against, per game. A port of
#'   sportsdataverse-py's `nhl_line_games()`.
#'
#'   A line is exactly three forwards (or two defenders) on the ice together with
#'   both teams at five skaters and both goalies in; seconds with four forwards
#'   and one defender belong to no line. Sum over `game_id` for a season.
#'   [nhl_unit_ratings()] rates the same lines from their players' ratings; these
#'   are the plain totals.
#'
#' @inheritParams nhl_skater_games
#' @param positions A frame with `player_id` and `position` or `position_code`,
#'   such as [load_nhl_rosters()]. A skater it leaves out is placed by who they
#'   played with, with a warning that names them.
#'
#' @return A tibble, one row per line and game, most ice time first. Every line
#'   that shared a second has a row.
#'
#'    |col_name      |type      |description |
#'    |:-------------|:---------|:-----------|
#'    |season        |integer   |Season, both years (20252026). |
#'    |game_id       |integer   |The game's id. |
#'    |team_abbr     |character |The line's team. |
#'    |opponent_abbr |character |The other team. |
#'    |is_home       |logical   |The line's team is at home. |
#'    |line_type     |character |`line` (three forwards) or `pair` (two defenders). |
#'    |unit_ids      |character |The players' ids, ascending, joined by `-`. |
#'    |ice_time      |integer   |Seconds together. |
#'    |ice_time_rank |integer   |1 for the team's most used line (or pair) of the game. |
#'    |on_for_*, on_against_* |double |[nhl_shot_value_summary()] of both teams' shots while the line was on. |
#'    |on_for_hits to on_against_penalty_minutes |integer |Each side's hits, takeaways, giveaways, faceoffs won, blocks and penalties. |
#'
#' @export
#' @examplesIf interactive()
#' # Downloads a season of play-by-play and its rosters.
#' try({
#'   pbp <- load_nhl_pbp_full(2026)
#'   pbp <- pbp[pbp$game_id %in% unique(pbp$game_id)[1:20], ]
#'   head(nhl_line_games(pbp, nhl_shot_value(pbp, xg_scored = TRUE), load_nhl_rosters(2026)))
#' })
nhl_line_games <- function(pbp, shots, positions, shifts = NULL) {
  .need_columns(shots, .sv_columns, "shots", "Pass {.fn nhl_shot_value} output.")
  prep <- .oi_prepare(pbp, shifts, positions)
  if (nrow(prep$p) == 0) return(.on_ice_empty(nhl_line_games))
  pass <- .oi_pass(prep, .oi_fives)
  fives <- lapply(pass$parts, function(x) x$ids)
  seconds <- lapply(pass$parts, function(x) x$seconds)
  played <- unique(unlist(lapply(pass$parts, `[[`, "skaters")))
  pos <- .place_fives(prep$pos, c(unlist(fives, recursive = FALSE), as.list(played)),
                      c(unlist(seconds), rep(0, length(played))), "positions")
  sets <- data.frame(
    set = seq_len(sum(lengths(fives))), game_id = rep(pass$games, lengths(fives)),
    home = unlist(lapply(pass$parts, `[[`, "home")), seconds = as.numeric(unlist(seconds))
  )
  long <- data.frame(set = rep(sets$set, lengths(unlist(fives, recursive = FALSE))), id = unlist(fives))
  units <- .oi_units(long$set, long$id, pos)
  if (nrow(units) == 0) return(.on_ice_empty(nhl_line_games))
  ice <- data.table::data.table(sets[units$set, c("game_id", "home", "seconds")], unit_ids = units$unit_ids,
                                line_type = units$line_type)
  out <- as.data.frame(ice[, list(ice_time = as.integer(sum(seconds))), by = c("game_id", "unit_ids", "line_type", "home")])
  p <- pass$p
  att <- .oi_attempts(pass, shots, prep$listed)
  a <- att$a
  events <- .oi_box_events(p)
  events <- events[events$situation == 2L & events$stat %in% .oi_team_box, ]
  on <- .oi_present(pass, unique(events$play), prep$listed)
  on <- .oi_units(paste(on$play, on$home), on$id, pos)
  key <- c("game_id", "unit_ids")
  sums <- lapply(c("for", "against"), function(d) {
    i <- att$ice[[d]]
    i <- i[a$sit_for[i$shot] == 2L, ]
    u <- .oi_units(i$shot, i$id, pos)
    .sum_parts(att$parts, u$set, list(game_id = a$game_id[u$set], unit_ids = u$unit_ids), paste0("on_", d, "_"))
  })
  # the events of the unit's own side, then the other's
  counts <- lapply(c("for", "against"), function(d) {
    side <- if (d == "for") events$home else !events$home
    e <- data.table::data.table(events[c("game_id", "stat", "n")], set = paste(events$play, side))[!is.na(side)]
    e <- e[data.table::as.data.table(on), on = "set", nomatch = NULL, allow.cartesian = TRUE]
    .oi_counted(as.data.frame(e), key, .oi_team_box, paste0("on_", d, "_"))
  })
  for (tab in c(sums, counts)) out <- .add_from(out, tab, key)
  value <- names(out)[startsWith(names(out), "on_")]
  out <- .oi_filled(out, value)
  info <- .first_known(p, c("season", "home_abbr", "away_abbr"))[match(out$game_id, unique(p$game_id)), ]
  out$season <- info$season
  out$team_abbr <- ifelse(out$home, info$home_abbr, info$away_abbr)
  out$opponent_abbr <- ifelse(out$home, info$away_abbr, info$home_abbr)
  out$is_home <- out$home
  out$ice_time_rank <- .rank_down(out$ice_time, list(out$game_id, out$home, out$line_type))
  out <- out[order(-out$ice_time, out$game_id, out$unit_ids, method = "radix"),
             c("season", "game_id", "team_abbr", "opponent_abbr", "is_home", "line_type", "unit_ids", "ice_time",
               "ice_time_rank", value)]
  tibble::as_tibble(out)
}

# The groups of skaters each side had on at 5v5, with their seconds together, and everybody who skated.
.oi_fives <- function(chart) {
  out <- list(ids = list(), seconds = double(), home = logical(), skaters = chart$id[!chart$goalie])
  for (side in c("home", "away")) {
    who <- which(!chart$goalie & chart$home == (side == "home"))
    sec <- which(chart$clock[[side]][, 1])
    if (length(who) == 0 || length(sec) == 0) next
    # a group is the sum of its members' powers of two, exact for up to 52 skaters
    code <- as.numeric(2^(seq_along(who) - 1) %*% chart$on[who, sec, drop = FALSE])
    groups <- unique(code)
    at <- match(groups, code)
    out$ids <- c(out$ids, lapply(at, function(i) chart$id[who[chart$on[who, sec[i]]]]))
    out$seconds <- c(out$seconds, tabulate(match(code, groups)))
    out$home <- c(out$home, rep(side == "home", length(groups)))
  }
  out
}

# The trio (three forwards exactly) and the pair (two defenders) in each set of skaters.
.oi_units <- function(set, id, pos) {
  if (length(set) == 0) return(data.frame(set = set, unit_ids = character(), line_type = character()))
  kind <- unname(pos[as.character(id)])
  kind[is.na(kind)] <- "F"
  levels <- unique(set)
  g <- match(set, levels)
  one <- function(want, size, name) {
    use <- which(kind == want)
    use <- use[order(g[use], id[use], method = "radix")]
    use <- use[tabulate(g[use], length(levels))[g[use]] == size]
    if (length(use) == 0) return(NULL)
    m <- matrix(use, nrow = size)
    ids <- do.call(paste, c(lapply(seq_len(size), function(i) id[m[i, ]]), sep = "-"))
    data.frame(set = levels[g[m[1, ]]], unit_ids = ids, line_type = name)
  }
  out <- rbind(one("F", 3L, "line"), one("D", 2L, "pair"))
  if (is.null(out)) data.frame(set = levels[0], unit_ids = character(), line_type = character()) else out
}
