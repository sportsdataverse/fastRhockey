# nhl_market.R -- game forecasts from two team ratings, and the live win probability: a port of sportsdataverse-py's
# nhl_market.py. Closed form; the constants come from the `nhl_xg_models` release.

.predictions_empty <- function() {
  tibble::tibble(
    game_id = integer(), home_team = character(), away_team = character(), neutral_site = logical(),
    exp_margin = double(), home_win_prob = double(), exp_total = double(), market_edge = double(),
    home_reg_win_prob = double(), reg_tie_prob = double(), away_reg_win_prob = double(),
    exp_home_reg_goals = double(), exp_away_reg_goals = double()
  )
}

#' **NHL game predictions**
#'
#' @description A forecast for each game from the two teams' ratings: the
#'   expected goal margin and total, the home side's chance to win, and the
#'   chance of a win or a tie after 60 minutes. A port of sportsdataverse-py's
#'   `nhl_predict_games()`.
#'
#'   A team's expected goals are the average of its own attack and the
#'   opponent's defense, moved by half the home edge. The win chance is the
#'   normal probability of that margin. The regulation columns come from a
#'   60-minute score model whose own win chance and total match the first two.
#'
#' @param games One row per game: `game_id`, `home_team`, `away_team` and
#'   `neutral_site`, the teams spelled as in `ratings`.
#' @param ratings [nhl_team_ratings()] output, or one `as_of_date` of
#'   [load_nhl_team_ratings()] (or of [load_pwhl_team_ratings()]). For a fair
#'   forecast use ratings from before the games.
#' @param odds Optional closing lines, `game_id` and `close_puck_line_home`:
#'   `market_edge` is then the expected margin less the line.
#' @param league `"nhl"` or `"pwhl"`: whose home edge, spread and averages to
#'   use.
#'
#' @return A tibble, one row per game in the order given. A game with an
#'   unrated team has `NA` forecasts, and so does every game when `ratings` has
#'   no rows yet.
#'
#'    |col_name           |type      |description |
#'    |:------------------|:---------|:-----------|
#'    |game_id            |integer   |The game's id. |
#'    |home_team          |character |Home team. |
#'    |away_team          |character |Away team. |
#'    |neutral_site       |logical   |Played at a neutral site. |
#'    |exp_margin         |double    |Expected home margin, on the ratings' own narrow scale. |
#'    |home_win_prob      |double    |Chance the home side wins, overtime and shootout included. |
#'    |exp_total          |double    |Expected total goals. |
#'    |market_edge        |double    |`exp_margin` less the line; `NA` without `odds`. |
#'    |home_reg_win_prob  |double    |Chance the home side leads after 60 minutes. |
#'    |reg_tie_prob       |double    |Chance of a tie after 60 minutes. |
#'    |away_reg_win_prob  |double    |Chance the away side leads after 60 minutes. |
#'    |exp_home_reg_goals |double    |Home side's mean goals in the 60-minute model, before ties are made likelier. |
#'    |exp_away_reg_goals |double    |Away side's mean goals in the 60-minute model, before ties are made likelier. |
#'
#' @seealso [nhl_score_distribution()], [nhl_total_goals_distribution()] and
#'   [load_nhl_game_predictions()] for the published forecasts.
#' @export
#' @examplesIf interactive()
#' # Downloads the season's ratings and schedule.
#' try({
#'   ratings <- load_nhl_team_ratings(2026)
#'   day <- as.Date("2026-01-10")
#'   games <- subset(load_nhl_schedule(2026), as.Date(game_date) == day)
#'   nhl_predict_games(
#'     data.frame(game_id = games$game_id, home_team = games$home_team_abbr,
#'                away_team = games$away_team_abbr, neutral_site = FALSE),
#'     subset(ratings, as.Date(as_of_date) == day)
#'   )
#' })
nhl_predict_games <- function(games, ratings, odds = NULL, league = "nhl") {
  .need_columns(games, c("game_id", "home_team", "away_team", "neutral_site"), "games")
  .need_columns(ratings, c("team", "adj_xgf", "adj_xga"), "ratings", "Pass {.fn nhl_team_ratings} output.")
  if (anyDuplicated(ratings$team)) {
    cli::cli_abort(c("{.arg ratings} must have one row per team.",
                     "i" = "Keep one {.field as_of_date} of a ratings history."))
  }
  if (nrow(games) == 0) {
    return(.predictions_empty())
  }
  const <- .prediction_constants(league)
  home <- match(as.character(games$home_team), ratings$team)
  away <- match(as.character(games$away_team), ratings$team)
  side <- ifelse(games$neutral_site %in% TRUE, 0, const$hfa / 2)
  home_goals <- 0.5 * (ratings$adj_xgf[home] + ratings$adj_xga[away]) + side
  away_goals <- 0.5 * (ratings$adj_xgf[away] + ratings$adj_xga[home]) - side
  margin <- home_goals - away_goals
  # shrunk 5-on-5 ratings spread less than real totals and leave out special teams: stretch around the league's mean
  total <- const$avg_total_goals + const$total_scale * (home_goals + away_goals - 2 * const$avg_xgf)
  win <- stats::pnorm(margin / const$margin_sd)
  edge <- rep(NA_real_, nrow(games))
  if (NROW(odds) > 0) {
    .need_columns(odds, c("game_id", "close_puck_line_home"), "odds")
    edge <- margin - as.numeric(odds$close_puck_line_home)[match(.as_num_id(games$game_id), .as_num_id(odds$game_id))]
  }
  reg <- .regulation_outcomes(win, total, const)
  tibble::tibble(
    game_id = .as_int_id(games$game_id), home_team = as.character(games$home_team),
    away_team = as.character(games$away_team), neutral_site = as.logical(games$neutral_site),
    exp_margin = margin, home_win_prob = win, exp_total = total, market_edge = edge,
    home_reg_win_prob = reg$home, reg_tie_prob = reg$tie, away_reg_win_prob = reg$away,
    exp_home_reg_goals = reg$home_goals, exp_away_reg_goals = reg$away_goals
  )
}

#' **NHL expected total goals**
#'
#' @description The `exp_total` of [nhl_predict_games()] alone, a port of
#'   sportsdataverse-py's `nhl_game_total()`.
#'
#' @inheritParams nhl_predict_games
#' @return A tibble, one row per game: `game_id` (integer) and `exp_total`
#'   (double).
#' @seealso [nhl_total_goals_distribution()] for the chance of each total.
#' @export
#' @examplesIf interactive()
#' try({
#'   ratings <- subset(load_nhl_team_ratings(2026), as.Date(as_of_date) == as.Date("2026-01-10"))
#'   nhl_game_total(data.frame(game_id = 1, home_team = "BOS", away_team = "NYR",
#'                             neutral_site = FALSE), ratings)
#' })
nhl_game_total <- function(games, ratings, league = "nhl") {
  nhl_predict_games(games, ratings, league = league)[, c("game_id", "exp_total")]
}

# ---- the 60-minute score model ----
#
# Two independent Poissons with every tied score made `1 + reg_draw_inflation` times as likely. A game level after 60
# minutes ends with one more goal, for the home side as often as it leads among the games that are not level. Scores run
# from 0 to 15 a side; matrices are one row per game.

.MAX_REG_GOALS <- 15L

.poisson_rows <- function(lambda) {
  goals <- 0:.MAX_REG_GOALS
  exp(outer(log(pmax(lambda, 1e-12)), goals) - lambda - rep(lgamma(goals + 1), each = length(lambda)))
}

# The home side's chance to win the game and the expected total, for one pair of 60-minute means per row.
.final_from_means <- function(home, away, inflation) {
  goals <- 0:.MAX_REG_GOALS
  ph <- .poisson_rows(home)
  pa <- .poisson_rows(away)
  below <- function(p) { # P(fewer goals than each column's)
    out <- p
    out[, 1] <- 0
    for (j in seq_len(ncol(p))[-1]) out[, j] <- out[, j - 1] + p[, j - 1]
    out
  }
  ahead <- rowSums(ph * below(pa))
  behind <- rowSums(pa * below(ph))
  tied <- ph * pa
  mass_h <- rowSums(ph)
  mass_a <- rowSums(pa)
  level <- rowSums(tied)
  scored <- as.numeric(ph %*% goals) * mass_a + as.numeric(pa %*% goals) * mass_h +
    2 * inflation * as.numeric(tied %*% goals)
  list(home = ahead / (ahead + behind),
       total = (scored + (1 + inflation) * level) / (mass_h * mass_a + inflation * level))
}

.bisect <- function(f, target, lo, hi) {
  lo <- rep(lo, length(target))
  hi <- rep(hi, length(target))
  for (i in seq_len(50)) {
    mid <- (lo + hi) / 2
    below <- f(mid) < target
    lo <- ifelse(below, mid, lo)
    hi <- ifelse(below, hi, mid)
  }
  (lo + hi) / 2
}

# sdv-py regulation_goal_means(): the pair of 60-minute means whose game has this win chance and this total; NaN where
# no pair does (a total below about 1).
.regulation_means <- function(win, total, inflation) {
  win <- pmin(pmax(win, 1e-6), 1 - 1e-6)
  goals <- pmax(total - 0.25, 0.5)
  for (i in seq_len(8)) { # two one-way searches in turn: they barely move each other
    share <- .bisect(function(s) .final_from_means(goals * s, goals * (1 - s), inflation)$home, win, 1e-4, 1 - 1e-4)
    goals <- .bisect(function(g) .final_from_means(g * share, g * (1 - share), inflation)$total, total, 0.05, 20)
  }
  got <- .final_from_means(goals * share, goals * (1 - share), inflation)
  reached <- abs(got$home - win) < 1e-6 & abs(got$total - total) < 1e-6
  list(home = ifelse(reached, goals * share, NaN), away = ifelse(reached, goals * (1 - share), NaN))
}

# P(home = i, away = j) after 60 minutes: an array [game, home + 1, away + 1].
.regulation_grid <- function(home, away, inflation) {
  size <- .MAX_REG_GOALS + 1L
  ph <- .poisson_rows(home)
  pa <- .poisson_rows(away)
  grid <- array(ph[, rep(seq_len(size), size)] * pa[, rep(seq_len(size), each = size)], c(length(home), size, size))
  for (g in seq_len(size)) grid[, g, g] <- grid[, g, g] * (1 + inflation)
  grid / rowSums(grid)
}

.grid_home_tie <- function(grid) {
  size <- dim(grid)[2]
  flat <- matrix(grid, nrow = dim(grid)[1])
  list(home = as.numeric(flat %*% as.numeric(row(diag(size)) > col(diag(size)))),
       tie = as.numeric(flat %*% as.numeric(diag(size))))
}

.regulation_outcomes <- function(win, total, const) {
  ok <- is.finite(win) & is.finite(total)
  out <- lapply(stats::setNames(nm = c("home", "tie", "away", "home_goals", "away_goals")),
                function(x) rep(NA_real_, length(win)))
  if (!any(ok)) return(out)
  means <- .regulation_means(win[ok], total[ok], const$reg_draw_inflation)
  p <- .grid_home_tie(.regulation_grid(means$home, means$away, const$reg_draw_inflation))
  values <- list(p$home, p$tie, 1 - p$home - p$tie, means$home, means$away)
  for (i in seq_along(out)) out[[i]][ok] <- ifelse(is.nan(values[[i]]), NA_real_, values[[i]])
  out
}

# sdv-py _final_score_grid(): the chance of each final score, one row per game and one column per score (home 0 with
# away 0 to 16, then home 1, ...), and the part of it from games level after 60 minutes.
.final_scores <- function(preds, league) {
  .need_columns(preds, c("game_id", "home_win_prob", "exp_total"), "preds", "Pass {.fn nhl_predict_games} output.",
                call = rlang::caller_env())
  inflation <- .prediction_constants(league)$reg_draw_inflation
  win <- as.numeric(preds$home_win_prob)
  total <- as.numeric(preds$exp_total)
  keep <- which(is.finite(win) & is.finite(total))
  means <- .regulation_means(win[keep], total[keep], inflation)
  reached <- is.finite(means$home)
  keep <- keep[reached]
  n <- length(keep)
  size <- .MAX_REG_GOALS + 2L
  final <- beyond <- matrix(0, n, size * size)
  cell <- function(h, a) h * size + a + 1L
  if (n > 0) {
    reg <- .regulation_grid(means$home[reached], means$away[reached], inflation)
    p <- .grid_home_tie(reg)
    wins_after <- p$home / (1 - p$tie)
    for (h in 0:.MAX_REG_GOALS) {
      for (a in 0:.MAX_REG_GOALS) if (h != a) final[, cell(h, a)] <- reg[, h + 1, a + 1]
      beyond[, cell(h + 1L, h)] <- wins_after * reg[, h + 1, h + 1]
      beyond[, cell(h, h + 1L)] <- (1 - wins_after) * reg[, h + 1, h + 1]
    }
    final <- final + beyond
  }
  list(game_id = .as_int_id(preds$game_id)[keep], final = final, beyond = beyond, size = size)
}

#' **NHL final-score and total-goals chances**
#'
#' @description The most likely final scores of each forecast game, and the
#'   chance of each total. Ports of sportsdataverse-py's
#'   `nhl_score_distribution()` and `nhl_total_goals_distribution()`.
#'
#'   Both come from the 60-minute score model behind [nhl_predict_games()],
#'   where an overtime or shootout win counts one goal, as the NHL scores it.
#'   Over every score, the home side's chance is the game's `home_win_prob` and
#'   the average total its `exp_total`.
#'
#' @param preds [nhl_predict_games()] output, or any frame with `game_id`,
#'   `home_win_prob` and `exp_total`. A game missing either is skipped.
#' @param top_n How many scores to keep for a game, the most likely first.
#' @inheritParams nhl_predict_games
#'
#' @return `nhl_score_distribution()`: a tibble, up to `top_n` rows per game:
#'
#'    |col_name               |type    |description |
#'    |:----------------------|:-------|:-----------|
#'    |game_id                |integer |The game's id. |
#'    |rank                   |integer |1 is the most likely score. |
#'    |home_goals             |integer |Home goals. |
#'    |away_goals             |integer |Away goals. |
#'    |prob                   |double  |Chance of the score. |
#'    |prob_beyond_regulation |double  |The part of it from games tied after 60 minutes. |
#'
#'   `nhl_total_goals_distribution()`: a tibble, one row per game and total from
#'   0 to 32:
#'
#'    |col_name    |type    |description |
#'    |:-----------|:-------|:-----------|
#'    |game_id     |integer |The game's id. |
#'    |total_goals |integer |Both teams' goals. |
#'    |prob        |double  |Chance of the total. |
#'    |prob_over   |double  |Chance of more: the over for a line half a goal higher. |
#'
#' @seealso [load_nhl_score_distribution()] and
#'   [load_nhl_total_goals_distribution()] for the published games.
#' @export
#' @examples
#' preds <- data.frame(game_id = 2025020001, home_win_prob = 0.55, exp_total = 6.2)
#' try(nhl_score_distribution(preds, top_n = 5))
#' try(nhl_total_goals_distribution(preds))
nhl_score_distribution <- function(preds, top_n = 10, league = "nhl") {
  if (!(is.numeric(top_n) && length(top_n) == 1L && !is.na(top_n) && top_n >= 1)) {
    cli::cli_abort("{.arg top_n} must be at least 1.")
  }
  s <- .final_scores(preds, league)
  n <- length(s$game_id)
  k <- as.integer(min(top_n, ncol(s$final)))
  # one column per game; ties keep the score order
  best <- vapply(seq_len(n), function(i) order(-s$final[i, ])[seq_len(k)], integer(k))
  best <- as.integer(best)
  at <- cbind(rep(seq_len(n), each = k), best)
  tibble::tibble(
    game_id = rep(s$game_id, each = k), rank = rep(seq_len(k), n), home_goals = (best - 1L) %/% s$size,
    away_goals = (best - 1L) %% s$size, prob = s$final[at], prob_beyond_regulation = s$beyond[at]
  )
}

#' @rdname nhl_score_distribution
#' @export
nhl_total_goals_distribution <- function(preds, league = "nhl") {
  s <- .final_scores(preds, league)
  n <- length(s$game_id)
  cell <- seq_len(ncol(s$final)) - 1L
  totals <- cell %/% s$size + cell %% s$size
  width <- 2L * s$size - 1L
  probs <- s$final %*% outer(totals, seq_len(width) - 1L, `==`)
  over <- probs
  for (j in seq_len(width)) over[, j] <- pmin(pmax(1 - rowSums(probs[, seq_len(j), drop = FALSE]), 0), 1)
  tibble::tibble(
    game_id = rep(s$game_id, each = width), total_goals = rep(seq_len(width) - 1L, n),
    prob = as.numeric(t(probs)), prob_over = as.numeric(t(over))
  )
}

#' **NHL live win probability**
#'
#' @description The home side's chance to win at every play, from the score, the
#'   time left, the skaters on the ice, a pulled goalie and the pregame chance.
#'   A port of sportsdataverse-py's `nhl_in_game_win_prob()`, and the model
#'   behind [nhl_pbp_game_story()].
#'
#' @param pbp A play-by-play frame shaped like [load_nhl_pbp_full()] output, one
#'   game or several with the same pregame chance: `period`,
#'   `game_seconds_remaining`, `home_score`, `away_score`, `home_skaters`,
#'   `away_skaters`, `home_goalie_in`, `away_goalie_in`, and `period_type` when
#'   it has one.
#' @param pregame_home_prob The home side's chance before the game, above 0 and
#'   below 1: [nhl_predict_games()]'s `home_win_prob`.
#'
#' @details A play with no regulation time left and a side ahead scores 1 or 0.
#'   A shootout reads as tied overtime throughout, so its last play is neither.
#'   The model is read from the `nhl_xg_models` release and cached; without a
#'   connection the copy in the package is used, and a message says so.
#'
#' @return A tibble, one row per play in the order given, with `home_win_prob`
#'   (double; `NaN` where a needed value is missing).
#' @seealso [load_nhl_pbp_full()], whose published `home_win_prob` uses each
#'   season's own pregame number.
#' @export
#' @examplesIf interactive()
#' try({
#'   pbp <- load_nhl_pbp_full(2026)
#'   game <- pbp[pbp$game_id == 2025020006, ]
#'   tail(nhl_in_game_win_prob(game, pregame_home_prob = 0.55))
#' })
nhl_in_game_win_prob <- function(pbp, pregame_home_prob) {
  .need_columns(pbp, c("period", "game_seconds_remaining", "home_score", "away_score", "home_skaters", "away_skaters",
                       "home_goalie_in", "away_goalie_in"), "pbp",
                "Pass a frame shaped like {.fn load_nhl_pbp_full} output.")
  p <- pregame_home_prob
  if (!(is.numeric(p) && length(p) == 1L && !is.na(p) && p > 0 && p < 1)) {
    cli::cli_abort("{.arg pregame_home_prob} must be one probability above 0 and below 1.")
  }
  if (nrow(pbp) == 0) {
    return(tibble::tibble(home_win_prob = double()))
  }
  tibble::tibble(home_win_prob = .nhl_gs_win_prob(as.data.frame(pbp), p, .nhl_gs_wp()))
}
