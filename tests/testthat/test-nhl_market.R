# Parity with sportsdataverse-py's team ratings, game predictions, live win probability, player props and goalie saves
# on real 2025-26 games from opening night to 2025-11-30 (fixtures/nhl_analytics/README.md).

test_that("nhl_team_ratings matches sportsdataverse-py", {
  skip_analytics_parity()
  mock_released_constants()
  pbp <- read_analytics("ratings_pbp")
  schedule <- read_analytics("schedule")
  expect_parity(nhl_team_ratings(2026, pbp = pbp, schedule = schedule), read_analytics("team_ratings", "all"), "team")
  expect_parity(nhl_team_ratings(2026, "2025-11-15", pbp, schedule), read_analytics("team_ratings", "as_of"), "team")
  expect_equal(nrow(nhl_team_ratings(2026, "2025-10-07", pbp, schedule)), 0)
  expect_error(nhl_team_ratings(2026, "soon", pbp, schedule), "as_of_date")
})

test_that("nhl_team_ratings_history matches sportsdataverse-py", {
  skip_analytics_parity()
  mock_released_constants()
  pbp <- read_analytics("ratings_pbp")
  schedule <- read_analytics("schedule")
  days <- c("2025-12-01", "2025-10-07", "2025-10-20", "2025-11-15")
  out <- nhl_team_ratings_history(2026, days, pbp, schedule)
  expect_parity(out, read_analytics("ratings_history"), c("as_of_date", "team"))
  all <- nhl_team_ratings_history(2026, pbp = pbp, schedule = schedule)
  dates <- read_analytics("ratings_dates")
  expect_identical(sort(unique(all$as_of_date)), dates$as_of_date)
  expect_equal(as.integer(table(all$as_of_date)), dates$len)
})

rated_games <- function() {
  g <- read_analytics("schedule")
  g <- g[g$game_type == "R" & g$game_date >= "2025-11-15" & g$game_date <= "2025-11-17", ]
  g <- g[order(g$game_id), ]
  data.frame(game_id = g$game_id, home_team = g$home_team_abbr, away_team = g$away_team_abbr, neutral_site = FALSE)
}

test_that("nhl_predict_games and nhl_game_total match sportsdataverse-py", {
  skip_analytics_parity()
  mock_released_constants()
  games <- rated_games()
  ratings <- read_analytics("team_ratings", "as_of")
  neutral <- transform(games, neutral_site = TRUE)
  fewer <- ratings[ratings$team != games$home_team[1], ]
  expect_parity(nhl_predict_games(games, ratings), read_analytics("predictions", "nhl"), "game_id")
  expect_parity(nhl_predict_games(neutral, ratings), read_analytics("predictions", "neutral"), "game_id")
  expect_parity(nhl_predict_games(games, fewer), read_analytics("predictions", "unrated"), "game_id")
  expect_parity(nhl_predict_games(games, ratings, league = "pwhl"), read_analytics("predictions", "pwhl_constants"),
                "game_id")
  expect_identical(nhl_game_total(games, ratings), nhl_predict_games(games, ratings)[c("game_id", "exp_total")])
  p <- nhl_predict_games(games, ratings, odds = data.frame(game_id = games$game_id[2:3], close_puck_line_home = -1.5))
  expect_equal(p$market_edge[2:3], p$exp_margin[2:3] + 1.5)
  expect_true(all(is.na(p$market_edge[-(2:3)])))
  expect_error(nhl_predict_games(games, rbind(ratings, ratings)), "one row per team")
  expect_error(nhl_predict_games(games, ratings, league = "ahl"), "league")
  expect_named(nhl_predict_games(games[0, ], ratings), names(p))
})

test_that("the score and total distributions match sportsdataverse-py", {
  skip_analytics_parity()
  mock_released_constants()
  preds <- read_analytics("predictions", "nhl")
  scores <- nhl_score_distribution(preds, top_n = 12)
  expect_parity(scores, read_analytics("score_distribution"), c("game_id", "rank"))
  totals <- nhl_total_goals_distribution(preds)
  expect_parity(totals, read_analytics("total_distribution"), c("game_id", "total_goals"))
  # every score together is the forecast it came from
  all <- nhl_score_distribution(preds, top_n = 1000)
  expect_identical(nhl_score_distribution(preds, top_n = Inf), all)
  home <- all$home_goals > all$away_goals
  expect_equal(as.numeric(tapply(all$prob * home, all$game_id, sum)), preds$home_win_prob, tolerance = 1e-6)
  expect_equal(as.numeric(tapply(totals$prob * totals$total_goals, totals$game_id, sum)), preds$exp_total,
               tolerance = 1e-6)
  preds$exp_total[1] <- NA
  preds$exp_total[2] <- 0.2 # no pair of means reaches it
  expect_identical(unique(nhl_total_goals_distribution(preds)$game_id), preds$game_id[-(1:2)])
  expect_equal(nrow(nhl_score_distribution(preds[1:2, ])), 0)
  expect_equal(nrow(nhl_total_goals_distribution(preds[0, ])), 0)
  expect_error(nhl_score_distribution(preds, top_n = 0), "top_n")
})

test_that("nhl_in_game_win_prob matches sportsdataverse-py on a shootout and an overtime game", {
  skip_analytics_parity()
  mock_released_constants()
  pbp <- analytics_games()$pbp
  for (g in list(c(2025020006, 0.55), c(2025020008, 0.42))) {
    out <- nhl_in_game_win_prob(pbp[pbp$game_id == g[1], ], g[2])
    oracle <- read_analytics("win_prob", paste(g, collapse = "_"))
    expect_equal(out$home_win_prob, oracle$home_win_prob, tolerance = 1e-9)
  }
  expect_error(nhl_in_game_win_prob(pbp, 1), "pregame_home_prob")
  expect_equal(nrow(nhl_in_game_win_prob(pbp[0, ], 0.5)), 0)
})

test_that("nhl_player_props matches sportsdataverse-py", {
  skip_analytics_parity()
  mock_released_constants()
  box <- read_analytics("skater_box")
  ratings <- read_analytics("team_ratings", "as_of")
  by <- c("stat", "player_id", "game_id")
  oracle <- read_analytics("player_props", "all")
  oracle[c("p_over", "line")] <- NA_real_
  expect_parity(nhl_player_props(2026, box = box, ratings = ratings), oracle, by)
  # ratings of two seasons: each game reads its own, though the box scores write both years
  other <- ratings
  other$season <- ratings$season - 1L
  other$adj_xga <- rev(ratings$adj_xga) + 1
  expect_parity(nhl_player_props(2026, box = box, ratings = rbind(other, ratings)), oracle, by)
  oracle <- read_analytics("player_props", "as_of")
  oracle[c("p_over", "line")] <- NA_real_
  out <- nhl_player_props(2026, "2025-10-20", stats = "points", box = box, ratings = ratings)
  expect_parity(out, oracle, by)
  # a later game never changes an earlier projection
  early <- nhl_player_props(2026, box = box[box$game_date < "2025-10-20", ], stats = "points", ratings = ratings)
  expect_equal(early, out)
  expect_error(nhl_player_props(2026, stats = "hits", box = box), "stats")
  expect_named(nhl_player_props(2026, box = box[0, ]), names(out))
})

test_that("nhl_goalie_saves matches sportsdataverse-py", {
  skip_analytics_parity()
  mock_released_constants()
  box <- read_analytics("goalie_box")
  starters <- read_analytics("starters")
  by <- c("game_id", "team")
  expect_parity(nhl_goalie_saves(2026, box = box), read_analytics("goalie_saves", "box"), by)
  expect_parity(nhl_goalie_saves(2026, coverage = 0.95, box = box), read_analytics("goalie_saves", "wide"), by)
  out <- nhl_goalie_saves(2026, starters = starters, box = box)
  expect_parity(out, read_analytics("goalie_saves", "starters"), by)
  # a game's own result never reaches its projection
  now <- nhl_goalie_saves(2026, box = box)
  now <- now[match(paste(out$game_id, out$team), paste(now$game_id, now$team)), ]
  expect_equal(out$exp_saves, now$exp_saves)
  expect_error(nhl_goalie_saves(2026, starters = starters[1, ], box = box), "both teams")
  expect_error(nhl_goalie_saves(2026, coverage = 1, box = box), "coverage")
  expect_named(nhl_goalie_saves(2026, starters = starters[0, ], box = box), names(out))
})

test_that("games keep their rows before anybody is rated", {
  skip_analytics_parity()
  mock_released_constants()
  ratings <- read_analytics("team_ratings", "as_of")
  games <- data.frame(game_id = 2025020001:2025020002, home_team = ratings$team[1:2], away_team = ratings$team[3:4],
                      neutral_site = FALSE)
  out <- nhl_predict_games(games, ratings[0, ])
  expect_identical(out$game_id, games$game_id)
  expect_true(all(is.na(out$home_win_prob) & is.na(out$exp_total) & is.na(out$home_reg_win_prob)))
  expect_identical(nhl_game_total(games, ratings[0, ])$game_id, games$game_id)
  expect_identical(nrow(nhl_predict_games(games[0, ], ratings)), 0L)
})

test_that("pooled ratings carry the first season asked for, whatever order the schedule is in", {
  skip_analytics_parity()
  mock_released_constants()
  pbp <- read_analytics("ratings_pbp")
  schedule <- read_analytics("schedule")
  # the same games again as the season before, listed after it
  last <- schedule
  last$game_id <- last$game_id - 1000000L
  last$season <- last$season - 1L
  before <- pbp
  before$game_id <- before$game_id - 1000000L
  out <- nhl_team_ratings(c(2025, 2026), pbp = rbind(pbp, before), schedule = rbind(schedule, last))
  expect_identical(unique(out$season), 2025L)
})

test_that("goalies named as starters are projected before anyone has played", {
  skip_analytics_parity()
  mock_released_constants()
  box <- read_analytics("goalie_box")
  starters <- read_analytics("starters")
  out <- nhl_goalie_saves(2026, starters = starters, box = box[0, ])
  expect_identical(nrow(out), nrow(starters))
  expect_false(anyNA(out$exp_saves))
  expect_identical(nrow(nhl_goalie_saves(2026, box = box[0, ])), 0L)
})
