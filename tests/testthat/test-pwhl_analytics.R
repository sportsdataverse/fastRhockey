# PWHL analytics against sportsdataverse-py on eight real games of 2025-26 (fixtures/hockey_tables/README.md).

pwhl_games <- function(games = NULL) {
  d <- list(pbp = read_tables("pwhl_pbp"), shifts = read_tables("pwhl_shifts"), rosters = read_tables("pwhl_rosters"))
  if (!is.null(games)) d[1:2] <- lapply(d[1:2], function(x) x[x$game_id %in% games, ])
  d
}
in_order <- function(d) cbind(row = seq_len(nrow(d)) - 1L, as.data.frame(d))

test_that("the skaters and nets are replayed as sportsdataverse-py does", {
  skip_tables_parity()
  pbp <- pwhl_games()$pbp
  found <- .pwhl_strength(pbp)
  expect_parity(in_order(found$plays[c("skaters_home", "skaters_away", "strength_state")]), read_tables("pwhl_strength"), "row")
  expect_parity(found$timeline, read_tables("pwhl_timeline"), c("game_id", "game_seconds"), exact = FALSE)
  expect_parity(in_order(.pwhl_game_state(pbp)), read_tables("pwhl_state"), "row")
  # a live game's frame has no goalie_out_id, power_play or season id to go by
  bare <- pbp[setdiff(names(pbp), c("goalie_out_id", "power_play", "game_season_id"))]
  same <- .pwhl_strength(bare)$plays$strength_state == found$plays$strength_state
  expect_gt(mean(same, na.rm = TRUE), 0.98)
})

test_that("the shifts become the same line changes", {
  skip_tables_parity()
  d <- pwhl_games()
  tidy <- function(x) {
    ids <- function(v) vapply(strsplit(v, ", "), function(i) paste(sort(as.integer(i)), collapse = ", "), "")
    x$ids_on <- ids(x$ids_on)
    x$ids_off <- ids(x$ids_off)
    x
  }
  expect_parity(tidy(.pwhl_chart(d$shifts, d$pbp)), tidy(read_tables("pwhl_chart")),
                c("game_id", "game_seconds", "team_abbr"), exact = FALSE)
})

test_that("pwhl_shot_xg matches sportsdataverse-py", {
  skip_tables_parity()
  pbp <- pwhl_games()$pbp
  shots <- pwhl_shot_xg(pbp)
  expect_parity(in_order(shots), read_tables("pwhl_xg"), "row", tolerance = 1e-8)
  # scikit-learn's own fit stops short of the exact one: 0.004 at most on these shots
  expect_lt(max(abs(shots$xg - read_tables("pwhl_xg_shipped")$xg)), 0.01)
  model <- pwhl_fit_shot_xg(pbp)
  expect_equal(pwhl_shot_xg(pbp, xg_model = model), shots)
  # a model scores a game it was not fitted on
  one <- pwhl_shot_xg(pbp[pbp$game_id == 260, ], xg_model = model)
  expect_equal(one$xg, shots$xg[shots$game_id == 260])
  # too few shots for a model: the goal rate
  few <- pwhl_shot_xg(pbp[pbp$game_id == 260, ])
  expect_equal(few$xg, rep(mean(few$goal), nrow(few)))
  expect_error(pwhl_shot_xg(pbp, xg_model = "v2"), "pwhl_fit_shot_xg")
  expect_error(pwhl_shot_xg(pbp[setdiff(names(pbp), "home_team_id")]), "home_team_id")
  raw <- pbp
  raw$x_coord <- raw$x_coord * 3 + 300
  raw$shot_distance <- raw$shot_angle <- NULL
  expect_error(pwhl_shot_xg(raw), "raw coordinates")
})

test_that("a shot's distance and angle are worked out where the frame has none", {
  skip_tables_parity()
  pbp <- pwhl_games()$pbp
  bare <- pbp[setdiff(names(pbp), c("shot_distance", "shot_angle"))]
  found <- pwhl_shot_xg(bare)
  expect_parity(in_order(found[c("game_id", "shot_distance", "shot_angle", "xg")]), read_tables("pwhl_xg_bare"), "row",
    tolerance = 1e-8)
})

test_that("the PWHL player ratings match sportsdataverse-py", {
  skip_tables_parity()
  skip_if_not_installed("Matrix")
  d <- pwhl_games()
  model <- pwhl_fit_shot_xg(d$pbp)
  expect_parity(pwhl_goalie_gsax(d$pbp, d$shifts, model), read_tables("pwhl_gsax"), tolerance = 1e-8)
  expect_parity(pwhl_skater_rapm(d$pbp, d$shifts, xg_model = model), read_tables("pwhl_rapm"), tolerance = 1e-7)
  units <- pwhl_unit_ratings(d$pbp, d$shifts, min_toi = 5, players = d$rosters, xg_model = model)
  expect_parity(units, read_tables("pwhl_units"), c("team", "unit_ids"), tolerance = 1e-7)
  expect_parity(pwhl_special_teams_value(d$pbp, d$shifts, model), read_tables("pwhl_special_teams"), tolerance = 1e-8)
  expect_parity(pwhl_skater_war(d$pbp, d$shifts, model), read_tables("pwhl_war"), tolerance = 1e-7)
})

test_that("a missing shift chart gives an empty result and says so", {
  skip_tables_parity()
  d <- pwhl_games(260)
  for (f in list(pwhl_skater_rapm, pwhl_unit_ratings, pwhl_special_teams_value, pwhl_skater_war)) {
    expect_warning(out <- f(d$pbp, d$shifts[0, ]), "too few")
    expect_identical(nrow(out), 0L)
  }
})

test_that("the PWHL shot values match sportsdataverse-py", {
  skip_tables_parity()
  d <- pwhl_games()
  shots <- pwhl_shot_value(d$pbp)
  expect_parity(shots, read_tables("pwhl_shots"), c("game_id", "event_id"), tolerance = 1e-8)
  expect_parity(pwhl_shooting_talent(shots, d$rosters), read_tables("pwhl_talent"), "shooter_id", tolerance = 1e-8)
  arena <- read_tables("pwhl_arena_shots")
  out <- pwhl_arena_adjusted_shots(arena)
  expect_identical(nrow(out), nrow(arena))
  oracle <- read_tables("pwhl_arena") # one row in five
  at <- match(paste(oracle$game_id, oracle$event_id), paste(out$game_id, out$event_id))
  expect_parity(out[at, ], oracle, c("game_id", "event_id"))
  expect_gt(max(abs(out$arena_adjusted_distance - out$distance)), 1)
})

test_that("the PWHL game tables match sportsdataverse-py", {
  skip_tables_parity()
  d <- pwhl_games()
  model <- pwhl_fit_shot_xg(d$pbp)
  few <- pwhl_games(c(260, 269, 341))
  keys <- c("game_id", "player_id", "situation")
  expect_parity(pwhl_skater_games(few$pbp, few$shifts, few$rosters, model), read_tables("pwhl_skaters"), keys, 1e-8)
  expect_parity(pwhl_line_games(few$pbp, few$shifts, few$rosters, model), read_tables("pwhl_lines"),
                c("game_id", "unit_ids"), 1e-8)
  expect_parity(pwhl_team_games(d$pbp, d$shifts, model), read_tables("pwhl_teams"),
                c("game_id", "team_abbr", "situation"), 1e-8)
  expect_parity(pwhl_goalie_games(d$pbp, d$shifts, model), read_tables("pwhl_goalies"), keys, 1e-8)
  expect_parity(pwhl_shot_shift_context(d$pbp, d$shifts, d$rosters, model), read_tables("pwhl_context"),
                c("game_id", "event_id"), 1e-8)
})

test_that("the PWHL functions take games with no plays, no clock or hardly a shift", {
  skip_tables_parity()
  d <- pwhl_games(c(248, 260))
  model <- pwhl_fit_shot_xg(pwhl_games()$pbp)
  tables <- function(pbp, shifts) {
    list(pwhl_skater_games(pbp, shifts, d$rosters, model), pwhl_line_games(pbp, shifts, d$rosters, model),
         pwhl_team_games(pbp, shifts, model), pwhl_goalie_games(pbp, shifts, model),
         pwhl_shot_shift_context(pbp, shifts, d$rosters, model))
  }
  rows <- function(x) vapply(x, nrow, 0L)
  types <- function(x) lapply(x, function(t) vapply(t, function(c) class(c)[1], ""))
  full <- tables(d$pbp, d$shifts)
  none <- tables(d$pbp[0, ], d$shifts[0, ])
  expect_identical(rows(none), rep(0L, 5))
  expect_identical(types(none), types(full))
  expect_identical(nrow(pwhl_goalie_gsax(d$pbp[0, ], d$shifts[0, ], model)), 0L)
  expect_identical(nrow(pwhl_arena_adjusted_shots(d$pbp[0, ])), 0L)
  still <- d$pbp
  still$time_of_period <- NA_character_
  still <- tables(still, d$shifts)
  bare <- tables(d$pbp, d$shifts[0, ])
  expect_identical(types(still), types(full))
  expect_identical(types(bare), types(full))
  # the rows sportsdataverse-py gives
  expect_identical(rows(bare), c(0L, 0L, 20L, 16L, 153L))
  expect_identical(rows(still), c(380L, 71L, 20L, 8L, 0L))
})

test_that("Montreal has one name, however the schedule spells it", {
  skip_tables_parity()
  mock_released_constants()
  pbp <- pwhl_games()$pbp
  schedule <- as.data.frame(read_tables("pwhl_schedule"))
  info <- read_tables("pwhl_info")
  box <- read_tables("pwhl_box")
  bare <- function(frame, columns) { # as the 2023-24 schedule writes it
    frame[columns] <- lapply(frame[columns], function(v) sub("Montr\u00e9al", "Montreal", v, fixed = TRUE))
    frame
  }
  old <- bare(schedule, c("home_team", "away_team"))
  expect_true("Montreal" %in% c(old$home_team, old$away_team))
  now <- pwhl_team_ratings(2026, pbp = pbp, schedule = schedule, game_info = info)
  expect_true("Montr\u00e9al" %in% now$team)
  expect_equal(pwhl_team_ratings(2026, pbp = pbp, schedule = old, game_info = info), now)
  games <- function(s) cbind(s[c("game_id", "home_team", "away_team")], neutral_site = FALSE)
  old_ratings <- bare(now, "team")
  preds <- pwhl_predict_games(games(schedule), now)
  expect_identical(nrow(preds), nrow(schedule))
  expect_false(anyNA(preds$home_win_prob))
  expect_equal(pwhl_predict_games(games(old), old_ratings), preds)
  as_factors <- function(frame, columns) {
    frame[columns] <- lapply(frame[columns], factor)
    frame
  }
  expect_equal(
    pwhl_predict_games(as_factors(games(old), c("home_team", "away_team")), as_factors(old_ratings, "team")), preds
  )
  expect_equal(pwhl_game_total(games(old), now), pwhl_game_total(games(schedule), old_ratings))
  props <- function(s, r) pwhl_player_props(2026, box = box, ratings = r, schedule = s, game_info = info)
  expect_gt(nrow(props(schedule, now)), 0)
  expect_equal(props(old, old_ratings), props(schedule, now))
  local_mocked_bindings(load_pwhl_pbp = function(...) pbp) # without ratings it rates the teams itself
  expect_equal(props(old, NULL), props(schedule, now))
})

test_that("the PWHL ratings and forecasts match sportsdataverse-py", {
  skip_tables_parity()
  mock_released_constants()
  pbp <- pwhl_games()$pbp
  schedule <- read_tables("pwhl_schedule")
  info <- read_tables("pwhl_info")
  oracle <- read_tables("pwhl_ratings")
  case <- function(k) oracle[oracle$case == k, setdiff(names(oracle), "case")]
  now <- pwhl_team_ratings(2026, pbp = pbp, schedule = schedule, game_info = info)
  expect_parity(now, case("all"), "team", 1e-8)
  before <- pwhl_team_ratings(2026, as_of_date = "2026-03-01", pbp = pbp, schedule = schedule, game_info = info)
  expect_parity(before, case("as_of"), "team", 1e-8)
  games <- cbind(schedule[c("game_id", "home_team", "away_team")], neutral_site = FALSE)
  preds <- pwhl_predict_games(games, now)
  expect_parity(preds, read_tables("pwhl_predictions"), "game_id", 1e-8)
  expect_equal(pwhl_game_total(games, now)$exp_total, preds$exp_total)
  props <- pwhl_player_props(2026, box = read_tables("pwhl_box"), ratings = now, schedule = schedule, game_info = info)
  expect_parity(props, read_tables("pwhl_props"), c("game_id", "player_id", "stat"), 1e-8)
  expect_identical(nrow(pwhl_team_ratings(2026, "2025-01-01", pbp = pbp, schedule = schedule, game_info = info)), 0L)
  # games the schedule lists and nobody has played yet are not 0 to 0
  some <- pbp[pbp$game_id != 210, ]
  part <- pwhl_team_ratings(2026, pbp = some, schedule = schedule, game_info = info)
  expect_equal(sum(part$games), sum(now$games) - 2)
  known <- schedule[schedule$game_id != 210, ]
  expect_equal(part, pwhl_team_ratings(2026, pbp = some, schedule = known, game_info = info))
  expect_identical(nrow(pwhl_team_ratings(2026, pbp = pbp, schedule = schedule[0, ], game_info = info)), 0L)
  # each game is read against its own season's ratings
  other <- now
  other$season <- 2025L
  other$adj_xga <- rev(other$adj_xga)
  both <- pwhl_player_props(2026, box = read_tables("pwhl_box"), ratings = rbind(other, now), schedule = schedule,
                            game_info = info)
  expect_equal(both, props)
})

test_that("pwhl_in_game_win_prob matches sportsdataverse-py", {
  skip_tables_parity()
  mock_released_constants()
  pbp <- pwhl_games()$pbp
  games <- split(pbp, factor(pbp$game_id, unique(pbp$game_id)))
  out <- do.call(rbind, lapply(games, pwhl_in_game_win_prob, pregame_home_prob = 0.55))
  expect_parity(in_order(out), read_tables("pwhl_win_prob"), "row")
  expect_identical(nrow(pwhl_in_game_win_prob(pbp[0, ], 0.5)), 0L)
})
