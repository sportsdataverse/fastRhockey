# Parity with sportsdataverse-py's nhl_special_teams_value(), nhl_unit_ratings(), nhl_skater_war(), nhl_goalie_gsax()
# and nhl_skater_rapm() on the seven real games of fixtures/nhl_rapm. The shots carry the xG sportsdataverse-py gave
# them, so these run offline; test-nhl_shot_quality.R checks the scoring itself.

scored_v1 <- function(g) {
  g$pbp$xg <- NULL
  dplyr::left_join(g$pbp, g$xg_v1, by = c("game_id", "event_id"))
}

test_that("special teams, WAR and GSAx match sportsdataverse-py on both shot models", {
  skip_analytics_parity()
  skip_if_not_installed("Matrix")
  g <- analytics_games()
  players <- read_analytics("players")
  calls <- mock_py_shot_quality()
  v1 <- scored_v1(g)
  expect_parity(nhl_special_teams_value(v1, g$shifts, xg_scored = TRUE), read_analytics("special_teams", "v1"))
  expect_parity(nhl_skater_war(v1, g$shifts, xg_scored = TRUE), read_analytics("war", "v1"))
  gsax <- c("player_id", "goalie")
  expect_parity(nhl_goalie_gsax(v1, g$shifts, xg_scored = TRUE), read_analytics("gsax", "v1"), by = gsax)
  expect_equal(calls$n, 0L)
  expect_parity(nhl_special_teams_value(g$pbp, g$shifts, players = players), read_analytics("special_teams", "v2"))
  expect_parity(nhl_skater_war(g$pbp, g$shifts, players = players), read_analytics("war", "v2"))
  expect_parity(nhl_goalie_gsax(g$pbp, players = players), read_analytics("gsax", "v2"), by = gsax)
  expect_parity(nhl_skater_rapm(g$pbp, g$shifts, strength_states = "5v5", players = players),
                read_analytics("rapm_v2"))
  expect_equal(calls$n, 4L)
})

test_that("special-teams shares add up to what the units did", {
  skip_analytics_parity()
  g <- analytics_games()
  v1 <- scored_v1(g)
  stints <- nhl_build_stints(g$shifts, v1[order(v1$event_idx), ])
  men <- .parse_strength(stints$strength_state)
  pp <- which(men$home != men$away & stints$duration > 0)
  home_pp <- men$home[pp] > men$away[pp]
  above <- ifelse(home_pp, stints$xgf_home[pp], stints$xgf_away[pp]) -
    .NHL_IMPACT$v1$league_xg_rate_pp * stints$duration[pp] / 3600
  # a side the chart has nobody on for shares with nobody
  home_on <- lengths(stints$home_ids[pp]) > 0
  away_on <- lengths(stints$away_ids[pp]) > 0
  out <- nhl_special_teams_value(v1, g$shifts, xg_scored = TRUE)
  expect_equal(sum(out$pp_value), sum(above[ifelse(home_pp, home_on, away_on)]))
  expect_equal(sum(out$pk_value), -sum(above[ifelse(home_pp, away_on, home_on)]))
})

test_that("nhl_unit_ratings matches sportsdataverse-py", {
  skip_analytics_parity()
  skip_if_not_installed("Matrix")
  g <- analytics_games()
  players <- read_analytics("players")
  mock_py_shot_quality()
  rate <- function(...) nhl_unit_ratings(g$pbp, g$shifts, ...)
  by <- c("team", "unit_ids")
  expect_parity(rate(min_toi = 2, players = players), read_analytics("units", "line"), by)
  expect_parity(rate("defense_pair", min_toi = 2, players = players), read_analytics("units", "pair"), by)
  expect_parity(rate(min_toi = 2, players = players, strength_states = NULL), read_analytics("units", "line_all"), by)
  expect_parity(rate("defense_pair", min_toi = 8), read_analytics("units", "any_two"), by)
  out <- rate(min_toi = 2, players = players)
  expect_false(is.unsorted(-out$unit_value))
  expect_match(out$unit_players[1], "[a-z]")
})

test_that("a skater the rosters leave out is placed by who they played with", {
  skip_analytics_parity()
  skip_if_not_installed("Matrix")
  g <- analytics_games()
  players <- read_analytics("players")
  left_out <- read_analytics("unlisted")$player_id
  mock_py_shot_quality()
  expect_warning(
    out <- nhl_unit_ratings(g$pbp, g$shifts, min_toi = 2, players = players[!players$player_id %in% left_out, ]),
    "8475172 \\(F\\).*8477346 \\(D\\)"
  )
  expect_parity(out, read_analytics("units", "unlisted"), c("team", "unit_ids"))
})

test_that("the bundled rates are sportsdataverse-py's", {
  skip_analytics_parity()
  py <- jsonlite::fromJSON(analytics_path("impact_constants.json"))
  for (model in c("v1", "v2")) {
    expect_equal(.NHL_IMPACT[[model]], py[[model]][names(.NHL_IMPACT[[model]])])
    expect_equal(.RAPM_GRID, py[[model]]$rapm_lambda_grid)
  }
  expect_equal(eval(formals(nhl_skater_rapm)$lambda_grid), .RAPM_GRID)
})

test_that("the shot model is read off a scored frame, and a wrong one is refused", {
  pbp <- data.frame(xg = 0.1)
  expect_identical(.impact_shot_model(pbp, FALSE, NULL), "v2")
  expect_identical(.impact_shot_model(pbp, TRUE, NULL), "v1")
  expect_identical(.impact_shot_model(transform(pbp, x_on_goal = 0.5), TRUE, NULL), "v2")
  expect_error(nhl_skater_war(pbp, pbp, xg_model = "v3"), "xg_model")
  expect_error(nhl_special_teams_value(data.frame(game_id = 1), pbp, xg_scored = TRUE), "xg")
})

test_that("the goalie the league names on a shot is credited over the chart's", {
  pbp <- data.frame(
    event_type = c("SHOT", "SHOT", "GOAL", "SHOT", "FACEOFF"), period_type = c(rep("REGULAR", 3), "SHOOTOUT", "REGULAR"),
    event_team_abbr = "BOS", home_abbr = "BOS", home_goalie_id = 1L, away_goalie_id = c(NA, 7L, 7L, NA, NA),
    home_goalie = "Home", away_goalie = c(NA, "Chart", "Same", NA, NA), event_goalie_id = c(8L, 8L, 7L, 8L, 8L),
    event_goalie_name = c("Named", "Named", "Other spelling", "Named", "Named")
  )
  out <- .gsax_named_goalies(pbp)
  expect_identical(out$away_goalie_id, c(8L, 8L, 7L, NA, NA))
  expect_identical(out$away_goalie, c("Named", "Named", "Same", NA, NA))
  expect_identical(out$home_goalie_id, pbp$home_goalie_id)
  no_period <- .gsax_named_goalies(pbp[-4, names(pbp) != "period_type"])
  expect_identical(no_period$away_goalie_id, out$away_goalie_id[-4])
})

test_that("ids are read the same as integers, text, factors or integer64", {
  skip_if_not_installed("bit64")
  id <- c(8478402L, NA, 2025020001L)
  for (as in list(as.character, factor, as.double, bit64::as.integer64)) expect_identical(.as_int_id(as(id)), id)
})

test_that("empty input gives the documented empty frames", {
  none <- data.frame()
  expect_named(nhl_special_teams_value(none, none), names(.special_teams_empty()))
  expect_named(nhl_skater_war(none, none), names(.war_empty()))
  expect_named(nhl_unit_ratings(none, none), names(.unit_empty()))
  expect_error(nhl_unit_ratings(none, none, unit_type = "trio"), "unit_type")
  expect_error(nhl_unit_ratings(none, none, players = data.frame(player_id = 1)), "position")
})
