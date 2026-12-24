test_that("PWHL - Get PWHL Player Box Scores", {
    skip_on_cran()
    skip_pwhl_test()
    x <- pwhl_player_box(game_id = 27)

    expect_type(x, "list")
    expect_true("skaters" %in% names(x))
    expect_true("goalies" %in% names(x))

    # Skater box scores
    skaters <- x$skaters
    expect_s3_class(skaters, "data.frame")
    expect_true(nrow(skaters) > 0)

    skater_cols <- c(
        "player_id",
        "first_name",
        "last_name",
        "position",
        "goals",
        "assists",
        "points",
        "penalty_minutes",
        "plus_minus",
        "shots",
        "hits",
        "blocked_shots",
        "toi",
        "team_id",
        "game_id"
    )
    for (col in skater_cols) {
        expect_true(col %in% names(skaters), info = paste("Missing skater column:", col))
    }

    # Goalie box scores
    goalies <- x$goalies
    expect_s3_class(goalies, "data.frame")
    expect_true(nrow(goalies) > 0)

    goalie_cols <- c(
        "player_id",
        "first_name",
        "last_name",
        "position",
        "toi",
        "shots_against",
        "goals_against",
        "saves",
        "team_id",
        "game_id"
    )
    for (col in goalie_cols) {
        expect_true(col %in% names(goalies), info = paste("Missing goalie column:", col))
    }
})

test_that("PWHL game 164 preserves null backup TOI and the named goalie stats", {
  # HockeyTech statviewfeed gameSummary, regular season 2025, captured by sportsdataverse-py.
  raw <- jsonlite::read_json(test_path("fixtures", "hockeytech", "pwhl_svf_gamesummary_164.json"))
  local_mocked_bindings(.pwhl_api = function(url) raw)
  box <- pwhl_player_box(164)
  g <- box$goalies
  expect_identical(g$player_id, c(211L, 64L, 155L, 228L))
  expect_identical(g$toi, c(NA_character_, "60:00", "58:59", NA_character_))
  expect_equal(g$time_on_ice, c(NA_real_, 60, 59, NA_real_))
  expect_equal(g$shots_against, c(0, 28, 29, 0))
  expect_equal(g$goals_against, c(0, 1, 2, 0))
  expect_equal(g$saves, c(0, 27, 27, 0))
  expect_equal(g$starting, c(0, 1, 1, 0))
  expect_identical(g$team_id, rep(c(raw$homeTeam$info$id, raw$visitingTeam$info$id), each = 2L))
})
