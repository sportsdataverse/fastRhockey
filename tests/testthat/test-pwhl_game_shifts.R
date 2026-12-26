## Offline parse test (no network; uses fixture bundled with the package) --------

test_that("pwhl game shifts offline parse", {
  testthat::skip_on_cran()
  payload <- jsonlite::read_json(
    testthat::test_path("fixtures", "hockeytech", "pwhl_gameshifts_42.json")
  )
  df  <- fastRhockey:::.parse_hockeytech_shifts(payload, game_id = 42)
  toi <- fastRhockey:::hockeytech_player_toi(df)

  expect_true(
    all(c("toi_seconds", "num_shifts") %in% names(toi)) && nrow(toi) > 0,
    label = "toi has required columns and rows"
  )
  expect_s3_class(df, "data.frame")
  expect_true(nrow(df) > 0, label = "shifts data frame is non-empty")

  expected_shift_cols <- c(
    "game_id", "player_id", "first_name", "last_name",
    "jersey_number", "home", "period",
    "start_time", "end_time", "length",
    "start_s", "end_s", "goal_on_shift", "penalty_on_shift"
  )
  expect_true(
    all(expected_shift_cols %in% names(df)),
    label = "all expected shift columns present"
  )
})

test_that("a shift the league never closed stays open", {
  testthat::skip_on_cran()
  read_shifts <- function(file, game_id) {
    payload <- jsonlite::read_json(testthat::test_path("fixtures", "hockeytech", file))
    fastRhockey:::.parse_hockeytech_shifts(payload, game_id = game_id)
  }

  # The league rewrote these six to end at 00:00; its earlier reply left them empty.
  df   <- read_shifts("pwhl_gameshifts_339_trimmed.json", 339)
  open <- df[df$start_s > 0 & is.na(df$end_s), ]
  expect_equal(open$player_id, c(16, 97, 243, 243, 256, 217))
  expect_equal(open$period, c(1L, 1L, 1L, 3L, 3L, 2L))
  expect_equal(open$start_time, c("17:28", "18:31", "18:31", "16:35", "16:35", "12:19"))
  expect_equal(unique(open$end_time), "")
  expect_equal(unique(open$length), "00:00")

  # Goalie 6 played the whole third period and carries a stray second entry;
  # skater 23 has eleven more shifts after the one that "ends" at 00:00.
  df    <- read_shifts("pwhl_gameshifts_4_trimmed.json", 4)
  first <- df[df$period == 3L & df$start_time %in% c("20:00", "19:30"), ]
  expect_equal(first$player_id, c(6, 23))
  expect_equal(first$end_s, c(0L, NA))
})


## Live test (network; skipped on CRAN and when RUN_PWHL_TESTS != "true") -------

test_that("PWHL - pwhl_game_shifts returns expected columns", {
  skip_on_cran()
  skip_pwhl_test()

  x <- pwhl_game_shifts(game_id = 42)

  if (!is.data.frame(x) || nrow(x) == 0) {
    skip("No rows returned from pwhl_game_shifts at test time")
  }

  expected_cols <- c(
    "game_id", "player_id", "first_name", "last_name",
    "jersey_number", "home", "period",
    "start_time", "end_time", "length",
    "start_s", "end_s", "goal_on_shift", "penalty_on_shift"
  )
  expect_true(
    all(expected_cols %in% names(x)),
    label = "all expected columns present in live result"
  )
  expect_s3_class(x, "data.frame")
})
