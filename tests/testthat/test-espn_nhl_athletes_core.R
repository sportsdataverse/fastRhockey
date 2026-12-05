# Tests for ESPN NHL core-v2 athlete-detail wrappers (Tier 4).
#
# Athlete IDs used:
#   "4024820" = Patrik Laine (active skater with position/team/statistics)
#   "3114"    = Sidney Crosby (veteran with 16 awards)
#
# Live verification (2026-06-08):
#   player_core          -> OK  (1 row)
#   player_statistics    -> OK  (1 wide row, 70+ stat columns)
#   player_statisticslog -> OK  (10 rows for Laine)
#   player_eventlog      -> OK  (25 rows per page for Laine; 71 total events)
#   player_contracts     -> count=0 / graceful empty
#   player_awards        -> OK for Crosby (16 rows); empty for Laine
#   player_records       -> count=0 / graceful empty
#   player_seasons       -> HTTP 404 / graceful empty
#   player_injuries      -> seasons/{s}/athletes/{id}/injuries (2026-12-04:
#                           1 record for 5291946 in 2027; unseasoned route 404)
#   player_vs_player     -> HTTP 404 / graceful empty
#   player_notes         -> HTTP 404 / graceful empty
#   athletes_index       -> OK  (paginated, 1197 active athletes)

ATHLETE_ID  <- "4024820"  # Patrik Laine
ATHLETE_ID2 <- "3114"     # Sidney Crosby


# ---------------------------------------------------------------------------
# 1. Player Core
# ---------------------------------------------------------------------------
test_that("ESPN - espn_nhl_player_core returns 1-row tibble with identity", {
  skip_on_cran()
  skip_espn_test()

  x <- espn_nhl_player_core(athlete_id = ATHLETE_ID)

  if (!is.data.frame(x) || nrow(x) == 0) {
    skip("No rows returned from espn_nhl_player_core at test time")
  }

  key_cols <- c(
    "athlete_id", "first_name", "last_name", "full_name",
    "active", "athlete_ref"
  )
  expect_in(sort(key_cols), sort(colnames(x)))
  expect_s3_class(x, "data.frame")
  expect_equal(nrow(x), 1L)
  expect_equal(x$athlete_id, ATHLETE_ID)
  expect_true(is.logical(x$active))

  Sys.sleep(1)
})


# ---------------------------------------------------------------------------
# 2. Player Statistics
# ---------------------------------------------------------------------------
test_that("ESPN - espn_nhl_player_statistics returns wide 1-row tibble", {
  skip_on_cran()
  skip_espn_test()

  x <- espn_nhl_player_statistics(athlete_id = ATHLETE_ID)

  if (!is.data.frame(x) || nrow(x) == 0) {
    skip("No rows returned from espn_nhl_player_statistics at test time")
  }

  key_cols <- c("athlete_id", "split_id", "split_name", "split_type")
  expect_in(sort(key_cols), sort(colnames(x)))
  expect_s3_class(x, "data.frame")
  expect_equal(nrow(x), 1L)
  expect_equal(x$athlete_id, ATHLETE_ID)
  # Should have many stat columns flattened
  expect_true(ncol(x) > 10L)

  Sys.sleep(1)
})


# ---------------------------------------------------------------------------
# 3. Player Statisticslog
# ---------------------------------------------------------------------------
test_that("ESPN - espn_nhl_player_statisticslog returns season-by-season log", {
  skip_on_cran()
  skip_espn_test()

  x <- espn_nhl_player_statisticslog(athlete_id = ATHLETE_ID)

  if (!is.data.frame(x) || nrow(x) == 0) {
    skip("No rows returned from espn_nhl_player_statisticslog at test time")
  }

  key_cols <- c("athlete_id", "season", "season_ref", "total_stats_ref")
  expect_in(sort(key_cols), sort(colnames(x)))
  expect_s3_class(x, "data.frame")
  expect_true(nrow(x) >= 1L)
  expect_true(all(x$athlete_id == ATHLETE_ID))
  expect_true(is.integer(x$season))
  # Should cover multiple seasons
  expect_true(nrow(x) >= 5L)

  Sys.sleep(1)
})


# ---------------------------------------------------------------------------
# 4. Player Eventlog
# ---------------------------------------------------------------------------
test_that("ESPN - espn_nhl_player_eventlog returns one row per event", {
  skip_on_cran()
  skip_espn_test()

  x <- espn_nhl_player_eventlog(athlete_id = ATHLETE_ID)

  if (!is.data.frame(x) || nrow(x) == 0) {
    skip("No rows returned from espn_nhl_player_eventlog at test time")
  }

  key_cols <- c(
    "athlete_id", "event_id", "team_id", "played",
    "event_ref", "statistics_ref", "count"
  )
  expect_in(sort(key_cols), sort(colnames(x)))
  expect_s3_class(x, "data.frame")
  expect_true(nrow(x) >= 1L)
  expect_true(all(x$athlete_id == ATHLETE_ID))
  expect_true(is.logical(x$played))
  expect_true(is.character(x$event_id))

  Sys.sleep(1)
})


# ---------------------------------------------------------------------------
# 5. Player Contracts (count=0 for NHL)
# ---------------------------------------------------------------------------
test_that("ESPN - espn_nhl_player_contracts returns graceful empty for NHL", {
  skip_on_cran()
  skip_espn_test()

  # Should not error; should return empty data.frame
  x <- suppressWarnings(
    espn_nhl_player_contracts(athlete_id = ATHLETE_ID)
  )

  expect_s3_class(x, "data.frame")
  # count=0 path returns empty
  expect_equal(nrow(x), 0L)

  Sys.sleep(1)
})


# ---------------------------------------------------------------------------
# 6. Player Awards
# ---------------------------------------------------------------------------
test_that("ESPN - espn_nhl_player_awards returns award rows for decorated player", {
  skip_on_cran()
  skip_espn_test()

  # Crosby has 16 awards
  x <- espn_nhl_player_awards(athlete_id = ATHLETE_ID2)

  if (!is.data.frame(x) || nrow(x) == 0) {
    skip("No awards returned for Crosby at test time")
  }

  key_cols <- c("ref", "award_id", "athlete_id", "count")
  expect_in(sort(key_cols), sort(colnames(x)))
  expect_s3_class(x, "data.frame")
  expect_true(nrow(x) >= 1L)
  expect_true(all(x$athlete_id == ATHLETE_ID2))
  expect_true(x$count[1] >= 1L)

  Sys.sleep(1)
})

test_that("ESPN - espn_nhl_player_awards returns graceful empty for player without awards", {
  skip_on_cran()
  skip_espn_test()

  # Laine has count=0
  x <- suppressWarnings(
    espn_nhl_player_awards(athlete_id = ATHLETE_ID)
  )

  expect_s3_class(x, "data.frame")
  expect_equal(nrow(x), 0L)

  Sys.sleep(1)
})


# ---------------------------------------------------------------------------
# 7. Player Records (count=0 for NHL)
# ---------------------------------------------------------------------------
test_that("ESPN - espn_nhl_player_records returns graceful empty for NHL", {
  skip_on_cran()
  skip_espn_test()

  x <- suppressWarnings(
    espn_nhl_player_records(athlete_id = ATHLETE_ID)
  )

  expect_s3_class(x, "data.frame")
  expect_equal(nrow(x), 0L)

  Sys.sleep(1)
})


# ---------------------------------------------------------------------------
# 8. Player Seasons (HTTP 404 for NHL)
# ---------------------------------------------------------------------------
test_that("ESPN - espn_nhl_player_seasons returns graceful empty for NHL", {
  skip_on_cran()
  skip_espn_test()

  x <- suppressWarnings(
    espn_nhl_player_seasons(athlete_id = ATHLETE_ID)
  )

  expect_s3_class(x, "data.frame")
  expect_equal(nrow(x), 0L)

  Sys.sleep(1)
})


# ---------------------------------------------------------------------------
# 9. Player Injuries (seasons/{season}/athletes/{id}/injuries)
# ---------------------------------------------------------------------------
INJURY_COLS <- c(
  "injury_id", "athlete_id", "season", "status", "date", "short_comment",
  "long_comment", "type_id", "type_name", "type_description",
  "type_abbreviation", "details_type", "details_location", "details_detail",
  "details_side", "details_return_date", "details_fantasy_status_description",
  "details_fantasy_status_abbreviation", "source_id", "source_description",
  "source_state", "team_id", "injury_ref", "athlete_ref", "team_ref",
  "count", "page_count"
)

# Answer every request with `body` and record the URL + query.
mock_core <- function(body, env = parent.frame()) {
  seen <- new.env()
  seen$urls <- character()
  seen$params <- list()
  testthat::local_mocked_bindings(
    .retry_request = function(url, params = list(), ...) {
      seen$urls <- c(seen$urls, url)
      seen$params[[length(seen$params) + 1L]] <- params
      httr2::response(
        status_code = 200L,
        headers = list(`Content-Type` = "application/json"),
        body = charToRaw(body)
      )
    },
    .package = "fastRhockey",
    .env = env
  )
  seen
}

test_that("espn_nhl_player_injuries reads the seasoned route (recorded body)", {
  # Live body for athlete 5291946, season 2027 (fixtures/nhl/README.md).
  body <- paste(readLines(test_path("fixtures", "nhl",
                                    "espn_player_injuries_5291946_2027.json"),
                          warn = FALSE), collapse = "\n")
  seen <- mock_core(body)

  x <- espn_nhl_player_injuries(athlete_id = "5291946", season = 2027)

  expect_identical(
    seen$urls[1],
    paste0("https://sports.core.api.espn.com/v2/sports/hockey/leagues/nhl/",
           "seasons/2027/athletes/5291946/injuries")
  )
  expect_identical(seen$params[[1]], list(limit = 1000L))
  expect_s3_class(x, "fastRhockey_data")
  expect_identical(names(x), INJURY_COLS)
  expect_equal(nrow(x), 1L)
  expect_identical(x$injury_id, "601978")
  expect_identical(x$athlete_id, "5291946")
  expect_identical(x$season, 2027L)
  expect_identical(x$status, "Day-To-Day")
  expect_identical(x$type_abbreviation, "DD")
  expect_identical(x$details_type, "Illness")
  expect_identical(x$details_return_date, "2026-12-04")
  expect_identical(x$team_id, "25")
  # NHL leaves out details.location / details.side: NA, not a dropped column
  expect_true(is.na(x$details_location))
  expect_true(is.na(x$details_side))
  expect_identical(x$count, 1L)
  expect_identical(x$page_count, 1L)
})

test_that("espn_nhl_player_injuries returns an empty frame for count = 0", {
  seen <- mock_core('{"count":0,"pageIndex":0,"pageSize":25,"pageCount":0,"items":[]}')

  x <- suppressMessages(espn_nhl_player_injuries(athlete_id = ATHLETE_ID2, season = 2027))

  expect_match(seen$urls[1], "/leagues/nhl/seasons/2027/athletes/3114/injuries$")
  expect_s3_class(x, "data.frame")
  expect_equal(nrow(x), 0L)
})

test_that("espn_nhl_player_injuries defaults season to most_recent_nhl_season()", {
  seen <- mock_core('{"count":0,"items":[]}')

  suppressMessages(espn_nhl_player_injuries(athlete_id = ATHLETE_ID))

  expect_match(
    seen$urls[1],
    paste0("/leagues/nhl/seasons/", most_recent_nhl_season(),
           "/athletes/", ATHLETE_ID, "/injuries$")
  )
})

test_that("ESPN - espn_nhl_player_injuries returns injury rows live", {
  skip_on_cran()
  skip_espn_test()

  # 5291946 had a day-to-day record in season 2027 when this was written
  # (2026-12-04); the test skips if ESPN no longer serves it.
  x <- espn_nhl_player_injuries(athlete_id = "5291946", season = 2027)

  if (!is.data.frame(x) || nrow(x) == 0) {
    skip("No injury rows returned from espn_nhl_player_injuries at test time")
  }

  expect_s3_class(x, "fastRhockey_data")
  expect_identical(names(x), INJURY_COLS)
  expect_true(all(x$athlete_id == "5291946"))
  expect_true(all(x$season == 2027L))

  Sys.sleep(1)
})


# ---------------------------------------------------------------------------
# 10. Player vs Player (HTTP 404 for NHL)
# ---------------------------------------------------------------------------
test_that("ESPN - espn_nhl_player_vs_player returns graceful empty for NHL", {
  skip_on_cran()
  skip_espn_test()

  x <- suppressWarnings(
    espn_nhl_player_vs_player(athlete_id = ATHLETE_ID, opponent_id = ATHLETE_ID2)
  )

  expect_s3_class(x, "data.frame")
  expect_equal(nrow(x), 0L)

  Sys.sleep(1)
})


# ---------------------------------------------------------------------------
# 11. Player Notes (HTTP 404 for NHL)
# ---------------------------------------------------------------------------
test_that("ESPN - espn_nhl_player_notes returns graceful empty for NHL", {
  skip_on_cran()
  skip_espn_test()

  x <- suppressWarnings(
    espn_nhl_player_notes(athlete_id = ATHLETE_ID)
  )

  expect_s3_class(x, "data.frame")
  expect_equal(nrow(x), 0L)

  Sys.sleep(1)
})


# ---------------------------------------------------------------------------
# 12. Athletes Index
# ---------------------------------------------------------------------------
test_that("ESPN - espn_nhl_athletes_index returns paginated athlete rows", {
  skip_on_cran()
  skip_espn_test()

  x <- espn_nhl_athletes_index(active = TRUE, limit = 10, page = 1)

  if (!is.data.frame(x) || nrow(x) == 0) {
    skip("No rows returned from espn_nhl_athletes_index at test time")
  }

  key_cols <- c("ref", "athlete_id", "active", "page", "count", "page_count")
  expect_in(sort(key_cols), sort(colnames(x)))
  expect_s3_class(x, "data.frame")
  expect_equal(nrow(x), 10L)
  expect_true(all(x$active == TRUE))
  expect_true(all(x$page == 1L))
  expect_true(x$count[1] >= 100L)
  expect_true(x$page_count[1] >= 10L)
  expect_true(is.character(x$athlete_id))

  Sys.sleep(1)
})
