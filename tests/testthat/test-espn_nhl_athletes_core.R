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

# Answer each request and record the URL + query. A URL ending in a name of
# `routes` gets that entry (`list(body = , status = )`); any other URL gets
# `body` with status 200.
mock_core <- function(body = "{}", routes = list(), env = parent.frame()) {
  seen <- new.env()
  seen$urls <- character()
  seen$params <- list()
  testthat::local_mocked_bindings(
    .retry_request = function(url, params = list(), ...) {
      seen$urls <- c(seen$urls, url)
      seen$params[[length(seen$params) + 1L]] <- params
      hit <- Filter(function(k) endsWith(url, k), names(routes))
      ans <- if (length(hit)) routes[[hit[[1]]]] else list(body = body, status = 200L)
      httr2::response(
        status_code = ans$status %||% 200L,
        headers = list(`Content-Type` = "application/json"),
        body = charToRaw(ans$body)
      )
    },
    .package = "fastRhockey",
    .env = env
  )
  seen
}

CORE_NHL <- "https://sports.core.api.espn.com/v2/sports/hockey/leagues/nhl/"

# The resolved ESPN season is cached per league for the session: start each
# test that resolves it from an empty cache, and leave it empty afterwards.
local_empty_season_cache <- function(env = parent.frame()) {
  cache <- fastRhockey:::.espn_season_cache
  rm(list = ls(cache), envir = cache)
  withr::defer(rm(list = ls(cache), envir = cache), envir = env)
}
EMPTY_PAGE <- '{"count":0,"pageIndex":0,"pageSize":25,"pageCount":0,"items":[]}'
read_injury_fixture <- function() {
  paste(readLines(test_path("fixtures", "nhl", "espn_player_injuries_5291946_2027.json"),
                  warn = FALSE), collapse = "\n")
}

test_that("espn_nhl_player_injuries reads the seasoned route (recorded body)", {
  # Live body for athlete 5291946, season 2027 (fixtures/nhl/README.md).
  seen <- mock_core(read_injury_fixture())

  x <- espn_nhl_player_injuries(athlete_id = "5291946", season = 2027)

  expect_identical(seen$urls, paste0(CORE_NHL, "seasons/2027/athletes/5291946/injuries"))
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
  # This report leaves out details.location / details.side: NA, not a dropped column
  expect_true(is.na(x$details_location))
  expect_true(is.na(x$details_side))
  expect_identical(x$count, 1L)
  expect_identical(x$page_count, 1L)
})

test_that("espn_nhl_player_injuries returns an empty frame for count = 0", {
  seen <- mock_core(EMPTY_PAGE)

  x <- suppressMessages(espn_nhl_player_injuries(athlete_id = ATHLETE_ID2, season = 2027))

  expect_identical(seen$urls, paste0(CORE_NHL, "seasons/2027/athletes/3114/injuries"))
  expect_s3_class(x, "data.frame")
  expect_equal(nrow(x), 0L)
})

test_that("espn_nhl_player_injuries resolves season = NULL from ESPN's current season", {
  local_empty_season_cache()
  # leagues/nhl/season answers ESPN's own year, which turns in September,
  # before most_recent_nhl_season() does; 2031 cannot be today's fallback.
  seen <- mock_core(EMPTY_PAGE, routes = list(
    "/leagues/nhl/season" = list(body = '{"year":2031,"startDate":"2030-09-15T07:00Z"}')
  ))

  suppressMessages(espn_nhl_player_injuries(athlete_id = ATHLETE_ID))

  expect_identical(seen$urls, c(
    paste0(CORE_NHL, "season"),
    paste0(CORE_NHL, "seasons/2031/athletes/", ATHLETE_ID, "/injuries")
  ))
})

test_that("espn_mch_player_injuries resolves season = NULL for its own league", {
  local_empty_season_cache()
  seen <- mock_core(EMPTY_PAGE, routes = list(
    "/leagues/mens-college-hockey/season" = list(body = '{"year":2031}')
  ))

  suppressMessages(espn_mch_player_injuries(athlete_id = "A1"))

  expect_match(seen$urls[1], "/leagues/mens-college-hockey/season$")
  expect_match(seen$urls[2], "/leagues/mens-college-hockey/seasons/2031/athletes/A1/injuries$")
})

test_that("season = NULL falls back to most_recent_nhl_season() when the lookup fails", {
  local_empty_season_cache()
  fallback <- paste0(CORE_NHL, "seasons/", most_recent_nhl_season(),
                     "/athletes/", ATHLETE_ID, "/injuries")
  # HTTP error from leagues/nhl/season
  seen <- mock_core(EMPTY_PAGE, routes = list(
    "/leagues/nhl/season" = list(body = '{"error":{"code":500}}', status = 500L)
  ))
  expect_message(espn_nhl_player_injuries(athlete_id = ATHLETE_ID),
                 "Could not read ESPN's current nhl season")
  expect_identical(seen$urls[2], fallback)

  # 200 without a year
  seen <- mock_core(EMPTY_PAGE, routes = list("/leagues/nhl/season" = list(body = "{}")))
  suppressMessages(espn_nhl_player_injuries(athlete_id = ATHLETE_ID))
  expect_identical(seen$urls[2], fallback)
})

test_that("espn_nhl_player_injuries follows an item that is only a $ref", {
  full <- jsonlite::fromJSON(read_injury_fixture(), simplifyVector = FALSE)$items[[1]]
  ref <- full[["$ref"]]
  list_body <- jsonlite::toJSON(
    list(count = 1L, pageIndex = 1L, pageSize = 1000L, pageCount = 1L,
         items = list(list(`$ref` = ref))),
    auto_unbox = TRUE
  )
  seen <- mock_core(list_body, routes = list(
    "/injuries/601978?lang=en&region=us" = list(
      body = as.character(jsonlite::toJSON(full, auto_unbox = TRUE)))
  ))

  x <- espn_nhl_player_injuries(athlete_id = "5291946", season = 2027)

  expect_identical(seen$urls[2], ref)
  expect_equal(nrow(x), 1L)
  expect_identical(x$injury_id, "601978")
  expect_identical(x$status, "Day-To-Day")
  expect_identical(x$details_type, "Illness")
  expect_identical(x$injury_ref, ref)
  expect_identical(x$team_id, "25")
})

test_that("the resolved season is cached per league for the session", {
  local_empty_season_cache()
  seen <- mock_core(EMPTY_PAGE, routes = list(
    "/leagues/nhl/season" = list(body = '{"year":2031}')
  ))

  suppressMessages(espn_nhl_player_injuries(athlete_id = ATHLETE_ID))
  suppressMessages(espn_nhl_player_injuries(athlete_id = ATHLETE_ID2))

  expect_identical(sum(endsWith(seen$urls, "/leagues/nhl/season")), 1L)
  expect_match(seen$urls[3], "/seasons/2031/athletes/3114/injuries$")
})

test_that("a cached season from an earlier day is read again", {
  local_empty_season_cache()
  # cached yesterday, before a rollover: must not be reused today
  assign("nhl", list(year = 2030L, date = Sys.Date() - 1),
         envir = fastRhockey:::.espn_season_cache)
  seen <- mock_core(EMPTY_PAGE, routes = list(
    "/leagues/nhl/season" = list(body = '{"year":2031}')
  ))

  suppressMessages(espn_nhl_player_injuries(athlete_id = ATHLETE_ID))

  expect_identical(seen$urls[1], paste0(CORE_NHL, "season"))
  expect_match(seen$urls[2], "/seasons/2031/athletes/")
  expect_identical(fastRhockey:::.espn_season_cache$nhl,
                   list(year = 2031L, date = Sys.Date()))
})

test_that("a failed season lookup is not cached", {
  local_empty_season_cache()
  seen <- mock_core(EMPTY_PAGE, routes = list(
    "/leagues/nhl/season" = list(body = "{}", status = 503L)
  ))

  suppressMessages(espn_nhl_player_injuries(athlete_id = ATHLETE_ID))
  suppressMessages(espn_nhl_player_injuries(athlete_id = ATHLETE_ID))

  expect_identical(sum(endsWith(seen$urls, "/leagues/nhl/season")), 2L)
})

test_that("espn_nhl_player_injuries rejects a season that is not a 4-digit year", {
  for (bad in list(20262027, "20262027", 27, "2027-28")) {
    seen <- mock_core(EMPTY_PAGE)
    msgs <- character()
    x <- withCallingHandlers(
      espn_nhl_player_injuries(athlete_id = ATHLETE_ID, season = bad),
      message = function(m) {
        msgs <<- c(msgs, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    )
    expect_length(seen$urls, 0L)
    expect_equal(nrow(x), 0L)
    expect_true(any(grepl("ESPN's season end year", msgs)), info = as.character(bad))
  }
})

test_that("a $ref item whose follow fails keeps its row and the other rows", {
  full <- jsonlite::fromJSON(read_injury_fixture(), simplifyVector = FALSE)$items[[1]]
  bad_ref <- paste0("http://sports.core.api.espn.com/v2/sports/hockey/leagues/nhl/",
                    "seasons/2027/athletes/5291946/injuries/1")
  list_body <- jsonlite::toJSON(
    list(count = 2L, pageIndex = 1L, pageSize = 1000L, pageCount = 1L,
         items = list(list(`$ref` = bad_ref), full)),
    auto_unbox = TRUE
  )
  seen <- mock_core(list_body, routes = list(
    "/injuries/1" = list(body = '{"error":{"code":404}}', status = 404L)
  ))

  x <- suppressMessages(espn_nhl_player_injuries(athlete_id = "5291946", season = 2027))

  expect_identical(seen$urls[2], bad_ref)
  expect_equal(nrow(x), 2L)
  expect_identical(x$injury_ref, c(bad_ref, full[["$ref"]]))
  expect_true(is.na(x$status[1]))
  expect_identical(x$status[2], "Day-To-Day")
})

test_that("ESPN - espn_nhl_player_injuries returns a report for a listed injured player", {
  skip_on_cran()
  skip_espn_test()

  # Take a currently injured athlete from the league-wide site-v2 list.
  # espn_nhl_injuries() is not used: its player_id is NA (site-v2 sends the
  # athlete id only inside athlete$links[]$href), so read the same payload.
  raw <- .espn_hockey_request("site_v2", "injuries", league = "nhl",
                              simplifyVector = FALSE)
  hrefs <- unlist(lapply(raw$injuries, function(team) {
    # an entry without links is dropped, not an error
    lapply(team$injuries, function(inj) {
      links <- inj$athlete$links
      if (length(links)) links[[1]]$href else NULL
    })
  }))
  ids <- sub("^.*/id/([0-9]+).*$", "\\1", grep("/id/[0-9]+", hrefs, value = TRUE))
  if (length(ids) == 0) {
    skip("ESPN's league-wide NHL injury list is empty at test time")
  }
  athlete <- ids[[1]]
  Sys.sleep(1)

  x <- espn_nhl_player_injuries(athlete_id = athlete)

  expect_s3_class(x, "fastRhockey_data")
  expect_identical(names(x), INJURY_COLS)
  expect_gte(nrow(x), 1L)
  expect_true(all(x$athlete_id == athlete))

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
