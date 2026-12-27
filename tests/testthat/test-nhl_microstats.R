# Parity with sportsdataverse-py's microstat values on 60 real 2023-24 games and its converter on one raw payload
# (fixtures/nhl_analytics/README.md). sportsdataverse-py's ids are text; here they are integers.

int_ids <- function(d) {
  for (col in grep("_id$", names(d), value = TRUE)) d[[col]] <- as.integer(d[[col]])
  d
}

microstat_games <- function() int_ids(read_analytics("microstat_games"))

test_that("nhl_web_pbp_to_microstat matches sportsdataverse-py", {
  skip_analytics_parity()
  text <- paste(readLines(analytics_path("web_pbp_2023020001.json"), warn = FALSE, encoding = "UTF-8"), collapse = "")
  payload <- jsonlite::fromJSON(text)
  oracle <- int_ids(read_analytics("microstat_pbp"))
  out <- nhl_web_pbp_to_microstat(payload)
  expect_parity(out, oracle, by = "event_idx")
  expect_identical(nhl_web_pbp_to_microstat(jsonlite::fromJSON(text, simplifyVector = FALSE)), out)
  expect_equal(nrow(nhl_web_pbp_to_microstat(list(payload, payload))), 2 * nrow(out))
  expect_identical(nhl_web_pbp_to_microstat(list(`2023020001` = payload)), out) # a list named by game
  payload$gameState <- "LIVE"
  expect_error(nhl_web_pbp_to_microstat(payload), "not final")
  expect_identical(nhl_web_pbp_to_microstat(payload, require_final = FALSE), out)
  expect_named(nhl_web_pbp_to_microstat(list()), names(out))
})

test_that("nhl_microstat_pbp requests each game and gives all of them or none", {
  skip_analytics_parity()
  body <- readBin(analytics_path("web_pbp_2023020001.json"), "raw", 1e6)
  urls <- character()
  answer <- function(req) {
    urls <<- c(urls, req$url)
    httr2::response(status_code = if (grepl("2023020009", req$url)) 404L else 200L, url = req$url,
                    headers = list(`Content-Type` = "application/json"), body = body)
  }
  httr2::with_mocked_responses(answer, {
    out <- nhl_microstat_pbp(c(2023020001, 2023020002), sleep_seconds = 0)
    expect_message(none <- nhl_microstat_pbp(c(2023020001, 2023020009), sleep_seconds = 0), "404")
  })
  expect_equal(nrow(out), 656)
  expect_match(urls[1], "gamecenter/2023020001/play-by-play$")
  expect_null(none)
  expect_error(nhl_microstat_pbp(integer()), "game_ids")
})

test_that("nhl_penalty_value matches sportsdataverse-py", {
  skip_analytics_parity()
  mock_released_constants()
  expect_parity(nhl_penalty_value(microstat_games()), int_ids(read_analytics("penalty_value")))
})

test_that("nhl_zone_transitions matches sportsdataverse-py, less its row for no player", {
  skip_analytics_parity()
  mock_released_constants()
  pbp <- microstat_games()
  events <- .zone_events(pbp, 4)
  expect_parity(events, int_ids(read_analytics("zone_events")), by = c("game_id", "event_idx"))
  oracle <- int_ids(read_analytics("zone_transitions"))
  expect_true(anyNA(oracle$player_id))
  expect_parity(nhl_zone_transitions(pbp), oracle[!is.na(oracle$player_id), ])
})

test_that("tagged entries replace the guess", {
  skip_analytics_parity()
  mock_released_constants()
  pbp <- microstat_games()
  events <- .zone_events(pbp, 4)
  events <- events[events$transition_type == "entry" & !is.na(events$player_id), ]
  flipped <- transform(as.data.frame(events), controlled = !controlled)
  a <- nhl_zone_transitions(pbp)
  b <- nhl_zone_transitions(pbp, tags = flipped)
  b <- b[match(a$player_id, b$player_id), ]
  expect_identical(b$controlled_entries, a$dump_entries)
  expect_identical(b$dump_entries, a$controlled_entries)
})

test_that("faceoff value and expected assists match sportsdataverse-py's model solved exactly", {
  skip_analytics_parity()
  mock_released_constants()
  pbp <- microstat_games()
  faceoffs <- nhl_faceoff_value(pbp)
  assists <- nhl_expected_assists(pbp)
  expect_parity(faceoffs, int_ids(read_analytics("faceoff_value", "exact")), tolerance = 1e-8)
  expect_parity(assists, int_ids(read_analytics("expected_assists", "exact")), tolerance = 1e-8)
  # as shipped, scikit-learn stops a little short of the solution: up to 0.012 of a faceoff's value and 0.023 of an assist
  expect_parity(faceoffs, int_ids(read_analytics("faceoff_value", "shipped")), tolerance = 0.025)
  expect_parity(assists, int_ids(read_analytics("expected_assists", "shipped")), tolerance = 0.025)
})

test_that("nhl_edge_skating_value matches sportsdataverse-py", {
  skip_analytics_parity()
  mock_released_constants()
  d <- read_analytics("edge_detail")
  for (method in c("zscore", "percentile")) {
    for (zone in c(FALSE, TRUE)) {
      oracle <- int_ids(read_analytics("edge_value", paste0(method, if (zone) "_zone")))
      if (!zone) oracle$oz_dz_time_balance <- NULL
      # sportsdataverse-py lets the last bit of a sum order two skaters who tie; they go in the order given here
      tied <- duplicated(round(oracle$skating_value, 12)) | duplicated(round(oracle$skating_value, 12), fromLast = TRUE)
      ranks <- as.integer(rank(-round(oracle$skating_value, 12), ties.method = "first"))
      expect_identical(ranks[!tied], oracle$skating_value_rank[!tied])
      oracle$skating_value_rank <- ranks
      expect_parity(nhl_edge_skating_value(d, method = method, include_zone_balance = zone), oracle, tolerance = 1e-9)
    }
  }
})

test_that("frames without the plays give the documented empty frames", {
  skip_analytics_parity()
  mock_released_constants()
  none <- .microstat_empty()
  expect_equal(nrow(nhl_faceoff_value(none)), 0)
  expect_equal(nrow(nhl_penalty_value(none)), 0)
  expect_equal(nrow(nhl_expected_assists(none)), 0)
  expect_equal(nrow(nhl_zone_transitions(none)), 0)
  pbp <- microstat_games()
  few <- pbp[pbp$game_id == pbp$game_id[1], ]
  expect_named(nhl_faceoff_value(none), names(nhl_faceoff_value(few)))
  expect_named(nhl_penalty_value(none), names(nhl_penalty_value(few)))
  expect_named(nhl_expected_assists(none), names(nhl_expected_assists(few)))
  expect_named(nhl_zone_transitions(none), names(nhl_zone_transitions(few)))
  expect_error(nhl_faceoff_value(data.frame(type_desc_key = "faceoff")), "zone_code")
  few$event_owner_team_id[few$type_desc_key == "faceoff"][1] <- NA
  expect_error(nhl_faceoff_value(few), "event_owner_team_id")
})
