# When the shiftcharts endpoint has nothing, nhl_game_shifts() reads the league's time-on-ice reports. They label a
# regular-season overtime "OT" where the endpoint says 4. The fixtures are real: game 2025020305 (MTL at CBJ).

fixture <- function(name) {
  con <- gzfile(test_path("fixtures", "nhl", name), "rb")  # reads a plain file as it is
  on.exit(close(con))
  readBin(con, "raw", 5e6)
}

test_that("nhl_game_shifts() keeps regular-season overtime from the time-on-ice reports", {
  skip_if_not_installed("rvest")
  local_mocked_bindings(
    .retry_request = function(url, ...) {
      reply <- function(body, type) {
        httr2::response(status_code = 200L, url = url, headers = list(`Content-Type` = type), body = body)
      }
      if (grepl("shiftcharts", url, fixed = TRUE)) {
        reply(charToRaw('{"data":[],"total":0}'), "application/json")
      } else if (grepl("/TH020305.HTM", url, fixed = TRUE)) {
        reply(fixture("toi_home_2025020305.html.gz"), "text/html")
      } else if (grepl("/boxscore", url, fixed = TRUE)) {
        reply(fixture("boxscore_2025020305.json"), "application/json")
      } else {
        stop("no report for the visitors here: ", url)
      }
    }
  )
  shifts <- suppressMessages(nhl_game_shifts(2025020305, detailed = TRUE))
  expect_s3_class(shifts, "data.frame")
  expect_true(all(
    c("game_id", "player_id", "team_abbrev", "period", "start_time", "end_time", "start_seconds", "end_seconds",
      "start_game_seconds", "end_game_seconds", "duration_seconds") %in% names(shifts)
  ))
  expect_setequal(shifts$period, 1:4)

  league <- jsonlite::fromJSON(test_path("fixtures", "nhl", "shiftcharts_ot_2025020305.json"))
  overtime <- shifts[shifts$period == 4, ]
  clock <- function(x) lubridate::period_to_seconds(lubridate::ms(x))
  expect_identical(
    sort(paste(overtime$start_seconds, overtime$end_seconds)),
    sort(paste(clock(league$startTime), clock(league$endTime)))
  )
  expect_true(all(overtime$start_game_seconds >= 3600))
  expect_true(all(overtime$team_abbrev == "CBJ"))

  # the default output counts who came on and off, the overtime's changes included
  changes <- suppressMessages(nhl_game_shifts(2025020305))
  expect_s3_class(changes, "data.frame")
  expect_s3_class(changes, "fastRhockey_data")
  expect_true(all(c("event_team", "period", "game_seconds", "num_on", "num_off") %in% names(changes)))
  expect_setequal(changes$period, 1:4)
})
