# Real plays, one of each kind (fixtures/nhl/text_plays.json, fixtures/hockeytech/pwhl_second_players.json).

nhl_plays <- function() {
  raw <- jsonlite::fromJSON(test_path("fixtures", "nhl", "text_plays.json"), flatten = TRUE)
  games <- lapply(split(raw, raw$game_id), function(x) {
    pbp <- fastRhockey:::.parse_plays(x, "HOM", "AWY", x$home_id[1], x$away_id[1], x$game_id[1], "20252026", "R")
    pbp$owner <- ifelse(x$details.eventOwnerTeamId == x$home_id, "HOM", "AWY")
    for (i in 1:3) pbp[[paste0("event_player_", i, "_name")]] <- as.character(pbp[[paste0("event_player_", i, "_id")]])
    pbp$event_goalie_name <- as.character(x$details.goalieInNetId)
    fastRhockey:::.add_descriptions(pbp, "HOM", "AWY")
  })
  dplyr::bind_rows(games)
}

test_that("an unassisted goal does not credit the goalie with the assist", {
  goals <- dplyr::filter(nhl_plays(), .data$event_type == "GOAL")
  expect_equal(goals$event_player_2_id, goals$details.assist1PlayerId)
  expect_true(any(is.na(goals$event_player_2_id)) && !all(is.na(goals$event_player_2_id)))
  expect_equal(goals$event_player_4_id, goals$details.goalieInNetId)
  expect_equal(is.na(goals$event_player_2_type), is.na(goals$event_player_2_id))
  expect_equal(grepl("unassisted$", goals$description), is.na(goals$details.assist1PlayerId))
})

test_that("a missed shot says where it went", {
  miss <- dplyr::filter(nhl_plays(), .data$event_type == "MISSED_SHOT")
  text <- setNames(sub("^[0-9]+ ", "", miss$description), ifelse(is.na(miss$reason), "none", miss$reason))
  expect_equal(text[["none"]], "shot missed")
  expect_equal(text[["wide-of-net"]], "shot missed wide of net")
  expect_equal(text[["goalpost"]], "shot missed off the goalpost")
  expect_equal(text[["high-and-wide-left"]], "shot missed high and wide left")
  expect_equal(text[["short"]], "shot missed short of net")
  expect_false(any(grepl("-|NA", text)))
  expect_equal(sum(grepl("wide of net", text)), 1L)
})

test_that("every penalty code has a severity and every play a text", {
  pbp <- nhl_plays()
  pen <- dplyr::filter(pbp, .data$event_type == "PENALTY")
  severity <- setNames(pen$penalty_severity, pen$typeCode)
  expect_equal(severity[["GAM"]], "Game Misconduct")
  expect_equal(severity[["PS"]], "Penalty Shot")
  expect_false(anyNA(severity))
  expect_false(anyNA(pbp$description))
  expect_false(any(grepl("\\bNA\\b", pbp$description)))
  expect_false(any(pbp$event == pbp$event_type))
})

test_that("a delayed penalty and a bench minor name the penalized team", {
  pbp <- nhl_plays()
  delayed <- dplyr::filter(pbp, .data$event_type == "DELAYED_PENALTY")
  expect_setequal(delayed$owner, c("HOM", "AWY"))
  expect_equal(delayed$description, paste("Delayed penalty on", delayed$owner))
  bench <- dplyr::filter(pbp, .data$event_type == "PENALTY", is.na(.data$event_player_1_id))
  expect_setequal(bench$owner, c("HOM", "AWY"))
  expect_equal(bench$description, paste(bench$owner, bench$secondary_type))
})

test_that("a goal without a shot type and a shot without a goalie read cleanly", {
  pbp <- nhl_plays()
  bare <- dplyr::filter(pbp, .data$event_type == "GOAL", is.na(.data$secondary_type))
  expect_equal(bare$description, paste0(bare$event_player_1_name, ", unassisted"))
  open <- dplyr::filter(pbp, .data$event_type == "SHOT", is.na(.data$event_goalie_name))
  expect_equal(open$description, paste(open$event_player_1_name, "shot on goal"))
  expect_gt(min(nrow(bare), nrow(open)), 0)
})

test_that("PWHL plays name the second player", {
  events <- jsonlite::fromJSON(
    test_path("fixtures", "hockeytech", "pwhl_second_players.json"),
    simplifyVector = FALSE
  )
  kind <- vapply(events, `[[`, "", "kind")
  df <- fastRhockey:::.parse_hockeytech_pbp(events, game_id = 1)
  expect_equal(nrow(df), length(events))
  id <- function(k, member) vapply(events[kind == k], function(e) as.integer(e$details[[member]]$id), 1L)
  expect_equal(as.integer(df$player_two_id[kind == "faceoff"]), id("faceoff", "visitingPlayer"))
  expect_equal(as.integer(df$player_two_id[kind == "hit"]), id("hit", "onPlayer"))
  expect_equal(as.integer(df$player_two_id[kind == "served"]), id("served", "takenBy"))
  expect_equal(as.integer(df$goalie_out_id[kind == "goalie_out"]), id("goalie_out", "goalieGoingOut"))
  expect_true(all(is.na(df$goalie_id[kind == "goalie_out"])))
  # nobody took a bench minor: the feed writes id 0
  expect_true(all(is.na(df$player_two_id[kind == "bench"])))
})
