# Real plays, one of each kind (fixtures/nhl/text_plays.json, fixtures/nhl/blocked_shots*.json,
# fixtures/hockeytech/pwhl_second_players.json).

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
  want <- c(
    "none" = "", "wide-of-net" = " wide of net", "wide-left" = " wide left", "wide-right" = " wide right",
    "high-and-wide-left" = " high and wide left", "high-and-wide-right" = " high and wide right",
    "over-net" = " over net", "above-crossbar" = " above crossbar", "goalpost" = " off the goalpost",
    "hit-crossbar" = " off the crossbar", "hit-left-post" = " off the left post",
    "hit-right-post" = " off the right post", "short" = " short of net",
    "failed-bank-attempt" = " on a failed bank attempt"
  )
  expect_setequal(names(text), names(want))
  expect_equal(text, setNames(paste0("shot missed", want[names(text)]), names(text)))
  expect_equal(unname(fastRhockey:::.miss_text("a-new-code")), " a new code")
})

test_that("every penalty code has a severity and every play a text", {
  pbp <- nhl_plays()
  pen <- dplyr::filter(pbp, .data$event_type == "PENALTY")
  severity <- setNames(pen$penalty_severity, pen$typeCode)
  want <- c(
    BEN = "Minor", MIN = "Minor", MAJ = "Major", MIS = "Misconduct", MAT = "Match",
    GAM = "Game Misconduct", PS = "Penalty Shot"
  )
  expect_setequal(names(severity), names(want))
  expect_equal(severity, want[names(severity)])
  expect_false("scored" %in% names(pbp))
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

test_that("goals name the shot and every assist, and saves name the goalie", {
  pbp <- nhl_plays()
  goals <- dplyr::filter(pbp, .data$event_type == "GOAL", !is.na(.data$secondary_type))
  one <- goals$event_player_2_name
  two <- goals$event_player_3_name
  helpers <- ifelse(is.na(one), "unassisted", paste0("assists: ", one, ifelse(is.na(two), "", paste0(", ", two))))
  expect_setequal((!is.na(one)) + (!is.na(two)), 0:2)
  expect_equal(goals$description, paste0(goals$event_player_1_name, " ", goals$secondary_type, ", ", helpers))
  saves <- dplyr::filter(pbp, .data$event_type == "SHOT", !is.na(.data$event_goalie_name))
  expect_gt(nrow(saves), 0)
  expect_equal(saves$description, paste(saves$event_player_1_name, "shot on goal saved by", saves$event_goalie_name))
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
  second <- list(
    faceoff = c("visitingPlayer", "player_two_"), hit = c("onPlayer", "player_two_"),
    served = c("takenBy", "player_two_"), goalie_out = c("goalieGoingOut", "goalie_out_")
  )
  for (k in names(second)) {
    who <- lapply(events[kind == k], function(e) e$details[[second[[k]][1]]])
    text <- function(field) vapply(who, function(p) as.character(p[[field]]), "")
    got <- function(column) as.character(df[[paste0(second[[k]][2], column)]][kind == k])
    name <- if (k == "goalie_out") "" else "name_"
    expect_equal(got("id"), text("id"), info = k)
    expect_equal(got(paste0(name, "first")), text("firstName"), info = k)
    expect_equal(got(paste0(name, "last")), text("lastName"), info = k)
    if (k != "goalie_out") expect_equal(got("position"), text("position"), info = k)
  }
  expect_true(all(is.na(df$goalie_id[kind == "goalie_out"])))
  # a game without a goalie change still has the columns, with the same types
  none <- fastRhockey:::.parse_hockeytech_pbp(events[kind == "hit"], game_id = 1)
  for (column in c("goalie_out_id", "goalie_out_first", "goalie_out_last")) {
    expect_true(all(is.na(none[[column]])), info = column)
    expect_equal(typeof(none[[column]]), typeof(df[[column]]), info = column)
  }
  # nobody took a bench minor: the feed writes id 0
  expect_true(all(is.na(df$player_two_id[kind == "bench"])))
})

# Runs the parser over the games of one blocked-shot fixture.
blocked_plays <- function(file) {
  games <- jsonlite::fromJSON(test_path("fixtures", "nhl", file), simplifyVector = FALSE)
  dplyr::bind_rows(lapply(games, function(g) {
    plays <- jsonlite::fromJSON(jsonlite::toJSON(g$plays, auto_unbox = TRUE, null = "null"), flatten = TRUE)
    home <- g$homeTeam$abbrev
    away <- g$awayTeam$abbrev
    ids <- c(g$homeTeam$id, g$awayTeam$id)
    pbp <- fastRhockey:::.parse_plays(plays, home, away, ids[1], ids[2], g$id, "20232024", "R")
    pbp <- fastRhockey:::.fix_coordinates(pbp, list(plays = g$plays), home, away)
    pbp <- fastRhockey:::.add_shot_metrics(pbp, home)
    for (i in 1:3) pbp[[paste0("event_player_", i, "_name")]] <- as.character(pbp[[paste0("event_player_", i, "_id")]])
    pbp$event_goalie_name <- NA_character_
    pbp <- fastRhockey:::.add_descriptions(pbp, home, away)
    abbr <- c(home, away)[match(vapply(g$rosterSpots, function(r) r$teamId, 1L), ids)]
    who <- vapply(g$rosterSpots, function(r) r$playerId, 1L)
    pbp$home <- home
    pbp$home_id <- ids[1]
    pbp$shooter_team <- abbr[match(pbp$event_player_1_id, who)]
    pbp$blocker_team <- abbr[match(pbp$event_player_2_id, who)]
    pbp
  }))
}

test_that("a blocked shot belongs to the team of the player who blocked it", {
  blocks <- blocked_plays("blocked_shots.json")
  expect_equal(c(table(blocks$reason)), c(blocked = 3L, "other-block" = 1L, "teammate-blocked" = 5L))
  expect_false(".opponent_block" %in% names(blocks))
  named <- !is.na(blocks$blocker_team)
  expect_equal(blocks$event_team_abbr[named], blocks$blocker_team[named])
  expect_equal(blocks$event_team_abbr == blocks$shooter_team, blocks$reason == "teammate-blocked")
  expect_equal(blocks$event_team_type, ifelse(blocks$event_team_abbr == blocks$home, "home", "away"))
  expect_equal(blocks$event_owner_team_id == blocks$home_id, blocks$event_team_abbr == blocks$home)
  by <- ifelse(named, paste0(" by ", blocks$event_player_2_name), "")
  expect_equal(blocks$description, paste0(blocks$event_player_1_name, " shot blocked", by))
  # measured to the net the SHOOTER attacks: home at x = +89, away at x = -89
  net <- ifelse(blocks$shooter_team == blocks$home, 89, -89)
  expect_equal(blocks$shot_distance, round(sqrt((blocks$x_fixed - net)^2 + blocks$y_fixed^2), 1))
})

test_that("a blocked shot with no reason (before 2023-24) belongs to the blocker's team", {
  blocks <- blocked_plays("blocked_shots_2010.json")
  expect_equal(blocks$reason, rep(NA_character_, 2))
  expect_equal(blocks$event_team_abbr, blocks$blocker_team)
  expect_true(all(blocks$event_team_abbr != blocks$shooter_team))
  net <- ifelse(blocks$shooter_team == blocks$home, 89, -89)
  expect_equal(blocks$shot_distance, round(sqrt((blocks$x_fixed - net)^2 + blocks$y_fixed^2), 1))
})
