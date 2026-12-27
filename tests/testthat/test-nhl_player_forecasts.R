# Starting goalies and player projections against sportsdataverse-py (fixtures/hockey_tables/README.md).

test_that("nhl_starting_goalies matches sportsdataverse-py on 2026-27 so far", {
  skip_tables_parity()
  skip_if_not_installed("xgboost", "3.1.0")
  box <- read_tables("goalie_box")
  schedule <- read_tables("goalie_schedule")
  out <- nhl_starting_goalies(2027, box = box, schedule = schedule)
  # xgboost adds its trees up in single precision
  expect_parity(out, read_tables("starting_goalies"), c("game_id", "team", "player_id"), tolerance = 1e-6)
  expect_equal(unname(tapply(out$start_prob, paste(out$game_id, out$team), sum)), rep(1, length(unique(paste(out$game_id, out$team)))),
               ignore_attr = TRUE)
  ahead <- out[is.na(out$started), ]
  expect_true(all(ahead$game_date > max(as.Date(box$game_date[box$game_id > 2026000000]))))
})

test_that("the starting goalie model is given sportsdataverse-py's inputs", {
  skip_tables_parity()
  inputs <- .sg_inputs(read_tables("goalie_box"), read_tables("goalie_schedule"), 2027L)
  oracle <- read_tables("starting_goalie_inputs")
  same <- setdiff(names(oracle), .sg_features)
  expect_setequal(names(inputs), names(oracle))
  as_numbers <- function(d) {
    d <- as.data.frame(d)[names(oracle)]
    d[.sg_features] <- lapply(d[.sg_features], as.numeric)
    d
  }
  expect_parity(as_numbers(inputs)[c(same, .sg_features)], as_numbers(oracle)[c(same, .sg_features)],
                c("game_id", "team", "player_id"))
})

test_that("nhl_starting_goalies says what it needs", {
  expect_error(nhl_starting_goalies(2010), "2011 or later")
  expect_error(nhl_starting_goalies(c(2026, 2027)), "one season")
  local_mocked_bindings(.has_xgboost = function() FALSE)
  expect_error(nhl_starting_goalies(2027), "xgboost")
})

test_that("nhl_player_projection matches sportsdataverse-py", {
  skip_tables_parity()
  box <- read_tables("skater_box")
  births <- read_tables("births")
  out <- nhl_player_projection(2027, box = box, births = births)
  expect_parity(out, read_tables("projection"))
  # half the games, half the counts, the same rates
  half <- nhl_player_projection(2027, box = box, births = births, season_games = 42)
  expect_equal(half$goals, out$goals / 2)
  expect_identical(half$goals_per_60, out$goals_per_60)
  # the skater without a birth date counts as 26
  unknown <- setdiff(out$player_id, births$player_id)
  expect_length(unknown, 1L)
  known <- rbind(births, data.frame(player_id = unknown, birth_date = as.Date("2000-01-01")))
  expect_equal(nhl_player_projection(2027, box = box, births = known), out)
  expect_error(nhl_player_projection(2026, box = box, births = births), "no regular-season game of 2025")
  # the team is the one of the last game played, also when that game was put off and has an early id
  last <- box[box$season == max(box$season), ]
  one <- last$player_id[1]
  mine <- which(box$player_id == one & box$season == max(box$season) & box$game_id %/% 10000 %% 100 == 2)
  put_off <- mine[which.min(box$game_id[mine])]
  moved <- box
  moved$game_date <- as.character(moved$game_date)
  moved$game_date[put_off] <- "2026-04-30"
  moved$team_abbrev[put_off] <- "ZZZ"
  moved <- nhl_player_projection(2027, box = moved, births = births)
  expect_identical(moved$team_abbrev[moved$player_id == one], "ZZZ")
  # a season without a single hit projects none
  soft <- box
  soft$hits <- 0L
  expect_true(all(nhl_player_projection(2027, box = soft, births = births)$hits == 0))
  expect_error(nhl_player_projection(2012), "2013 or later")
})

test_that("ages are whole years on October 1", {
  expect_identical(.age_on_opening(c("2000-10-01", "2000-10-02", NA), 2027L), c(26L, 25L, NA))
})

test_that("birth dates are read from the bios report a hundred at a time", {
  asked <- character()
  page <- function(n, first) {
    jsonlite::toJSON(list(data = data.frame(playerId = first + seq_len(n), birthDate = rep("2000-01-01", n))))
  }
  local_mocked_bindings(
    .retry_request = function(url, ...) {
      asked <<- c(asked, url)
      page(if (length(asked) == 1) 100 else 3, 1000 * length(asked))
    },
    check_status = function(res) invisible(NULL), .resp_text = function(res) res
  )
  births <- .skater_births(2024L, 2026L)
  expect_identical(nrow(births), 103L)
  expect_match(asked[1], "start=0&limit=100")
  expect_match(asked[2], "start=100&limit=100")
  expect_match(utils::URLdecode(asked[2]), "seasonId<=20252026 and seasonId>=20232024", fixed = TRUE)
})
