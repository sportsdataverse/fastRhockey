# Every HockeyTech id column is an integer, whichever view it came from, so the
# functions' results join. sportsdataverse-py's parsers have the same integers.

test_that(".hockeytech_ids() converts whole ids only and keeps the rest", {
  x <- data.frame(id = c("10146", NA, ""), player_id = c(7, NA, 9), code_id = c("LW", "12", NA),
                  big_id = c(3e9, 1, 2), name = c("1", "2", "3"), stringsAsFactors = FALSE)
  attr(x, "fastRhockey_type") <- "kept"
  got <- .hockeytech_ids(x)
  expect_identical(got$id, c(10146L, NA, NA))
  expect_identical(got$player_id, c(7L, NA, 9L))
  # not a number, or past the integer range: left as sent
  expect_identical(got$code_id, x$code_id)
  expect_identical(got$big_id, x$big_id)
  expect_identical(got$name, x$name)
  expect_identical(attr(got, "fastRhockey_type"), "kept")
  # a list of data frames keeps its names and its other elements; nothing stays nothing
  both <- .hockeytech_ids(list(skaters = x, note = "28", none = NULL))
  expect_identical(both, list(skaters = got, note = "28", none = NULL))
  expect_null(.hockeytech_ids(NULL))
})

.ht_id_types <- function(x) {
  if (is.data.frame(x)) return(vapply(x[grepl("(^|_)id(_|$)", names(x))], function(v) class(v)[1], ""))
  if (is.list(x)) unlist(lapply(x, .ht_id_types)) else character()
}

# every recorded call of a HockeyTech function: the CALLS below are the pwhl_ / ahl_ / ohl_ / whl_ / qmjhl_ lines of
# data-raw/http_fixtures/calls.txt, read off the generated replay tests
.ht_recorded_calls <- function() {
  files <- testthat::test_path(paste0("test-", c("pwhl", "ahl", "ohl", "whl", "qmjhl"), "_offline.R"))
  calls <- lapply(files, function(f) {
    named <- unlist(lapply(as.list(parse(f)), function(e) if (identical(e[[1]], quote(test_that))) e[[2]]))
    sub(" parses a recorded response$", "", grep(" parses a recorded response$", named, value = TRUE))
  })
  unlist(calls)
}

test_that("every HockeyTech result has integer ids", {
  skip_on_cran()
  local_http_fixtures()
  calls <- .ht_recorded_calls()
  expect_gt(length(calls), 50)
  types <- lapply(calls, function(call) {
    .ht_id_types(suppressWarnings(suppressMessages(eval(str2lang(call), asNamespace("fastRhockey")))))
  })
  wrong <- calls[vapply(types, function(t) any(t != "integer"), NA)]
  expect_identical(wrong, character())
  # the check read ids from nearly all of them (standings and a few summaries have none)
  expect_gt(sum(lengths(types) > 0), 45)
})

test_that("PWHL results join on their ids", {
  skip_on_cran()
  local_http_fixtures()
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  leaders <- quiet(pwhl_leaders(position = "skaters", season = 2025))
  pbp <- quiet(pwhl_pbp(game_id = 27))
  teams <- quiet(pwhl_teams())
  box <- quiet(pwhl_player_box(game_id = 27))
  # these joins stopped with "incompatible types" while one side was character
  goals <- dplyr::inner_join(pbp[!is.na(pbp$player_id), c("player_id", "event")], box$skaters, by = "player_id")
  expect_gt(nrow(goals), 0)
  expect_true(all(stats::na.omit(pbp$team_id) %in% teams$team_id))
  expect_gt(nrow(dplyr::inner_join(leaders[c("player_id", "team_id")], teams, by = "team_id")), 0)
})

test_that("the PWHL release loaders read text ids as integers", {
  # the 2026 files: `team_id` is text in the play-by-play, `player_id` in the player boxes
  files <- list(
    play_by_play = data.frame(game_id = 210L, team_id = c("1", NA), player_id = c(28L, NA), event = "shot"),
    player_box = data.frame(player_id = c("28", "31"), team_id = 1L, game_id = 210L)
  )
  read <- NULL
  local_mocked_bindings(rds_from_url = function(url) {
    read <<- c(read, url)
    if (grepl("play_by_play", url)) files$play_by_play else files$player_box
  })
  pbp <- load_pwhl_pbp(2026)
  box <- load_pwhl_player_box(2026)
  expect_length(read, 2)
  expect_identical(pbp$team_id, c(1L, NA))
  expect_identical(box$player_id, c(28L, 31L))
  expect_identical(nrow(dplyr::inner_join(pbp, box, by = c("player_id", "team_id", "game_id"))), 1L)
})
