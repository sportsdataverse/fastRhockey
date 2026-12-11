# update_nhl_db() / update_pwhl_db() against an in-memory SQLite database, with the
# release loaders mocked: the first call builds the table from scratch, the
# second finds nothing missing, a forced rebuild of one season purges and reloads
# it, and a bad force_rebuild is rejected.

fake_games <- function(seasons) {
  data.frame(season = rep(seasons, each = 2),
             game_id = as.integer(paste0(rep(seasons, each = 2), c(1001, 1002))))
}

fake_pbp_loader <- function(games) {
  function(seasons, ..., dbConnection = NULL, tablename = NULL) {
    pbp <- games[games$season %in% seasons, c("season", "game_id")]
    pbp$event <- "Shot"
    DBI::dbWriteTable(dbConnection, tablename, pbp, append = TRUE)
    invisible(NULL)
  }
}

# rule_header()/rule_footer() print with cat(); keep the test log clean.
quietly <- function(x) invisible(utils::capture.output(suppressMessages(x)))

expect_db_update <- function(update, loader_games, loader_pbp, seasons) {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  withr::defer(DBI::dbDisconnect(con))
  games <- fake_games(seasons)
  mocks <- list(function() games, fake_pbp_loader(games))
  names(mocks) <- c(loader_games, loader_pbp)
  testthat::local_mocked_bindings(!!!mocks)

  quietly(update(db_connection = con, tblname = "pbp"))
  expect_setequal(DBI::dbGetQuery(con, "SELECT DISTINCT game_id FROM pbp")$game_id, games$game_id)

  # Nothing missing: a second run leaves the table as it is.
  quietly(update(db_connection = con, tblname = "pbp"))
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM pbp")$n, nrow(games))

  # A forced rebuild of one season purges and reloads only that season.
  quietly(update(db_connection = con, tblname = "pbp", force_rebuild = seasons[1]))
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM pbp")$n, nrow(games))

  # A full rebuild drops and reloads the table.
  quietly(update(db_connection = con, tblname = "pbp", force_rebuild = TRUE))
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM pbp")$n, nrow(games))

  expect_error(quietly(update(db_connection = con, force_rebuild = "x")), "force_rebuild")
  expect_error(quietly(update(db_connection = con, force_rebuild = "NEW")), "internal")
}

test_that("update_nhl_db() builds, tops up and rebuilds a database", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  expect_db_update(update_nhl_db, "load_nhl_games", "load_nhl_pbp", c(2023, 2024))
})

test_that("update_pwhl_db() builds, tops up and rebuilds a database", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  expect_db_update(update_pwhl_db, "load_pwhl_games", "load_pwhl_pbp", c(2024, 2025))
})

expect_catch_up <- function(update, loader_games, loader_pbp, games, have) {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  withr::defer(DBI::dbDisconnect(con))
  mocks <- list(function() games, fake_pbp_loader(games))
  names(mocks) <- c(loader_games, loader_pbp)
  testthat::local_mocked_bindings(!!!mocks)
  DBI::dbWriteTable(con, "pbp", cbind(games[games$game_id %in% have, c("season", "game_id")], event = "Shot"))

  quietly(update(db_connection = con, tblname = "pbp"))
  expect_setequal(DBI::dbGetQuery(con, "SELECT DISTINCT game_id FROM pbp")$game_id, games$game_id)
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM pbp")$n, nrow(games))
}

test_that("update_pwhl_db() catches up a table that is missing games", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  # Real PWHL ids are small HockeyTech ids with no season prefix.
  games <- data.frame(season = rep(c(2024L, 2025L), each = 40), game_id = 1:80)
  expect_catch_up(update_pwhl_db, "load_pwhl_games", "load_pwhl_pbp", games, have = 1:41)  # 39 behind
  expect_catch_up(update_pwhl_db, "load_pwhl_games", "load_pwhl_pbp", games, have = 1L)  # 79 behind
})

test_that("update_nhl_db() reloads the season the missing games belong to", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  # A 2025 NHL game's id starts with 2024, the season's start year.
  games <- data.frame(
    season = rep(c(2024L, 2025L), each = 120),
    game_id = c(2023020001 + 0:119, 2024020001 + 0:119)
  )
  expect_catch_up(update_nhl_db, "load_nhl_games", "load_nhl_pbp", games, have = games$game_id[1:120])
})

test_that("update_pwhl_db() warns about games the release still lacks", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  withr::defer(DBI::dbDisconnect(con))
  games <- data.frame(season = 2024L, game_id = 1:10)
  published <- games[games$game_id <= 8, ]  # the pbp release lacks games 9 and 10
  testthat::local_mocked_bindings(load_pwhl_games = function() games, load_pwhl_pbp = fake_pbp_loader(published))
  DBI::dbWriteTable(con, "pbp", data.frame(season = 2024L, game_id = 1L, event = "Shot"))

  expect_warning(quietly(update_pwhl_db(db_connection = con, tblname = "pbp")), "2 games .* still missing")
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM pbp")$n, 8)
})

test_that("a failed season reload keeps the rows that were there", {
  skip_on_cran()
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  withr::defer(DBI::dbDisconnect(con))
  games <- data.frame(season = 2025L, game_id = 1:3)
  testthat::local_mocked_bindings(
    load_pwhl_games = function() games,
    load_pwhl_pbp = function(seasons, ..., dbConnection = NULL, tablename = NULL) invisible(NULL)  # read failed
  )
  DBI::dbWriteTable(con, "pbp", data.frame(season = 2025L, game_id = 1:2, event = "Shot"))

  expect_warning(
    expect_warning(quietly(update_pwhl_db(db_connection = con, tblname = "pbp")), "returned no rows"),
    "still missing"
  )
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM pbp")$n, 2)
})
