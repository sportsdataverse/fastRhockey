# update_nhl_db() / update_pwhl_db() against an in-memory SQLite database, with the
# release loaders mocked: the first call builds the table from scratch, the
# second finds nothing missing, a forced rebuild of one season purges and reloads
# it, and a bad force_rebuild is rejected.

fake_games <- function(seasons) {
  data.frame(season = rep(seasons, each = 2),
             game_id = as.integer(paste0(rep(seasons, each = 2), c(1001, 1002))))
}

# Play-by-play shaped like the release files. NHL rows carry `season` as
# "20242025", and line changes (CHANGE) have no game_id. PWHL rows have no
# `season`, only a calendar-year `game_season`, so a season's early games carry
# its start year.
fake_pbp <- function(games, seasons, league) {
  g <- games[games$season %in% seasons, ]
  if (league == "pwhl") {
    return(data.frame(game_id = g$game_id,
                      game_season = g$season - seq_len(nrow(g)) %% 2L,
                      event_type = rep("SHOT", nrow(g))))
  }
  s <- unique(g$season)
  rbind(
    data.frame(season = paste0(g$season - 1L, g$season), game_id = g$game_id,
               event_type = rep("SHOT", nrow(g))),
    data.frame(season = paste0(s - 1L, s), game_id = rep(NA_integer_, length(s)),
               event_type = rep("CHANGE", length(s)))
  )
}

# Writes to the table when given one (a build from scratch), otherwise returns
# the rows (a season replaced by .replace_seasons()).
fake_pbp_loader <- function(games, league) {
  function(seasons, ..., dbConnection = NULL, tablename = NULL) {
    pbp <- fake_pbp(games, seasons, league)
    if (is.null(dbConnection)) return(pbp)
    DBI::dbWriteTable(dbConnection, tablename, pbp, append = TRUE)
    invisible(NULL)
  }
}

# rule_header()/rule_footer() print with cat(); keep the test log clean.
quietly <- function(x) invisible(utils::capture.output(suppressMessages(x)))

expect_db_update <- function(update, loader_games, loader_pbp, seasons, league) {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  withr::defer(DBI::dbDisconnect(con))
  games <- fake_games(seasons)
  n <- nrow(fake_pbp(games, seasons, league))
  mocks <- list(function() games, fake_pbp_loader(games, league))
  names(mocks) <- c(loader_games, loader_pbp)
  testthat::local_mocked_bindings(!!!mocks)

  quietly(update(db_connection = con, tblname = "pbp"))
  expect_setequal(stats::na.omit(DBI::dbGetQuery(con, "SELECT DISTINCT game_id FROM pbp")$game_id), games$game_id)

  # Nothing missing: a second run leaves the table as it is.
  quietly(update(db_connection = con, tblname = "pbp"))
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM pbp")$n, n)

  # A forced rebuild of one season purges and reloads only that season, its
  # line changes included: nothing is appended twice.
  quietly(update(db_connection = con, tblname = "pbp", force_rebuild = seasons[1]))
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM pbp")$n, n)

  # A full rebuild drops and reloads the table.
  quietly(update(db_connection = con, tblname = "pbp", force_rebuild = TRUE))
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM pbp")$n, n)

  expect_error(quietly(update(db_connection = con, force_rebuild = "x")), "force_rebuild")
  expect_error(quietly(update(db_connection = con, force_rebuild = "NEW")), "internal")
}

test_that("update_nhl_db() builds, tops up and rebuilds a database", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  expect_db_update(update_nhl_db, "load_nhl_games", "load_nhl_pbp", c(2023, 2024), league = "nhl")
})

test_that("update_pwhl_db() builds, tops up and rebuilds a database", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  expect_db_update(update_pwhl_db, "load_pwhl_games", "load_pwhl_pbp", c(2024, 2025), league = "pwhl")
})

expect_catch_up <- function(update, loader_games, loader_pbp, games, have, league) {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  withr::defer(DBI::dbDisconnect(con))
  mocks <- list(function() games, fake_pbp_loader(games, league))
  names(mocks) <- c(loader_games, loader_pbp)
  testthat::local_mocked_bindings(!!!mocks)
  # The table holds the games in `have`, with their seasons' line changes.
  full <- fake_pbp(games, unique(games$season), league)
  had <- games$season[games$game_id %in% have]
  keep <- full$game_id %in% have
  if (league == "nhl") keep <- keep | (is.na(full$game_id) & full$season %in% paste0(had - 1L, had))
  DBI::dbWriteTable(con, "pbp", full[keep, ])

  quietly(update(db_connection = con, tblname = "pbp"))
  expect_setequal(stats::na.omit(DBI::dbGetQuery(con, "SELECT DISTINCT game_id FROM pbp")$game_id), games$game_id)
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM pbp")$n, nrow(full))
}

test_that("update_pwhl_db() catches up a table that is missing games", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  # Real PWHL ids are small HockeyTech ids with no season prefix.
  games <- data.frame(season = rep(c(2024L, 2025L), each = 40), game_id = 1:80)
  expect_catch_up(update_pwhl_db, "load_pwhl_games", "load_pwhl_pbp", games, have = 1:41, league = "pwhl")  # 39 behind
  expect_catch_up(update_pwhl_db, "load_pwhl_games", "load_pwhl_pbp", games, have = 1L, league = "pwhl")  # 79 behind
})

test_that("update_nhl_db() reloads the season the missing games belong to", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  # A 2025 NHL game's id starts with 2024, the season's start year.
  games <- data.frame(
    season = rep(c(2024L, 2025L), each = 120),
    game_id = c(2023020001 + 0:119, 2024020001 + 0:119)
  )
  # 2025 is half loaded, with its line change: it is reloaded, not appended twice.
  expect_catch_up(update_nhl_db, "load_nhl_games", "load_nhl_pbp", games, have = games$game_id[1:180], league = "nhl")
})

test_that("update_nhl_db() starts at 2010, the first published season", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  # From scratch, and as a top-up of a table built when the floor was 2011.
  expect_db_update(update_nhl_db, "load_nhl_games", "load_nhl_pbp", c(2010, 2011), league = "nhl")
  games <- data.frame(season = rep(c(2010L, 2011L), each = 2), game_id = c(2009020001:2009020002, 2010020001:2010020002))
  expect_catch_up(update_nhl_db, "load_nhl_games", "load_nhl_pbp", games, have = games$game_id[3:4], league = "nhl")
})

test_that("update_pwhl_db() warns about games the release still lacks", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  withr::defer(DBI::dbDisconnect(con))
  games <- data.frame(season = 2024L, game_id = 1:10)
  published <- games[games$game_id <= 8, ]  # the pbp release lacks games 9 and 10
  testthat::local_mocked_bindings(load_pwhl_games = function() games, load_pwhl_pbp = fake_pbp_loader(published, "pwhl"))
  DBI::dbWriteTable(con, "pbp", fake_pbp(games[1, ], 2024L, "pwhl"))

  expect_warning(quietly(update_pwhl_db(db_connection = con, tblname = "pbp")), "2 games .* still missing")
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM pbp")$n, 8)
})

test_that("a failed season reload keeps the rows that were there", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  withr::defer(DBI::dbDisconnect(con))
  games <- data.frame(season = 2025L, game_id = 1:3)
  testthat::local_mocked_bindings(
    load_pwhl_games = function() games,
    load_pwhl_pbp = function(seasons, ...) data.frame()  # the release read failed
  )
  DBI::dbWriteTable(con, "pbp", fake_pbp(games[1:2, ], 2025L, "pwhl"))

  expect_warning(
    expect_warning(quietly(update_pwhl_db(db_connection = con, tblname = "pbp")), "returned no rows"),
    "still missing"
  )
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM pbp")$n, 2)
})
