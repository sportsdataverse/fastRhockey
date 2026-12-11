# build_*_db(rebuild = TRUE) reads the games index, drops the table and reloads
# only the seasons the index lists. A failed, empty or partial index read must
# abort before the drop and leave the existing table as it was.

local_pbp_db <- function(env = parent.frame()) {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  withr::defer(DBI::dbDisconnect(con), envir = env)
  con
}

expect_table_kept <- function(con, tbl) {
  expect_true(DBI::dbExistsTable(con, tbl))
  expect_equal(DBI::dbGetQuery(con, paste("SELECT COUNT(*) AS n FROM", tbl))$n, 3L)
}

test_that("build_phf_db(rebuild = TRUE) aborts on a partial games index", {
  con <- local_pbp_db()
  DBI::dbWriteTable(con, "pbp", data.frame(season = 2021:2023, game_id = 1:3))
  local_mocked_bindings(
    download.file = function(url, destfile, ...) {
      writeLines("season,game_id\n2021,1\n", destfile)
      0L
    },
    .package = "utils"
  )
  local_mocked_bindings(
    csv_from_url = function(...) {
      warning("Stopped early on line 3.")
      data.table::data.table(season = 2021L, game_id = 1L)
    },
    load_phf_pbp = function(...) stop("must not reload")
  )
  expect_error(
    suppressWarnings(build_phf_db("pbp", con, rebuild = TRUE)),
    "phf_games_in_data_repo.csv"
  )
  expect_table_kept(con, "pbp")
})

test_that("build_nhl_db(rebuild = TRUE) aborts on an unreadable games index", {
  con <- local_pbp_db()
  DBI::dbWriteTable(con, "pbp", data.frame(season = 2021:2023, game_id = 1:3))
  local_mocked_bindings(
    rds_from_url = function(url) data.table::data.table(),
    load_nhl_pbp = function(...) stop("must not reload")
  )
  expect_error(build_nhl_db("pbp", con, rebuild = TRUE), "nhl_games_in_data_repo.rds.*untouched")
  expect_table_kept(con, "pbp")
})

test_that("build_pwhl_db(rebuild = TRUE) aborts on an unreadable games index", {
  con <- local_pbp_db()
  DBI::dbWriteTable(con, "pbp", data.frame(season = 2024:2026, game_id = 1:3))
  local_mocked_bindings(
    rds_from_url = function(url) data.table::data.table(),
    load_pwhl_pbp = function(...) stop("must not reload")
  )
  expect_error(build_pwhl_db("pbp", con, rebuild = TRUE), "pwhl_games_in_data_repo.rds.*untouched")
  expect_table_kept(con, "pbp")
})

test_that("update_pwhl_db() aborts on an unreadable games index", {
  con <- local_pbp_db()
  DBI::dbWriteTable(con, "pbp", data.frame(season = 2024:2026, game_id = 1:3))
  local_mocked_bindings(
    rds_from_url = function(url) data.table::data.table(),
    load_pwhl_pbp = function(...) stop("must not reload")
  )
  expect_error(
    suppressMessages(utils::capture.output(update_pwhl_db(db_connection = con, tblname = "pbp"))),
    "pwhl_games_in_data_repo.rds.*untouched"
  )
  expect_table_kept(con, "pbp")
})

test_that("update_nhl_db() aborts on an unreadable games index", {
  con <- local_pbp_db()
  DBI::dbWriteTable(con, "pbp", data.frame(season = 2024:2026, game_id = 1:3))
  local_mocked_bindings(
    rds_from_url = function(url) data.table::data.table(),
    load_nhl_pbp = function(...) stop("must not reload")
  )
  expect_error(
    suppressMessages(utils::capture.output(update_nhl_db(db_connection = con, tblname = "pbp"))),
    "nhl_games_in_data_repo.rds.*untouched"
  )
  expect_table_kept(con, "pbp")
})

test_that(".replace_seasons() reads each season first and keeps one whose read fails", {
  con <- local_pbp_db()
  start <- data.frame(season = c(2024L, 2025L, 2026L), game_id = 1:3)
  DBI::dbWriteTable(con, "pbp", start)
  rows <- function() DBI::dbGetQuery(con, "SELECT season, game_id FROM pbp ORDER BY game_id")
  reads <- function(df) function(seasons, ...) df[df$season %in% seasons, ]
  by_season <- function(season, data) list(column = "season", values = season)

  expect_warning(.replace_seasons(con, "pbp", c(2024L, 2025L), function(...) data.frame(), by_season),
                 "seasons .* returned no rows")
  expect_equal(rows(), start)

  expect_error(.replace_seasons(con, "pbp", 2024L, function(...) stop("boom"), by_season), "boom")
  expect_equal(rows(), start)

  # A write that fails rolls its season's delete back.
  expect_error(.replace_seasons(con, "pbp", 2024L, reads(data.frame(season = 2024L, game_id = 10L, extra = 1L)),
                                by_season))
  expect_equal(rows(), start)

  .replace_seasons(con, "pbp", 2024L, reads(data.frame(season = 2024L, game_id = 10:11)), by_season)
  expect_equal(rows()$game_id, c(2L, 3L, 10L, 11L))

  # 2025's read fails: 2026 is replaced, 2025 keeps its row.
  expect_warning(
    .replace_seasons(con, "pbp", c(2025L, 2026L), reads(data.frame(season = 2026L, game_id = 20L)), by_season),
    "season 2025 returned no rows"
  )
  expect_equal(rows()$game_id, c(2L, 10L, 11L, 20L))

  # Rows matched on game ids instead (PWHL): only those games are replaced.
  .replace_seasons(con, "pbp", 2024L, reads(data.frame(season = 2024L, game_id = 11L)),
                   function(season, data) list(column = "game_id", values = data$game_id))
  expect_equal(rows()$game_id, c(2L, 10L, 11L, 20L))
})
