# A loader given a database writes a table only when it read a file. With no file
# read there are no rows: dbWriteTable() would stop, or leave an empty table.
test_that("no release loader writes to a database when it read no file", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  withr::defer(DBI::dbDisconnect(con))
  nothing <- function(...) data.table::data.table()
  # a CSV that cannot be downloaded raises, and the group loaders fall back to typed, empty columns
  local_mocked_bindings(csv_from_url = function(...) stop("no file"), rds_from_url = nothing,
                        parquet_from_url = nothing,
                        .release_asset_exists = function(url) TRUE)
  ns <- asNamespace("fastRhockey")
  loaders <- Filter(function(fn) {
    f <- get(fn, envir = ns)
    is.function(f) && "dbConnection" %in% names(formals(f))
  }, grep("^load_", getNamespaceExports(ns), value = TRUE))
  # The defunct PHF loaders stop before they read anything.
  loaders <- grep("^load_phf_", loaders, value = TRUE, invert = TRUE)
  # it reads Parquet, so it stops without 'arrow' (a suggested package)
  if (!rlang::is_installed("arrow")) loaders <- setdiff(loaders, "load_nhl_pregame_snapshots")
  expect_gt(length(loaders), 30)
  for (fn in sort(loaders)) {
    said <- tryCatch({
      suppressMessages(suppressWarnings(get(fn, envir = ns)(dbConnection = con, tablename = fn)))
      ""
    }, error = conditionMessage)
    expect_identical(said, "", info = fn)
  }
  expect_identical(DBI::dbListTables(con), character())
})

test_that("a PWHL loader and a group loader write the rows they read", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  withr::defer(DBI::dbDisconnect(con))
  row <- function(...) data.table::data.table(season = 2025L, team_id = "3", group_id = "nhl:metropolitan")
  local_mocked_bindings(csv_from_url = row, rds_from_url = row, .release_asset_exists = function(url) TRUE)
  expect_null(load_pwhl_team_box(2025, dbConnection = con, tablename = "box"))
  expect_null(load_nhl_groups(dbConnection = con, tablename = "groups"))
  expect_identical(DBI::dbReadTable(con, "box")$team_id, 3L)
  expect_identical(DBI::dbReadTable(con, "groups")$group_id, "nhl:metropolitan")
})
