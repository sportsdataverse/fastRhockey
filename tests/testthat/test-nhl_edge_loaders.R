# The NHL EDGE season loaders and the pregame snapshots: offline against rows of the
# published releases (fixtures/edge_loaders/README.md), live against the releases.

edge_loaders <- list(
  nhl_edge_skater_season = load_nhl_edge_skater_season,
  nhl_edge_goalie_season = load_nhl_edge_goalie_season,
  nhl_edge_team_season = load_nhl_edge_team_season,
  nhl_edge_skating_value = load_nhl_edge_skating_value
)

edge_fixture <- function(file) test_path("fixtures", "edge_loaders", file)

# A loader's help page: its column table, as names and types.
documented_columns <- function(fn) {
  rd <- test_path("..", "..", "man", paste0(fn, ".Rd"))
  skip_if_not(file.exists(rd), "no man/ outside the source tree")
  rows <- grep("^ *[a-z0-9_\\\\]+ *\\\\tab", readLines(rd), value = TRUE)
  cells <- strsplit(gsub("\\_", "_", rows, fixed = TRUE), "\\tab", fixed = TRUE)
  types <- vapply(cells, function(x) trimws(x[2]), "")
  names(types) <- vapply(cells, function(x) trimws(x[1]), "")
  types[names(types) != "col_name"]
}

column_types <- function(df) {
  vapply(df, function(x) if (is.object(x)) class(x)[1] else typeof(x), "")
}

test_that("each EDGE loader reads its release file and returns the documented columns", {
  for (tag in names(edge_loaders)) {
    urls <- character()
    local_mocked_bindings(rds_from_url = function(url) {
      urls <<- c(urls, url)
      data.table::as.data.table(readRDS(edge_fixture(basename(url))))
    })
    out <- edge_loaders[[tag]](2026)
    expect_identical(urls, paste0(
      "https://github.com/sportsdataverse/sportsdataverse-data/releases/download/",
      tag, "/", tag, "_2026.rds"
    ))
    expect_s3_class(out, "fastRhockey_data")
    expect_identical(nrow(out), 3L, label = tag)
    expect_identical(column_types(out), documented_columns(paste0("load_", tag)), label = tag)
    # 2026 is the end year, as in every NHL loader
    expect_true(all(out$season == 2026), label = tag)
    if (tag != "nhl_edge_skating_value") expect_setequal(out$game_type, c(2, 3))
  }
})

test_that("the pregame snapshots are read from Parquet, with intervals that meet", {
  skip_if_not_installed("arrow")
  urls <- character()
  local_mocked_bindings(.download_url = function(url, dest, ...) {
    urls <<- c(urls, url)
    file.copy(edge_fixture(basename(url)), dest)
  })
  out <- load_nhl_pregame_snapshots(2027)
  expect_identical(urls, paste0(
    "https://github.com/sportsdataverse/sportsdataverse-data/releases/download/",
    "nhl_pregame_snapshots/nhl_pregame_snapshots_2027.parquet"
  ))
  expect_s3_class(out, "fastRhockey_data")
  expect_identical(column_types(out), documented_columns("load_nhl_pregame_snapshots"))
  expect_identical(attr(out$valid_from, "tzone"), "UTC")
  # The goalie was expected until the row that confirms the start.
  goalie <- out[out$kind == "probable_goalie", ]
  expect_identical(goalie$status, c("Expected", "Confirmed"))
  expect_identical(goalie$valid_to[1], goalie$valid_from[2])
  expect_true(is.na(goalie$valid_to[2]))
})

test_that("a Parquet file that cannot be read warns and gives no rows", {
  skip_if_not_installed("arrow")
  local_mocked_bindings(.download_url = function(url, dest, ...) stop("HTTP status was '404 Not Found'"))
  expect_warning(out <- load_nhl_pregame_snapshots(2027), "nhl_pregame_snapshots_2027.parquet")
  expect_identical(nrow(out), 0L)
})

test_that("the EDGE and pregame loaders write to a database", {
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("arrow")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  withr::defer(DBI::dbDisconnect(con))
  local_mocked_bindings(
    rds_from_url = function(url) data.table::as.data.table(readRDS(edge_fixture(basename(url)))),
    .download_url = function(url, dest, ...) file.copy(edge_fixture(basename(url)), dest)
  )
  expect_null(load_nhl_edge_team_season(2026, dbConnection = con, tablename = "teams"))
  expect_null(load_nhl_pregame_snapshots(2027, dbConnection = con, tablename = "pregame"))
  expect_identical(DBI::dbGetQuery(con, "select count(*) n from teams")$n, 3L)
  expect_identical(DBI::dbGetQuery(con, "select count(*) n from pregame")$n, 3L)
})

test_that("seasons before the first one are refused", {
  for (fn in edge_loaders) expect_error(fn(2021), "2022")
  skip_if_not_installed("arrow")
  expect_error(load_nhl_pregame_snapshots(2026), "2027")
})

test_that("the EDGE and pregame loaders read the published releases", {
  skip_on_cran()
  skip_nhl_test()
  for (tag in names(edge_loaders)) {
    out <- edge_loaders[[tag]](2022)
    expect_gt(nrow(out), 40)
    expect_identical(column_types(out), documented_columns(paste0("load_", tag)), label = tag)
  }
  skip_if_not_installed("arrow")
  out <- load_nhl_pregame_snapshots(2027)
  expect_gt(nrow(out), 1000)
  expect_identical(column_types(out), documented_columns("load_nhl_pregame_snapshots"))
})
