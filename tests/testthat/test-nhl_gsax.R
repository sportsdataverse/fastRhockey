# Parity with sportsdataverse-py's nhl_goalie_gsax() on six real 2025-26
# games (fixtures/nhl_gsax/README.md). The first test feeds the xG that
# sdv-py scored, so it checks the attribution, aggregation and TOI offline;
# the second rescores with the R xG model when it can be loaded.
#
# Both overwrite the input's own xg (the published one, equal to the
# oracle's) with 0.999 first, so they fail if nhl_goalie_gsax() stops
# rescoring: checked by removing the helper_nhl_calculate_xg() call and
# seeing both go red.

gsax_path <- function(...) testthat::test_path("fixtures", "nhl_gsax", ...)

read_gsax_fixture <- function(file) {
  df <- as.data.frame(arrow::read_parquet(gsax_path(file)))
  for (col in names(df)) {
    if (inherits(df[[col]], "integer64")) df[[col]] <- as.integer(df[[col]])
  }
  df
}

gsax_pbp <- function() {
  pbp <- read_gsax_fixture("nhl_gsax_pbp.parquet")
  pbp$xg <- 0.999
  pbp
}

gsax_oracle <- function() {
  o <- read_gsax_fixture("nhl_gsax_oracle.parquet")
  o$player_id <- as.integer(o$player_id)
  o$shots <- as.integer(o$shots)
  o$ga <- as.integer(o$ga)
  o[order(o$player_id), ]
}

by_player <- function(x) {
  x <- as.data.frame(x)
  x[order(x$player_id), ]
}

gsax_cols <- c("player_id", "goalie", "shots", "xga", "ga", "gsax", "gsax_per_60")

test_that("nhl_goalie_gsax matches sportsdataverse-py given its xG", {
  skip_on_cran()
  skip_if_not_installed("arrow")
  skip_if_not_installed("bit64")
  pbp <- gsax_pbp()
  py_xg <- read_gsax_fixture("nhl_gsax_xg.parquet")
  calls <- 0L
  local_mocked_bindings(helper_nhl_calculate_xg = function(pbp) {
    calls <<- calls + 1L
    pbp$xg <- NULL
    dplyr::left_join(pbp, py_xg, by = c("game_id", "event_id"))
  })
  out <- nhl_goalie_gsax(pbp, xg_model = "v1")
  expect_equal(calls, 1L)
  expect_named(out, gsax_cols)
  expect_type(out$player_id, "integer")
  expect_type(out$shots, "integer")
  expect_type(out$ga, "integer")
  expect_false(is.unsorted(rev(out$gsax)))
  expect_equal(by_player(out), gsax_oracle(), ignore_attr = TRUE)
})

test_that("nhl_goalie_gsax rescoring with the R xG model matches sportsdataverse-py", {
  skip_on_cran()
  skip_if_not_installed("arrow")
  skip_if_not_installed("bit64")
  skip_if_not_installed("xgboost")
  skip_if(inherits(try(fastRhockey:::.load_xg_models(), silent = TRUE), "try-error"),
          message = "xG models could not be loaded (offline?)")
  pbp <- gsax_pbp()
  py_xg <- read_gsax_fixture("nhl_gsax_xg.parquet")
  r_xg <- helper_nhl_calculate_xg(pbp)[, c("game_id", "event_id", "xg")]
  both <- dplyr::inner_join(r_xg, py_xg, by = c("game_id", "event_id"), suffix = c("_r", "_py"))
  expect_equal(nrow(both), nrow(py_xg))
  expect_equal(is.na(both$xg_r), is.na(both$xg_py))
  expect_equal(both$xg_r, both$xg_py, tolerance = 1e-6)
  expect_equal(by_player(nhl_goalie_gsax(pbp, xg_model = "v1")), gsax_oracle(),
               ignore_attr = TRUE, tolerance = 1e-6)
})

test_that("nhl_goalie_gsax returns the documented empty frame", {
  out <- nhl_goalie_gsax(data.frame())
  expect_equal(nrow(out), 0)
  expect_named(out, gsax_cols)
  expect_type(out$player_id, "integer")
  expect_error(nhl_goalie_gsax(data.frame(game_id = 1L)), "missing column")
  expect_error(nhl_goalie_gsax(1), "must be a data frame")
  expect_equal(nrow(nhl_goalie_gsax(NULL)), 0)
})

edge_pbp <- function() {
  data.frame(
    game_id = 1L, event_id = 1:6,
    event_type = c("SHOT", "GOAL", "BLOCKED_SHOT", "SHOT", "GOAL", "SHOT"),
    # row 4: no shooting team -> the home goalie, as polars when(null) does;
    # row 5: empty net (no away goalie) -> nobody.
    event_team_abbr = c("HOM", "AWY", "HOM", NA, "HOM", "AWY"),
    home_abbr = "HOM",
    home_goalie_id = 10L,
    away_goalie_id = c(20L, 20L, 20L, 20L, NA, 20L),
    home_goalie = "H", away_goalie = c("A", "A", "A", "A", NA, "A"),
    game_seconds = c(0L, 600L, 900L, 1200L, 3500L, 3600L),
    xg = c(0.1, 0.3, 0.5, 0.2, 0.9, NaN)
  )
}

test_that("nhl_goalie_gsax credits, drops and times attempts as sdv-py does", {
  local_mocked_bindings(helper_nhl_calculate_xg = function(pbp) pbp)
  out <- as.data.frame(nhl_goalie_gsax(edge_pbp(), xg_model = "v1"))
  home <- out[out$player_id == 10L, ]
  away <- out[out$player_id == 20L, ]
  # home faces rows 2, 4 and 6; the NaN xG on row 6 counts, as polars'
  # is_not_null() keeps NaN.
  expect_equal(home$shots, 3L)
  expect_true(is.nan(home$xga))
  expect_equal(home$ga, 1L)
  expect_equal(away$shots, 1L)
  expect_equal(away$xga, 0.1)
  expect_equal(away$gsax_per_60, 0.1 * 3600 / 3600)
  # NaN gsax sorts first, as in polars' descending sort.
  expect_equal(out$player_id[1], 10L)
})

test_that("nhl_goalie_gsax is empty when no attempt has xG (no xgboost)", {
  local_mocked_bindings(helper_nhl_calculate_xg = function(pbp) {
    pbp$xg <- NA_real_
    pbp
  })
  out <- nhl_goalie_gsax(edge_pbp(), xg_model = "v1")
  expect_equal(nrow(out), 0)
  expect_named(out, gsax_cols)
  expect_type(out$player_id, "integer")
  expect_type(out$shots, "integer")
  expect_type(out$xga, "double")
})

test_that("nhl_goalie_gsax leaves gsax_per_60 NA for a zero-second span", {
  local_mocked_bindings(helper_nhl_calculate_xg = function(pbp) pbp)
  one <- edge_pbp()[1, ]
  out <- nhl_goalie_gsax(one, xg_model = "v1")
  expect_equal(out$shots, 1L)
  expect_true(is.na(out$gsax_per_60))
})
