# Parity with sportsdataverse-py's nhl_goalie_gsax() on six real 2025-26
# games (fixtures/nhl_gsax/README.md). The offline test feeds the xG that
# sdv-py scored, so it checks the attribution, aggregation and TOI; the
# second test rescores with the R xG model when it can be loaded.

skip_on_cran()

gsax_path <- function(...) testthat::test_path("fixtures", "nhl_gsax", ...)

read_gsax_fixture <- function(file) {
  as.data.frame(arrow::read_parquet(gsax_path(file)))
}

ids_to_int <- function(df) {
  for (col in names(df)) {
    if (inherits(df[[col]], "integer64")) df[[col]] <- as.integer(df[[col]])
  }
  df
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

test_that("nhl_goalie_gsax matches sportsdataverse-py given its xG", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("bit64")
  pbp <- ids_to_int(read_gsax_fixture("nhl_gsax_pbp.parquet"))
  py_xg <- ids_to_int(read_gsax_fixture("nhl_gsax_xg.parquet"))
  local_mocked_bindings(helper_nhl_calculate_xg = function(pbp) {
    pbp$xg <- NULL
    dplyr::left_join(pbp, py_xg, by = c("game_id", "event_id"))
  })
  out <- nhl_goalie_gsax(pbp)
  expect_named(out, c("player_id", "goalie", "shots", "xga", "ga", "gsax", "gsax_per_60"))
  expect_type(out$player_id, "integer")
  expect_type(out$shots, "integer")
  expect_type(out$ga, "integer")
  expect_false(is.unsorted(rev(out$gsax)))
  expect_equal(by_player(out), gsax_oracle(), ignore_attr = TRUE)
})

test_that("nhl_goalie_gsax rescoring with the R xG model matches sportsdataverse-py", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("bit64")
  skip_if_not_installed("xgboost")
  skip_if(inherits(try(fastRhockey:::.load_xg_models(), silent = TRUE), "try-error"),
          message = "xG models could not be loaded (offline?)")
  pbp <- ids_to_int(read_gsax_fixture("nhl_gsax_pbp.parquet"))
  py_xg <- ids_to_int(read_gsax_fixture("nhl_gsax_xg.parquet"))
  r_xg <- helper_nhl_calculate_xg(pbp)[, c("game_id", "event_id", "xg")]
  both <- dplyr::inner_join(r_xg, py_xg, by = c("game_id", "event_id"), suffix = c("_r", "_py"))
  expect_equal(nrow(both), nrow(py_xg))
  expect_equal(is.na(both$xg_r), is.na(both$xg_py))
  expect_equal(both$xg_r, both$xg_py, tolerance = 1e-6)
  expect_equal(by_player(nhl_goalie_gsax(pbp)), gsax_oracle(),
               ignore_attr = TRUE, tolerance = 1e-6)
})

test_that("nhl_goalie_gsax returns the documented empty frame", {
  out <- nhl_goalie_gsax(data.frame())
  expect_equal(nrow(out), 0)
  expect_named(out, c("player_id", "goalie", "shots", "xga", "ga", "gsax", "gsax_per_60"))
  expect_type(out$player_id, "integer")
  expect_error(nhl_goalie_gsax(data.frame(game_id = 1L)), "missing column")
})

test_that("nhl_goalie_gsax credits, drops and times attempts as sdv-py does", {
  pbp <- data.frame(
    game_id = 1L, event_id = 1:6,
    event_type = c("SHOT", "GOAL", "BLOCKED_SHOT", "SHOT", "GOAL", "SHOT"),
    # row 4: no shooting team -> the home goalie, as polars when(null) does;
    # row 5: empty net (no away goalie) -> nobody.
    event_team_abbr = c("HOM", "AWY", "HOM", NA, "HOM", "AWY"),
    home_abbr = "HOM",
    home_goalie_id = c(10L, 10L, 10L, 10L, 10L, 10L),
    away_goalie_id = c(20L, 20L, 20L, 20L, NA, 20L),
    home_goalie = "H", away_goalie = c("A", "A", "A", "A", NA, "A"),
    game_seconds = c(0L, 600L, 900L, 1200L, 3500L, 3600L),
    xg = c(0.1, 0.3, 0.5, 0.2, 0.9, NaN)
  )
  local_mocked_bindings(helper_nhl_calculate_xg = function(pbp) pbp)
  out <- as.data.frame(nhl_goalie_gsax(pbp))
  home <- out[out$player_id == 10L, ]
  away <- out[out$player_id == 20L, ]
  # home faces 2 (goal xg 0.3, NaN shot kept as polars keeps NaN) + row 4.
  expect_equal(home$shots, 3L)
  expect_true(is.nan(home$xga))
  expect_equal(home$ga, 1L)
  expect_equal(away$shots, 1L)
  expect_equal(away$xga, 0.1)
  expect_equal(away$gsax_per_60, 0.1 * 3600 / 3600)
  # NaN gsax sorts first, as in polars' descending sort.
  expect_equal(out$player_id[1], 10L)
})
