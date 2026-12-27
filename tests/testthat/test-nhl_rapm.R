# Parity with sportsdataverse-py's build_stints() and nhl_skater_rapm() on seven
# real 2025-26 games (fixtures/nhl_rapm/README.md). The offline tests feed the
# xG that sdv-py scored (the input's own xg is overwritten with 0.999 first,
# so they fail if the rescoring is skipped); the last parity test rescores with
# the R xG model when it can be loaded.

rapm_path <- function(...) testthat::test_path("fixtures", "nhl_rapm", ...)

read_rapm_fixture <- function(file) {
  df <- as.data.frame(arrow::read_parquet(rapm_path(file)))
  for (col in names(df)) {
    if (inherits(df[[col]], "integer64")) df[[col]] <- as.integer(df[[col]])
    if (is.list(df[[col]])) df[[col]] <- lapply(df[[col]], function(x) as.integer(x))
  }
  df
}

rapm_inputs <- function() {
  pbp <- read_rapm_fixture("nhl_rapm_pbp.parquet")
  pbp$xg <- 0.999
  list(pbp = pbp, shifts = read_rapm_fixture("nhl_rapm_shifts.parquet"),
       xg = read_rapm_fixture("nhl_rapm_xg.parquet"))
}

mock_py_xg <- function(py_xg, env = parent.frame()) {
  calls <- new.env()
  calls$n <- 0L
  local_mocked_bindings(helper_nhl_calculate_xg = function(pbp) {
    calls$n <- calls$n + 1L
    pbp$xg <- NULL
    dplyr::left_join(pbp, py_xg, by = c("game_id", "event_id"))
  }, .env = env)
  calls
}

rapm_oracle <- function(case) {
  o <- read_rapm_fixture("nhl_rapm_oracle.parquet")
  o <- o[o$case == case, setdiff(names(o), "case")]
  o$player_id <- as.integer(o$player_id)
  o <- o[order(o$player_id), ]
  rownames(o) <- NULL
  o
}

as_plain <- function(x) {
  x <- as.data.frame(x)
  rownames(x) <- NULL
  x
}

skip_rapm_parity <- function() {
  skip_on_cran()
  skip_if_not_installed("arrow")
  skip_if_not_installed("bit64")
  skip_if_not_installed("Matrix")
}

test_that("nhl_build_stints matches sportsdataverse-py build_stints", {
  skip_rapm_parity()
  inp <- rapm_inputs()
  inp$pbp$xg <- NULL
  scored <- dplyr::left_join(inp$pbp, inp$xg, by = c("game_id", "event_id"))
  scored <- scored[order(scored$event_idx), ]
  r <- as_plain(nhl_build_stints(inp$shifts, scored))
  py <- read_rapm_fixture("nhl_rapm_stints_oracle.parquet")
  expect_named(r, names(py))
  expect_equal(nrow(r), nrow(py))
  for (col in c("game_id", "period", "start_s", "end_s", "duration", "home_goalie", "away_goalie")) {
    expect_identical(r[[col]], as.integer(py[[col]]), label = col)
  }
  expect_identical(r$strength_state, py$strength_state)
  expect_identical(r$home_ids, py$home_ids)
  expect_identical(r$away_ids, py$away_ids)
  expect_equal(r$xgf_home, py$xgf_home, tolerance = 1e-12)
  expect_equal(r$xgf_away, py$xgf_away, tolerance = 1e-12)
})

test_that("nhl_skater_rapm matches sportsdataverse-py given its xG", {
  skip_rapm_parity()
  inp <- rapm_inputs()
  calls <- mock_py_xg(inp$xg)
  args <- list(
    cv = list(), lam100 = list(lam = 100), ev = list(strength_states = "5v5"),
    as_of = list(as_of = 2400, lam = 100)
  )
  for (case in names(args)) {
    out <- do.call(nhl_skater_rapm, c(list(inp$pbp, inp$shifts, xg_model = "v1"), args[[case]]))
    expect_named(out, c("player_id", "xg_rapm_off", "xg_rapm_def", "xg_rapm", "toi_minutes"))
    expect_type(out$player_id, "integer")
    expect_equal(as_plain(out), rapm_oracle(case), tolerance = 1e-9, label = case)
  }
  expect_equal(calls$n, length(args))
})

test_that("the RAPM cross-validation picks sportsdataverse-py's lambda", {
  skip_rapm_parity()
  inp <- rapm_inputs()
  inp$pbp$xg <- NULL
  scored <- dplyr::left_join(inp$pbp, inp$xg, by = c("game_id", "event_id"))
  scored <- scored[order(scored$event_idx), ]
  stints <- nhl_build_stints(inp$shifts, scored)
  lam <- read_rapm_fixture("nhl_rapm_lambda.parquet")
  grid <- eval(formals(nhl_skater_rapm)$lambda_grid)
  cv <- fastRhockey:::.rapm_cv_lambda(fastRhockey:::.rapm_design(stints), grid)
  ev_stints <- stints[!is.na(stints$strength_state) & stints$strength_state == "5v5", ]
  ev <- fastRhockey:::.rapm_cv_lambda(fastRhockey:::.rapm_design(ev_stints), grid)
  expect_equal(c(cv = cv, ev = ev), c(cv = lam$lam[lam$case == "cv"], ev = lam$lam[lam$case == "ev"]))
})

test_that("nhl_skater_rapm rescoring with the R xG model matches sportsdataverse-py", {
  skip_rapm_parity()
  skip_if_not_installed("xgboost")
  skip_if(inherits(try(fastRhockey:::.load_xg_models(), silent = TRUE), "try-error"),
          message = "xG models could not be loaded (offline?)")
  inp <- rapm_inputs()
  out <- nhl_skater_rapm(inp$pbp, inp$shifts, lam = 100, xg_model = "v1")
  expect_equal(as_plain(out), rapm_oracle("lam100"), tolerance = 1e-6)
})

test_that("nhl_build_stints reads line-change rows only for a chart with team_abbr", {
  skip_rapm_parity()
  inp <- rapm_inputs()
  gid <- inp$pbp$game_id[1]
  shifts <- inp$shifts[inp$shifts$game_id == gid, ]
  scored <- inp$pbp[inp$pbp$game_id == gid, ]
  events <- scored[scored$event_type != "CHANGE", ]
  expect_gt(nrow(scored), nrow(events))
  without <- nhl_build_stints(shifts, events)
  expect_identical(nhl_build_stints(shifts, scored), without)
  shifts$team_abbr <- fastRhockey:::.nhl_team_abbr(shifts$event_team)
  expect_identical(nhl_build_stints(shifts, events), without)
  expect_false(identical(nhl_build_stints(shifts, scored), without))
})

test_that("nhl_build_stints names the teams it cannot match and leaves their shifts out", {
  skip_rapm_parity()
  inp <- rapm_inputs()
  gid <- inp$pbp$game_id[1]
  shifts <- inp$shifts[inp$shifts$game_id == gid, ]
  scored <- inp$pbp[inp$pbp$game_id == gid, ]
  home <- fastRhockey:::.nhl_team_abbr(shifts$event_team) == scored$home_abbr[1]
  shifts$event_team[home] <- "Renamed Club"
  expect_warning(out <- nhl_build_stints(shifts, scored), "Renamed Club")
  expect_true(all(lengths(out$home_ids) == 0))
  expect_true(any(lengths(out$away_ids) > 0))
})

test_that("the shift chart's team names map to abbreviations, accent included", {
  expect_identical(
    fastRhockey:::.nhl_team_abbr(c("Montr\u00e9al Canadiens", "Montreal Canadiens", "St. Louis Blues", "Nobody", NA)),
    c("MTL", "MTL", "STL", NA, NA)
  )
})

test_that("RAPM CV folds hold out whole games, as sdv-py _cv_folds does", {
  folds <- fastRhockey:::.rapm_cv_folds(rep(c(30, 10, 70, 20, 10, 60, 50, 40, 30), each = 2))
  groups <- rep(c(30, 10, 70, 20, 10, 60, 50, 40, 30), each = 2)
  expect_length(folds, 5)
  expect_setequal(groups[folds[[1]]], c(10, 60))
  expect_setequal(groups[folds[[2]]], c(20, 70))
  expect_setequal(groups[folds[[3]]], 30)
  expect_equal(fastRhockey:::.rapm_cv_folds(rep(5, 6)), list(1:2, 3:4, 5:6))
  expect_equal(fastRhockey:::.rapm_cv_folds(c(5, 5)), list())
})

test_that("nhl_skater_rapm and nhl_build_stints return the documented empty frames", {
  out <- nhl_skater_rapm(data.frame(), data.frame())
  expect_equal(nrow(out), 0)
  expect_named(out, c("player_id", "xg_rapm_off", "xg_rapm_def", "xg_rapm", "toi_minutes"))
  st <- nhl_build_stints(data.frame(), data.frame())
  expect_equal(nrow(st), 0)
  expect_type(st$home_ids, "list")
})
