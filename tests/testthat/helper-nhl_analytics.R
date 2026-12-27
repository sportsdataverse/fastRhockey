# Shared by the parity tests of the NHL analytics ported from sportsdataverse-py (fixtures/nhl_analytics/README.md).

analytics_path <- function(...) testthat::test_path("fixtures", "nhl_analytics", ...)

skip_analytics_parity <- function() {
  skip_on_cran()
  skip_if_not_installed("arrow")
  skip_if_not_installed("bit64")
  # the fixtures are not in the source package (.Rbuildignore)
  skip_if_not(dir.exists(analytics_path()), "nhl_analytics fixtures not available")
}

read_analytics <- function(name, case = NULL, dir = analytics_path()) {
  df <- as.data.frame(arrow::read_parquet(file.path(dir, paste0(name, ".parquet"))))
  for (col in names(df)) {
    if (inherits(df[[col]], "integer64")) df[[col]] <- as.integer(df[[col]])
  }
  if (!is.null(case)) {
    df <- df[df$case == case, setdiff(names(df), "case"), drop = FALSE]
    rownames(df) <- NULL
  }
  df
}

# The seven games of fixtures/nhl_rapm.
analytics_games <- function() {
  dir <- testthat::test_path("fixtures", "nhl_rapm")
  list(pbp = read_analytics("nhl_rapm_pbp", dir = dir), shifts = read_analytics("nhl_rapm_shifts", dir = dir),
       xg_v1 = read_analytics("nhl_rapm_xg", dir = dir))
}

# The model constants of the release, from the fixture copy test-nhl_model_constants.R checks.
mock_released_constants <- function(env = parent.frame()) {
  local_mocked_bindings(.nhl_model_constants = function(name) {
    jsonlite::fromJSON(testthat::test_path("fixtures", "nhl", "model_constants", name),
                       simplifyDataFrame = FALSE, simplifyMatrix = FALSE)
  }, .nhl_gs_wp = function() .NHL_GS_WP, .env = env)
}

# The second shot model answering with the scores sportsdataverse-py gave; `calls` counts how often it is asked.
mock_py_shot_quality <- function(env = parent.frame()) {
  scores <- read_analytics("shot_scores")
  calls <- new.env()
  calls$n <- 0L
  local_mocked_bindings(nhl_shot_quality = function(pbp, players = NULL) {
    calls$n <- calls$n + 1L
    pbp <- pbp[setdiff(names(pbp), names(scores)[-(1:2)])]
    dplyr::left_join(pbp, scores, by = c("game_id", "event_id"))
  }, .env = env)
  calls
}

# Same rows, columns and values as the oracle once both are in the order of `by`.
expect_parity <- function(object, oracle, by = "player_id", tolerance = 1e-9, exact = TRUE) {
  sorted <- function(d) {
    d <- as.data.frame(d)
    d <- d[do.call(order, unname(as.list(d[by]))), , drop = FALSE]
    rownames(d) <- NULL
    d
  }
  if (exact) expect_named(object, names(oracle))
  a <- sorted(object)[names(oracle)]
  b <- sorted(oracle)
  expect_equal(nrow(a), nrow(b))
  for (col in names(b)) {
    if (is.numeric(b[[col]]) && is.double(b[[col]])) {
      a[[col]][is.nan(a[[col]])] <- NA
      b[[col]][is.nan(b[[col]])] <- NA
      expect_equal(is.na(a[[col]]), is.na(b[[col]]), label = paste(col, "missing values"))
      worst <- suppressWarnings(max(abs(a[[col]] - b[[col]]), na.rm = TRUE))
      expect_lt(max(worst, 0), tolerance, label = paste0("largest difference in ", col))
    } else {
      expect_identical(a[[col]], b[[col]], label = col)
    }
  }
}
