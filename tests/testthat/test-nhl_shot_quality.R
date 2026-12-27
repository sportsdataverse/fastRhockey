# Parity with sportsdataverse-py's nhl_shot_features() and nhl_shot_quality() on nine real games: the seven of
# fixtures/nhl_rapm, one 2022-23 game (the early model) and one with a penalty shot in play.

all_shots_pbp <- function() {
  need <- c(.shot_required)
  rbind(analytics_games()$pbp[need], read_analytics("shots_more_pbp")[need])
}

test_that("nhl_shot_features matches sportsdataverse-py", {
  skip_analytics_parity()
  out <- nhl_shot_features(all_shots_pbp(), read_analytics("players"))
  expect_type(out$game_id, "integer")
  expect_parity(out, read_analytics("shot_features"), by = c("game_id", "event_id"), tolerance = 1e-12)
})

test_that("nhl_shot_features without players leaves only the shooter inputs unknown", {
  skip_analytics_parity()
  shooter <- c("shooter_is_defence", "shooter_shoots_right", "y_off_wing")
  pbp <- all_shots_pbp()
  with <- nhl_shot_features(pbp, read_analytics("players"))
  without <- nhl_shot_features(pbp)
  expect_true(all(is.na(without[shooter])))
  expect_identical(without[setdiff(names(without), shooter)], with[setdiff(names(with), shooter)])
})

test_that("nhl_shot_quality scores as sportsdataverse-py does", {
  skip_analytics_parity()
  skip_if_not_installed("xgboost", "3.1.0")
  skip_if(inherits(try(.load_shot_quality_models(), silent = TRUE), "try-error"),
          "shot models could not be loaded (offline?)")
  pbp <- all_shots_pbp()
  out <- nhl_shot_quality(pbp, read_analytics("players"))
  expect_s3_class(out, "tbl_df")
  expect_equal(as.data.frame(out[names(pbp)]), pbp)
  scored <- out[!is.na(out$xg), c("game_id", "event_id", .shot_scores)]
  expect_parity(scored, read_analytics("shot_scores"), by = c("game_id", "event_id"), tolerance = 1e-6)
  outcomes <- rowSums(scored[c("xg", paste0("x_", .shot_outcomes))])
  expect_equal(outcomes, rep(1, length(outcomes)), tolerance = 1e-12)
  lone <- which(is.na(scored$x_on_goal))
  expect_gt(length(lone), 0) # the penalty shot
  expect_equal(unique(scored$xg[lone]), .v2_env$models$ps)
})

test_that("a shot without a location gets no score", {
  skip_analytics_parity()
  skip_if_not_installed("xgboost", "3.1.0")
  skip_if(inherits(try(.load_shot_quality_models(), silent = TRUE), "try-error"),
          "shot models could not be loaded (offline?)")
  pbp <- all_shots_pbp()
  shot <- which(pbp$event_type == "SHOT")[1]
  pbp$x_fixed[shot] <- NA
  out <- nhl_shot_quality(pbp)
  expect_true(all(is.na(out[shot, .shot_scores])))
})

test_that("nhl_shot_quality says what is missing", {
  expect_error(nhl_shot_quality(data.frame(game_id = 1)), "event_id")
  expect_error(nhl_shot_features(NULL), "data frame")
  empty <- as.data.frame(stats::setNames(rep(list(character()), length(.shot_required)), .shot_required))
  expect_equal(nrow(nhl_shot_quality(empty)), 0)
  expect_true(all(.shot_scores %in% names(nhl_shot_quality(empty))))
  local_mocked_bindings(.has_xgboost = function() FALSE)
  one <- empty[1, ]
  expect_error(nhl_shot_quality(one), "xgboost")
})

test_that("the second model's files are cached as one checked set", {
  cache <- withr::local_tempdir()
  release <- withr::local_tempdir()
  local_mocked_bindings(.xg_cache_dir = function() cache, .xg_load_booster = rawToChar)
  old <- .v2_env$models
  .v2_env$models <- NULL
  withr::defer(.v2_env$models <- old)
  publish <- function(tag, features = .shot_features) {
    for (f in .v2_files) writeBin(charToRaw(paste(tag, f)), file.path(release, f))
    pins <- vapply(file.path(release, .v2_files), cli::hash_file_sha256, "")
    jsonlite::write_json(list(files = as.list(stats::setNames(pins, .v2_files)), features = features,
                              outcomes = .shot_outcomes, version = tag, xg_model_ps = 0.3),
                         file.path(release, .v2_manifest_name), auto_unbox = TRUE)
  }
  online <- TRUE
  local_mocked_bindings(download.file = function(url, destfile, ...) {
    if (!online) stop("no network")
    file.copy(file.path(release, basename(url)), destfile, overwrite = TRUE)
  }, .package = "utils")
  publish("a")
  expect_identical(.load_shot_quality_models()$version, "a")
  expect_identical(.v2_env$models$boosters$goal_recent, "a xg_v2_goal_recent.json")
  # a retrain replaces every file
  .v2_env$models <- NULL
  publish("b")
  expect_identical(.load_shot_quality_models()$boosters$outcome_early, "b xg_v2_outcome_early.json")
  # one file that does not match its sha256 keeps the whole earlier set
  .v2_env$models <- NULL
  publish("c")
  writeBin(charToRaw("cut short"), file.path(release, .v2_files[6]))
  expect_identical(.load_shot_quality_models()$boosters$goal_early, "b xg_v2_goal_early.json")
  # so does a model on inputs this version does not build
  .v2_env$models <- NULL
  publish("d", features = c(.shot_features, "new_input"))
  expect_identical(.load_shot_quality_models()$version, "b")
  # offline, the cached set; with none, the cause
  .v2_env$models <- NULL
  online <- FALSE
  expect_silent(offline <- .load_shot_quality_models())
  expect_identical(offline$version, "b")
  .v2_env$models <- NULL
  # asked for the released files, it says that it kept the cached ones
  expect_warning(offline <- .load_shot_quality_models(refresh = TRUE), "could not be downloaded.*no network")
  expect_identical(offline$version, "b")
  .v2_env$models <- NULL
  unlink(file.path(cache, .v2_files[1]))
  expect_error(.load_shot_quality_models(), "no network")
  expect_length(list.files(cache, pattern = "-|bak"), 0)
})
