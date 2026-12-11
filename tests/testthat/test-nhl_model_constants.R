# sportsdataverse-py's model constants (the game story's in-game win-probability model, the
# prediction, player-impact and microstat LEAGUE_CONSTANTS) come from the `nhl_xg_models` release
# under their own manifest (nhl_model_constants_meta.json), checked against its sha256s and cached
# with the xG models. download.file is mocked; the fixtures are the set the publisher builds.

mc_fixture_dir <- test_path("fixtures", "nhl", "model_constants")

# A fake release serving `files` (asset name -> local path); NULL = no network. A failure warns
# and then errors, as download.file() does.
mc_mock_release <- function(env) {
  function(url, destfile, ...) {
    env$calls <- c(env$calls, url)
    if (is.null(env$files)) {
      warning("URL '", url, "': status was 'Could not resolve host'")
      stop("cannot open URL '", url, "'")
    }
    src <- env$files[[basename(url)]]
    if (is.null(src)) {
      warning("URL '", url, "': status was 'HTTP 404'")
      stop("HTTP status was '404 Not Found'")
    }
    file.copy(src, destfile, overwrite = TRUE)
    0L
  }
}

# A release in `dir`: the fixture set with the model's coefficients scaled by `k` (and its features
# and the NHL hfa replaceable, and any other change `edit` makes to the model), and a manifest for it.
mc_fake_release <- function(dir, k = 1, features = .wp_features, hfa = 0.05, tag = "v", edit = identity) {
  for (f in .mc_files) file.copy(file.path(mc_fixture_dir, f), dir)
  w <- jsonlite::fromJSON(file.path(dir, "nhl_in_game_wp.json"))
  w$coef <- w$coef * k
  w$features <- features
  w$trained_date <- tag
  w <- edit(w)
  writeBin(charToRaw(as.character(jsonlite::toJSON(w, auto_unbox = TRUE, digits = NA))),
           file.path(dir, "nhl_in_game_wp.json"))
  p <- jsonlite::fromJSON(file.path(dir, "nhl_prediction_constants.json"), simplifyVector = FALSE)
  p$constants$nhl$hfa <- hfa
  writeBin(charToRaw(as.character(jsonlite::toJSON(p, auto_unbox = TRUE, digits = NA))),
           file.path(dir, "nhl_prediction_constants.json"))
  paths <- file.path(dir, .mc_files)
  m <- list(version = tag, files = as.list(stats::setNames(vapply(paths, cli::hash_file_sha256, ""), .mc_files)))
  mp <- file.path(dir, .mc_manifest_name)
  jsonlite::write_json(m, mp, auto_unbox = TRUE, digits = NA)
  stats::setNames(as.list(c(paths, mp)), c(.mc_files, .mc_manifest_name))
}

mc_fixture_release <- function() {
  f <- c(.mc_files, .mc_manifest_name)
  stats::setNames(as.list(file.path(mc_fixture_dir, f)), f)
}

# A fresh session for the constants (restored afterwards), with `cache` as the cache dir.
local_mc_session <- function(cache, env = parent.frame()) {
  local_mocked_bindings(.xg_cache_dir = function() cache, .env = env)
  old <- as.list(.mc_env, all.names = TRUE)
  .mc_reset()
  withr::defer({
    .mc_reset()
    for (n in names(old)) assign(n, old[[n]], envir = .mc_env)
  }, envir = env)
}

test_that("loading the package does not fetch the model constants", {
  expect_false(exists(".onLoad", envir = asNamespace("fastRhockey"), inherits = FALSE))
})

test_that("the cache is tempdir() under R CMD check", {
  withr::local_envvar(`_R_CHECK_PACKAGE_NAME_` = "fastRhockey")
  expect_identical(.xg_cache_dir(), file.path(tempdir(), "fastRhockey"))
})

test_that("the published set names every file with its sha256", {
  m <- .mc_read_manifest(file.path(mc_fixture_dir, .mc_manifest_name))
  expect_identical(names(m$files), .mc_files)
  for (f in .mc_files) expect_identical(m$files[[f]], cli::hash_file_sha256(file.path(mc_fixture_dir, f)))
})

test_that("a manifest that lacks a file, or names more, is read by what it pins", {
  dir <- withr::local_tempdir()
  rel <- mc_fake_release(dir)
  m <- jsonlite::fromJSON(rel[[.mc_manifest_name]], simplifyVector = FALSE)
  m$files$nhl_future_constants.json <- strrep("b", 64) # a file a later fastRhockey reads
  jsonlite::write_json(m, rel[[.mc_manifest_name]], auto_unbox = TRUE)
  expect_identical(names(.mc_read_manifest(rel[[.mc_manifest_name]])$files), .mc_files)
  m$files$nhl_microstat_constants.json <- NULL
  jsonlite::write_json(m, rel[[.mc_manifest_name]], auto_unbox = TRUE)
  expect_error(.mc_read_manifest(rel[[.mc_manifest_name]]), "not in the expected format")
  writeLines("[1, 2]", rel[[.mc_manifest_name]])
  expect_error(.mc_read_manifest(rel[[.mc_manifest_name]]), "not in the expected format")
})

test_that("the published model and home-ice prior are the bundled constants' values", {
  rel <- mc_fixture_release()
  wp <- .wp_parse(jsonlite::fromJSON(rel[["nhl_in_game_wp.json"]]),
                  jsonlite::fromJSON(rel[["nhl_prediction_constants.json"]])$constants$nhl)
  expect_identical(names(wp$coef), names(.NHL_GS_WP$coef))
  keys <- c("coef", "intercept", "time_floor_sec", "hfa", "margin_sd")
  expect_identical(wp[keys], .NHL_GS_WP[keys]) # to the last digit: a refit copied by hand must match exactly
  expect_identical(wp$version, "2026-12-11")
})

test_that("every constants set is read by name, synced once per session", {
  cache <- withr::local_tempdir()
  local_mc_session(cache)
  env <- new.env(); env$files <- mc_fixture_release()
  local_mocked_bindings(download.file = mc_mock_release(env), .package = "utils")
  ic <- .nhl_model_constants("nhl_player_impact_constants.json")
  expect_identical(ic$module, "sportsdataverse.nhl.nhl_player_impact_constants")
  expect_setequal(names(ic$constants), c("nhl", "pwhl"))
  expect_true(is.numeric(ic$constants$nhl$goals_per_win))
  expect_true(is.numeric(ic$constants$nhl$rapm_lambda_grid) && length(ic$constants$nhl$rapm_lambda_grid) > 1)
  expect_true(is.list(ic$constants$nhl$danger_high))
  ms <- .nhl_model_constants("nhl_microstat_constants.json")
  expect_identical(ms$module, "sportsdataverse.nhl.nhl_microstat_constants")
  pc <- .nhl_model_constants("nhl_prediction_constants.json")
  expect_identical(pc$constants$nhl$margin_sd, 0.5109)
  expect_match(env$calls[[1]], "releases/download/nhl_xg_models/nhl_model_constants_meta.json$")
  expect_length(env$calls, 1L + length(.mc_files)) # the manifest, then each file once
  expect_setequal(list.files(cache), c(.mc_files, .mc_manifest_name)) # no temp files left
  expect_error(.nhl_model_constants("xg_model_5v5.json"), "must be one of")
})

test_that("a refit reaches the cache, and cached matches are not downloaded again", {
  old <- withr::local_tempdir(); new <- withr::local_tempdir(); cache <- withr::local_tempdir()
  for (p in mc_fake_release(old, k = 1, tag = "old")) file.copy(p, cache)
  rel <- mc_fake_release(new, k = 2, tag = "new")
  env <- new.env(); env$files <- rel
  local_mocked_bindings(download.file = mc_mock_release(env), .package = "utils")
  local_mc_session(cache)
  wp <- .nhl_gs_wp()
  expect_identical(wp$version, "new")
  expect_equal(unname(wp$coef), 2 * jsonlite::fromJSON(file.path(mc_fixture_dir, "nhl_in_game_wp.json"))$coef)
  # only the model file changed between old and new
  expect_length(env$calls, 2L)
  # a new session with the same release fetches the manifest only
  env$calls <- NULL
  .mc_reset()
  expect_identical(.nhl_gs_wp()$version, "new")
  expect_length(env$calls, 1L)
})

test_that("offline, the last cached set is used", {
  src <- withr::local_tempdir(); cache <- withr::local_tempdir()
  for (p in mc_fake_release(src, k = 3, tag = "cached")) file.copy(p, cache)
  env <- new.env(); env$files <- NULL
  local_mocked_bindings(download.file = mc_mock_release(env), .package = "utils")
  local_mc_session(cache)
  expect_no_message(wp <- .nhl_gs_wp())
  expect_identical(wp$version, "cached")
  expect_identical(.nhl_model_constants("nhl_prediction_constants.json")$constants$nhl$hfa, 0.05)
})

test_that("offline with no cache, reads error with the cause and the game story uses the bundled constants", {
  cache <- withr::local_tempdir()
  env <- new.env(); env$files <- NULL
  local_mocked_bindings(download.file = mc_mock_release(env), .package = "utils")
  local_mc_session(cache)
  expect_no_warning(expect_error(.nhl_model_constants("nhl_microstat_constants.json"), "cannot open URL"))
  expect_error(.nhl_model_constants("nhl_microstat_constants.json"), "cannot open URL") # not retried
  expect_length(env$calls, 1L)
  .mc_reset()
  expect_no_warning(expect_message(wp <- .nhl_gs_wp(), "bundled in fastRhockey"))
  expect_identical(wp, .NHL_GS_WP)
  expect_no_message(.nhl_gs_wp()) # told once per session
})

test_that("a download that fails its sha256 keeps, and scores with, the last cached set", {
  a <- withr::local_tempdir(); b <- withr::local_tempdir(); cache <- withr::local_tempdir()
  for (p in mc_fake_release(a, tag = "A")) file.copy(p, cache)
  before <- vapply(file.path(cache, c(.mc_files, .mc_manifest_name)), cli::hash_file_sha256, "")
  rel <- mc_fake_release(b, k = 5, tag = "B")
  writeLines("truncated", rel[["nhl_in_game_wp.json"]])
  env <- new.env(); env$files <- rel
  local_mocked_bindings(download.file = mc_mock_release(env), .package = "utils")
  local_mc_session(cache)
  expect_no_message(wp <- .nhl_gs_wp())
  expect_identical(wp$version, "A")
  expect_identical(vapply(file.path(cache, c(.mc_files, .mc_manifest_name)), cli::hash_file_sha256, ""), before)
})

test_that("a file missing from the release keeps the cached set, warning nothing", {
  a <- withr::local_tempdir(); b <- withr::local_tempdir(); cache <- withr::local_tempdir()
  for (p in mc_fake_release(a, tag = "A")) file.copy(p, cache)
  rel <- mc_fake_release(b, k = 5, tag = "B")
  rel[["nhl_microstat_constants.json"]] <- NULL # mid-publish: the manifest names it, the release lacks it
  writeLines("{}", file.path(b, "nhl_microstat_constants.json"))
  m <- jsonlite::fromJSON(rel[[.mc_manifest_name]], simplifyVector = FALSE)
  m$files$nhl_microstat_constants.json <- strrep("c", 64)
  jsonlite::write_json(m, rel[[.mc_manifest_name]], auto_unbox = TRUE)
  env <- new.env(); env$files <- rel
  local_mocked_bindings(download.file = mc_mock_release(env), .package = "utils")
  local_mc_session(cache)
  expect_no_warning(expect_no_message(wp <- .nhl_gs_wp()))
  expect_identical(wp$version, "A")
})

test_that("with no cached set, a download that fails its sha256 falls back to the bundled constants", {
  b <- withr::local_tempdir(); cache <- withr::local_tempdir()
  rel <- mc_fake_release(b, k = 5, tag = "B")
  writeLines("truncated", rel[["nhl_in_game_wp.json"]])
  env <- new.env(); env$files <- rel
  local_mocked_bindings(download.file = mc_mock_release(env), .package = "utils")
  local_mc_session(cache)
  expect_no_warning(expect_message(wp <- .nhl_gs_wp(), "does not match"))
  expect_identical(wp, .NHL_GS_WP)
})

test_that("an unchanged manifest is not rewritten", {
  src <- withr::local_tempdir(); cache <- withr::local_tempdir()
  rel <- mc_fake_release(src, tag = "same")
  for (p in rel) file.copy(p, cache)
  env <- new.env(); env$files <- rel
  local_mocked_bindings(download.file = mc_mock_release(env), .package = "utils")
  commits <- 0L
  local_mocked_bindings(.xg_commit_set = function(...) commits <<- commits + 1L)
  local_mc_session(cache)
  expect_identical(.nhl_gs_wp()$version, "same")
  expect_identical(commits, 0L)
  expect_setequal(list.files(cache), c(.mc_files, .mc_manifest_name))
})

test_that("a released model on features this version cannot build falls back", {
  src <- withr::local_tempdir(); cache <- withr::local_tempdir()
  env <- new.env(); env$files <- mc_fake_release(src, features = rev(.wp_features))
  local_mocked_bindings(download.file = mc_mock_release(env), .package = "utils")
  local_mc_session(cache)
  expect_message(wp <- .nhl_gs_wp(), "can score with")
  expect_identical(wp, .NHL_GS_WP)
})

test_that("a released model without a positive time floor falls back", {
  # the model divides by sqrt(time left + floor): with no floor a tie at the end of regulation is 0 / 0,
  # and a missing one silently empties the score vector
  no_floor <- function(w) {
    w$time_floor_sec <- NULL
    w
  }
  zero_floor <- function(w) {
    w$time_floor_sec <- 0
    w
  }
  for (edit in list(no_floor, zero_floor)) {
    src <- withr::local_tempdir(); cache <- withr::local_tempdir()
    env <- new.env(); env$files <- mc_fake_release(src, edit = edit)
    local_mocked_bindings(download.file = mc_mock_release(env), .package = "utils")
    local_mc_session(cache)
    expect_message(wp <- .nhl_gs_wp(), "can score with")
    expect_identical(wp, .NHL_GS_WP)
  }
})

test_that("the game story scores with the released model", {
  src <- withr::local_tempdir(); cache <- withr::local_tempdir()
  env <- new.env(); env$files <- mc_fake_release(src, k = 0, hfa = 0)
  local_mocked_bindings(download.file = mc_mock_release(env), .package = "utils")
  local_mc_session(cache)
  model <- .nhl_gs_wp()
  one <- data.frame(period = 3L, home_score = 3L, away_score = 0L, game_seconds_remaining = 60L, home_skaters = 5L,
                    away_skaters = 5L, home_goalie_in = 1L, away_goalie_in = 1L)
  # every coefficient zeroed and no home edge: the probability is the intercept's alone
  expect_equal(.nhl_gs_prior(model), 0.5)
  expect_equal(.nhl_gs_win_prob(one, 0.5, model), stats::plogis(model$intercept))
})
