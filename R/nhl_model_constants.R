# nhl_model_constants.R -- sportsdataverse-py's fitted NHL / PWHL model constants, from a release
#
# sportsdataverse-py is the source of truth for the constants its models were fitted with.
# fastRhockey-nhl-data's publisher (nhl_data_build.xg_publish) writes them, from the installed
# sportsdataverse-py, to the sportsdataverse-data `nhl_xg_models` release beside the xG boosters,
# under a manifest of their own (nhl_model_constants_meta.json: a version, the sdv-py commit and the
# sha256 of each file):
#
#   nhl_in_game_wp.json               the in-game win-probability model (nhl_pbp_game_story()),
#                                     sdv-py's sportsdataverse/nhl/models file byte for byte
#   nhl_prediction_constants.json     nhl_prediction_constants.LEAGUE_CONSTANTS
#   nhl_player_impact_constants.json  nhl_player_impact_constants.LEAGUE_CONSTANTS (ImpactConfig)
#   nhl_microstat_constants.json      nhl_microstat_constants.LEAGUE_CONSTANTS
#
# Each constants file is {"module": ..., "constants": {league: fields}}. A refit in sdv-py reaches
# installed copies by publishing. `.nhl_model_constants(name)` reads any of them, the same way the
# xG models load: no network call at library(fastRhockey); the first read of a session fetches the
# manifest and replaces any cached file whose sha256 differs, committing the set atomically (the
# manifest last) into the xG cache dir (tempdir() under R CMD check). When the release cannot be
# synced (offline, a file missing or failing its sha256) the last complete cached set is used, and
# it errors when there is none: a caller with bundled constants (the game story) falls back to them.
# The four files sync as one set, so a bad publish of any of them keeps the previous set for all.

.mc_env <- new.env(parent = emptyenv())

.mc_manifest_name <- "nhl_model_constants_meta.json"
.mc_files <- c(
  "nhl_in_game_wp.json", "nhl_prediction_constants.json", "nhl_player_impact_constants.json",
  "nhl_microstat_constants.json"
)

#' Forget this session's constants (the next read fetches the manifest again)
#' @keywords internal
#' @noRd
.mc_reset <- function() {
  rm(list = ls(.mc_env, all.names = TRUE), envir = .mc_env)
  invisible(NULL)
}
.mc_reset()

#' Read and check the constants manifest
#'
#' @return The manifest list, `files` a named sha256 vector in `.mc_files`
#'   order. Errors unless it carries a sha256 for every file this version
#'   reads (it may name more: a later fastRhockey may read files this one
#'   does not).
#' @keywords internal
#' @noRd
.mc_read_manifest <- function(path) {
  m <- jsonlite::fromJSON(path, simplifyVector = TRUE)
  pins <- if (is.list(m) && is.list(m[["files"]])) unlist(m[["files"]])
  ok <- is.character(pins) && all(.mc_files %in% names(pins)) &&
    all(grepl("^[0-9a-f]{64}$", pins[.mc_files]))
  if (!isTRUE(ok)) {
    manifest <- .mc_manifest_name # cli reads a leading "." in {} as a style, not a name
    expected <- .mc_files
    cli::cli_abort(c(
      "The {.val nhl_xg_models} release manifest {.file {manifest}} is not in the expected format.",
      "i" = "It must carry a sha256 for each of {.file {expected}}."
    ))
  }
  m[["files"]] <- pins[.mc_files]
  m
}

#' Evaluate `expr` without its warnings
#'
#' A failed `download.file()` or `readBin()` warns and then errors; the error
#' carries the cause and is what the callers act on, so the warning would only
#' surface beside the fallback message as a stray top-level warning.
#' @keywords internal
#' @noRd
.mc_quietly <- function(expr) withCallingHandlers(expr, warning = function(w) invokeRestart("muffleWarning"))

#' The last manifest seen, when every file it names is cached and verifies;
#' otherwise `cause` is raised
#' @keywords internal
#' @noRd
.mc_cached_manifest <- function(cache_dir, cause) {
  m <- tryCatch(.mc_read_manifest(file.path(cache_dir, .mc_manifest_name)), error = function(e) NULL)
  ok <- !is.null(m) && all(vapply(.mc_files, function(f) {
    .xg_hash_is(file.path(cache_dir, f), m[["files"]][[f]])
  }, logical(1)))
  if (!ok) stop(cause)
  m
}

#' Bring the cache up to the release manifest, or keep the last complete set
#'
#' @return The manifest the cached files match: the release's when every file
#'   it names was fetched and verified, else the last one seen whose files are
#'   all cached and verify (offline, a file missing from the release, a
#'   download that fails its sha256). Errors with the cause when neither.
#' @keywords internal
#' @noRd
.mc_sync <- function(cache_dir) {
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile("nhl_model_constants_meta-", tmpdir = cache_dir)
  staged <- list()
  on.exit(unlink(c(tmp, unlist(staged))), add = TRUE)
  fetched <- tryCatch({
    utils::download.file(paste0(.xg_base_url, .mc_manifest_name), tmp, mode = "wb", quiet = TRUE)
    .mc_read_manifest(tmp)
  }, error = function(e) e)
  if (inherits(fetched, "error")) return(.mc_cached_manifest(cache_dir, fetched))
  updated <- tryCatch({
    for (f in .mc_files) {
      s <- .xg_stage_file(f, fetched[["files"]][[f]], cache_dir)
      if (!is.null(s)) staged[[f]] <- s
    }
    pin <- cli::hash_file_sha256(tmp)
    # an unchanged manifest is not rewritten, so a concurrent reader never finds it missing
    if (length(staged) || !.xg_hash_is(file.path(cache_dir, .mc_manifest_name), pin)) {
      staged[[.mc_manifest_name]] <- tmp # committed last
    }
    pins <- c(as.list(fetched[["files"]]), stats::setNames(list(pin), .mc_manifest_name))
    if (length(staged)) .xg_commit_set(staged, pins[names(staged)], cache_dir)
    fetched
  }, error = function(e) e)
  if (inherits(updated, "error")) return(.mc_cached_manifest(cache_dir, updated))
  updated
}

#' One of sportsdataverse-py's published NHL / PWHL model constants files
#'
#' The first call of a session syncs the cache with the release (see the top
#' of this file); later calls read the cache, each file checked against the
#' manifest's sha256 as it is read. The set is synced as one: a file the
#' release lacks or that fails its sha256 keeps the whole previous set. Unlike
#' the xG models, a session whose sync failed (offline with no complete cached
#' set) raises that failure again without retrying, so a loop over games does
#' not wait on the network each time; `.mc_reset()` retries.
#'
#' @param name One of `.mc_files`.
#' @return The parsed JSON: lists for objects, vectors for arrays. For the
#'   constants files, `$constants$nhl` / `$constants$pwhl` hold one league's
#'   fields under sportsdataverse-py's names.
#' @keywords internal
#' @noRd
.nhl_model_constants <- function(name) {
  if (!(is.character(name) && length(name) == 1L && name %in% .mc_files)) {
    known <- .mc_files
    cli::cli_abort("{.arg name} must be one of {.file {known}}.")
  }
  if (!is.null(.mc_env$parsed[[name]])) return(.mc_env$parsed[[name]])
  if (!is.null(.mc_env$error)) stop(.mc_env$error)
  if (is.null(.mc_env$manifest)) {
    cache_dir <- .xg_cache_dir()
    synced <- tryCatch(.mc_quietly(.mc_sync(cache_dir)), error = function(e) e)
    if (inherits(synced, "error")) {
      .mc_env$error <- synced
      stop(synced)
    }
    .mc_env$manifest <- synced
    .mc_env$cache_dir <- cache_dir
    .mc_env$parsed <- list()
  }
  bytes <- .mc_quietly(.xg_verified_bytes(name, .mc_env$manifest[["files"]][[name]], .mc_env$cache_dir))
  value <- jsonlite::fromJSON(rawToChar(bytes), simplifyVector = TRUE, simplifyDataFrame = FALSE,
                              simplifyMatrix = FALSE)
  .mc_env$parsed[[name]] <- value
  value
}

# ---- the game story's in-game win probability ----

#' The features `.nhl_gs_win_prob()` builds, in the model file's order
#' @keywords internal
#' @noRd
.wp_features <- c(
  "score_diff", "score_diff_per_sqrt_time", "strength_diff", "home_goalie_pulled",
  "away_goalie_pulled", "pregame_logit_x_sqrt_time", "sqrt_time", "pregame_logit_x_overtime"
)

#' One finite number
#' @keywords internal
#' @noRd
.wp_is_number <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x)

#' The model as `.nhl_gs_win_prob()` reads it, from the released model and
#' the NHL prediction constants (the home-ice prior)
#'
#' @return `list(coef, intercept, time_floor_sec, hfa, margin_sd, version)`,
#'   `coef` named by feature. Errors when the model names other features than
#'   the ones this version builds (a retrain on new features needs a
#'   fastRhockey release).
#' @keywords internal
#' @noRd
.wp_parse <- function(w, nhl) {
  ok <- is.list(w) && is.list(nhl) && identical(w[["features"]], .wp_features) &&
    is.numeric(w[["coef"]]) && length(w[["coef"]]) == length(.wp_features) && all(is.finite(w[["coef"]])) &&
    .wp_is_number(w[["intercept"]]) && .wp_is_number(w[["time_floor_sec"]]) && w[["time_floor_sec"]] > 0 &&
    .wp_is_number(nhl[["hfa"]]) && .wp_is_number(nhl[["margin_sd"]]) && nhl[["margin_sd"]] > 0
  if (!isTRUE(ok)) {
    features <- .wp_features
    cli::cli_abort(c(
      "The released in-game win-probability model is not one this version of fastRhockey can score with.",
      "i" = "It needs {.field coef} for {.field {features}}, in that order, an {.field intercept}, a positive {.field time_floor_sec}, and an NHL {.field hfa} and positive {.field margin_sd}."
    ))
  }
  trained <- w[["trained_date"]]
  list(
    coef = stats::setNames(as.double(w[["coef"]]), .wp_features),
    intercept = as.double(w[["intercept"]]),
    time_floor_sec = as.double(w[["time_floor_sec"]]),
    hfa = as.double(nhl[["hfa"]]),
    margin_sd = as.double(nhl[["margin_sd"]]),
    version = if (is.character(trained) && length(trained) == 1L) trained else NA_character_
  )
}

#' The win-probability model for this session: the released one, else the
#' bundled constants
#'
#' The first call of a session loads it; every later call reuses that result,
#' the fallback included, so an offline session is told once.
#' @keywords internal
#' @noRd
.nhl_gs_wp <- function() {
  if (!is.null(.mc_env$wp)) return(.mc_env$wp)
  wp <- tryCatch(
    .wp_parse(.nhl_model_constants("nhl_in_game_wp.json"),
              .nhl_model_constants("nhl_prediction_constants.json")[["constants"]][["nhl"]]),
    error = function(e) {
      why <- conditionMessage(e)
      cli::cli_inform(c(
        "!" = "Scoring the NHL win probability with the constants bundled in fastRhockey.",
        "i" = "Could not load the {.val nhl_xg_models} release's in-game model: {why}"
      ))
      NULL
    }
  )
  .mc_env$wp <- if (is.null(wp)) .NHL_GS_WP else wp
  .mc_env$wp
}
