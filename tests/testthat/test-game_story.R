### Parity oracle for sportsdataverse-py's hockey game story:
###   sportsdataverse/nhl/nhl_game_story.py and sportsdataverse/pwhl/pwhl_game_story.py (adapters) +
###   sportsdataverse/_common/game_story.py (core) -> nhl_pbp_game_story(), pwhl_game_story()
###
### Inputs are real released NHL and PWHL games (and the same games edited one way per case); the
### oracles are sdv-py's output, one parquet per frame, keyed by `case` and `league`
### (fixtures/game_story/README.md and data-raw/parity_game_story_oracle.py).

skip_on_cran()

gs_path <- function(...) testthat::test_path("fixtures", "game_story", ...)

gs_read <- function(file) {
  x <- as.data.frame(arrow::read_parquet(gs_path(file)))
  for (col in names(x)) {
    if (inherits(x[[col]], "integer64")) x[[col]] <- bit64::as.integer.integer64(x[[col]])
  }
  x
}

gs_frames <- c("summary", "edges", "moment", "periods", "runs", "performers")

# The NHL stories score with the in-game model on the `nhl_xg_models` release; here that release is
# the fixture the publisher builds (sdv-py's model file and constants, and their manifest), served
# offline into an empty cache, so the parity check runs through the release path.
local_released_wp <- function(env = parent.frame(), dir = testthat::test_path("fixtures", "nhl", "model_constants")) {
  rel <- list.files(dir, full.names = TRUE)
  names(rel) <- basename(rel)
  cache <- withr::local_tempdir(.local_envir = env)
  local_mocked_bindings(
    download.file = function(url, destfile, ...) {
      if (!basename(url) %in% names(rel)) stop("HTTP status was '404 Not Found'")
      file.copy(rel[[basename(url)]], destfile, overwrite = TRUE)
      0L
    },
    .package = "utils", .env = env
  )
  local_mocked_bindings(.xg_cache_dir = function() cache, .env = env)
  mc <- fastRhockey:::.mc_env
  old <- as.list(mc, all.names = TRUE)
  fastRhockey:::.mc_reset()
  withr::defer({
    fastRhockey:::.mc_reset()
    for (n in names(old)) assign(n, old[[n]], envir = mc)
  }, envir = env)
}

gs_inputs <- function(league) {
  keys <- c("pbp", "schedule", "skater_box", if (league == "pwhl") "xg_shots")
  stats::setNames(lapply(keys, function(k) gs_read(paste0(league, "_game_story_", k, ".parquet"))), keys)
}

gs_case <- function(inputs, case) {
  lapply(inputs, function(x) {
    x <- x[x$case == case, , drop = FALSE]
    rownames(x) <- NULL
    x[, names(x) != "case", drop = FALSE]
  })
}

gs_story <- function(league, x) {
  if (league == "nhl") {
    return(nhl_pbp_game_story(x$pbp, x$schedule, x$skater_box))
  }
  xg <- if (nrow(x$xg_shots)) x$xg_shots else NULL
  pwhl_game_story(x$pbp, x$schedule, x$skater_box, xg)
}

gs_expect_frame <- function(r, o, info) {
  expect_identical(names(r), names(o), info = info)
  expect_equal(nrow(r), nrow(o), info = info)
  if (nrow(r) != nrow(o)) return(invisible())
  for (col in names(o)) {
    i <- paste(info, col)
    if (is.double(r[[col]])) {
      # float sums: the two engines add in different orders (about 1e-15 apart)
      expect_equal(r[[col]], as.double(o[[col]]), tolerance = 1e-9, info = i)
    } else {
      expect_identical(as.character(r[[col]]), as.character(o[[col]]), info = i)
    }
  }
}

test_that("nhl_pbp_game_story and pwhl_game_story match sdv-py on every frame, row and column", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("bit64")
  local_released_wp()
  oracle <- lapply(stats::setNames(gs_frames, gs_frames), function(f) {
    gs_read(paste0("game_story_", f, "_oracle.parquet"))
  })
  # sportsdataverse-py's shared summary marks football games whose plays stop early; no hockey game sets it
  expect_true(all(oracle$summary$pbp_partial %in% FALSE))
  oracle$summary$pbp_partial <- NULL
  want <- list(nhl = c("as_released", "null_game_id", "tie", "nan_xg"), pwhl = c("as_released", "null_game_id", "no_xg"))
  for (league in names(want)) {
    inputs <- gs_inputs(league)
    expect_setequal(unique(inputs$pbp$case), want[[league]])
    for (case in want[[league]]) {
      x <- gs_case(inputs, case)
      story <- NULL
      if (case == "null_game_id") {
        expect_warning(story <- gs_story(league, x), "dropped rows without a.*3 pbp, 1 skater_box")
      } else {
        expect_no_warning(story <- gs_story(league, x))
      }
      for (f in gs_frames) {
        o <- oracle[[f]]
        o <- o[o$case == case & o$league == league, setdiff(names(o), c("case", "league")), drop = FALSE]
        gs_expect_frame(story[[f]], o, paste(league, case, f))
      }
    }
  }
  # the NHL frames were scored with the released model, not the bundled fallback
  expect_identical(fastRhockey:::.mc_env$wp$version, "2026-12-11")
})

test_that("the frames have their documented columns and types, and the accounting adds up", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("bit64")
  local_released_wp()
  for (league in c("nhl", "pwhl")) {
    story <- gs_story(league, gs_case(gs_inputs(league), "as_released"))
    for (f in gs_frames) {
      expect_s3_class(story[[f]], "tbl_df")
      expect_identical(names(story[[f]]), names(fastRhockey:::.GS_SCHEMAS[[f]]), info = f)
      expect_identical(unname(vapply(story[[f]], typeof, "")), unname(fastRhockey:::.GS_SCHEMAS[[f]]), info = f)
    }
    s <- story$summary
    acct <- story$edges[story$edges$kind == "accounting", ]
    for (gid in s$game_id[s$decided]) {
      # every goal once, the shootout's included: the winner-minus-loser worths are the margin
      expect_equal(sum(acct$points_worth[acct$game_id == gid]), s$margin[s$game_id == gid], info = paste(league, gid))
    }
    expect_true(all(s$periods_agree))
  }
})

test_that("a shootout is its own period and its goal settles the game", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("bit64")
  local_released_wp()
  story <- gs_story("nhl", gs_case(gs_inputs("nhl"), "as_released"))
  so <- story$periods[story$periods$game_id == 2024020022L, ]
  expect_identical(so$period_label, c("P1", "P2", "P3", "OT", "SO"))
  expect_identical(story$periods$period_label[story$periods$game_id == 2025030132L], c("P1", "P2", "P3", "OT", "OT2"))
  m <- story$moment[story$moment$game_id == 2024020022L, ]
  expect_identical(m$text, "Shootout")
  e <- story$edges[story$edges$game_id == 2024020022L & story$edges$edge == "shootout", ]
  expect_identical(c(e$winner_value, e$loser_value), c(1, 0))
  # 2024020009's home goal at 6v5 (a pulled goalie, not a man advantage) is even strength
  x <- gs_case(gs_inputs("nhl"), "as_released")$pbp
  home_goals <- x[x$game_id == 2024020009L & x$event_type == "GOAL" & x$event_team_type == "home", ]
  expect_identical(sum(home_goals$strength_state == "6v5"), 1L)
  pp <- story$edges[story$edges$game_id == 2024020009L & story$edges$edge == "power_play_goals", ]
  s <- story$summary[story$summary$game_id == 2024020009L, ]
  home_pp <- if (s$winner_team_id == s$home_team_id) pp$winner_value else pp$loser_value
  expect_identical(home_pp, as.double(sum(pmin(home_goals$home_skaters, 5L) > home_goals$away_skaters &
    !home_goals$empty_net %in% TRUE)))
  pw <- gs_story("pwhl", gs_case(gs_inputs("pwhl"), "as_released"))
  expect_identical(unique(pw$moment$rule), "deciding_score")
  expect_identical(pw$periods$period_label[pw$periods$game_id == 341L], c("P1", "P2", "P3", "OT", "OT2", "OT3"))
})

test_that("the in-game win probability matches the model's constants", {
  model <- fastRhockey:::.NHL_GS_WP
  b <- model$coef
  prior <- fastRhockey:::.nhl_gs_prior(model)
  wp <- function(p) fastRhockey:::.nhl_gs_win_prob(p, prior, model)
  # the home-ice prior, Phi(hfa / margin_sd)
  expect_equal(prior, stats::pnorm(0.0296 / 0.5077), tolerance = 1e-15)
  one <- data.frame(
    period = 3L, home_score = 1L, away_score = 0L, game_seconds_remaining = 600L, home_skaters = 5L,
    away_skaters = 4L, home_goalie_in = NA_integer_, away_goalie_in = 0L
  )
  t <- 600 / 3600
  lg <- log(prior / (1 - prior))
  z <- b[["score_diff"]] + b[["score_diff_per_sqrt_time"]] / sqrt(t + model$time_floor_sec / 3600) +
    b[["strength_diff"]] + b[["away_goalie_pulled"]] + b[["pregame_logit_x_sqrt_time"]] * lg * sqrt(t) +
    b[["sqrt_time"]] * sqrt(t) + model$intercept
  expect_equal(wp(one), 1 / (1 + exp(-z)), tolerance = 1e-12)
  # overtime: the regulation clock is spent, a tie leans on the prior's own term, a goal ends it
  ot <- transform(one, period = 4L, home_score = 0L, game_seconds_remaining = 1200L, away_skaters = 5L,
                  away_goalie_in = 1L)
  z_ot <- b[["pregame_logit_x_overtime"]] * lg + model$intercept
  expect_equal(wp(ot), 1 / (1 + exp(-z_ot)), tolerance = 1e-12)
  expect_identical(wp(transform(ot, home_score = 1L)), 1)
  expect_identical(wp(transform(ot, away_score = 1L)), 0)
  expect_true(is.nan(wp(transform(one, period = NA_integer_))))
  # a tie at 0:00 of the third scores as the overtime it goes to
  expect_equal(wp(transform(ot, period = 3L, game_seconds_remaining = 0L)), wp(ot), tolerance = 1e-15)
  # the regulation clock is clamped to [0, 3600]
  level <- transform(one, home_score = 0L)
  expect_identical(wp(transform(level, period = 2L, game_seconds_remaining = -5L)),
                   wp(transform(level, period = 2L, game_seconds_remaining = 0L)))
  expect_identical(wp(transform(level, period = 1L, game_seconds_remaining = 4000L)),
                   wp(transform(level, period = 1L, game_seconds_remaining = 3600L)))
  # a shootout attempt's 1-v-0 skaters and empty net are not a power play or a pulled goalie
  so <- transform(ot, period = 5L, game_seconds_remaining = 0L, home_skaters = 1L, away_skaters = 0L,
                  home_goalie_in = 0L, period_type = "SHOOTOUT")
  expect_equal(wp(so), wp(ot), tolerance = 1e-15)
})

test_that("the in-game win probability matches sportsdataverse-py on real plays", {
  # data-raw/nhl_in_game_wp_parity.py: every play of four 2025-26 games (regulation, overtime,
  # shootout, pulled goalies), a 2024-25 double-overtime playoff game and the shootout rows of eight
  # 2010-11 to 2013-14 games, then edge rows (`edge`:
  # a real play with a column nulled or pushed out of range), scored by sportsdataverse-py's
  # nhl_in_game_win_prob
  fx <- utils::read.csv(test_path("fixtures", "nhl", "in_game_wp_parity.csv"))
  model <- fastRhockey:::.NHL_GS_WP
  prior <- fastRhockey:::.nhl_gs_prior(model)
  expect_gt(nrow(fx), 1000L)
  real <- fx$edge == ""
  expect_true(any(fx$period[real] >= 5 & !fx$period_type[real] %in% "SHOOTOUT")) # a second overtime
  expect_true(any(fx$period_type[real] %in% "SHOOTOUT"))
  expect_true(any(fx$period[real] <= 3 & (fx$home_goalie_in[real] == 0 | fx$away_goalie_in[real] == 0)))
  expect_gte(sum(!real), 14L)
  got <- fastRhockey:::.nhl_gs_win_prob(fx, prior, model)
  expect_equal(got, fx$wp, tolerance = 1e-12)
  # 2010-11 to 2013-14 shootout rows whose pbp already carries the winner's shootout goal: tied overtime, not 1 / 0
  old_so <- real & fx$game_id < 2014000000 & fx$period_type %in% "SHOOTOUT"
  untied <- old_so & fx$home_score != fx$away_score
  expect_equal(length(unique(fx$game_id[untied])), 8L)
  expect_gte(sum(untied), 40L)
  tied_ot <- fastRhockey:::.nhl_gs_win_prob(
    data.frame(period = 5L, period_type = "OVERTIME", game_seconds_remaining = 0L, home_score = 0L,
               away_score = 0L, home_skaters = 5L, away_skaters = 5L, home_goalie_in = 1L, away_goalie_in = 1L),
    prior, model
  )
  expect_equal(got[old_so], rep(tied_ot, sum(old_so)), tolerance = 1e-12)
  # read.csv reads the blank period_type as "": pin a true NA too (a regular play, so an untied row settles)
  na_row <- fx[fx$edge %in% "untied shootout row without period_type", , drop = FALSE]
  expect_equal(nrow(na_row), 1L)
  expect_equal(fastRhockey:::.nhl_gs_win_prob(transform(na_row, period_type = NA_character_), prior, model),
               na_row$wp, tolerance = 1e-12)
})

test_that("a blank, whitespace-only, non-numeric or NaN game_id counts as missing", {
  frames <- list(
    pbp = data.frame(game_id = c("105", "", "  ", "x1", NA, "106"), v = 1:6),
    schedule = data.frame(game_id = c(105, NaN, NA, 106), v = 1:4),
    skater_box = data.frame(game_id = c(105L, 106L), v = 1:2)
  )
  expect_warning(out <- fastRhockey:::.gs_drop_na_ids(frames), "dropped rows without a.*4 pbp, 2 schedule")
  expect_identical(out$pbp$game_id, c("105", "106"))
  expect_identical(out$schedule$game_id, c(105, 106))
  expect_identical(out$skater_box, frames$skater_box)
  # end to end: a game whose schedule id is blank is dropped, not summarised as game NA
  skip_if_not_installed("arrow")
  skip_if_not_installed("bit64")
  x <- gs_case(gs_inputs("pwhl"), "as_released")
  x$schedule$game_id[1] <- ""
  x$schedule$game_id[2] <- "  "
  expect_warning(story <- gs_story("pwhl", x), "dropped rows without a.*2 schedule")
  expect_false(anyNA(story$summary$game_id))
})

test_that("missing columns abort and empty inputs give empty frames", {
  expect_error(nhl_pbp_game_story(data.frame(game_id = 1L), data.frame(), data.frame()), "missing")
  expect_error(pwhl_game_story(data.frame(game_id = 1L), data.frame(), data.frame()), "missing")
  skip_if_not_installed("arrow")
  skip_if_not_installed("bit64")
  local_released_wp()
  for (league in c("nhl", "pwhl")) {
    x <- lapply(gs_case(gs_inputs(league), "as_released"), function(d) d[0, , drop = FALSE])
    story <- if (league == "nhl") {
      nhl_pbp_game_story(x$pbp, x$schedule, x$skater_box)
    } else {
      pwhl_game_story(x$pbp, x$schedule, x$skater_box, x$xg_shots)
    }
    expect_identical(names(story), gs_frames)
    expect_true(all(vapply(story, nrow, 0L) == 0L))
  }
})

test_that("the NHL story scores with the model the release carries", {
  skip_if_not_installed("arrow")
  skip_if_not_installed("bit64")
  # a release whose model is the intercept alone and whose prior is even: every play's home win
  # probability is plogis(intercept), so no play moves it
  dir <- withr::local_tempdir()
  fx <- testthat::test_path("fixtures", "nhl", "model_constants")
  for (f in list.files(fx)) file.copy(file.path(fx, f), dir)
  w <- jsonlite::fromJSON(file.path(dir, "nhl_in_game_wp.json"))
  w$coef <- w$coef * 0
  writeBin(charToRaw(as.character(jsonlite::toJSON(w, auto_unbox = TRUE, digits = NA))), file.path(dir, "nhl_in_game_wp.json"))
  p <- jsonlite::fromJSON(file.path(dir, "nhl_prediction_constants.json"), simplifyVector = FALSE)
  p$constants$nhl$hfa <- 0
  writeBin(charToRaw(as.character(jsonlite::toJSON(p, auto_unbox = TRUE, digits = NA))), file.path(dir, "nhl_prediction_constants.json"))
  files <- setdiff(list.files(dir), "nhl_model_constants_meta.json")
  m <- list(version = "flat", files = as.list(stats::setNames(vapply(file.path(dir, files), cli::hash_file_sha256, ""), files)))
  jsonlite::write_json(m, file.path(dir, "nhl_model_constants_meta.json"), auto_unbox = TRUE)
  local_released_wp(dir = dir)
  flat <- gs_story("nhl", gs_case(gs_inputs("nhl"), "as_released"))
  # the first play moves off the even prior by plogis(intercept) - 0.5 and nothing else moves until the
  # game is decided: then the play that settles it (a lead with no regulation clock left, or the
  # shootout) goes from plogis(intercept) to the result, every game's largest swing
  wp0 <- stats::plogis(w$intercept)
  expect_identical(sum(flat$moment$text == "Shootout"), 1L)
  settle <- vapply(flat$moment$wpa, function(x) min(abs(x - c(1 - wp0, -wp0))), double(1))
  expect_true(all(settle < 1e-12))
})
