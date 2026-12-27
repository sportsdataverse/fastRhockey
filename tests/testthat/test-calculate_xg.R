# The models load on first use; skip when they cannot be fetched (offline).
skip_if_xg_unavailable <- function() {
    skip_if(inherits(try(fastRhockey:::.load_xg_models(), silent = TRUE), "try-error"),
            message = "xG models could not be loaded (offline?)")
}

test_that("NHL - helper_nhl_calculate_xg adds xg column", {
    skip_on_cran()
    skip_nhl_test()
    skip_if_not_installed("xgboost")

    skip_if_xg_unavailable()

    # Get a small PBP to test with
    pbp <- nhl_game_pbp(game_id = 2025021229)
    result <- pbp

    expect_true("xg" %in% names(result))
    expect_equal(nrow(result), nrow(pbp))
})

test_that("NHL - helper_nhl_calculate_xg values are in [0, 1]", {
    skip_on_cran()
    skip_nhl_test()
    skip_if_not_installed("xgboost")

    skip_if_xg_unavailable()

    pbp <- nhl_game_pbp(game_id = 2025021229)
    result <- pbp

    xg_vals <- result$xg[!is.na(result$xg)]
    expect_true(length(xg_vals) > 0, info = "No non-NA xg values produced")
    expect_true(
        all(xg_vals >= 0 & xg_vals <= 1),
        info = "xg values should be probabilities in [0, 1]"
    )
})

test_that("NHL - helper_nhl_calculate_xg only fills shot events", {
    skip_on_cran()
    skip_nhl_test()
    skip_if_not_installed("xgboost")

    skip_if_xg_unavailable()

    pbp <- nhl_game_pbp(game_id = 2025021229)
    result <- pbp

    shot_types <- c("SHOT", "GOAL", "MISSED_SHOT", "BLOCKED_SHOT")
    non_shot_rows <- result[!(result$event_type %in% shot_types), ]

    # Non-shot events should have NA xg
    if (nrow(non_shot_rows) > 0) {
        expect_true(
            all(is.na(non_shot_rows$xg)),
            info = "Non-shot events should have NA xg values"
        )
    }
})

test_that("NHL - helper_nhl_calculate_xg keeps one row per event across games", {
    skip_on_cran()
    skip_if_not_installed("xgboost")
    skip_if_xg_unavailable()

    # Two real games (2025021229, 2025021230); event_id restarts at 0 in each.
    games <- readRDS(test_path("fixtures", "nhl", "xg_two_games.rds"))
    two <- rbind(games[[1]], games[[2]])
    out <- helper_nhl_calculate_xg(two)

    expect_equal(nrow(out), nrow(two))
    expect_equal(out$event_id, two$event_id)

    single <- helper_nhl_calculate_xg(games[[1]])
    first <- out[seq_len(nrow(games[[1]])), ]
    shot <- which(!is.na(single$xg))[1]
    expect_false(is.na(shot))
    expect_equal(first$xg[shot], single$xg[shot])
    expect_equal(first$xg, single$xg)
    second <- out[-seq_len(nrow(games[[1]])), ]
    expect_equal(second$xg, helper_nhl_calculate_xg(games[[2]])$xg)

    # An existing xg column (nhl_game_pbp() output has one) is replaced.
    again <- helper_nhl_calculate_xg(out)
    expect_equal(names(again), names(out))
    expect_equal(again$xg, out$xg)
})

test_that("NHL - helper_nhl_calculate_xg returns NA xg with a warning without xgboost", {
    games <- readRDS(test_path("fixtures", "nhl", "xg_two_games.rds"))
    # The warning fires once per session; make it fire on every call here.
    withr::local_options(rlib_warning_verbosity = "verbose")
    local_mocked_bindings(
        requireNamespace = function(...) FALSE,
        .package = "base"
    )
    expect_warning(
        out <- helper_nhl_calculate_xg(games[[1]]),
        class = "fastRhockey_no_xgboost"
    )
    expect_equal(nrow(out), nrow(games[[1]]))
    expect_type(out$xg, "double")
    expect_true(all(is.na(out$xg)))
    # the second model's outcome chances go with its own xg: kept, they would mark these shots as that model's
    twice <- games[[1]]
    twice[c("x_rebound", "x_on_goal")] <- 0.1
    expect_named(suppressWarnings(helper_nhl_calculate_xg(twice)), names(out), ignore.order = TRUE)

    empty <- suppressWarnings(helper_nhl_calculate_xg(games[[1]][0, ]))
    expect_equal(nrow(empty), 0L)
    expect_type(empty$xg, "double")
})

test_that("NHL - an xgboost before 3.1.0 is refused, not scored with", {
    # R wraps Suggests at a width of its own when the package is installed.
    floor <- gsub("\\s+", " ", utils::packageDescription("fastRhockey")$Suggests)
    expect_match(floor, paste0("xgboost (>= ", .XGB_MIN, ")"), fixed = TRUE)
    local_mocked_bindings(requireNamespace = function(...) TRUE, .package = "base")
    local_mocked_bindings(.xgb_version = function() package_version("3.0.5"))
    expect_false(.has_xgboost())

    games <- readRDS(test_path("fixtures", "nhl", "xg_two_games.rds"))
    withr::local_options(rlib_warning_verbosity = "verbose")
    expect_warning(out <- helper_nhl_calculate_xg(games[[1]]), class = "fastRhockey_no_xgboost")
    expect_equal(nrow(out), nrow(games[[1]]))
    expect_s3_class(out, class(games[[1]]), exact = TRUE)
    expect_type(out$xg, "double")
    expect_true(all(is.na(out$xg)))
    expect_error(refresh_xg_models(), "3.1.0 or newer")

    local_mocked_bindings(.xgb_version = function() package_version("3.1.0"))
    expect_true(.has_xgboost())
})

test_that("NHL - the xgboost version is the loaded one, compared as a version", {
    local_mocked_bindings(requireNamespace = function(...) TRUE, .package = "base")
    # Below the floor, at it, and above it, with three and four parts.
    ok <- c("1.7.11.1" = FALSE, "2.1.4.1" = FALSE, "3.1.0" = TRUE, "3.4.2.1" = TRUE, "3.10.0" = TRUE)
    for (v in names(ok)) {
        local_mocked_bindings(getNamespaceVersion = function(ns) c(version = v), .package = "base")
        expect_true(.xgb_version() == v)
        expect_equal(.has_xgboost(), ok[[v]], info = v)
    }
})
