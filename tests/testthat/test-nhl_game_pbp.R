test_that("NHL - Get Game PBP (v1 wrapper)", {
    skip_on_cran()
    skip_nhl_test()
    x <- suppressWarnings(nhl_game_pbp(game_id = 2023020001))

    if (!is.null(x)) {
        expect_s3_class(x, "data.frame")
        expect_true(nrow(x) > 0)
    }
})

test_that("NHL - nhl_game_pbp fills game_id on shift CHANGE rows (offline)", {
    # Game 2025021229: the play-by-play JSON and nhl_game_shifts() output,
    # captured from the NHL API, stand in for the two network calls.
    pbp_json <- readRDS(test_path("fixtures", "nhl", "pbp_2025021229.rds"))
    shifts <- readRDS(test_path("fixtures", "nhl", "shifts_2025021229.rds"))
    local_mocked_bindings(
        .retry_request = function(...) NULL,
        check_status = function(...) invisible(NULL),
        .resp_text = function(...) pbp_json,
        nhl_game_shifts = function(...) shifts,
        # with xgboost installed, keep the xG model download out of an offline test
        .load_xg_models = function() stop("no network in offline tests")
    )

    pbp <- suppressMessages(expect_xgboost_warning_if_absent(nhl_game_pbp(game_id = 2025021229)))
    expect_s3_class(pbp, "data.frame")
    expect_s3_class(pbp, "fastRhockey_data")

    # Every captured shift row made it in, so integration really ran.
    expect_equal(sum(pbp$event_type == "CHANGE"), nrow(shifts))
    expect_false(anyNA(pbp$game_id))
    expect_true(all(pbp$game_id == 2025021229L))
    expect_type(pbp$game_id, "integer")
})

test_that("NHL - nhl_game_pbp rotates the rink by homeTeamDefendingSide (offline)", {
    pbp_json <- readRDS(test_path("fixtures", "nhl", "pbp_2025021229.rds"))
    shifts <- readRDS(test_path("fixtures", "nhl", "shifts_2025021229.rds"))
    local_mocked_bindings(
        .retry_request = function(...) NULL,
        check_status = function(...) invisible(NULL),
        .resp_text = function(...) pbp_json,
        nhl_game_shifts = function(...) shifts,
        # with xgboost installed, keep the xG model download out of an offline test
        .load_xg_models = function() stop("no network in offline tests")
    )
    pbp <- suppressMessages(expect_xgboost_warning_if_absent(nhl_game_pbp(game_id = 2025021229)))
    expect_s3_class(pbp, "data.frame")
    expect_s3_class(pbp, "fastRhockey_data")
    expect_true(all(c("x", "y", "x_fixed", "y_fixed", "event_team_abbr", "home_abbr",
                      "shot_distance", "period", "period_time") %in% names(pbp)))
    plays <- jsonlite::fromJSON(pbp_json, flatten = TRUE)$plays
    side <- plays[!is.na(plays$homeTeamDefendingSide) & !is.na(plays$details.xCoord), ]
    key <- paste(side$periodDescriptor.number, side$timeInPeriod, side$details.xCoord, side$details.yCoord)
    side <- side[!duplicated(key) & !duplicated(key, fromLast = TRUE), ]
    pk <- paste(pbp$period, pbp$period_time, pbp$x, pbp$y)
    sk <- paste(side$periodDescriptor.number, side$timeInPeriod, side$details.xCoord, side$details.yCoord)
    m <- match(sk, pk)
    keep <- !is.na(m)
    expect_gt(sum(keep), 150)
    flip <- side$homeTeamDefendingSide[keep] == "right"
    # every event: home defends left -> (x, y) kept; right -> (-x, -y)
    expect_equal(pbp$x_fixed[m[keep]], ifelse(flip, -pbp$x[m[keep]], pbp$x[m[keep]]))
    expect_equal(pbp$y_fixed[m[keep]], ifelse(flip, -pbp$y[m[keep]], pbp$y[m[keep]]))

    home <- pbp$home_abbr[1]
    goals <- pbp[pbp$event_type == "GOAL" & !is.na(pbp$x_fixed), ]
    expect_true(all(ifelse(goals$event_team_abbr == home, goals$x_fixed > 0, goals$x_fixed < 0)))
    # a blocked shot (event team = blocker) is measured to the shooter's target net
    blocked <- pbp[pbp$event_type == "BLOCKED_SHOT" & !is.na(pbp$shot_distance), ]
    expect_gt(nrow(blocked), 5)
    expect_lt(stats::median(blocked$shot_distance), 89)
})

test_that("NHL - nhl_game_pbp counts a shift the chart lists twice once (offline)", {
    # Game 2023020504: the league's chart lists some shifts twice with another
    # start or end, so one CHANGE row names the player twice and another once.
    pbp_json <- readRDS(test_path("fixtures", "nhl", "pbp_2023020504.rds"))
    shifts <- readRDS(test_path("fixtures", "nhl", "shifts_2023020504.rds"))
    local_mocked_bindings(
        .retry_request = function(...) NULL,
        check_status = function(...) invisible(NULL),
        .resp_text = function(...) pbp_json,
        nhl_game_shifts = function(...) shifts,
        # with xgboost installed, keep the xG model download out of an offline test
        .load_xg_models = function() stop("no network in offline tests")
    )
    pbp <- suppressMessages(expect_xgboost_warning_if_absent(nhl_game_pbp(game_id = 2023020504)))
    plays <- pbp[pbp$event_type != "CHANGE" & !is.na(pbp$home_skaters), ]
    expect_equal(nrow(plays), 326L)
    # The players on the ice agree with the feed's own skater count. Counting
    # each CHANGE row once gave 171 and 320 plays.
    agree <- vapply(c("home", "away"), function(side) {
        on_ice <- rowSums(!is.na(plays[, paste0(side, "_on_", 1:7, "_id")]))
        sum(on_ice == plays[[paste0(side, "_skaters")]])
    }, integer(1))
    expect_equal(agree, c(home = 321L, away = 320L))
})

test_that("NHL - nhl_game_pbp keeps the league's play id on request (offline)", {
    pbp_json <- readRDS(test_path("fixtures", "nhl", "pbp_2025021229.rds"))
    shifts <- readRDS(test_path("fixtures", "nhl", "shifts_2025021229.rds"))
    feed <- pbp_json
    local_mocked_bindings(
        .retry_request = function(...) NULL,
        check_status = function(...) invisible(NULL),
        .resp_text = function(...) feed,
        nhl_game_shifts = function(...) shifts,
        .load_xg_models = function() stop("no network in offline tests")
    )
    game <- function(...) suppressMessages(expect_xgboost_warning_if_absent(nhl_game_pbp(2025021229, ...)))
    plain <- game()
    pbp <- game(include_source_event_id = TRUE)
    expect_s3_class(pbp, "data.frame")
    expect_s3_class(pbp, "fastRhockey_data")
    expect_false("source_event_id" %in% names(plain))
    expect_equal(match("source_event_id", names(pbp)), match("event_id", names(pbp)) + 1L)
    rest <- setdiff(names(pbp), "source_event_id")
    expect_equal(as.data.frame(pbp[rest]), as.data.frame(plain), ignore_attr = TRUE)

    # each id stands on its own play, and only the shift changes have none
    plays <- jsonlite::fromJSON(pbp_json, flatten = TRUE)$plays
    expect_type(pbp$source_event_id, "integer")
    expect_equal(is.na(pbp$source_event_id), pbp$event_type == "CHANGE")
    own <- pbp[!is.na(pbp$source_event_id), ]
    own <- own[match(plays$eventId, own$source_event_id), ]
    expect_equal(own$period_time, plays$timeInPeriod)
    expect_equal(own$x, plays$details.xCoord)

    # as sportsdataverse-py: a feed whose ids can't be a key is refused
    first <- plays$eventId[1]
    second <- plays$eventId[2]
    feed <- sub(paste0("\"eventId\":", second, ","), paste0("\"eventId\":", first, ","), pbp_json, fixed = TRUE)
    expect_error(nhl_game_feed(2025021229, include_source_event_id = TRUE), "is on two plays")
    feed <- sub(paste0("\"eventId\":", second, ","), "\"eventId\":null,", pbp_json, fixed = TRUE)
    expect_error(nhl_game_feed(2025021229, include_source_event_id = TRUE), "no valid eventId")
})
