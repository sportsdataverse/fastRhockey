test_that(".extract_series_map: handles empty/NULL carousel", {
  testthat::skip_on_cran()
    expect_null(fastRhockey:::.extract_series_map(NULL))
    expect_null(fastRhockey:::.extract_series_map(list()))
    expect_null(fastRhockey:::.extract_series_map(list(rounds = NULL)))
})

test_that(".extract_series_map: extracts letter and round from nested rounds", {
  testthat::skip_on_cran()
    # Carousel structure produced by jsonlite::fromJSON(..., flatten = TRUE):
    # $rounds is a data frame; each row has $series (a list-column of data frames).
    fake_carousel <- list(
        rounds = data.frame(
            roundNumber = c(1L, 2L),
            stringsAsFactors = FALSE
        )
    )
    fake_carousel$rounds$series <- list(
        data.frame(
            seriesLetter = c("a", "b", "c", "d"),
            stringsAsFactors = FALSE
        ),
        data.frame(
            seriesLetter = c("i", "j"),
            stringsAsFactors = FALSE
        )
    )

    out <- fastRhockey:::.extract_series_map(fake_carousel)

    expect_s3_class(out, "data.frame")
    expect_equal(nrow(out), 6L)
    expect_setequal(out$series_letter, c("a", "b", "c", "d", "i", "j"))
    expect_equal(
        out$playoff_round[out$series_letter == "a"], 1L
    )
    expect_equal(
        out$playoff_round[out$series_letter == "i"], 2L
    )
})

test_that(".extract_series_map: tolerates letterCode alternate field name", {
  testthat::skip_on_cran()
    fake_carousel <- list(
        rounds = data.frame(
            roundNumber = 1L,
            stringsAsFactors = FALSE
        )
    )
    fake_carousel$rounds$series <- list(
        data.frame(
            letterCode = c("a", "b"),
            stringsAsFactors = FALSE
        )
    )
    out <- fastRhockey:::.extract_series_map(fake_carousel)
    expect_equal(nrow(out), 2L)
    expect_setequal(out$series_letter, c("a", "b"))
})

test_that(".parse_playoff_series_games: returns 16-column tibble with context populated", {
  testthat::skip_on_cran()
    # Construct minimal games_df with the nested structure that
    # jsonlite::fromJSON(..., flatten = FALSE) produces.
    games_df <- data.frame(
        id = c(2023030111L, 2023030112L),
        season = c("20232024", "20232024"),
        gameType = c(3L, 3L),
        startTimeUTC = c("2024-04-23T00:00:00Z", "2024-04-24T23:00:00Z"),
        gameState = c("OFF", "OFF"),
        stringsAsFactors = FALSE
    )
    games_df$homeTeam <- data.frame(
        abbrev = c("TOR", "BOS"),
        score = c(3L, 5L),
        stringsAsFactors = FALSE
    )
    games_df$homeTeam$placeName <- data.frame(
        default = c("Toronto", "Boston"),
        stringsAsFactors = FALSE
    )
    games_df$awayTeam <- data.frame(
        abbrev = c("BOS", "TOR"),
        score = c(1L, 4L),
        stringsAsFactors = FALSE
    )
    games_df$awayTeam$placeName <- data.frame(
        default = c("Boston", "Toronto"),
        stringsAsFactors = FALSE
    )
    games_df$venue <- data.frame(
        default = c("Scotiabank Arena", "TD Garden"),
        stringsAsFactors = FALSE
    )

    out <- fastRhockey:::.parse_playoff_series_games(
        games_df,
        series_letter = "a",
        playoff_round = 1L
    )

    expect_s3_class(out, "data.frame")
    expect_equal(nrow(out), 2L)

    expected_cols <- c(
        "game_id", "season_full", "game_type", "game_date", "game_time",
        "home_team_abbr", "away_team_abbr", "home_team_name", "away_team_name",
        "home_score", "away_score", "game_state", "venue",
        "series_letter", "playoff_round", "series_game_number"
    )
    for (col in expected_cols) {
        expect_true(col %in% names(out), info = paste("Missing column:", col))
    }
    expect_setequal(names(out), expected_cols)

    expect_equal(unique(out$series_letter), "a")
    expect_equal(unique(out$playoff_round), 1L)
    expect_equal(out$series_game_number, c(1L, 2L))
    expect_equal(unique(out$game_type), "P")
})

test_that(".parse_playoff_series_games: uses gameNumber when present", {
  testthat::skip_on_cran()
    games_df <- data.frame(
        id = c(2023030111L, 2023030112L, 2023030113L),
        season = c("20232024", "20232024", "20232024"),
        gameType = c(3L, 3L, 3L),
        startTimeUTC = c(
            "2024-04-23T00:00:00Z",
            "2024-04-24T23:00:00Z",
            "2024-04-27T00:00:00Z"
        ),
        gameState = c("OFF", "OFF", "OFF"),
        gameNumber = c(7L, 5L, 6L),  # deliberately out of chrono order
        stringsAsFactors = FALSE
    )
    games_df$homeTeam <- data.frame(
        abbrev = c("TOR", "BOS", "TOR"),
        score = c(3L, 5L, 2L),
        stringsAsFactors = FALSE
    )
    games_df$homeTeam$placeName <- data.frame(
        default = c("Toronto", "Boston", "Toronto"),
        stringsAsFactors = FALSE
    )
    games_df$awayTeam <- data.frame(
        abbrev = c("BOS", "TOR", "BOS"),
        score = c(1L, 4L, 3L),
        stringsAsFactors = FALSE
    )
    games_df$awayTeam$placeName <- data.frame(
        default = c("Boston", "Toronto", "Boston"),
        stringsAsFactors = FALSE
    )
    games_df$venue <- data.frame(
        default = c("Scotiabank Arena", "TD Garden", "Scotiabank Arena"),
        stringsAsFactors = FALSE
    )

    out <- fastRhockey:::.parse_playoff_series_games(
        games_df,
        series_letter = "b",
        playoff_round = 1L
    )

    # Should use the API-provided gameNumber, not chronological order.
    expect_equal(out$series_game_number, c(7L, 5L, 6L))
})

test_that(".fetch_nhl_season_playoffs: returns playoff games for 2023-24", {
    skip_on_cran()
    skip_nhl_test()

    # season = 2024 means the 2023-24 season (end-year convention).
    out <- fastRhockey:::.fetch_nhl_season_playoffs(season = 2024)

    expect_s3_class(out, "data.frame")
    expect_true(nrow(out) > 0)
    expect_true(all(out$game_type == "P"))
    expect_true(all(!is.na(out$series_letter)))
    expect_true(all(!is.na(out$playoff_round)))
    expect_true(all(!is.na(out$series_game_number)))
    expect_true(all(out$playoff_round %in% 1L:4L))
})

test_that(".fetch_nhl_season_playoffs: returns empty tibble with the 16-col schema when carousel is NULL", {
  testthat::skip_on_cran()
    local_mocked_bindings(
        nhl_playoff_carousel = function(...) NULL,
        .package = "fastRhockey"
    )

    out <- suppressMessages(
        fastRhockey:::.fetch_nhl_season_playoffs(season = 2024)
    )

    expect_s3_class(out, "data.frame")
    expect_equal(nrow(out), 0L)
    expected_cols <- c(
        "game_id", "season_full", "game_type", "game_date", "game_time",
        "home_team_abbr", "away_team_abbr", "home_team_name", "away_team_name",
        "home_score", "away_score", "game_state", "venue",
        "series_letter", "playoff_round", "series_game_number"
    )
    expect_setequal(names(out), expected_cols)
})

test_that(".fetch_nhl_season_playoffs: returns empty tibble when no playoffs", {
    skip_on_cran()
    skip_nhl_test()

    # Use a far-future season that cannot yet have playoff data.
    out <- suppressMessages(
        fastRhockey:::.fetch_nhl_season_playoffs(season = 2099)
    )

    expect_s3_class(out, "data.frame")
    expect_equal(nrow(out), 0L)
})

test_that(".nhl_eastern_date: dates a game by its Eastern start", {
    skip_on_cran()
    expect_equal(
        fastRhockey:::.nhl_eastern_date(c(
            "2020-08-13T02:30:00Z", # 10:30 PM on the 12th, daylight time
            "2024-01-16T04:30:00Z", # 11:30 PM on the 15th, standard time
            "2024-04-21T16:30:00Z",
            NA
        )),
        c("2020-08-12", "2024-01-15", "2024-04-21", NA)
    )
})

test_that("a playoff game keeps the date the league gives it", {
    skip_on_cran()
    local_http_fixtures()
    # Vancouver-St. Louis 2020: the series feed has only UTC starts, the daily
    # schedule has the league's own dates.
    raw <- fastRhockey:::.fetch_playoff_series("20192020", "H", flatten = FALSE)
    series <- fastRhockey:::.parse_playoff_series_games(raw$games, "H", 1L)
    week <- nhl_schedule(day = "2020-08-09")
    both <- merge(series, week, by = "game_id")

    expect_equal(sort(both$game_id), c(2019030181L, 2019030182L))
    expect_equal(both$game_date.x, both$game_date.y)
    expect_true(any(substr(both$game_time.x, 1, 10) != both$game_date.y))
})

test_that("the 2020 playoffs include the 12 round-robin games", {
    skip_on_cran()
    local_http_fixtures()
    # Only series "H" is recorded; the other 22 answer 404 and are skipped.
    out <- suppressMessages(nhl_schedule(season = 2020, game_type = "playoffs"))
    robin <- out[out$game_id < 2019030021L, ]

    expect_setequal(robin$game_id, c(2019030001:2019030006, 2019030011:2019030016))
    expect_true(all(robin$game_type == "P" & robin$playoff_round == 0L))
    expect_true(all(is.na(robin$series_letter) & is.na(robin$series_game_number)))
    philadelphia <- robin[robin$game_id == 2019030001L, ]
    expect_equal(philadelphia$game_date, "2020-08-02")
    expect_equal(c(philadelphia$away_team_abbr, philadelphia$home_team_abbr), c("PHI", "BOS"))
    expect_equal(c(philadelphia$away_score, philadelphia$home_score), c(4L, 1L))
    expect_setequal(out$series_letter[out$game_id >= 2019030021L], "H")

    boston <- suppressMessages(
        nhl_schedule(season = 2020, team_abbr = "BOS", game_type = "playoffs")
    )
    expect_equal(boston$game_id, c(2019030001L, 2019030003L, 2019030005L))
})

test_that("a failed round-robin week leaves the other games in place", {
    skip_on_cran()
    local_mocked_bindings(
        .read_json_url = function(...) stop("HTTP 503"),
        .package = "fastRhockey"
    )
    expect_message(
        out <- fastRhockey:::.fetch_nhl_round_robin(),
        "HTTP 503"
    )
    expect_equal(nrow(out), 0L)
    expect_equal(names(out), names(fastRhockey:::.empty_schedule_tibble()))
})
