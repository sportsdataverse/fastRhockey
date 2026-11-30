# The analytics loaders: offline against fixtures recorded from the producers'
# dry-run builds (fixtures/analytics_loaders/README.md), live against the
# release when its tag is published. The tags were not published when these
# loaders were written, so the live tests accept a missing tag (an empty frame
# with a warning) and check the columns only when rows come back.

analytics_fixture <- function(file) {
  testthat::test_path("fixtures", "analytics_loaders", file)
}

# The documented @return types, per tag (season files load as .rds).
analytics_types <- list(
  nhl_goalie_gsax = c(season = "integer", player_id = "integer", goalie = "character",
                      shots = "integer", xga = "double", ga = "integer", gsax = "double",
                      gsax_per_60 = "double"),
  nhl_special_teams_value = c(season = "integer", player_id = "integer",
                              pp_toi_minutes = "double", pk_toi_minutes = "double",
                              pp_value = "double", pk_value = "double"),
  nhl_team_ratings = c(season = "integer", as_of_date = "Date", team = "character",
                       adj_xgf = "double", adj_xga = "double", adj_xg_net = "double",
                       adj_gf = "double", adj_ga = "double", games = "integer",
                       off_rank = "integer", def_rank = "integer", net_rank = "integer",
                       net_z = "double"),
  nhl_game_predictions = c(season = "integer", game_id = "integer", game_date = "Date",
                           as_of_date = "Date", home_team = "character",
                           away_team = "character", neutral_site = "logical",
                           exp_margin = "double", home_win_prob = "double",
                           exp_total = "double", market_edge = "double",
                           home_reg_win_prob = "double", reg_tie_prob = "double",
                           away_reg_win_prob = "double", exp_home_reg_goals = "double",
                           exp_away_reg_goals = "double"),
  nhl_score_distribution = c(season = "integer", game_id = "integer", rank = "integer",
                             home_goals = "integer", away_goals = "integer",
                             prob = "double", prob_beyond_regulation = "double"),
  nhl_total_goals_distribution = c(season = "integer", game_id = "integer",
                                   total_goals = "integer", prob = "double",
                                   prob_over = "double")
)
analytics_types$pwhl_special_teams_value <- analytics_types$nhl_special_teams_value
analytics_types$pwhl_team_ratings <- analytics_types$nhl_team_ratings
analytics_types$pwhl_game_predictions <- analytics_types$nhl_game_predictions

col_types <- function(df) {
  vapply(df, function(x) if (inherits(x, "Date")) "Date" else typeof(x), character(1))
}

analytics_loaders <- list(
  nhl_goalie_gsax = list(load_nhl_goalie_gsax, 2024),
  nhl_special_teams_value = list(load_nhl_special_teams_value, 2024),
  nhl_team_ratings = list(load_nhl_team_ratings, 2024),
  nhl_game_predictions = list(load_nhl_game_predictions, 2024),
  nhl_score_distribution = list(load_nhl_score_distribution, 2024),
  nhl_total_goals_distribution = list(load_nhl_total_goals_distribution, 2024),
  pwhl_special_teams_value = list(load_pwhl_special_teams_value, 2025),
  pwhl_team_ratings = list(load_pwhl_team_ratings, 2025),
  pwhl_game_predictions = list(load_pwhl_game_predictions, 2025)
)

test_that("analytics loaders read {tag}/{tag}_{season}.rds with the documented columns", {
  for (tag in names(analytics_loaders)) {
    fn <- analytics_loaders[[tag]][[1]]
    season <- analytics_loaders[[tag]][[2]]
    fixture <- analytics_fixture(paste0(tag, "_", season, ".rds"))
    urls <- character()
    local_mocked_bindings(rds_from_url = function(url) {
      urls <<- c(urls, url)
      if (file.exists(fixture)) data.table::as.data.table(readRDS(fixture)) else data.table::data.table()
    })
    out <- fn(season)
    expect_identical(urls, paste0(
      "https://github.com/sportsdataverse/sportsdataverse-data/releases/download/",
      tag, "/", tag, "_", season, ".rds"
    ), label = tag)
    expect_s3_class(out, "fastRhockey_data")
    if (tag == "nhl_special_teams_value") next # not in the dry run yet: URL only
    expect_gt(nrow(out), 0)
    expect_identical(col_types(out), analytics_types[[tag]], label = tag)
    # Every tag's season is the end year, as the loaders' seasons are.
    expect_true(all(out$season == season), label = paste(tag, "season"))
  }
})

test_that("game predictions keep sdv-py's NA rows: NaN home_win_prob, NA elsewhere", {
  for (tag in c("nhl_game_predictions", "pwhl_game_predictions")) {
    x <- readRDS(analytics_fixture(paste0(tag, "_", analytics_loaders[[tag]][[2]], ".rds")))
    na_rows <- is.na(x$exp_margin)
    expect_true(any(na_rows), label = paste(tag, "has NA rows"))
    expect_true(all(is.nan(x$home_win_prob[na_rows])), label = tag)
    expect_true(all(is.na(x$exp_total[na_rows]) & !is.nan(x$exp_total[na_rows])), label = tag)
    expect_false(anyNA(x$home_win_prob[!na_rows]), label = tag)
  }
})

test_that("analytics loaders reject seasons before the first one", {
  expect_error(load_nhl_goalie_gsax(2009), "2010")
  expect_error(load_pwhl_team_ratings(2023), "2024")
})

test_that("NHL analytics loaders read the published release", {
  skip_on_cran()
  skip_nhl_test()
  for (tag in grep("^nhl_", names(analytics_loaders), value = TRUE)) {
    # An unpublished tag returns an empty frame with a warning; any error fails.
    x <- suppressWarnings(analytics_loaders[[tag]][[1]](2024))
    if (nrow(x) > 0) {
      expect_identical(col_types(x), analytics_types[[tag]], label = tag)
    }
  }
})

test_that("PWHL analytics loaders read the published release", {
  skip_on_cran()
  skip_pwhl_test()
  for (tag in grep("^pwhl_", names(analytics_loaders), value = TRUE)) {
    # An unpublished tag returns an empty frame with a warning; any error fails.
    x <- suppressWarnings(analytics_loaders[[tag]][[1]](2025))
    if (nrow(x) > 0) {
      expect_identical(col_types(x), analytics_types[[tag]], label = tag)
    }
  }
})
