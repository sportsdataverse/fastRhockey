# The analytics loaders: offline against rows of the published releases
# (fixtures/analytics_loaders/README.md), live against the releases themselves.
# pwhl_special_teams_value has no release yet: its fixture is from a dry run,
# and its live call returns an empty frame with a warning.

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
                                   prob_over = "double"),
  nhl_skater_rapm = c(season = "integer", player_id = "integer", xg_rapm_off = "double",
                      xg_rapm_def = "double", xg_rapm = "double", toi_minutes = "double"),
  nhl_unit_ratings = c(season = "integer", unit_type = "character", team = "character",
                       unit_ids = "character", unit_players = "character",
                       toi_minutes = "double", on_ice_xgf = "double", on_ice_xga = "double",
                       on_ice_xgf_pct = "double", summed_rapm = "double",
                       unit_value = "double"),
  nhl_skater_war = c(season = "integer", player_id = "integer", ev_off = "double",
                     ev_def = "double", pp = "double", pk = "double", pens = "double",
                     faceoffs = "double", gar = "double", war = "double"),
  nhl_player_props = c(season = "integer", game_id = "integer", player_id = "integer",
                       team = "character", opp_team = "character", stat = "character",
                       proj_mean = "double", proj_sd = "double", p_over = "double",
                       line = "double", game_date = "Date")
)
analytics_types$pwhl_special_teams_value <- analytics_types$nhl_special_teams_value
analytics_types$pwhl_team_ratings <- analytics_types$nhl_team_ratings
analytics_types$pwhl_game_predictions <- analytics_types$nhl_game_predictions
analytics_types$pwhl_upcoming_predictions <- analytics_types$nhl_game_predictions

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
  nhl_skater_rapm = list(load_nhl_skater_rapm, 2024),
  nhl_unit_ratings = list(load_nhl_unit_ratings, 2024),
  nhl_skater_war = list(load_nhl_skater_war, 2024),
  nhl_player_props = list(load_nhl_player_props, 2024),
  pwhl_special_teams_value = list(load_pwhl_special_teams_value, 2025),
  pwhl_team_ratings = list(load_pwhl_team_ratings, 2025),
  pwhl_game_predictions = list(load_pwhl_game_predictions, 2025),
  pwhl_upcoming_predictions = list(load_pwhl_upcoming_predictions, 2027)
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
    expect_gt(nrow(out), 0)
    expect_identical(col_types(out), analytics_types[[tag]], label = tag)
    # Every tag's season is the end year, as the loaders' seasons are.
    expect_true(all(out$season == season), label = paste(tag, "season"))
  }
})

test_that("game predictions are NA, not NaN, for a team that has not played yet", {
  for (tag in c("nhl_game_predictions", "pwhl_game_predictions")) {
    x <- readRDS(analytics_fixture(paste0(tag, "_", analytics_loaders[[tag]][[2]], ".rds")))
    na_rows <- is.na(x$exp_margin)
    expect_true(any(na_rows), label = paste(tag, "has NA rows"))
    for (column in c("home_win_prob", "exp_total")) {
      expect_identical(is.na(x[[column]]), na_rows, label = paste(tag, column))
      expect_false(any(is.nan(x[[column]])), label = paste(tag, column))
    }
  }
})

test_that("skater WAR, unit and projection columns add up as documented", {
  war <- readRDS(analytics_fixture("nhl_skater_war_2024.rds"))
  parts <- c("ev_off", "ev_def", "pp", "pk", "pens", "faceoffs")
  expect_equal(war$gar, rowSums(as.data.frame(war)[parts]))
  rapm <- readRDS(analytics_fixture("nhl_skater_rapm_2024.rds"))
  expect_equal(rapm$xg_rapm, rapm$xg_rapm_off + rapm$xg_rapm_def)
  units <- readRDS(analytics_fixture("nhl_unit_ratings_2024.rds"))
  expect_true(all(units$toi_minutes >= 20))
  expect_equal(units$on_ice_xgf_pct, units$on_ice_xgf / (units$on_ice_xgf + units$on_ice_xga))
  expect_identical(lengths(strsplit(units$unit_ids, "-")),
                   ifelse(units$unit_type == "forward_line", 3L, 2L))
  # unit_value = w * summed_rapm + (1 - w) * average, with w = minutes / (minutes + 30).
  # Solved for the average: one per team and unit type, not one per team.
  w <- units$toi_minutes / (units$toi_minutes + .UNIT_SHRINK_MINUTES)
  average <- (units$unit_value - w * units$summed_rapm) / (1 - w)
  by_type <- split(average, paste(units$team, units$unit_type))
  for (type in names(by_type)) expect_equal(diff(range(by_type[[type]])), 0, label = type)
  expect_gt(abs(by_type[["EDM forward_line"]][1] - by_type[["EDM defense_pair"]][1]), 0.01)
  props <- readRDS(analytics_fixture("nhl_player_props_2024.rds"))
  expect_equal(props$proj_sd, sqrt(props$proj_mean))
  expect_true(all(is.na(props$p_over) & is.na(props$line)))
})

test_that("the unit rating help says which average unit_value is pulled toward", {
  rd <- test_path("..", "..", "man", "load_nhl_unit_ratings.Rd")
  skip_if_not(file.exists(rd), "no man/ outside the source tree")
  expect_match(paste(readLines(rd), collapse = " "),
               "average of the team's units of the same type", fixed = TRUE)
})

test_that("an NHL season that cannot be read writes nothing to the database", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  withr::defer(DBI::dbDisconnect(con))
  local_mocked_bindings(rds_from_url = function(url) data.table::data.table())
  expect_null(load_nhl_goalie_gsax(2024, dbConnection = con, tablename = "gsax"))
  expect_false(DBI::dbExistsTable(con, "gsax"))
  released <- readRDS(analytics_fixture("nhl_goalie_gsax_2024.rds"))
  local_mocked_bindings(rds_from_url = function(url) data.table::as.data.table(released))
  expect_null(load_nhl_goalie_gsax(2024, dbConnection = con, tablename = "gsax"))
  expect_identical(DBI::dbReadTable(con, "gsax")$player_id, released$player_id)
})

test_that("analytics loaders reject seasons before the first one", {
  expect_error(load_nhl_goalie_gsax(2009), "2010")
  expect_error(load_pwhl_team_ratings(2023), "2024")
  expect_error(load_pwhl_upcoming_predictions(2026), "2027")
})

test_that("NHL analytics loaders read the published release", {
  skip_on_cran()
  skip_nhl_test()
  for (tag in grep("^nhl_", names(analytics_loaders), value = TRUE)) {
    x <- analytics_loaders[[tag]][[1]](2024)
    expect_gt(nrow(x), 0)
    expect_identical(col_types(x), analytics_types[[tag]], label = tag)
  }
})

test_that("PWHL analytics loaders read the published release", {
  skip_on_cran()
  skip_pwhl_test()
  for (tag in c("pwhl_team_ratings", "pwhl_game_predictions")) {
    x <- analytics_loaders[[tag]][[1]](2025)
    expect_gt(nrow(x), 0)
    expect_identical(col_types(x), analytics_types[[tag]], label = tag)
  }
  # Empty once the season is over, with the same columns.
  expect_identical(col_types(load_pwhl_upcoming_predictions(2027)), analytics_types$pwhl_upcoming_predictions)
})
