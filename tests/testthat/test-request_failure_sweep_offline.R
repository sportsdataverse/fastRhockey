# Offline sweep of the failure contract: every NHL / ESPN NHL / Fox / PWHL / AHL /
# OHL / WHL / QMJHL wrapper is called with placeholder arguments while every httr2
# request either fails outright or warns. NHL and PWHL wrappers message and return
# NULL, ESPN, Fox and the HockeyTech leagues return an empty frame: none may
# error. A few wrappers let the failure propagate on purpose (listed below).

sweep_fns <- function() {
  fns <- getNamespaceExports("fastRhockey")
  # the game stories and the player-impact analytics read frames already loaded
  # and make no request
  fns <- setdiff(fns, c("nhl_pbp_game_story", "pwhl_game_story", "nhl_goalie_gsax",
                         "nhl_build_stints", "nhl_skater_rapm", "nhl_skater_war",
                         "nhl_special_teams_value", "nhl_unit_ratings", "nhl_shot_features",
                         "nhl_shot_quality", "nhl_web_pbp_to_microstat", "nhl_faceoff_value",
                         "nhl_penalty_value", "nhl_expected_assists", "nhl_zone_transitions",
                         "nhl_edge_skating_value", "nhl_predict_games", "nhl_game_total",
                         "nhl_score_distribution", "nhl_total_goals_distribution",
                         "nhl_in_game_win_prob",
                         # and these read a season through a load_nhl_*() loader
                         "nhl_team_ratings", "nhl_team_ratings_history", "nhl_player_props",
                         "nhl_goalie_saves",
                         # nor these: they read loaded frames, or load a season themselves
                         "nhl_arena_adjusted_shots", "nhl_deserve_to_win", "nhl_goalie_games",
                         "nhl_line_games", "nhl_player_projection", "nhl_shooting_talent",
                         "nhl_shot_shift_context", "nhl_shot_value", "nhl_shot_value_summary",
                         "nhl_skater_games", "nhl_skater_totals", "nhl_starting_goalies",
                         "nhl_team_games", "pwhl_arena_adjusted_shots", "pwhl_fit_shot_xg",
                         "pwhl_game_total", "pwhl_goalie_games", "pwhl_goalie_gsax",
                         "pwhl_in_game_win_prob", "pwhl_line_games", "pwhl_player_props",
                         "pwhl_predict_games", "pwhl_shooting_talent", "pwhl_shot_shift_context",
                         "pwhl_shot_value", "pwhl_shot_xg", "pwhl_skater_games", "pwhl_skater_rapm",
                         "pwhl_skater_war", "pwhl_special_teams_value", "pwhl_team_games",
                         "pwhl_team_ratings", "pwhl_unit_ratings"))
  sort(fns[grepl("^(espn_nhl|nhl|pwhl|fox|ahl|ohl|whl|qmjhl)_", fns)])
}

placeholder_args <- function(f) {
  fm <- formals(getExportedValue("fastRhockey", f))
  req <- setdiff(names(fm)[vapply(fm, function(x) identical(x, quote(expr = )), TRUE)], "...")
  val <- function(nm) {
    if (grepl("season", nm)) return(2025)
    if (grepl("date|day", nm)) return("2025-01-10")
    if (grepl("abbr", nm)) return("TOR")
    if (grepl("id$|_ids?$|^id", nm)) return(1)
    if (grepl("name|term|key|handle|category|sort|position|attribute|endpoint|type|report", nm)) return("x")
    1
  }
  stats::setNames(lapply(req, val), req)
}

sweep <- function(responder, skip = character()) {
  for (f in setdiff(sweep_fns(), skip)) {
    out <- httr2::with_mocked_responses(responder, tryCatch(
      suppressMessages(suppressWarnings(do.call(f, placeholder_args(f)))),
      error = function(e) e
    ))
    expect_false(inherits(out, "error"), label = paste0(f, "() erred: ",
      if (inherits(out, "error")) conditionMessage(out) else ""))
  }
}

test_that("wrappers survive a failed request", {
  skip_on_cran()
  # These let the connection error propagate (the pbp/boxscore/shift builders and
  # the PWHL season/team lookups they depend on).
  propagate <- c("nhl_game_boxscore", "nhl_game_feed", "nhl_game_pbp", "nhl_game_shifts",
                 "pwhl_game_info", "pwhl_standings", "pwhl_team_roster", "pwhl_teams")
  sweep(function(req) stop("simulated connection failure"), skip = propagate)
})

test_that("wrappers survive a request that warns and returns an empty object", {
  skip_on_cran()
  sweep(function(req) {
    warning("simulated warning")
    httr2::response(status_code = 200L, url = req$url,
                    headers = list(`Content-Type` = "application/json"),
                    body = charToRaw("{}"))
  }, skip = c("pwhl_game_info", "pwhl_standings", "pwhl_team_roster"))
})
