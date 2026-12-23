phf_plays <- function(play_type, description, team = "New York RivetersNYR") {
  data.frame(
    play_type = play_type, team = team, time = "10:00", play_description = description,
    scoring_team_abbrev = NA_character_, scoring_team_on_ice = NA_character_,
    defending_team_abbrev = NA_character_, defending_team_on_ice = NA_character_,
    period_id = 1, game_id = 1, home_team = "New York Riveters", away_team = "Connecticut Whale"
  )
}

test_that("PHF plays keep whole player names and drop the words around them", {
  plays <- phf_plays(
    c("Goalie", "Goal", "Goal", "Penalty", "Miss"),
    c("Starting Goalie #33 Nana Fujimoto",
      "#8 Kelly Babstock from #61 Kelli StackEven Strength1 - 3 CTW",
      "#3 Kelley Steadman from #10 Meghan Duggan and #13 Shelby BramEven Strength1 - 1 Tie",
      "#10 Ashley Johnston Hooking Minor 2 minsPower Play",
      "#36 Kourtney Kunichika missed attempt against #24 Nicole Stock")
  )
  out <- fastRhockey:::helper_phf_pbp_data(plays)
  expect_equal(out$player_name_1,
               c("Nana Fujimoto", "Kelly Babstock", "Kelley Steadman", "Ashley Johnston", "Kourtney Kunichika"))
  expect_equal(out$player_name_2, c(NA, "Kelli Stack", "Meghan Duggan", NA, "Nicole Stock"))
  expect_equal(out$player_name_3, c(NA, NA, "Shelby Bram", NA, NA))
  expect_equal(unique(out$team), "New York Riveters")
})

test_that("a row without a jersey number gives NA instead of an error", {
  expect_equal(fastRhockey:::helper_phf_drop_text(c("#8 A", "B"), c("#8", NA)), c(" A", NA))
})
