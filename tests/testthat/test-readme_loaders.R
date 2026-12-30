# README.Rmd names every NHL and PWHL loader and says how many there are.
# README.Rmd is not in the built package, so this runs from a checkout only.

# The names that repeat another loader to match sportsdataverse-py.
loader_aliases <- c(
  "load_nhl_goalie_boxscores", "load_nhl_pbp_full", "load_nhl_player_boxscore",
  "load_nhl_player_boxscores", "load_nhl_schedules", "load_nhl_skater_boxscores",
  "load_nhl_team_boxscore", "load_nhl_team_boxscores",
  "load_pwhl_goalie_boxscores", "load_pwhl_player_boxscores", "load_pwhl_schedules",
  "load_pwhl_skater_boxscores", "load_pwhl_team_boxscores"
)

test_that("README.Rmd counts and names every season loader", {
  path <- test_path("..", "..", "README.Rmd")
  skip_if_not(file.exists(path), "README.Rmd is not in the built package")
  readme <- paste(readLines(path, encoding = "UTF-8"), collapse = "\n")
  exports <- getNamespaceExports("fastRhockey")
  expect_in(loader_aliases, exports)
  nhl <- setdiff(grep("^load_nhl_", exports, value = TRUE), loader_aliases)
  pwhl <- setdiff(grep("^load_pwhl_", exports, value = TRUE), loader_aliases)
  named <- function(fn) grepl(paste0("`", fn, "()`"), readme, fixed = TRUE)
  expect_identical(sort(Filter(Negate(named), c(nhl, pwhl))), character())
  says <- function(n, what) grepl(paste(n, what), readme, fixed = TRUE)
  expect_true(says(length(nhl), "NHL loaders covering"))
  expect_true(says(length(pwhl), "loaders covering play-by-play (plain"))
})
