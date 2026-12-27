# Shared by the parity tests of the NHL and PWHL game tables (fixtures/hockey_tables/README.md).

tables_path <- function(...) testthat::test_path("fixtures", "hockey_tables", ...)

skip_tables_parity <- function() {
  skip_on_cran()
  skip_if_not_installed("arrow")
  skip_if_not_installed("bit64")
  # the fixtures are not in the source package (.Rbuildignore)
  skip_if_not(dir.exists(tables_path()), "hockey_tables fixtures not available")
}

read_tables <- function(name) read_analytics(name, dir = tables_path())

# The four NHL games, with the published xG or the second model's scores.
tables_nhl <- function(model = "v2") {
  pbp <- read_tables("nhl_pbp")
  if (model == "v2") {
    pbp$xg <- NULL
    pbp <- dplyr::left_join(pbp, read_tables("nhl_scores"), by = c("game_id", "event_id"))
  }
  pbp
}
