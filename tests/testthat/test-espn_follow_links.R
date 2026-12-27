# `follow_links = TRUE`: the records behind ESPN's lists of links, on recorded
# ESPN responses, and what happens when a link fails.

link_json <- function(body, status = 200L, headers = list()) {
  httr2::response(
    status_code = status, headers = c(list(`Content-Type` = "application/json"), headers),
    body = charToRaw(body)
  )
}

# The recorded lists: a wrapper's name, its arguments, and a column that must be
# filled in every row.
followed <- list(
  list("espn_nhl_venues", list(limit = 5), "full_name"),
  list("espn_nhl_season_athletes", list(season = 2026, limit = 5), "display_name"),
  list("espn_nhl_athletes_index", list(limit = 5), "display_name"),
  list("espn_nhl_season_coaches", list(season = 2026, limit = 5), "last_name"),
  list("espn_nhl_season_teams", list(season = 2026, limit = 5), "display_name"),
  list("espn_nhl_season_types", list(season = 2026), "name"),
  list("espn_nhl_season_weeks", list(season = 2026, season_type = 2), "text"),
  list("espn_nhl_season_week_games", list(season = 2026, season_type = 2, week = 5, limit = 5), "name"),
  list("espn_nhl_season_groups", list(season = 2026, season_type = 2), "name"),
  list("espn_nhl_positions", list(limit = 5), "display_name"),
  list("espn_nhl_providers", list(limit = 5), "name"),
  list("espn_nhl_seasons", list(limit = 5), "display_name"),
  list("espn_nhl_franchises", list(limit = 5), "display_name"),
  list("espn_nhl_season_awards", list(season = 2025, limit = 5), "name"),
  list("espn_nhl_tournaments", list(), "display_name"),
  list("espn_nhl_leaders_core", list(), "athlete_name"),
  list("espn_nhl_season_type_leaders", list(season = 2026, season_type = 2), "athlete_name"),
  list("espn_mch_venues", list(limit = 5), "full_name"),
  list("espn_wch_season_players", list(season = 2026, limit = 5), "display_name")
)

test_that("follow_links = TRUE adds columns, a name in every row, and changes nothing else", {
  skip_on_cran()
  local_http_fixtures()
  for (case in followed) {
    f <- get(case[[1]])
    plain <- suppressMessages(do.call(f, case[[2]]))
    full <- suppressMessages(do.call(f, c(case[[2]], follow_links = TRUE)))
    expect_gt(nrow(plain), 0)
    expect_identical(names(full)[seq_along(plain)], names(plain), info = case[[1]])
    for (nm in names(plain)) expect_identical(full[[nm]], plain[[nm]], info = paste(case[[1]], nm))
    expect_identical(attr(full, "fastRhockey_type"), attr(plain, "fastRhockey_type"), info = case[[1]])
    expect_identical(class(full), class(plain), info = case[[1]])
    expect_identical(anyDuplicated(names(full)), 0L, info = case[[1]])
    expect_false(anyNA(full[[case[[3]]]]), info = case[[1]])
    expect_type(full[[case[[3]]]], "character")
  }
})

test_that("each row gets its own record", {
  skip_on_cran()
  local_http_fixtures()
  venues <- suppressMessages(espn_nhl_venues(limit = 5, follow_links = TRUE))
  one <- suppressMessages(espn_nhl_venue(venue_id = venues$venue_id[1]))
  expect_identical(venues$full_name[1], one$full_name)
  leaders <- suppressMessages(espn_nhl_season_type_leaders(season = 2026, season_type = 2, follow_links = TRUE))
  goals <- leaders[leaders$category_name == "goals", ]
  # 2025-26 NHL goals leaders and their teams
  expect_identical(goals$athlete_name[1:3], c("Nathan MacKinnon", "Cole Caufield", "Connor McDavid"))
  expect_identical(goals$team_abbreviation[1:3], c("COL", "MTL", "EDM"))
  expect_identical(goals$team_id, vapply(goals$team_ref, .espn_ref_id, "", USE.NAMES = FALSE))
})

test_that("every added column is in the help page's table, with its type", {
  skip_on_cran()
  fields_csv <- test_path("..", "..", "data-raw", "espn_link_fields.csv")
  skip_if_not(file.exists(fields_csv), "data-raw/ is not in this build")
  local_http_fixtures()
  fields <- utils::read.csv(fields_csv, colClasses = "character")
  kinds <- c(
    espn_nhl_venues = "venue", espn_nhl_season_athletes = "athlete", espn_nhl_athletes_index = "athlete",
    espn_nhl_season_coaches = "coach", espn_nhl_season_teams = "team", espn_nhl_season_types = "season_type",
    espn_nhl_season_weeks = "week", espn_nhl_season_week_games = "game", espn_nhl_season_groups = "group",
    espn_nhl_positions = "position", espn_nhl_providers = "provider", espn_nhl_seasons = "season",
    espn_nhl_franchises = "franchise", espn_nhl_season_awards = "award", espn_nhl_tournaments = "tournament",
    espn_nhl_leaders_core = "leader", espn_nhl_season_type_leaders = "leader", espn_mch_venues = "venue",
    espn_wch_season_players = "athlete"
  )
  for (case in followed) {
    plain <- suppressMessages(do.call(case[[1]], case[[2]]))
    full <- suppressMessages(do.call(case[[1]], c(case[[2]], follow_links = TRUE)))
    added <- setdiff(names(full), names(plain))
    documented <- fields[fields$kind == kinds[[case[[1]]]], ]
    expect_identical(setdiff(added, documented$col_name), character(), info = case[[1]])
    types <- vapply(added, function(nm) class(full[[nm]])[1], "")
    expect_identical(unname(types), documented$type[match(added, documented$col_name)], info = case[[1]])
  }
})

test_that("follow_links = FALSE is the default and makes no other request", {
  skip_on_cran()
  asked <- character()
  httr2::local_mocked_responses(function(req) {
    asked <<- c(asked, req$url)
    link_json('{"count": 1, "pageCount": 1, "items": [{"$ref": "http://x.test/venues/7?lang=en"}]}')
  })
  venues <- espn_nhl_venues()
  expect_length(asked, 1L)
  expect_named(venues, c("ref", "venue_id", "count", "page_count"))
})

test_that("a link that fails leaves NA in its row, with one alert that names the cause", {
  skip_on_cran()
  httr2::local_mocked_responses(function(req) {
    if (grepl("/venues/2", req$url)) return(link_json('{"message": "gone"}', 404L))
    if (grepl("/venues/", req$url)) return(link_json('{"id": "1", "fullName": "First", "indoor": true}'))
    link_json('{"count": 2, "pageCount": 1, "items": [{"$ref": "http://x.test/venues/1"}, {"$ref": "http://x.test/venues/2"}]}')
  })
  expect_message(venues <- espn_nhl_venues(follow_links = TRUE), "1 of 2 linked records failed.*HTTP 404")
  expect_identical(venues$venue_id, c("1", "2"))
  expect_identical(venues$full_name, c("First", NA))
  expect_identical(venues$indoor, c(TRUE, NA))
})

test_that("when no link answers, the list still comes back", {
  skip_on_cran()
  local_mocked_bindings(.espn_wait = function(...) NULL)
  httr2::local_mocked_responses(function(req) {
    if (grepl("/venues/", req$url)) return(link_json("{}", 503L))
    link_json('{"count": 1, "pageCount": 1, "items": [{"$ref": "http://x.test/venues/1"}]}')
  })
  expect_message(venues <- espn_nhl_venues(follow_links = TRUE), "1 of 1 linked records failed.*HTTP 503")
  expect_named(venues, c("ref", "venue_id", "count", "page_count"))
})

test_that("a record that can't be read leaves the list as it was and names the cause", {
  local_mocked_bindings(
    .espn_fetch_refs = function(...) stop("odd record"),
    .espn_flat_record = function(...) stop("odd record")
  )
  venues <- data.frame(ref = "http://x.test/venues/1", venue_id = "1")
  expect_message(out <- .espn_follow_links(venues, TRUE, "espn_nhl_venues"), "odd record")
  expect_identical(out, venues)
  leaders <- data.frame(value = 1, athlete_ref = "http://x.test/athletes/1")
  expect_message(out <- .espn_follow_leaders(leaders, TRUE, "espn_nhl_leaders_core"), "odd record")
  expect_identical(out, leaders)
})

test_that("a link that fails in passing is tried again, three times in all", {
  skip_on_cran()
  waits <- 0L
  local_mocked_bindings(.espn_wait = function(...) waits <<- waits + 1L)
  tries <- 0L
  httr2::local_mocked_responses(function(req) {
    if (!grepl("/venues/", req$url)) {
      return(link_json('{"count": 1, "pageCount": 1, "items": [{"$ref": "http://x.test/venues/1"}]}'))
    }
    tries <<- tries + 1L
    if (tries < 3L) link_json("{}", c(429L, 500L)[tries]) else link_json('{"fullName": "Third try"}')
  })
  expect_identical(espn_nhl_venues(follow_links = TRUE)$full_name, "Third try")
  expect_identical(c(tries, waits), c(3L, 2L))
})

test_that(".espn_wait() takes Retry-After, at most a minute", {
  slept <- NULL
  local_mocked_bindings(Sys.sleep = function(time) slept <<- time, .package = "base")
  .espn_wait(1L, list(link_json("{}", 429L, list(`Retry-After` = "30"))))
  expect_equal(slept, 30)
  .espn_wait(1L, list(link_json("{}", 429L, list(`Retry-After` = "900"))))
  expect_equal(slept, 60)
  .espn_wait(1L, list(simpleError("no answer")))
  expect_true(slept >= 1 && slept <= 3)
})

test_that(".espn_flat_record() names nested fields and leaves out arrays and nested lists", {
  record <- list(
    fullName = "A", links = list(list(href = "x")), team = list(`$ref` = "http://t"),
    venue = list(id = "3", address = list(city = "Boston")), nothing = NULL,
    types = list(count = 4L, items = list(list(id = "1")))
  )
  expect_identical(
    .espn_flat_record(record),
    list(fullName = "A", team_ref = "http://t", venue_id = "3", venue_address_city = "Boston")
  )
})

test_that("a record's field never replaces a column of the list", {
  skip_on_cran()
  local_http_fixtures()
  athletes <- suppressMessages(espn_nhl_athletes_index(limit = 5, follow_links = TRUE))
  expect_true(all(athletes$active)) # the argument
  expect_type(athletes$athlete_active, "logical") # the player's
})

test_that("espn_nhl_injuries() reads player_id from the player's links", {
  skip_on_cran()
  expect_identical(
    .espn_card_id(list(links = list(list(rel = "x"), list(href = "https://www.espn.com/nhl/player/_/id/3942905")))),
    "3942905"
  )
  expect_identical(.espn_card_id(list(displayName = "A")), NA_character_)
  local_http_fixtures()
  injuries <- suppressMessages(espn_nhl_injuries())
  expect_false(anyNA(injuries$player_id))
  expect_match(injuries$player_id, "^[0-9]+$")
})
