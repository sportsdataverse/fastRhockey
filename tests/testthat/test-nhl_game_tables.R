# NHL shot values and game tables against sportsdataverse-py on four real games (fixtures/hockey_tables/README.md).

shots_of <- function(model = "v2") nhl_shot_value(tables_nhl(model), xg_scored = TRUE)
by_game <- c("game_id", "event_id")
by_player <- c("game_id", "player_id", "situation")

test_that("nhl_shot_value and its sums match sportsdataverse-py", {
  skip_tables_parity()
  shots <- shots_of()
  expect_parity(shots, read_tables("nhl_shots"), by_game)
  v1 <- shots_of("v1")
  expect_parity(v1, read_tables("nhl_shots_v1"), by_game)
  expect_true(all(is.na(v1$created_xg)))
  expect_parity(nhl_shot_value_summary(shots, c("season", "shooter_id")), read_tables("nhl_sum_shooter"), "shooter_id")
  expect_parity(nhl_shot_value_summary(shots, c("team_abbr", "strength_state")), read_tables("nhl_sum_team"),
                c("team_abbr", "strength_state"))
  # chances nobody gave stay missing, they don't add up to 0
  expect_true(all(is.na(nhl_shot_value_summary(v1, "team_abbr")$x_rebound)))
})

test_that("nhl_shot_value scores with the model asked for", {
  skip_tables_parity()
  asked <- NULL
  local_mocked_bindings(nhl_shot_quality = function(pbp, players = NULL) {
    asked <<- players
    tables_nhl()
  })
  bare <- tables_nhl("v1")
  bare$xg <- NULL
  expect_equal(nhl_shot_value(bare, players = "rosters"), shots_of())
  expect_identical(asked, "rosters")
})

test_that("nhl_shooting_talent and nhl_deserve_to_win match sportsdataverse-py", {
  skip_tables_parity()
  shots <- shots_of()
  expect_parity(nhl_shooting_talent(shots, read_tables("nhl_players")), read_tables("nhl_talent"), "shooter_id")
  expect_parity(nhl_deserve_to_win(shots), read_tables("nhl_deserve"), "game_id")
  expect_true(all(nhl_shooting_talent(shots)$position_group == "F"))
  # evidence worth nothing leaves goals per expected goal
  raw <- nhl_shooting_talent(shots, priors = list(F = c(0, 1)))
  expect_equal(raw$talent, raw$goals / raw$xg)
})

test_that("nhl_arena_adjusted_shots matches sportsdataverse-py", {
  skip_tables_parity()
  shots <- read_tables("nhl_arena_shots")
  out <- nhl_arena_adjusted_shots(shots)
  expect_identical(nrow(out), nrow(shots))
  oracle <- read_tables("nhl_arena") # one row in 12
  at <- match(paste(oracle$game_id, oracle$event_id), paste(out$game_id, out$event_id))
  expect_parity(out[at, ], oracle, by_game)
  moved <- out$arena_adjusted_distance - out$distance
  expect_gt(mean(abs(moved[moved != 0])), 0.5)
  # too few shots to say anything about a rink
  few <- nhl_arena_adjusted_shots(shots[1:2000, ])
  expect_identical(few$arena_adjusted_distance, few$distance)
})

test_that("nhl_skater_games and nhl_skater_totals match sportsdataverse-py", {
  skip_tables_parity()
  games <- nhl_skater_games(tables_nhl(), shots_of(), positions = read_tables("nhl_players"))
  expect_parity(games, read_tables("nhl_skaters"), by_player)
  expect_parity(nhl_skater_totals(games, c("team_abbr", "situation")), read_tables("nhl_totals"),
                c("team_abbr", "situation"))
  parts <- games[games$situation != "all", ]
  whole <- games[games$situation == "all", ]
  expect_identical(sum(parts$ice_time), sum(whole$ice_time))
  expect_identical(sum(parts$shifts), sum(whole$shifts))
  # one rank for everybody when nobody's position is known
  bare <- nhl_skater_games(tables_nhl(), shots_of())
  expect_true(all(is.na(bare$position)))
  expect_gt(max(bare$ice_time_rank), max(games$ice_time_rank))
})

test_that("nhl_line_games matches sportsdataverse-py, a defender and a forward missing from the rosters", {
  skip_tables_parity()
  players <- read_tables("nhl_players")
  left_out <- c(8477447L, 8482093L)
  expect_warning(
    lines <- nhl_line_games(tables_nhl(), shots_of(), players[!players$player_id %in% left_out, ]),
    "2 skaters have no position in `positions`.*8477447 \\(D\\).*8482093 \\(F\\)"
  )
  expect_parity(lines, read_tables("nhl_lines"), c("game_id", "unit_ids"))
  expect_equal(nhl_line_games(tables_nhl(), shots_of(), players), lines)
})

test_that("nhl_team_games and nhl_goalie_games match sportsdataverse-py", {
  skip_tables_parity()
  teams <- nhl_team_games(tables_nhl(), shots_of())
  expect_parity(teams, read_tables("nhl_teams"), c("game_id", "team_abbr", "situation"))
  # one side's power play is the other's penalty kill
  expect_identical(sort(teams$ice_time[teams$situation == "5v4"]), sort(teams$ice_time[teams$situation == "4v5"]))
  goalies <- nhl_goalie_games(tables_nhl(), shots_of())
  expect_parity(goalies, read_tables("nhl_goalies"), by_player)
  expect_identical(sum(goalies$started & goalies$situation == "all"), 8L)
})

test_that("nhl_shot_shift_context matches sportsdataverse-py", {
  skip_tables_parity()
  out <- nhl_shot_shift_context(tables_nhl(), shots_of(), read_tables("nhl_players"))
  expect_parity(out, read_tables("nhl_context"), by_game)
})

test_that("line changes given apart are read as the plays' own", {
  skip_tables_parity()
  pbp <- tables_nhl()
  shots <- shots_of()
  # each player's own line changes, with the team the plays put the player on
  sides <- .oi_sides(.oi_prepare(pbp)$p, data.frame(game_id = integer(), id = integer(), home = logical()))
  ch <- pbp[pbp$event_type == "CHANGE", ]
  one <- function(text, column) {
    ids <- .split_ids(text)
    d <- data.frame(game_id = ch$game_id[ids$from], game_seconds = ch$game_seconds[ids$from], id = ids$id)
    d$ids_on <- d$ids_off <- ""
    d[[column]] <- as.character(d$id)
    d
  }
  shifts <- rbind(one(ch$ids_on, "ids_on"), one(ch$ids_off, "ids_off"))
  home <- sides$home[match(paste(shifts$game_id, shifts$id), paste(sides$game_id, sides$id))]
  game <- match(shifts$game_id, pbp$game_id)
  shifts$team_abbr <- ifelse(home, pbp$home_abbr[game], pbp$away_abbr[game])
  bare <- pbp[setdiff(names(pbp), c("ids_on", "ids_off"))]
  shifts <- shifts[!is.na(home), ]
  expect_equal(nhl_team_games(bare, shots, shifts = shifts), nhl_team_games(pbp, shots))
  # plays that flag the goalies but don't list the skaters: who was on comes from the shifts
  flagged <- pbp[!grepl("_on_[1-7]_id$", names(pbp))]
  people <- read_tables("nhl_players")
  skaters <- nhl_skater_games(flagged, shots, people, shifts = shifts)
  full <- nhl_skater_games(pbp, shots, people)
  expect_gt(sum(full$on_for_shot_attempts), 0)
  expect_equal(sum(skaters$on_for_shot_attempts), sum(full$on_for_shot_attempts))
  # and no clock on any play: the shifts say how long the games were, and who played how much
  flagged$game_seconds <- NA_integer_
  timeless <- expect_no_warning(nhl_skater_games(flagged, shots, people, shifts = shifts))
  expect_identical(timeless$ice_time[timeless$situation == "all"], skaters$ice_time[skaters$situation == "all"])
})

test_that("a shot without a location or an xG still ends the other team's flurry", {
  skip_tables_parity()
  pbp <- tables_nhl()
  shots <- shots_of()
  second <- shots[which(duplicated(shots$flurry_id) & !is.na(shots$flurry_adjusted_xg))[1], ]
  first <- shots[match(second$flurry_id, shots$flurry_id), ]
  at <- function(shot) which(pbp$game_id == shot$game_id & pbp$event_id == shot$event_id)
  between <- pbp[at(first), ]
  between$event_id <- 9999L
  between$event_type <- "SHOT"
  between$event_team_abbr <- first$opponent_abbr
  between$x_fixed <- between$y_fixed <- between$xg <- NA_real_
  crossed <- nhl_shot_value(rbind(pbp[seq_len(at(first)), ], between, pbp[-seq_len(at(first)), ]), xg_scored = TRUE)
  crossed <- crossed[crossed$game_id == second$game_id & crossed$event_id == second$event_id, ]
  expect_lt(second$flurry_adjusted_xg, second$xg)
  expect_equal(crossed$flurry_adjusted_xg, second$xg)
})

test_that("a shift that ends on a period's last second belongs to that period", {
  skip_tables_parity()
  play <- function(period, t) data.frame(game_id = 1L, period = period, game_seconds = t)
  shift <- data.frame(game_id = 1L, player_id = 9L, home = TRUE, t1 = 1200L, z1 = 4L)
  shot <- data.frame(game_id = 1L, period = 2L, game_seconds = 1203L, is_home = TRUE)
  plays <- rbind(play(1L, 0L), play(2L, 1200L), play(2L, 1203L))
  expect_identical(nrow(.oi_after_shifts(shift, plays, shot)), 0L)
  shift$t1 <- 1201L
  expect_identical(nrow(.oi_after_shifts(shift, plays, shot)), 1L)
})

test_that("the game tables say what is missing", {
  skip_tables_parity()
  pbp <- tables_nhl()
  shots <- shots_of()
  expect_error(nhl_shot_value(pbp[setdiff(names(pbp), "x_fixed")], xg_scored = TRUE), "x_fixed")
  expect_error(nhl_skater_games(pbp[setdiff(names(pbp), "ids_on")], shots), "ids_on")
  expect_error(nhl_skater_games(pbp[pbp$event_type != "CHANGE", ], shots), "no line changes")
  expect_error(nhl_team_games(pbp, shots[1:5]), "nhl_shot_value")
  expect_error(nhl_line_games(pbp, shots, data.frame(player_id = 1L)), "positions")
  expect_error(nhl_shot_value_summary(shots, "nobody"), "nobody")
  expect_error(nhl_shot_value_summary(shots, "xg"), "summed")
  games <- nhl_skater_games(pbp, shots)
  expect_error(nhl_skater_totals(games, "player_id"), "situation")
  expect_identical(nrow(nhl_shot_value(pbp[0, ], xg_scored = TRUE)), 0L)
  expect_named(nhl_shot_value(pbp[0, ], xg_scored = TRUE), names(shots))
  expect_identical(nrow(nhl_deserve_to_win(shots[0, ])), 0L)
})

# the class of every column, which a table with no rows keeps
column_types <- function(d) vapply(d, function(x) class(x)[1], "")

test_that("a frame with no plays gives every game table its columns and no rows", {
  skip_tables_parity()
  pbp <- tables_nhl()
  shots <- shots_of()
  people <- read_tables("nhl_players")
  tables <- list(
    function(p, s) nhl_skater_games(p, s, people), function(p, s) nhl_line_games(p, s, people), nhl_team_games,
    nhl_goalie_games, function(p, s) nhl_shot_shift_context(p, s, people)
  )
  for (f in tables) {
    none <- f(pbp[0, ], shots[0, ])
    expect_identical(nrow(none), 0L)
    expect_identical(column_types(none), column_types(f(pbp, shots)))
    expect_error(f(pbp[pbp$event_type != "CHANGE", ], shots), "no line changes")
  }
  expect_identical(nrow(nhl_shot_shift_context(pbp, shots[0, ], people)), 0L)
  # nobody at five skaters: no line to name
  few <- pbp[pbp$event_type == "CHANGE" & pbp$game_seconds > 0 | pbp$event_type == "SHOT", ]
  first <- few[few$game_id == few$game_id[1], ][1:3, ]
  expect_identical(nrow(nhl_line_games(first, shots, people)), 0L)
})
