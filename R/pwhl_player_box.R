# A backup can have a JSON null for timeOnIce. Unlisting the row drops the
# field and positional binding then shifts shotsAgainst into the TOI column.
.pwhl_goalie_rows <- function(team) {
  field <- function(name, section = NULL) {
    vapply(team$goalies, function(goalie) {
      row <- if (is.null(section)) goalie else goalie[[section]]
      value <- row[[name]]
      if (is.null(value)) NA_character_ else as.character(value)
    }, character(1), USE.NAMES = FALSE)
  }
  data.frame(
    player_id = field("id", "info"),
    first_name = field("firstName", "info"),
    last_name = field("lastName", "info"),
    position = field("position", "info"),
    goals = field("goals", "stats"),
    assists = field("assists", "stats"),
    points = field("points", "stats"),
    penalty_minutes = field("penaltyMinutes", "stats"),
    faceoff_attempts = field("faceoffAttempts", "stats"),
    faceoff_wins = field("faceoffWins", "stats"),
    toi = field("timeOnIce", "stats"),
    shots_against = field("shotsAgainst", "stats"),
    goals_against = field("goalsAgainst", "stats"),
    saves = field("saves", "stats"),
    starting = field("starting"),
    team_id = rep(team$info$id, length(team$goalies))
  )
}

#' @title  **PWHL Player Game Box Scores**
#' @description PWHL Player Box Scores
#'
#' @param game_id Game ID that you want play-by-play for
#' @return A named list of data frames: `skaters`, `goalies`.
#'
#'    **skaters**
#'
#'    |col_name         |types     |description                                  |
#'    |:----------------|:---------|:--------------------------------------------|
#'    |player_id        |integer   |Unique player identifier.                    |
#'    |first_name       |character |Player first name.                           |
#'    |last_name        |character |Player last name.                            |
#'    |position         |character |Player position.                             |
#'    |team_id          |integer   |Unique team identifier.                      |
#'    |game_id          |integer   |Unique game identifier.                      |
#'    |league           |character |League identifier ("pwhl").                  |
#'    |toi              |character |Time on ice (MM:SS).                         |
#'    |time_on_ice      |numeric   |Time on ice in minutes.                      |
#'    |goals            |numeric   |Goals scored.                                |
#'    |assists          |numeric   |Assists.                                     |
#'    |points           |numeric   |Total points (goals + assists).              |
#'    |shots            |numeric   |Shots on goal.                               |
#'    |hits             |numeric   |Hits.                                        |
#'    |blocked_shots    |numeric   |Blocked shots.                               |
#'    |penalty_minutes  |numeric   |Penalty minutes.                             |
#'    |plus_minus       |numeric   |Plus/minus rating.                           |
#'    |faceoff_attempts |numeric   |Faceoffs taken.                              |
#'    |faceoff_wins     |numeric   |Faceoffs won.                                |
#'    |faceoff_losses   |numeric   |Faceoffs lost.                               |
#'    |faceoff_pct      |numeric   |Faceoff win percentage.                      |
#'    |starting         |character |Whether the player started the game.         |
#'
#'    **goalies**
#'
#'    |col_name         |types     |description                                  |
#'    |:----------------|:---------|:--------------------------------------------|
#'    |player_id        |integer   |Unique player identifier.                    |
#'    |first_name       |character |Player first name.                           |
#'    |last_name        |character |Player last name.                            |
#'    |position         |character |Player position.                             |
#'    |team_id          |integer   |Unique team identifier.                      |
#'    |game_id          |integer   |Unique game identifier.                      |
#'    |league           |character |League identifier ("pwhl").                  |
#'    |toi              |character |Time on ice (MM:SS).                         |
#'    |time_on_ice      |numeric   |Time on ice in minutes.                      |
#'    |saves            |numeric   |Saves made.                                  |
#'    |goals_against    |numeric   |Goals against.                               |
#'    |shots_against    |numeric   |Shots faced.                                 |
#'    |goals            |numeric   |Goals scored.                                |
#'    |assists          |numeric   |Assists.                                     |
#'    |points           |numeric   |Total points (goals + assists).              |
#'    |penalty_minutes  |numeric   |Penalty minutes.                             |
#'    |faceoff_attempts |numeric   |Faceoffs taken.                              |
#'    |faceoff_wins     |numeric   |Faceoffs won.                                |
#'    |faceoff_losses   |numeric   |Faceoffs lost.                               |
#'    |faceoff_pct      |numeric   |Faceoff win percentage.                      |
#'    |starting         |numeric   |Whether the goalie started the game.         |
#' @import jsonlite
#' @import dplyr
#' @importFrom glue glue
#' @export
#' @examples \donttest{
#'   try(pwhl_player_box(game_id = 27))
#' }

pwhl_player_box <- function(game_id) {

  player_box <- NULL
  tryCatch(
    expr = .fastRhockey_with_warnings("pwhl_player_box", {
      URL <- glue::glue("https://lscluster.hockeytech.com/feed/index.php?feed=statviewfeed&view=gameSummary&game_id={game_id}&key=694cfeed58c932ee&site_id=2&client_code=pwhl&lang=en&league_id=&callback=angular.callbacks._6")

      r <- .pwhl_api(URL)

      suppressWarnings(
        expr = {

        home_skaters <- data.frame(row.names = NULL, (do.call(rbind, lapply(r$homeTeam$skaters, function(x) unlist(x))))) %>% janitor::clean_names()
        away_skaters <- data.frame(row.names = NULL, (do.call(rbind, lapply(r$visitingTeam$skaters, function(x) unlist(x))))) %>% janitor::clean_names()

      })

      home_skaters$team_id <- r$homeTeam$info$id
      away_skaters$team_id <- r$visitingTeam$info$id

      goalies <- dplyr::bind_rows(.pwhl_goalie_rows(r$homeTeam), .pwhl_goalie_rows(r$visitingTeam))
      skaters <- dplyr::bind_rows(home_skaters, away_skaters)
      skaters$game_id <- r$details$id
      goalies$game_id <- r$details$id

      skaters <- skaters %>%
        dplyr::select(-dplyr::all_of(c("info_birth_date", "info_jersey_number", "info_player_image_url", "status"))) %>%
        dplyr::mutate(league = "pwhl")

      goalies <- goalies %>%
        dplyr::mutate(starting = ifelse(.data$starting != "1", 0, 1)) %>%
        dplyr::mutate(league = "pwhl")

      skater_cols <- c("player_id", "first_name", "last_name", "position", "goals", "assists", "points", "penalty_minutes", "plus_minus", "faceoff_attempts",
                       "faceoff_wins", "shots", "hits", "blocked_shots", "toi", "starting", "team_id", "game_id", "league")
      colnames(skaters) <- skater_cols

      suppressWarnings(
        expr = {

        skaters <- skaters %>%
          dplyr::mutate(dplyr::across(
            dplyr::all_of(c("goals", "assists", "points", "penalty_minutes", "plus_minus",
                            "faceoff_attempts", "faceoff_wins", "shots", "hits", "blocked_shots")),
            as.numeric
          )) %>%
          dplyr::mutate(
            faceoff_losses = .data$faceoff_attempts - .data$faceoff_wins,
            faceoff_pct = .data$faceoff_wins / .data$faceoff_attempts
          ) %>%
          tidyr::separate("toi", into = c("minute", "second"), remove = FALSE) %>%
          dplyr::mutate(time_on_ice = round((as.numeric(.data$minute) * 60 + as.numeric(.data$second)) / 60, 1)) %>%
          dplyr::select(dplyr::all_of(c("player_id", "first_name", "last_name", "position", "team_id", "game_id", "league", "toi", "time_on_ice",
                          "goals", "assists", "points", "shots", "hits", "blocked_shots",
                          "penalty_minutes", "plus_minus", "faceoff_attempts", "faceoff_wins", "faceoff_losses", "faceoff_pct", "starting")))

        goalies <- goalies %>%
          dplyr::mutate(dplyr::across(
            dplyr::all_of(c("goals", "assists", "points", "penalty_minutes", "faceoff_attempts",
                            "faceoff_wins", "saves", "shots_against", "goals_against")),
            as.numeric
          )) %>%
          dplyr::mutate(
            faceoff_losses = .data$faceoff_attempts - .data$faceoff_wins,
            faceoff_pct = .data$faceoff_wins / .data$faceoff_attempts
          ) %>%
          tidyr::separate("toi", into = c("minute", "second"), remove = FALSE) %>%
          dplyr::mutate(time_on_ice = round((as.numeric(.data$minute) * 60 + as.numeric(.data$second)) / 60, 1)) %>%
          dplyr::select(dplyr::all_of(c("player_id", "first_name", "last_name", "position", "team_id", "game_id", "league", "toi", "time_on_ice",
                          "saves", "goals_against", "shots_against",
                          "goals", "assists", "points",
                          "penalty_minutes", "faceoff_attempts", "faceoff_wins", "faceoff_losses", "faceoff_pct", "starting")))

        })

      player_box <- c(list(skaters), list(goalies))
      names(player_box) <- c("skaters", "goalies")
    }),
    error = function(e) {
      message(glue::glue("{Sys.time()}: Invalid game_id or no player box data available! Try using `pwhl_schedule()` to find a game ID to look up! {conditionMessage(e)}"))
    },
    finally = {

    }
  )

  return(.hockeytech_ids(player_box))
}
