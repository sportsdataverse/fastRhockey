#' @title **NHL Game Play-by-Play**
#' @description Returns detailed play-by-play data for a given NHL game,
#' including event players, coordinates, on-ice skaters, strength states,
#' shot distance/angle, and shift integration.
#' Uses the new NHL API at api-web.nhle.com.
#'
#' @param game_id Game unique ID (e.g. 2024020001)
#' @param include_shifts Logical; whether to integrate shift data for on-ice
#' player tracking. Default TRUE.
#' @param raw Logical; if TRUE, return the unprocessed API response as a list
#' instead of the parsed data frame. Default FALSE.
#' @param include_source_event_id Logical; if TRUE, keep the league's own play id
#' (`eventId` in the feed) as `source_event_id`, right after `event_id`, which
#' counts rows. It is unique within a game and `NA` on the shift changes. A feed
#' with a missing or repeated id is an error. Default FALSE.
#' @section Shootouts:
#' A game decided by a shootout logs every attempt as a row with
#' `period_type` `"SHOOTOUT"` (period 5 of a regular-season or preseason game),
#' `strength_state` `"1v0"` (the shooter's side; with `include_shifts = TRUE` and shift
#' data returned) and no
#' `xg`, and an attempt that
#' scores has `event_type` `"GOAL"`, as the NHL API reports it. Those goals do
#' not change `home_score` / `away_score` (the score stays level), and the
#' goal the official final credits the shootout winner is on no row. To count
#' goals, keep `period_type != "SHOOTOUT"` (a penalty shot is also `"1v0"`, so
#' `strength_state` alone does not tell them apart); take the final score from
#' the schedule ([load_nhl_schedule()]) and the attempts from
#' [load_nhl_shootout()].
#' @return A data frame (`fastRhockey_data`) with one row per event and the
#' following columns (or the raw API response list when `raw = TRUE`):
#'
#'    |col_name                 |types     |description                                         |
#'    |:------------------------|:---------|:---------------------------------------------------|
#'    |event_type               |character |Normalized event type code. A scored shootout attempt is `GOAL` (see Shootouts). |
#'    |event                    |character |Human-readable event label.                         |
#'    |secondary_type           |character |Secondary type (shot type or penalty type).         |
#'    |event_team_abbr          |character |Abbreviation of the team that owns the event.       |
#'    |event_team_type          |character |Whether the event team is home or away.             |
#'    |description              |glue      |Text description of the event.                       |
#'    |period                   |integer   |Period number.                                      |
#'    |period_type              |character |Period type (regular, overtime, shootout).          |
#'    |period_time              |character |Time elapsed in the period (MM:SS).                 |
#'    |period_seconds           |numeric   |Seconds elapsed in the period.                      |
#'    |period_seconds_remaining |numeric   |Seconds remaining in the period.                    |
#'    |period_time_remaining    |character |Time remaining in the period (MM:SS).               |
#'    |game_seconds             |numeric   |Seconds elapsed in the game.                        |
#'    |game_seconds_remaining   |numeric   |Seconds remaining in the game.                      |
#'    |home_score               |integer   |Home team score at the event (shootout goals not counted). |
#'    |away_score               |integer   |Away team score at the event (shootout goals not counted). |
#'    |event_player_1_name      |character |Name of the primary event player.                   |
#'    |event_player_1_type      |character |Role of the primary event player.                   |
#'    |event_player_1_id        |integer   |Player ID of the primary event player.              |
#'    |event_player_2_name      |character |Name of the secondary event player.                 |
#'    |event_player_2_type      |character |Role of the secondary event player.                 |
#'    |event_player_2_id        |integer   |Player ID of the secondary event player.            |
#'    |event_player_3_name      |character |Name of the tertiary event player.                  |
#'    |event_player_3_type      |character |Role of the tertiary event player.                  |
#'    |event_player_3_id        |integer   |Player ID of the tertiary event player.             |
#'    |event_goalie_name        |character |Name of the goalie involved in the event.           |
#'    |event_goalie_id          |integer   |Player ID of the goalie involved in the event.      |
#'    |penalty_severity         |character |Severity of the penalty.                            |
#'    |penalty_minutes          |integer   |Penalty minutes assessed.                           |
#'    |strength_state           |glue      |On-ice strength state (e.g. 5v5).                   |
#'    |strength_code            |character |Strength code (EV, PP, SH).                         |
#'    |strength                 |character |Strength label (Even, Power Play, Shorthanded).     |
#'    |empty_net                |logical   |Whether the event occurred with an empty net.       |
#'    |extra_attacker           |logical   |Whether an extra attacker was on the ice.           |
#'    |x                        |numeric   |Raw x coordinate of the event.                      |
#'    |y                        |numeric   |Raw y coordinate of the event.                      |
#'    |x_fixed                  |numeric   |Normalized x coordinate (home shoots right).        |
#'    |y_fixed                  |numeric   |Normalized y coordinate (home shoots right).        |
#'    |shot_distance            |numeric   |Distance from the net for shot events.              |
#'    |shot_angle               |numeric   |Angle to the net for shot events.                   |
#'    |home_skaters             |integer   |Number of home skaters on the ice.                  |
#'    |away_skaters             |integer   |Number of away skaters on the ice.                  |
#'    |home_on_1                |character |Name of home on-ice skater 1.                       |
#'    |home_on_2                |character |Name of home on-ice skater 2.                       |
#'    |home_on_3                |character |Name of home on-ice skater 3.                       |
#'    |home_on_4                |character |Name of home on-ice skater 4.                       |
#'    |home_on_5                |character |Name of home on-ice skater 5.                       |
#'    |home_on_6                |character |Name of home on-ice skater 6.                       |
#'    |home_on_7                |character |Name of home on-ice skater 7.                       |
#'    |away_on_1                |character |Name of away on-ice skater 1.                       |
#'    |away_on_2                |character |Name of away on-ice skater 2.                       |
#'    |away_on_3                |character |Name of away on-ice skater 3.                       |
#'    |away_on_4                |character |Name of away on-ice skater 4.                       |
#'    |away_on_5                |character |Name of away on-ice skater 5.                       |
#'    |away_on_6                |character |Name of away on-ice skater 6.                       |
#'    |away_on_7                |character |Name of away on-ice skater 7.                       |
#'    |home_goalie              |character |Name of the home goalie on the ice.                 |
#'    |away_goalie              |character |Name of the away goalie on the ice.                 |
#'    |num_on                   |integer   |Number of players coming on for a change.           |
#'    |players_on               |character |Names of players coming on for a change.            |
#'    |num_off                  |integer   |Number of players going off for a change.           |
#'    |players_off              |character |Names of players going off for a change.            |
#'    |game_id                  |integer   |Unique game identifier.                             |
#'    |season                   |character |Season (concluding year, YYYY).                     |
#'    |season_type              |character |Season type code (PR, R, P, A).                     |
#'    |home_abbr                |character |Home team abbreviation.                             |
#'    |away_abbr                |character |Away team abbreviation.                             |
#'    |event_idx                |integer   |Sequential event index within the game.             |
#'    |event_id                 |integer   |The row's number in the game, from 0 (the same as `event_idx`). |
#'    |source_event_id          |integer   |The league's own play id, only with `include_source_event_id = TRUE`. |
#'    |pptReplayUrl             |character |URL to the play replay, if available.               |
#'    |away_goalie_in           |integer   |Whether the away goalie is on the ice (1/0).        |
#'    |home_goalie_in           |integer   |Whether the home goalie is on the ice (1/0).        |
#'    |reason                   |character |Reason for a stoppage, where a missed shot went, or who blocked a shot (`blocked`, `teammate-blocked`). |
#'    |secondaryReason          |character |Secondary reason for a stoppage.                    |
#'    |ids_on                   |character |Player IDs coming on for a change.                  |
#'    |ids_off                  |character |Player IDs going off for a change.                  |
#'    |home_on_1_id             |integer   |Player ID of home on-ice skater 1.                  |
#'    |away_on_1_id             |integer   |Player ID of away on-ice skater 1.                  |
#'    |home_on_2_id             |integer   |Player ID of home on-ice skater 2.                  |
#'    |away_on_2_id             |integer   |Player ID of away on-ice skater 2.                  |
#'    |home_on_3_id             |integer   |Player ID of home on-ice skater 3.                  |
#'    |away_on_3_id             |integer   |Player ID of away on-ice skater 3.                  |
#'    |home_on_4_id             |integer   |Player ID of home on-ice skater 4.                  |
#'    |away_on_4_id             |integer   |Player ID of away on-ice skater 4.                  |
#'    |home_on_5_id             |integer   |Player ID of home on-ice skater 5.                  |
#'    |away_on_5_id             |integer   |Player ID of away on-ice skater 5.                  |
#'    |home_on_6_id             |integer   |Player ID of home on-ice skater 6.                  |
#'    |away_on_6_id             |integer   |Player ID of away on-ice skater 6.                  |
#'    |home_on_7_id             |integer   |Player ID of home on-ice skater 7.                  |
#'    |away_on_7_id             |integer   |Player ID of away on-ice skater 7.                  |
#'    |home_goalie_id           |integer   |Player ID of the home goalie on the ice.            |
#'    |away_goalie_id           |integer   |Player ID of the away goalie on the ice.            |
#'    |xg                       |numeric   |Expected goals value for the event.                 |
#' @keywords NHL Game PBP Play-by-Play
#' @import rvest
#' @importFrom rlang .data :=
#' @importFrom lubridate ms period_to_seconds
#' @importFrom jsonlite fromJSON
#' @importFrom dplyr mutate filter select rename bind_cols bind_rows arrange
#'   left_join group_by ungroup summarize case_when coalesce lag lead row_number
#'   across all_of
#' @importFrom tidyr unnest_wider fill pivot_wider
#' @importFrom stringr str_detect str_pad
#' @importFrom glue glue
#' @importFrom janitor clean_names
#' @export
#' @examples
#' \donttest{
#'   try(nhl_game_pbp(game_id = 2024020001, raw = TRUE))
#' }
#' @examplesIf interactive()
#' # The first parsed game downloads the xG models (about 3 MB).
#' \donttest{
#'   try(nhl_game_pbp(game_id = 2024020001))
#' }
nhl_game_pbp <- function(game_id, include_shifts = TRUE, raw = FALSE, include_source_event_id = FALSE) {
    if (raw) {
        return(.get_raw_pbp(game_id))
    }
    .get_pbp_data(game_id = game_id, include_shifts = include_shifts,
                  include_source_event_id = include_source_event_id)
}

#' @title **NHL Game Feed**
#' @description Returns a named list with play-by-play data plus game metadata
#' for a given NHL game. Uses the new NHL API at api-web.nhle.com.
#'
#' @param game_id Game unique ID (e.g. 2024020001)
#' @param include_shifts Logical; whether to integrate shift data for on-ice
#' player tracking. Default TRUE.
#' @param raw Logical; if TRUE, return the unprocessed API response as a list
#' instead of parsed/enriched data. Default FALSE.
#' @param include_source_event_id Logical; if TRUE, keep the league's own play id
#' (`eventId` in the feed) as `source_event_id` in `pbp`, right after `event_id`, which
#' counts rows. It is unique within a game and `NA` on the shift changes. A feed
#' with a missing or repeated id is an error. Default FALSE.
#' @return A named list of data frames: `pbp`, `game_info`, `rosters`. When
#' `raw = TRUE`, returns the raw JSON response as a nested list.
#'
#'    **pbp**
#'
#'    See [nhl_game_pbp()] for the full play-by-play column dictionary; the
#'    `pbp` element returns the same one-row-per-event data frame.
#'
#'    **game_info**
#'
#'    |col_name       |types     |description                          |
#'    |:--------------|:---------|:------------------------------------|
#'    |game_id        |integer   |Unique game identifier.              |
#'    |season         |integer   |Season (concluding year, YYYY).      |
#'    |game_type      |character |Game type code (PR, R, P, A).        |
#'    |game_date      |character |Game date.                           |
#'    |venue          |character |Venue name.                          |
#'    |home_team_abbr |character |Home team abbreviation.              |
#'    |away_team_abbr |character |Away team abbreviation.              |
#'    |home_score     |integer   |Final home team score.               |
#'    |away_score     |integer   |Final away team score.               |
#'    |game_state     |character |Current state of the game.           |
#'
#'    **rosters**
#'
#'    |col_name       |types     |description                          |
#'    |:--------------|:---------|:------------------------------------|
#'    |player_id      |integer   |Unique player identifier.            |
#'    |full_name      |character |Player full name.                    |
#'    |first_name     |character |Player first name.                   |
#'    |last_name      |character |Player last name.                    |
#'    |team_abbr      |character |Team abbreviation.                   |
#'    |team_id        |integer   |Unique team identifier.              |
#'    |position_code  |character |Player position code.                |
#'    |sweater_number |integer   |Jersey number.                       |
#' @keywords NHL Game Feed
#' @export
#' @examples
#' \donttest{
#'   try(nhl_game_feed(game_id = 2024020001, raw = TRUE))
#' }
#' @examplesIf interactive()
#' # The first parsed game downloads the xG models (about 3 MB).
#' \donttest{
#'   try(nhl_game_feed(game_id = 2024020001))
#' }
nhl_game_feed <- function(game_id, include_shifts = TRUE, raw = FALSE, include_source_event_id = FALSE) {
    # Fetch raw API data
    pbp_url <- paste0(
        "https://api-web.nhle.com/v1/gamecenter/",
        game_id,
        "/play-by-play"
    )
    res <- .retry_request(pbp_url)
    check_status(res)
    resp <- .resp_text(res)
    raw_data <- jsonlite::fromJSON(
        resp, simplifyVector = TRUE, flatten = TRUE
    )

    if (raw) {
        return(raw_data)
    }

    # Extract game info
    game_info <- dplyr::tibble(
        game_id = as.integer(game_id),
        season = raw_data$season %||% NA_integer_,
        game_type = .game_type_label(raw_data$gameType %||% NA_integer_),
        game_date = raw_data$gameDate %||% NA_character_,
        venue = raw_data$venue$default %||% NA_character_,
        home_team_abbr = raw_data$homeTeam$abbrev %||% NA_character_,
        away_team_abbr = raw_data$awayTeam$abbrev %||% NA_character_,
        home_score = raw_data$homeTeam$score %||% NA_integer_,
        away_score = raw_data$awayTeam$score %||% NA_integer_,
        game_state = raw_data$gameState %||% NA_character_
    )

    # Extract rosters
    rosters <- .parse_game_rosters(raw_data)

    # Build PBP
    pbp <- .build_pbp(raw_data, rosters, game_id, include_shifts, include_source_event_id)

    result <- list(
        pbp = pbp,
        game_info = game_info,
        rosters = rosters
    )

    return(result)
}


#' Fetch raw play-by-play API response without processing
#' @noRd
.get_raw_pbp <- function(game_id) {
    pbp_url <- paste0(
        "https://api-web.nhle.com/v1/gamecenter/",
        game_id,
        "/play-by-play"
    )
    res <- .retry_request(pbp_url)
    check_status(res)
    resp <- .resp_text(res)
    jsonlite::fromJSON(resp, simplifyVector = TRUE, flatten = TRUE)
}


# ---- Internal helpers ----

#' Last-observation-carried-forward fill (base R, no zoo dependency)
#' @param x A vector (numeric, integer, or character).
#' @return The vector with NAs replaced by the most recent non-NA value.
#' @noRd
.nafill_locf <- function(x) {
    if (length(x) == 0L) {
        return(x)
    }
    non_na <- !is.na(x)
    idx <- cummax(seq_along(x) * non_na)
    idx[idx == 0L] <- NA_integer_
    x[idx]
}

#' The league's play ids: whole, positive and on one play each, as sportsdataverse-py's `nhl_game_pbp()` requires
#' @noRd
.source_event_ids <- function(plays, game_id) {
    ids <- plays[["eventId"]]
    if (!is.numeric(ids) || anyNA(ids) || any(ids <= 0 | ids != trunc(ids) | ids > .Machine$integer.max)) {
        stop(glue::glue("game {game_id}: a play has no valid eventId"), call. = FALSE)
    }
    if (anyDuplicated(ids)) {
        stop(glue::glue("game {game_id}: eventId {ids[anyDuplicated(ids)]} is on two plays"), call. = FALSE)
    }
    as.integer(ids)
}

#' Build the full PBP data from raw API response
#' @noRd
.build_pbp <- function(raw, rosters, game_id, include_shifts, include_source_event_id = FALSE) {
    plays <- raw$plays
    if (is.null(plays) || length(plays) == 0) {
        message(glue::glue(
            "{Sys.time()}: No play data available for game {game_id}"
        ))
        return(dplyr::tibble())
    }
    if (include_source_event_id) {
        # before the shift changes come in and the plays are sorted
        plays$source_event_id <- .source_event_ids(plays, game_id)
    }

    # Core game metadata
    season <- as.character(raw$season %||% NA)
    home_abbr <- raw$homeTeam$abbrev %||% NA_character_
    away_abbr <- raw$awayTeam$abbrev %||% NA_character_
    home_id <- raw$homeTeam$id %||% NA_integer_
    away_id <- raw$awayTeam$id %||% NA_integer_

    # Determine season type from game_id
    game_id_str <- as.character(game_id)
    season_type_code <- as.integer(substr(game_id_str, 5, 6))
    season_type <- dplyr::case_when(
        season_type_code == 1 ~ "PR",
        season_type_code == 2 ~ "R",
        season_type_code == 3 ~ "P",
        season_type_code == 4 ~ "A",
        TRUE ~ "R"
    )

    # ----- Parse plays into a data frame -----
    pbp <- .parse_plays(
        plays,
        home_abbr,
        away_abbr,
        home_id,
        away_id,
        game_id,
        season,
        season_type
    )

    if (nrow(pbp) == 0) {
        return(dplyr::tibble())
    }

    # ----- Coordinate fixing using homeTeamDefendingSide -----
    pbp <- .fix_coordinates(pbp, raw, home_abbr, away_abbr)

    # ----- Shot distance and angle -----
    pbp <- .add_shot_metrics(pbp, home_abbr)

    # ----- Shift integration -----
    if (include_shifts && nrow(pbp) > 0) {
        pbp <- tryCatch(
            .integrate_shifts(
                pbp,
                rosters,
                game_id,
                home_abbr,
                away_abbr,
                home_id,
                away_id,
                season_type
            ),
            error = function(e) {
                message(glue::glue(
                    "{Sys.time()}: Could not integrate shifts for game {game_id}: {e$message}"
                ))
                pbp
            }
        )
    }

    # ----- Score fill for CHANGE events -----
    if ("home_score" %in% names(pbp) && nrow(pbp) > 0) {
        pbp$home_score[1] <- ifelse(
            is.na(pbp$home_score[1]),
            0L,
            pbp$home_score[1]
        )
        pbp$away_score[1] <- ifelse(
            is.na(pbp$away_score[1]),
            0L,
            pbp$away_score[1]
        )
        pbp$home_score <- .nafill_locf(pbp$home_score)
        pbp$away_score <- .nafill_locf(pbp$away_score)
    }

    # ----- Period type -----
    # season_type is a local scalar, so compute via base R
    is_regular <- season_type %in% c("R", "PR")
    is_playoff <- season_type == "P"
    pbp$period_type <- dplyr::case_when(
        pbp$period < 4 ~ "REGULAR",
        is_regular & pbp$period == 4 ~ "OVERTIME",
        is_regular & pbp$period == 5 ~ "SHOOTOUT",
        is_playoff & pbp$period > 3 ~ "OVERTIME",
        TRUE ~ "REGULAR"
    )

    # ----- Join event player names (must happen before descriptions) -----
    pbp <- .join_event_player_names(pbp, rosters)

    # ----- Event index and description -----
    pbp <- .add_descriptions(pbp, home_abbr, away_abbr)

    # Add game, season and team columns needed by xG and downstream analysis.
    # Set after shift integration so the CHANGE rows get them too.
    pbp$game_id <- as.integer(game_id)
    pbp$season <- season
    pbp$season_type <- season_type
    pbp$home_abbr <- home_abbr
    pbp$away_abbr <- away_abbr

    # Cleanup and final column order
    pbp <- .finalize_columns(pbp)

    # ----- Expected goals (xG) -----
    # Requires xgboost; the models load on first use (zzz.R)
    # Other warnings are muffled; the missing-xgboost one is let through.
    pbp <- tryCatch(
        withCallingHandlers(
            helper_nhl_calculate_xg(pbp),
            warning = function(w) {
                if (!inherits(w, "fastRhockey_no_xgboost")) {
                    invokeRestart("muffleWarning")
                }
            }
        ),
        error = function(e) {
            message(glue::glue(
                "{Sys.time()}: Could not calculate xG for game {game_id}: {conditionMessage(e)}"
            ))
            pbp$xg <- NA_real_
            pbp
        }
    )

    pbp <- make_fastRhockey_data(
        pbp,
        "NHL Game PBP from NHL.com",
        Sys.time()
    )

    return(pbp)
}


#' Parse plays array from API response into a data frame
#' @noRd
.parse_plays <- function(
    plays,
    home_abbr,
    away_abbr,
    home_id,
    away_id,
    game_id,
    season,
    season_type
) {
    # plays is a data frame from jsonlite (flattened)
    pbp <- dplyr::as_tibble(plays)

    if (nrow(pbp) == 0) {
        return(dplyr::tibble())
    }

    # Normalize event type: typeDescKey → uppercase with underscores
    pbp <- pbp %>%
        dplyr::mutate(
            event_type = toupper(gsub("-", "_", .data$typeDescKey)),
            event_type = dplyr::case_when(
                .data$event_type == "SHOT_ON_GOAL" ~ "SHOT",
                .data$event_type == "STOPPAGE" ~ "STOP",
                TRUE ~ .data$event_type
            ),
            event = dplyr::case_when(
                .data$event_type == "SHOT" ~ "Shot",
                .data$event_type == "GOAL" ~ "Goal",
                .data$event_type == "MISSED_SHOT" ~ "Missed Shot",
                .data$event_type == "BLOCKED_SHOT" ~ "Blocked Shot",
                .data$event_type == "HIT" ~ "Hit",
                .data$event_type == "FACEOFF" ~ "Faceoff",
                .data$event_type == "GIVEAWAY" ~ "Giveaway",
                .data$event_type == "TAKEAWAY" ~ "Takeaway",
                .data$event_type == "PENALTY" ~ "Penalty",
                .data$event_type == "STOP" ~ "Stoppage",
                .data$event_type == "PERIOD_START" ~ "Period Start",
                .data$event_type == "PERIOD_END" ~ "Period End",
                .data$event_type == "GAME_END" ~ "Game End",
                .data$event_type == "CHANGE" ~ "Change",
                .data$event_type == "DELAYED_PENALTY" ~ "Delayed Penalty",
                .data$event_type == "GAME_SCHEDULED" ~ "Game Scheduled",
                .data$event_type == "SHOOTOUT_COMPLETE" ~ "Shootout Complete",
                .data$event_type == "FAILED_SHOT_ATTEMPT" ~ "Failed Shot Attempt",
                TRUE ~ .data$event_type
            )
        )

    # ----- Extract time fields -----
    # timeInPeriod is like "12:34", timeRemaining similar
    pbp <- pbp %>%
        dplyr::mutate(
            period = as.integer(.data$periodDescriptor.number),
            period_time = .data$timeInPeriod %||% NA_character_,
            period_time_remaining = .data$timeRemaining %||% NA_character_
        )

    # Parse period_time to seconds
    pbp <- pbp %>%
        dplyr::mutate(
            period_seconds = .time_to_seconds(.data$period_time),
            period_seconds_remaining = .time_to_seconds(.data$period_time_remaining),
            game_seconds = .data$period_seconds + (1200L * (.data$period - 1L)),
            game_seconds_remaining = dplyr::case_when(
                .data$period <= 3 ~ (3L - .data$period) * 1200L + .data$period_seconds_remaining,
                TRUE ~ .data$period_seconds_remaining
            )
        )

    # ----- Extract coordinates -----
    if ("details.xCoord" %in% names(pbp)) {
        pbp$x <- as.numeric(pbp$`details.xCoord`)
        pbp$y <- as.numeric(pbp$`details.yCoord`)
    } else {
        pbp$x <- NA_real_
        pbp$y <- NA_real_
    }

    # ----- Score columns -----
    if ("homeTeamDefendingSide" %in% names(pbp)) {
        # Present in newer API responses
    }

    # Extract scores - handle nested or flat formats
    pbp <- .extract_scores(pbp)

    # ----- Event owner team -----
    if ("details.eventOwnerTeamId" %in% names(pbp)) {
        pbp$event_owner_team_id <- as.integer(pbp$`details.eventOwnerTeamId`)
    } else {
        pbp$event_owner_team_id <- NA_integer_
    }

    # Map event owner to abbreviations
    pbp <- pbp %>%
        dplyr::mutate(
            event_team_abbr = dplyr::case_when(
                .data$event_owner_team_id == home_id ~ home_abbr,
                .data$event_owner_team_id == away_id ~ away_abbr,
                TRUE ~ NA_character_
            ),
            event_team_type = dplyr::case_when(
                .data$event_team_abbr == home_abbr ~ "home",
                .data$event_team_abbr == away_abbr ~ "away",
                TRUE ~ NA_character_
            )
        )

    # ----- Swap blocked shot team (blocker's team, not shooter's) -----
    # The feed gives the shooter's team. The blocker is on the other team unless
    # the feed says a teammate blocked it, so only the ordinary block changes teams.
    if (!"details.reason" %in% names(pbp)) pbp$details.reason <- NA_character_
    pbp <- pbp %>%
        dplyr::mutate(
            .opponent_block = .data$event_type %in% "BLOCKED_SHOT" &
                !.data$details.reason %in% "teammate-blocked",
            event_team_abbr = dplyr::case_when(
                .data$.opponent_block & .data$event_team_abbr == home_abbr ~ away_abbr,
                .data$.opponent_block & .data$event_team_abbr == away_abbr ~ home_abbr,
                TRUE ~ .data$event_team_abbr
            ),
            event_owner_team_id = dplyr::case_when(
                .data$.opponent_block & .data$event_owner_team_id == home_id ~ away_id,
                .data$.opponent_block & .data$event_owner_team_id == away_id ~ home_id,
                TRUE ~ .data$event_owner_team_id
            ),
            event_team_type = dplyr::case_when(
                .data$event_team_abbr == home_abbr ~ "home",
                .data$event_team_abbr == away_abbr ~ "away",
                TRUE ~ NA_character_
            )
        ) %>%
        dplyr::select(-".opponent_block")

    # ----- Event players via coalesce -----
    pbp <- .extract_event_players(pbp)

    # ----- Situation code parsing -----
    pbp <- .parse_situation_code(pbp)

    # ----- Penalty info -----
    pbp <- .extract_penalty_info(pbp)

    # ----- Secondary type (shot type, penalty type) -----
    pbp <- .extract_secondary_type(pbp)

    # ----- Empty net / extra attacker -----
    pbp <- .extract_empty_net(pbp)

    # Game ID

    pbp$game_id <- as.integer(game_id)

    return(pbp)
}


#' Extract scores from plays data
#' @noRd
.extract_scores <- function(pbp) {
    # The new API has scores in details.homeScore / details.awayScore for GOAL events
    # and possibly in other fields
    if ("details.homeScore" %in% names(pbp)) {
        pbp$home_score <- as.integer(pbp$`details.homeScore`)
        pbp$away_score <- as.integer(pbp$`details.awayScore`)
    } else {
        pbp$home_score <- NA_integer_
        pbp$away_score <- NA_integer_
    }
    return(pbp)
}


#' Extract event players using coalesce pattern (adapted from hockeyR by Daniel Morse)
#' @noRd
.extract_event_players <- function(pbp) {
    # Player ID columns from the new API (details.*)
    p1_cols <- c(
        "details.scoringPlayerId",
        "details.shootingPlayerId",
        "details.hittingPlayerId",
        "details.winningPlayerId",
        "details.committedByPlayerId",
        "details.playerId"
    )

    p2_cols <- c(
        "details.assist1PlayerId",
        "details.blockingPlayerId",
        "details.goalieInNetId",
        "details.hitteePlayerId",
        "details.losingPlayerId",
        "details.drawnByPlayerId"
    )

    p3_cols <- c(
        "details.assist2PlayerId",
        "details.servedByPlayerId"
    )

    # Pad missing columns with NA
    for (col in c(p1_cols, p2_cols, p3_cols)) {
        if (!col %in% names(pbp)) {
            pbp[[col]] <- NA_integer_
        }
    }

    # Coalesce player IDs
    pbp$event_player_1_id <- .coalesce_int(pbp, p1_cols)
    pbp$event_player_2_id <- .coalesce_int(pbp, p2_cols)
    # player 2 of a goal is the first assist; the goalie beaten is player 4
    unassisted <- pbp$event_type %in% "GOAL" & is.na(pbp$`details.assist1PlayerId`)
    pbp$event_player_2_id[unassisted] <- NA_integer_
    pbp$event_player_3_id <- .coalesce_int(pbp, p3_cols)

    # Player 4 (second assist for goals) — same as assist2 when goalie is P4
    if ("details.goalieInNetId" %in% names(pbp)) {
        pbp$event_player_4_id <- as.integer(pbp$`details.goalieInNetId`)
    } else {
        pbp$event_player_4_id <- NA_integer_
    }

    # Event player types
    pbp <- pbp %>%
        dplyr::mutate(
            event_player_1_type = dplyr::case_when(
                .data$event_type == "GOAL" ~ "Scorer",
                .data$event_type %in% c("SHOT", "MISSED_SHOT") ~ "Shooter",
                .data$event_type == "HIT" ~ "Hitter",
                .data$event_type == "FACEOFF" ~ "Winner",
                .data$event_type == "PENALTY" ~ "PenaltyOn",
                .data$event_type == "BLOCKED_SHOT" ~ "Shooter",
                .data$event_type %in% c("GIVEAWAY", "TAKEAWAY") ~ "PlayerID",
                TRUE ~ NA_character_
            ),
            event_player_2_type = dplyr::case_when(
                .data$event_type == "GOAL" & !is.na(.data$event_player_2_id) ~ "Assist",
                .data$event_type %in% c("SHOT", "MISSED_SHOT") ~ "Goalie",
                .data$event_type == "HIT" ~ "Hittee",
                .data$event_type == "FACEOFF" ~ "Loser",
                .data$event_type == "PENALTY" ~ "DrewBy",
                .data$event_type == "BLOCKED_SHOT" ~ "Blocker",
                TRUE ~ NA_character_
            ),
            event_player_3_type = dplyr::case_when(
                .data$event_type == "GOAL" & !is.na(.data$event_player_3_id) ~ "Assist",
                .data$event_type == "PENALTY" &
                    !is.na(.data$event_player_3_id) ~ "ServedBy",
                TRUE ~ NA_character_
            ),
            event_player_4_type = dplyr::case_when(
                .data$event_type == "GOAL" & !is.na(.data$event_player_4_id) ~ "Goalie",
                TRUE ~ NA_character_
            )
        )

    # Determine event goalie ID
    pbp <- pbp %>%
        dplyr::mutate(
            event_goalie_id = dplyr::case_when(
                .data$event_player_2_type == "Goalie" ~ .data$event_player_2_id,
                .data$event_player_3_type == "Goalie" ~ .data$event_player_3_id,
                .data$event_player_4_type == "Goalie" ~ .data$event_player_4_id,
                TRUE ~ NA_integer_
            )
        )

    return(pbp)
}


#' Parse situationCode into skater counts
#' @noRd
.parse_situation_code <- function(pbp) {
    if ("situationCode" %in% names(pbp)) {
        sc <- as.character(pbp$situationCode)
        pbp <- pbp %>%
            dplyr::mutate(
                away_goalie_in = as.integer(substr(sc, 1, 1)),
                away_skaters = as.integer(substr(sc, 2, 2)),
                home_skaters = as.integer(substr(sc, 3, 3)),
                home_goalie_in = as.integer(substr(sc, 4, 4))
            )
    } else {
        pbp$away_goalie_in <- NA_integer_
        pbp$away_skaters <- NA_integer_
        pbp$home_skaters <- NA_integer_
        pbp$home_goalie_in <- NA_integer_
    }
    return(pbp)
}


#' Extract penalty info
#' @noRd
.extract_penalty_info <- function(pbp) {
    if ("details.typeCode" %in% names(pbp)) {
        pbp$typeCode <- pbp$`details.typeCode`
    } else {
        pbp$typeCode <- NA_character_
    }

    if ("details.duration" %in% names(pbp)) {
        pbp$penalty_minutes <- as.integer(pbp$`details.duration`)
    } else {
        pbp$penalty_minutes <- NA_integer_
    }

    pbp <- pbp %>%
        dplyr::mutate(
            penalty_severity = dplyr::case_when(
                .data$typeCode %in% c("MIN", "BEN") ~ "Minor",
                .data$typeCode == "MAJ" ~ "Major",
                .data$typeCode == "MIS" ~ "Misconduct",
                .data$typeCode == "MAT" ~ "Match",
                .data$typeCode == "GAM" ~ "Game Misconduct",
                .data$typeCode == "PS" ~ "Penalty Shot",
                TRUE ~ NA_character_
            )
        )

    return(pbp)
}


#' Extract secondary type (shot type / penalty type)
#' @noRd
.extract_secondary_type <- function(pbp) {
    if ("details.shotType" %in% names(pbp)) {
        pbp$secondary_type <- pbp$`details.shotType`
    } else {
        pbp$secondary_type <- NA_character_
    }

    # For penalties, the descKey has the penalty type
    if ("details.descKey" %in% names(pbp)) {
        pbp <- pbp %>%
            dplyr::mutate(
                secondary_type = dplyr::case_when(
                    .data$event_type == "PENALTY" ~ .data$details.descKey,
                    TRUE ~ .data$secondary_type
                )
            )
    }

    # Reason for stoppages
    if ("details.reason" %in% names(pbp)) {
        pbp$reason <- pbp$`details.reason`
    } else {
        pbp$reason <- NA_character_
    }

    if ("details.secondaryReason" %in% names(pbp)) {
        pbp$secondaryReason <- pbp$`details.secondaryReason`
    } else {
        pbp$secondaryReason <- NA_character_
    }

    return(pbp)
}


#' Extract empty net info from situation code
#' @noRd
.extract_empty_net <- function(pbp) {
    pbp <- pbp %>%
        dplyr::mutate(
            empty_net = dplyr::case_when(
                .data$event_type %in%
                    c("GOAL", "SHOT", "MISSED_SHOT") &
                    .data$event_team_type == "home" &
                    .data$away_goalie_in == 0 ~ TRUE,
                .data$event_type %in%
                    c("GOAL", "SHOT", "MISSED_SHOT") &
                    .data$event_team_type == "away" &
                    .data$home_goalie_in == 0 ~ TRUE,
                TRUE ~ FALSE
            ),
            extra_attacker = dplyr::case_when(
                .data$event_team_type == "home" & .data$home_goalie_in == 0 ~ TRUE,
                .data$event_team_type == "away" & .data$away_goalie_in == 0 ~ TRUE,
                TRUE ~ FALSE
            )
        )
    return(pbp)
}


#' Rotate the rink so the home team always shoots right
#'
#' One rotation per period, applied to every event: when the home team defends
#' the right end, `(x, y) -> (-x, -y)`; otherwise the coordinates are kept. The
#' side comes from the play's own `homeTeamDefendingSide` ("left" = home net at
#' x < 0), else the period's side from the plays that carry it, else where the
#' home (then away) team's unblocked shots cluster in that period. The previous
#' form set `x_fixed = abs(x)` for home events and `-abs(x)` for away, which
#' mirrored every attempt from the shooter's own half into the attacking zone
#' (a 159 ft shot measured at 20 ft) and flipped `y` on the sign of `x`.
#' @noRd
.fix_coordinates <- function(pbp, raw, home_abbr, away_abbr) {
    fenwick_events <- c("SHOT", "MISSED_SHOT", "GOAL")
    side <- if ("homeTeamDefendingSide" %in% names(pbp)) {
        as.character(pbp$homeTeamDefendingSide)
    } else {
        rep(NA_character_, nrow(pbp))
    }
    side[!side %in% c("left", "right")] <- NA_character_
    pbp$.side <- side
    pbp <- pbp %>%
        dplyr::group_by(.data$period) %>%
        dplyr::mutate(
            .home_med = stats::median(
                .data$x[.data$event_type %in% fenwick_events & .data$event_team_abbr == home_abbr],
                na.rm = TRUE
            ),
            .away_med = stats::median(
                .data$x[.data$event_type %in% fenwick_events & .data$event_team_abbr == away_abbr],
                na.rm = TRUE
            ),
            .period_right = mean(.data$.side[!is.na(.data$.side)] == "right")
        ) %>%
        dplyr::ungroup() %>%
        dplyr::mutate(
            .flip = dplyr::case_when(
                !is.na(.data$.side) ~ .data$.side == "right",
                !is.na(.data$.period_right) ~ .data$.period_right > 0.5,
                !is.na(.data$.home_med) ~ .data$.home_med < 0,
                !is.na(.data$.away_med) ~ .data$.away_med > 0,
                TRUE ~ FALSE
            ),
            x_fixed = dplyr::if_else(.data$.flip, -.data$x, .data$x),
            y_fixed = dplyr::if_else(.data$.flip, -.data$y, .data$y)
        ) %>%
        dplyr::select(-dplyr::all_of(c(".side", ".home_med", ".away_med", ".period_right", ".flip")))

    return(pbp)
}


#' Add shot distance and angle
#' @noRd
.add_shot_metrics <- function(pbp, home_abbr) {
    fenwick_events <- c("SHOT", "MISSED_SHOT", "GOAL", "BLOCKED_SHOT")

    # The home team shoots at x = +89, the away team at x = -89. A BLOCKED_SHOT's
    # event team is the blocker's, so it is measured to the other team's net, or to
    # the event team's own when a teammate blocked it.
    pbp <- pbp %>%
        dplyr::mutate(
            .shooter_home = dplyr::if_else(
                .data$event_type == "BLOCKED_SHOT" & !.data$reason %in% "teammate-blocked",
                .data$event_team_abbr != home_abbr,
                .data$event_team_abbr == home_abbr
            ),
            shot_distance = dplyr::case_when(
                .data$event_type %in% fenwick_events & .data$.shooter_home ~
                    round(abs(sqrt((.data$x_fixed - 89)^2 + (.data$y_fixed)^2)), 1),
                .data$event_type %in% fenwick_events & !.data$.shooter_home ~
                    round(abs(sqrt((.data$x_fixed - (-89))^2 + (.data$y_fixed)^2)), 1),
                TRUE ~ NA_real_
            ),
            shot_angle = dplyr::case_when(
                .data$event_type %in% fenwick_events & .data$.shooter_home ~
                    round(
                        abs(atan((0 - .data$y_fixed) / (89 - .data$x_fixed)) * (180 / pi)),
                        1
                    ),
                .data$event_type %in% fenwick_events & !.data$.shooter_home ~
                    round(
                        abs(atan((0 - .data$y_fixed) / (-89 - .data$x_fixed)) * (180 / pi)),
                        1
                    ),
                TRUE ~ NA_real_
            ),
            # Fix behind-the-net angles
            shot_angle = dplyr::case_when(
                .data$event_type %in%
                    fenwick_events &
                    .data$.shooter_home &
                    .data$x_fixed > 89 ~ 180 - .data$shot_angle,
                .data$event_type %in%
                    fenwick_events &
                    !.data$.shooter_home &
                    .data$x_fixed < -89 ~ 180 - .data$shot_angle,
                TRUE ~ .data$shot_angle
            )
        ) %>%
        dplyr::select(-".shooter_home")

    return(pbp)
}


#' Integrate shift data into PBP for on-ice player tracking
#' @noRd
.integrate_shifts <- function(
    pbp,
    rosters,
    game_id,
    home_abbr,
    away_abbr,
    home_id,
    away_id,
    season_type
) {
    # Fetch shifts via the still-working shifts API
    shifts_raw <- tryCatch(
        nhl_game_shifts(game_id = game_id),
        error = function(e) NULL
    )

    if (is.null(shifts_raw) || nrow(shifts_raw) == 0) {
        return(pbp)
    }

    # Convert shifts into CHANGE events with players_on / players_off / ids_on / ids_off
    # The nhl_game_shifts function already returns this format
    shifts <- shifts_raw

    # Ensure required columns
    needed_shift_cols <- c(
        "event_type",
        "event",
        "period",
        "period_time",
        "period_seconds",
        "game_seconds",
        "event_team",
        "num_on",
        "players_on",
        "ids_on",
        "num_off",
        "players_off",
        "ids_off"
    )

    missing_cols <- setdiff(needed_shift_cols, names(shifts))
    if (length(missing_cols) > 0) {
        return(pbp)
    }

    # Pad PBP with shift-specific columns if missing
    if (!"num_on" %in% names(pbp)) {
        pbp$num_on <- NA_integer_
    }
    if (!"players_on" %in% names(pbp)) {
        pbp$players_on <- NA_character_
    }
    if (!"ids_on" %in% names(pbp)) {
        pbp$ids_on <- NA_character_
    }
    if (!"num_off" %in% names(pbp)) {
        pbp$num_off <- NA_integer_
    }
    if (!"players_off" %in% names(pbp)) {
        pbp$players_off <- NA_character_
    }
    if (!"ids_off" %in% names(pbp)) {
        pbp$ids_off <- NA_character_
    }

    # Pad shifts with PBP-specific columns if missing
    pbp_only_cols <- setdiff(names(pbp), names(shifts))
    for (col in pbp_only_cols) {
        shifts[[col]] <- NA
    }

    # Ensure matching columns
    shifts <- shifts[, names(pbp), drop = FALSE]

    # Bind PBP + shifts and sort by time
    pbp_full <- dplyr::bind_rows(pbp, shifts)

    # Priority sorting (adapted from hockeyR)
    pbp_full <- pbp_full %>%
        dplyr::mutate(
            priority = dplyr::case_when(
                .data$event_type %in%
                    c(
                        "SHOT",
                        "MISSED_SHOT",
                        "BLOCKED_SHOT",
                        "HIT",
                        "GIVEAWAY",
                        "TAKEAWAY"
                    ) ~ 1L,
                .data$event_type == "GOAL" ~ 2L,
                .data$event_type == "STOP" ~ 3L,
                .data$event_type == "PENALTY" ~ 4L,
                .data$event_type == "CHANGE" ~ 5L,
                .data$event_type == "PERIOD_END" ~ 6L,
                .data$event_type == "GAME_END" ~ 7L,
                .data$event_type == "FACEOFF" ~ 8L,
                TRUE ~ 9L
            )
        ) %>%
        dplyr::arrange(.data$period, .data$game_seconds, .data$priority)

    # ----- Build on-ice player matrix -----
    pbp_full <- .build_onice_matrix(pbp_full, rosters, home_abbr, away_abbr)

    # ----- Strength states -----
    pbp_full <- .add_strength_states(pbp_full, home_abbr, away_abbr)

    # Remove priority column
    pbp_full <- pbp_full %>% dplyr::select(-"priority")

    return(pbp_full)
}


#' Build on-ice player matrix using cumsum approach
#' @noRd
.build_onice_matrix <- function(pbp, rosters, home_abbr, away_abbr) {
    # Identify home and away players from shifts
    home_roster <- rosters %>%
        dplyr::filter(.data$team_abbr == home_abbr)
    away_roster <- rosters %>%
        dplyr::filter(.data$team_abbr == away_abbr)

    # For each player, on/off is the cumsum of their listings in ids_on minus ids_off
    home_players <- unique(home_roster$player_id)
    away_players <- unique(away_roster$player_id)

    # Initialize empty matrix
    n <- nrow(pbp)

    # Ensure ids_on and ids_off are character
    pbp$ids_on <- as.character(pbp$ids_on)
    pbp$ids_off <- as.character(pbp$ids_off)
    pbp$ids_on[is.na(pbp$ids_on)] <- ""
    pbp$ids_off[is.na(pbp$ids_off)] <- ""

    # Helper to compute on-ice status for a set of players
    .compute_onice <- function(player_ids, ids_on_vec, ids_off_vec) {
        onice <- matrix(
            0L,
            nrow = length(ids_on_vec),
            ncol = length(player_ids)
        )
        colnames(onice) <- as.character(player_ids)
        for (i in seq_along(player_ids)) {
            pid <- as.character(player_ids[i])
            # Count listings, not rows: the league's chart lists some shifts twice
            # with another start or end, so one row can name a player twice.
            on_count <- stringr::str_count(ids_on_vec, stringr::fixed(pid))
            off_count <- stringr::str_count(ids_off_vec, stringr::fixed(pid))
            onice[, i] <- cumsum(on_count) - cumsum(off_count)
        }
        # Clamp to 0/1
        onice[onice < 0] <- 0L
        onice[onice > 1] <- 1L
        return(onice)
    }

    home_onice <- .compute_onice(home_players, pbp$ids_on, pbp$ids_off)
    away_onice <- .compute_onice(away_players, pbp$ids_on, pbp$ids_off)

    # Identify goalies from roster
    home_goalies <- home_roster$player_id[home_roster$position_code == "G"]
    away_goalies <- away_roster$player_id[away_roster$position_code == "G"]

    home_goalie_cols <- as.character(home_goalies)
    away_goalie_cols <- as.character(away_goalies)

    # Extract on-ice player ids per row (up to 7 skaters)
    .get_onice_players <- function(onice_mat, goalie_ids) {
        goalie_id_strs <- as.character(goalie_ids)
        skater_cols <- setdiff(colnames(onice_mat), goalie_id_strs)

        n <- nrow(onice_mat)
        # Up to 7 on-ice skaters
        on_mat <- matrix(NA_integer_, nrow = n, ncol = 7)
        goalie_vec <- rep(NA_integer_, n)

        for (row_i in seq_len(n)) {
            # Determine which players are on ice
            on_ice_all <- colnames(onice_mat)[onice_mat[row_i, ] == 1]

            # Separate goalies from skaters
            on_ice_goalies <- intersect(on_ice_all, goalie_id_strs)
            on_ice_skaters <- setdiff(on_ice_all, goalie_id_strs)

            if (length(on_ice_goalies) > 0) {
                goalie_vec[row_i] <- as.integer(on_ice_goalies[1])
            }

            k <- min(length(on_ice_skaters), 7)
            if (k > 0) {
                on_mat[row_i, seq_len(k)] <- as.integer(on_ice_skaters[seq_len(
                    k
                )])
            }
        }

        list(skaters = on_mat, goalie = goalie_vec)
    }

    home_result <- .get_onice_players(home_onice, home_goalies)
    away_result <- .get_onice_players(away_onice, away_goalies)

    # Add to PBP
    for (i in 1:7) {
        pbp[[paste0("home_on_", i, "_id")]] <- home_result$skaters[, i]
        pbp[[paste0("away_on_", i, "_id")]] <- away_result$skaters[, i]
    }
    pbp$home_goalie_id <- home_result$goalie
    pbp$away_goalie_id <- away_result$goalie

    # Join player names from roster
    for (prefix in c("home", "away")) {
        roster_ref <- if (prefix == "home") rosters else rosters

        for (i in 1:7) {
            id_col <- paste0(prefix, "_on_", i, "_id")
            name_col <- paste0(prefix, "_on_", i)
            rename_vec <- stats::setNames(c("full_name", "player_id"), c(name_col, id_col))
            pbp <- pbp %>%
                dplyr::left_join(
                    dplyr::select(roster_ref, dplyr::all_of(c("full_name", "player_id"))) %>%
                        dplyr::rename(dplyr::all_of(rename_vec)),
                    by = id_col
                )
        }

        goalie_id_col <- paste0(prefix, "_goalie_id")
        goalie_name_col <- paste0(prefix, "_goalie")
        goalie_rename <- stats::setNames(c("full_name", "player_id"), c(goalie_name_col, goalie_id_col))
        pbp <- pbp %>%
            dplyr::left_join(
                dplyr::select(roster_ref, dplyr::all_of(c("full_name", "player_id"))) %>%
                    dplyr::rename(dplyr::all_of(goalie_rename)),
                by = goalie_id_col
            )
    }

    return(pbp)
}


#' Join event player names from roster
#' @noRd
.join_event_player_names <- function(pbp, rosters) {
    roster_lookup <- rosters %>%
        dplyr::select("player_id", player_name = "full_name") %>%
        dplyr::distinct()

    for (p in c(1, 2, 3)) {
        id_col <- paste0("event_player_", p, "_id")
        name_col <- paste0("event_player_", p, "_name")
        if (id_col %in% names(pbp)) {
            ev_rename <- stats::setNames(c("player_name", "player_id"), c(name_col, id_col))
            pbp <- pbp %>%
                dplyr::left_join(
                    dplyr::rename(roster_lookup, dplyr::all_of(ev_rename)),
                    by = id_col
                )
        }
    }

    # Event goalie name
    if ("event_goalie_id" %in% names(pbp)) {
        pbp <- pbp %>%
            dplyr::left_join(
                dplyr::rename(
                    roster_lookup,
                    event_goalie_name = "player_name",
                    event_goalie_id = "player_id"
                ),
                by = "event_goalie_id"
            )
    }

    return(pbp)
}


#' Add strength state columns
#' @noRd
.add_strength_states <- function(pbp, home_abbr, away_abbr) {
    non_plays <- c(
        "PERIOD_START",
        "PERIOD_END",
        "GAME_END",
        "GAME_SCHEDULED",
        "CHANGE"
    )

    pbp <- pbp %>%
        tidyr::fill(c("home_skaters", "away_skaters"), .direction = "updown") %>%
        dplyr::mutate(
            strength_state = dplyr::case_when(
                .data$event_team_abbr == home_abbr ~ glue::glue(
                    "{.data$home_skaters}v{.data$away_skaters}"
                ),
                .data$event_team_abbr == away_abbr ~ glue::glue(
                    "{.data$away_skaters}v{.data$home_skaters}"
                ),
                TRUE ~ glue::glue("{.data$home_skaters}v{.data$away_skaters}")
            ),
            strength_code = dplyr::case_when(
                .data$home_skaters == .data$away_skaters ~ "EV",
                (.data$home_skaters < .data$away_skaters & .data$event_team_abbr == home_abbr) |
                    (.data$away_skaters < .data$home_skaters &
                        .data$event_team_abbr == away_abbr) ~ "SH",
                (.data$home_skaters < .data$away_skaters & .data$event_team_abbr == away_abbr) |
                    (.data$away_skaters < .data$home_skaters &
                        .data$event_team_abbr == home_abbr) ~ "PP"
            ),
            strength_code = ifelse(
                .data$event_type %in%
                    non_plays |
                    dplyr::lead(.data$event_type) %in% non_plays |
                    dplyr::lag(.data$event_type) %in% non_plays,
                NA_character_,
                .data$strength_code
            ),
            strength = dplyr::case_when(
                .data$strength_code == "EV" ~ "Even",
                .data$strength_code == "SH" ~ "Shorthanded",
                .data$strength_code == "PP" ~ "Power Play"
            )
        )

    return(pbp)
}


#' Where a missed shot went, from the feed's reason code ("" when it gives none)
#' @noRd
.miss_text <- function(reason) {
    text <- c(
        "wide-of-net" = "wide of net",
        "wide-left" = "wide left",
        "wide-right" = "wide right",
        "high-and-wide-left" = "high and wide left",
        "high-and-wide-right" = "high and wide right",
        "over-net" = "over net",
        "above-crossbar" = "above crossbar",
        "goalpost" = "off the goalpost",
        "hit-crossbar" = "off the crossbar",
        "hit-left-post" = "off the left post",
        "hit-right-post" = "off the right post",
        "short" = "short of net",
        "failed-bank-attempt" = "on a failed bank attempt"
    )[as.character(reason)]
    text <- ifelse(is.na(text), gsub("-", " ", reason), text)
    ifelse(is.na(text), "", paste0(" ", text))
}


#' Add event descriptions
#' @noRd
.add_descriptions <- function(pbp, home_abbr, away_abbr) {
    # Ensure columns used in descriptions exist (may be absent without shifts)
    for (col in c("players_on", "players_off", "reason")) {
        if (!col %in% names(pbp)) pbp[[col]] <- NA_character_
    }
    pbp <- pbp %>%
        dplyr::mutate(
            event_idx = dplyr::row_number() - 1L,
            event_id = .data$event_idx,
            # a few goals carry no shot type
            scored = dplyr::if_else(
                is.na(.data$secondary_type),
                as.character(.data$event_player_1_name),
                paste(.data$event_player_1_name, .data$secondary_type)
            ),
            description = dplyr::case_when(
                .data$event_type == "PERIOD_START" ~ glue::glue(
                    "Start of Period {.data$period}"
                ),
                .data$event_type == "PERIOD_END" ~ glue::glue(
                    "End of Period {.data$period}"
                ),
                .data$event_type == "GAME_END" ~ "Game End",
                .data$event_type == "FACEOFF" ~ glue::glue(
                    "{.data$event_player_1_name} faceoff won against {.data$event_player_2_name}"
                ),
                # "other-block": the feed names no blocker
                .data$event_type == "BLOCKED_SHOT" & is.na(.data$event_player_2_name) ~ glue::glue(
                    "{.data$event_player_1_name} shot blocked"
                ),
                .data$event_type == "BLOCKED_SHOT" ~ glue::glue(
                    "{.data$event_player_1_name} shot blocked by {.data$event_player_2_name}"
                ),
                .data$event_type == "CHANGE" ~ glue::glue(
                    "ON: {.data$players_on}; OFF: {.data$players_off}"
                ),
                .data$event_type == "GIVEAWAY" ~ glue::glue(
                    "Giveaway by {.data$event_player_1_name}"
                ),
                .data$event_type == "TAKEAWAY" ~ glue::glue(
                    "Takeaway by {.data$event_player_1_name}"
                ),
                .data$event_type == "HIT" ~ glue::glue(
                    "{.data$event_player_1_name} hit {.data$event_player_2_name}"
                ),
                .data$event_type == "MISSED_SHOT" ~ glue::glue(
                    "{.data$event_player_1_name} shot missed{.miss_text(.data$reason)}"
                ),
                .data$event_type == "FAILED_SHOT_ATTEMPT" ~ glue::glue(
                    "{.data$event_player_1_name} failed shot attempt"
                ),
                .data$event_type == "DELAYED_PENALTY" ~ glue::glue(
                    "Delayed penalty on {.data$event_team_abbr}"
                ),
                .data$event_type == "SHOOTOUT_COMPLETE" ~ "Shootout complete",
                .data$event_type == "PENALTY" & is.na(.data$event_player_1_name) ~ glue::glue(
                    "{.data$event_team_abbr} {.data$secondary_type}"
                ),
                .data$event_type == "PENALTY" ~ glue::glue(
                    "{.data$event_player_1_name} {.data$secondary_type}"
                ),
                .data$event_type == "SHOT" & is.na(.data$event_goalie_name) ~ glue::glue(
                    "{.data$event_player_1_name} shot on goal"
                ),
                .data$event_type == "SHOT" ~ glue::glue(
                    "{.data$event_player_1_name} shot on goal saved by {.data$event_goalie_name}"
                ),
                .data$event_type == "STOP" & !is.na(.data$reason) ~ glue::glue(
                    "Stoppage in play ({.data$reason})"
                ),
                .data$event_type == "STOP" ~ "Stoppage in play",
                .data$event_type == "GOAL" & !is.na(.data$event_player_3_id) ~ glue::glue(
                    "{.data$scored}, assists: {.data$event_player_2_name}, {.data$event_player_3_name}"
                ),
                .data$event_type == "GOAL" &
                    !is.na(.data$event_player_2_id) &
                    .data$event_player_2_type == "Assist" ~ glue::glue(
                    "{.data$scored}, assists: {.data$event_player_2_name}"
                ),
                .data$event_type == "GOAL" ~ glue::glue(
                    "{.data$scored}, unassisted"
                ),
                TRUE ~ NA_character_
            )
        ) %>%
        dplyr::select(-"scored")

    return(pbp)
}


#' Finalize column ordering
#' @noRd
.finalize_columns <- function(pbp) {
    # Define preferred column order
    preferred <- c(
        "event_type",
        "event",
        "secondary_type",
        "event_team_abbr",
        "event_team_type",
        "description",
        "period",
        "period_type",
        "period_time",
        "period_seconds",
        "period_seconds_remaining",
        "period_time_remaining",
        "game_seconds",
        "game_seconds_remaining",
        "home_score",
        "away_score",
        "event_player_1_name",
        "event_player_1_type",
        "event_player_1_id",
        "event_player_2_name",
        "event_player_2_type",
        "event_player_2_id",
        "event_player_3_name",
        "event_player_3_type",
        "event_player_3_id",
        "event_goalie_name",
        "event_goalie_id",
        "penalty_severity",
        "penalty_minutes",
        "strength_state",
        "strength_code",
        "strength",
        "empty_net",
        "extra_attacker",
        "x",
        "y",
        "x_fixed",
        "y_fixed",
        "shot_distance",
        "shot_angle",
        "home_skaters",
        "away_skaters",
        "home_on_1",
        "home_on_2",
        "home_on_3",
        "home_on_4",
        "home_on_5",
        "home_on_6",
        "home_on_7",
        "away_on_1",
        "away_on_2",
        "away_on_3",
        "away_on_4",
        "away_on_5",
        "away_on_6",
        "away_on_7",
        "home_goalie",
        "away_goalie",
        "num_on",
        "players_on",
        "num_off",
        "players_off",
        "game_id",
        "season",
        "season_type",
        "home_abbr",
        "away_abbr",
        "event_idx",
        "event_id",
        "source_event_id"
    )

    # Select available preferred columns first, then the rest
    available <- intersect(preferred, names(pbp))
    remaining <- setdiff(names(pbp), preferred)

    # Remove raw API columns that have been processed
    raw_api_cols <- grep(
        "^(details\\.|periodDescriptor\\.|typeDescKey|typeCode$|situationCode$|sortOrder$|eventId$|homeTeamDefendingSide$|timeInPeriod$|timeRemaining$|event_owner_team_id$|event_player_4)",
        remaining,
        value = TRUE
    )
    remaining <- setdiff(remaining, raw_api_cols)

    pbp <- pbp[, c(available, remaining), drop = FALSE]

    return(pbp)
}


# ---- Utility helpers ----

#' Parse game rosters from the raw API response
#' @noRd
.parse_game_rosters <- function(raw) {
    # The PBP API includes rosterSpots array
    roster_spots <- raw$rosterSpots
    if (is.null(roster_spots) || length(roster_spots) == 0) {
        return(dplyr::tibble(
            player_id = integer(),
            full_name = character(),
            first_name = character(),
            last_name = character(),
            team_abbr = character(),
            position_code = character(),
            sweater_number = integer()
        ))
    }

    roster <- dplyr::as_tibble(roster_spots)

    # Handle nested name fields
    if ("firstName.default" %in% names(roster)) {
        roster$first_name <- roster$`firstName.default`
    } else if (is.list(roster$firstName)) {
        roster$first_name <- sapply(roster$firstName, function(x) {
            x$default %||% NA_character_
        })
    } else {
        roster$first_name <- as.character(roster$firstName)
    }

    if ("lastName.default" %in% names(roster)) {
        roster$last_name <- roster$`lastName.default`
    } else if (is.list(roster$lastName)) {
        roster$last_name <- sapply(roster$lastName, function(x) {
            x$default %||% NA_character_
        })
    } else {
        roster$last_name <- as.character(roster$lastName)
    }

    # Determine which team each player is on
    home_id <- raw$homeTeam$id
    away_id <- raw$awayTeam$id
    home_abbr <- raw$homeTeam$abbrev
    away_abbr <- raw$awayTeam$abbrev

    roster <- roster %>%
        dplyr::mutate(
            player_id = as.integer(.data$playerId),
            full_name = paste(.data$first_name, .data$last_name),
            team_id = as.integer(.data$teamId),
            team_abbr = dplyr::case_when(
                .data$team_id == home_id ~ home_abbr,
                .data$team_id == away_id ~ away_abbr,
                TRUE ~ NA_character_
            ),
            position_code = as.character(.data$positionCode),
            sweater_number = as.integer(.data$sweaterNumber)
        ) %>%
        dplyr::select(
            "player_id",
            "full_name",
            "first_name",
            "last_name",
            "team_abbr",
            "team_id",
            "position_code",
            "sweater_number"
        )

    return(roster)
}


#' Convert time string "MM:SS" to seconds
#' @noRd
.time_to_seconds <- function(time_str) {
    ifelse(
        is.na(time_str) | time_str == "",
        NA_real_,
        {
            parts <- strsplit(as.character(time_str), ":")
            sapply(parts, function(p) {
                if (length(p) == 2) {
                    as.numeric(p[1]) * 60 + as.numeric(p[2])
                } else {
                    NA_real_
                }
            })
        }
    )
}


#' Coalesce multiple integer columns
#' @noRd
.coalesce_int <- function(df, col_names) {
    vals <- lapply(col_names, function(cn) as.integer(df[[cn]]))
    do.call(dplyr::coalesce, vals)
}


#' Map game type code to label
#' @noRd
.game_type_label <- function(code) {
    dplyr::case_when(
        code == 1 ~ "PR",
        code == 2 ~ "R",
        code == 3 ~ "P",
        code == 4 ~ "A",
        TRUE ~ NA_character_
    )
}


#' Get PBP data (internal worker)
#' @noRd
.get_pbp_data <- function(game_id, include_shifts = TRUE, include_source_event_id = FALSE) {
    feed <- nhl_game_feed(
        game_id = game_id,
        include_shifts = include_shifts,
        include_source_event_id = include_source_event_id
    )
    return(feed$pbp)
}
