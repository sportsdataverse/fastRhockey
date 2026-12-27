#' Calculate expected goals (xG) for play-by-play data
#'
#' @description Adds an `xg` column to a play-by-play data frame using the
#'   fastRhockey xG models (XGBoost).
#'
#'   The models current at the 1.1.0 release were retrained on 2026-11-13 on
#'   NHL PBP data from 2009-10 to 2026-27, using the same methodology as the
#'   [hockeyR](https://github.com/danmorse314/hockeyR) (Daniel Morse) xG
#'   models; a later retrain replaces them (see below). Three models are used:
#'   * **5v5 model** - Even-strength situations
#'   * **Special teams model** - Power play, short-handed, and other
#'     non-5v5 situations (adds skater count features)
#'   * **Penalty shot model** - A constant xG value for penalty shot attempts
#'
#'   The models are downloaded on the first call from the sportsdataverse-data
#'   `nhl_xg_models` release, checked against the sha256s in the release's
#'   manifest (`xg_model_meta.json`) and cached. Each session re-reads the small
#'   manifest; files that still match it are not downloaded again, and a cached
#'   copy from another training is replaced, so a retrain needs no fastRhockey
#'   update. Offline, the last manifest seen and its cached files are used.
#'
#' @param pbp A play-by-play data frame produced by
#'   [nhl_game_pbp] or [nhl_game_feed].
#'   Must contain columns needed by `helper_nhl_prepare_xg_data()`: `event_type`,
#'   `secondary_type`, `period_type`, `period`, `game_seconds`, `x`, `y`,
#'   `x_fixed`, `event_team_abbr`, `home_abbr`, `away_abbr`, `home_skaters`,
#'   `away_skaters`, `shot_distance`, `shot_angle`, `empty_net`,
#'   `strength_state`, `game_id`, `event_id`, `season`.
#'
#'   `pbp` may hold more than one game: predictions are matched back by
#'   `game_id` and `event_id`. An existing `xg` column is replaced, and
#'   [nhl_shot_quality()]'s outcome chances, which go with its own `xg`, are
#'   dropped.
#'
#' @return The original `pbp` data frame, same rows in the same order, with an
#'   `xg` column appended (replacing any existing one):
#'
#'    |col_name |types   |description                                          |
#'    |:--------|:-------|:----------------------------------------------------|
#'    |xg       |numeric |Expected-goal probability of the shot, NA for non-shot events. |
#'
#'   If `xgboost` 3.1.0 or newer is not installed, every `xg` is NA (older
#'   versions score the models wrongly, without an error) and the function raises a
#'   warning of class `fastRhockey_no_xgboost` (once per session).
#'
#' @export
#'
#' @examples
#' \dontrun{
#'   pbp <- nhl_game_pbp(2024020001, include_shifts = TRUE)
#'   pbp <- helper_nhl_calculate_xg(pbp)
#'   # View xG for shots
#'   pbp[!is.na(pbp$xg), c("event_type", "shot_distance", "shot_angle", "xg")]
#' }
helper_nhl_calculate_xg <- function(pbp) {
    # nhl_shot_quality()'s outcome chances belong to its own xg, and mark a frame it scored
    pbp[intersect(names(pbp), .shot_scores)] <- NULL
    if (!.has_xgboost()) {
        min_xgb <- .XGB_MIN
        cli::cli_warn(c(
            "Package {.pkg xgboost} {min_xgb} or newer is not installed, so {.field xg} is {.val {NA}}.",
            "i" = "Older versions score the xG models wrongly. Install it with {.code install.packages(\"xgboost\")} and restart R."
        ), class = "fastRhockey_no_xgboost", .frequency = "once",
        .frequency_id = "fastRhockey_no_xgboost")
        pbp$xg <- rep(NA_real_, nrow(pbp))
        return(pbp)
    }

    # nhl_game_pbp() output already carries xg; replace it rather than
    # letting the join make xg.x / xg.y.
    pbp$xg <- NULL

    # Load the models on first use (a valid cached copy needs no network).
    tryCatch(.load_xg_models(), error = function(e) {
        cli::cli_abort(c(
            "The xG models could not be loaded.",
            "x" = conditionMessage(e),
            "i" = "They are downloaded once from the {.val nhl_xg_models} release; check the connection, or run {.fn refresh_xg_models}."
        ), call = NULL)
    })

    # Prepare features from PBP
    model_data <- helper_nhl_prepare_xg_data(pbp)

    if (nrow(model_data) == 0) {
        pbp$xg <- rep(NA_real_, nrow(pbp))
        return(pbp)
    }

    # --- 5v5 predictions ---
    data_5v5 <- model_data %>%
        dplyr::filter(.data$strength_state == "5v5")

    if (nrow(data_5v5) > 0) {
        feats_5v5 <- data_5v5 %>%
            dplyr::select(dplyr::all_of(.xg_env$xg_feature_names_5v5)) %>%
            as.matrix()
        dmat_5v5 <- xgboost::xgb.DMatrix(data = feats_5v5)
        data_5v5$xg <- stats::predict(.xg_env$xg_model_5v5, dmat_5v5)
    } else {
        data_5v5$xg <- numeric(0)
    }

    # --- Special teams predictions ---
    data_st <- model_data %>%
        dplyr::filter(.data$strength_state != "5v5")

    if (nrow(data_st) > 0) {
        feats_st <- data_st %>%
            dplyr::select(dplyr::all_of(.xg_env$xg_feature_names_st)) %>%
            as.matrix()
        dmat_st <- xgboost::xgb.DMatrix(data = feats_st)
        data_st$xg <- stats::predict(.xg_env$xg_model_st, dmat_st)
    } else {
        data_st$xg <- numeric(0)
    }

    # Combine predictions
    xg_results <- dplyr::bind_rows(
        data_5v5 %>% dplyr::select("game_id", "event_id", "xg"),
        data_st %>% dplyr::select("game_id", "event_id", "xg")
    )

    # Join xG back to original PBP. event_id is unique only within a game,
    # so the key must include game_id or a multi-game frame multiplies rows.
    # left_join keeps the row order of pbp.
    pbp <- pbp %>%
        dplyr::left_join(xg_results, by = c("game_id", "event_id"))

    # Override penalty shot xG with constant model value
    if ("secondary_type" %in% names(pbp)) {
        penalty_shot_mask <- !is.na(pbp$secondary_type) &
            pbp$secondary_type == "Penalty Shot"
        pbp$xg[penalty_shot_mask] <- .xg_env$xg_model_ps
    }

    return(pbp)
}


#' Prepare PBP data for xG model predictions
#'
#' @description Helper function to prepare fastRhockey PBP data for expected
#'   goals (xG) calculations.
#'
#'   Adapted from the [hockeyR](https://github.com/danmorse314/hockeyR)
#'   (Daniel Morse) `helper_nhl_prepare_xg_data()` function. The feature
#'   engineering logic (lag events, era dummies, shot metrics, one-hot
#'   encoding) is identical to the hockeyR xG training pipeline so that the
#'   same xgboost models can be used for inference.
#'
#' @param x A play-by-play data frame produced by
#'   [nhl_game_pbp] or
#'   [nhl_game_feed].
#'
#' @return A tibble with model features plus identifiers
#'   (`season`, `game_id`, `event_id`, `strength_state`).
#'
#' @details
#' The function:
#' 1. Filters out shootouts, penalty shots, and shift-change events.
#' 2. Computes lag features (last event type/team, time since last, distance
#'    from last, event zones).
#' 3. Adds era dummies for the four training eras (2011-13, 2014-18,
#'    2019-21, 2022+).
#' 4. Computes tactical booleans: `rebound`, `rush`, `cross_ice_event`.
#' 5. One-hot encodes `shot_type` and `last_event_type`.
#' 6. Pads any missing model features to zero so the xgboost DMatrix
#'    dimensions match the trained models.
#'
#' @keywords internal
helper_nhl_prepare_xg_data <- function(x) {
    # Column compatibility: nhl_game_feed uses slightly different names
    # Map them to the names the hockeyR xG model expects
    if (
        !("event_team_abbr" %in% names(x)) &&
            "event_owner_team_abbr" %in% names(x)
    ) {
        x$event_team_abbr <- x$event_owner_team_abbr
    }
    if (!("home_abbr" %in% names(x)) && "home_team_abbr" %in% names(x)) {
        x$home_abbr <- x$home_team_abbr
    }
    if (!("away_abbr" %in% names(x)) && "away_team_abbr" %in% names(x)) {
        x$away_abbr <- x$away_team_abbr
    }

    # If shift data was unavailable, default skater counts to 5v5
    if (!("strength_state" %in% names(x))) x$strength_state <- "5v5"
    if (!("home_skaters" %in% names(x)))   x$home_skaters   <- 5L
    if (!("away_skaters" %in% names(x)))   x$away_skaters   <- 5L

    model_df <- x %>%
        # --- Normalize secondary_type across NHL API eras ---
        # Old API (2010-2022): Title Case ("Wrist Shot", "Snap Shot", etc.)
        # New API (2023+): lowercase abbreviated ("wrist", "snap", etc.)
        # Must match the canonical values used when training the xG models.
        dplyr::mutate(
            secondary_type = dplyr::case_when(
                is.na(.data$secondary_type) ~ NA_character_,
                tolower(.data$secondary_type) == "wrist" ~ "Wrist Shot",
                tolower(.data$secondary_type) == "wrist shot" ~ "Wrist Shot",
                tolower(.data$secondary_type) == "snap" ~ "Snap Shot",
                tolower(.data$secondary_type) == "snap shot" ~ "Snap Shot",
                tolower(.data$secondary_type) == "slap" ~ "Slap Shot",
                tolower(.data$secondary_type) == "slap shot" ~ "Slap Shot",
                tolower(.data$secondary_type) == "backhand" ~ "Backhand",
                tolower(.data$secondary_type) == "deflected" ~ "Deflected",
                tolower(.data$secondary_type) == "tip-in" ~ "Tip-In",
                tolower(.data$secondary_type) == "wrap-around" ~ "Wrap-around",
                tolower(.data$secondary_type) == "bat" ~ "Batted",
                tolower(.data$secondary_type) == "batted" ~ "Batted",
                tolower(.data$secondary_type) == "poke" ~ "Poke",
                tolower(.data$secondary_type) == "between-legs" ~ "Between Legs",
                tolower(.data$secondary_type) == "between legs" ~ "Between Legs",
                tolower(.data$secondary_type) == "cradle" ~ "Cradle",
                tolower(.data$secondary_type) == "penalty shot" ~ "Penalty Shot",
                TRUE ~ .data$secondary_type
            )
        ) %>%
        # filter out shootouts
        dplyr::filter(.data$period_type != "SHOOTOUT") %>%
        # remove penalty shots
        dplyr::filter(
            .data$secondary_type != "Penalty Shot" | is.na(.data$secondary_type)
        ) %>%
        # remove shift change events (excluded from model)
        dplyr::filter(.data$event_type != "CHANGE") %>%
        # add lag feature variables
        dplyr::group_by(.data$game_id, .data$period) %>%
        dplyr::mutate(
            last_event_type = dplyr::lag(.data$event_type),
            last_event_team = dplyr::lag(.data$event_team_abbr),
            time_since_last = .data$game_seconds - dplyr::lag(.data$game_seconds),
            last_x = dplyr::lag(.data$x),
            last_y = dplyr::lag(.data$y),
            distance_from_last = round(
                sqrt(((.data$y - .data$last_y)^2) + ((.data$x - .data$last_x)^2)),
                1
            ),
            event_zone = dplyr::case_when(
                .data$x >= -25 & .data$x <= 25 ~ "NZ",
                (.data$x_fixed < -25 & .data$event_team_abbr == .data$home_abbr) |
                    (.data$x_fixed > 25 & .data$event_team_abbr == .data$away_abbr) ~ "DZ",
                (.data$x_fixed > 25 & .data$event_team_abbr == .data$home_abbr) |
                    (.data$x_fixed < -25 & .data$event_team_abbr == .data$away_abbr) ~ "OZ"
            ),
            last_event_zone = dplyr::lag(.data$event_zone)
        ) %>%
        dplyr::ungroup() %>%
        # keep only unblocked shots (SHOT, MISSED_SHOT, GOAL)
        dplyr::filter(.data$event_type %in% c("SHOT", "MISSED_SHOT", "GOAL")) %>%
        # filter to valid last-event types (removes oddball events)
        dplyr::filter(
            .data$last_event_type %in%
                c(
                    "FACEOFF",
                    "GIVEAWAY",
                    "TAKEAWAY",
                    "BLOCKED_SHOT",
                    "HIT",
                    "MISSED_SHOT",
                    "SHOT",
                    "STOP",
                    "PENALTY",
                    "GOAL"
                )
        ) %>%
        # era dummies (must match training eras exactly)
        dplyr::mutate(
            era_2011_2013 = ifelse(
                .data$season %in% c("20102011", "20112012", "20122013"),
                1,
                0
            ),
            era_2014_2018 = ifelse(
                .data$season %in%
                    c(
                        "20132014",
                        "20142015",
                        "20152016",
                        "20162017",
                        "20172018"
                    ),
                1,
                0
            ),
            era_2019_2021 = ifelse(
                .data$season %in% c("20182019", "20192020", "20202021"),
                1,
                0
            ),
            era_2022_2024 = ifelse(
                .data$season %in% c("20212022", "20222023", "20232024"),
                1,
                0
            ),
            era_2025_on = ifelse(as.numeric(.data$season) > 20232024, 1, 0),
            # ST model features
            event_team_skaters = ifelse(
                .data$event_team_abbr == .data$home_abbr,
                .data$home_skaters,
                .data$away_skaters
            ),
            opponent_team_skaters = ifelse(
                .data$event_team_abbr == .data$home_abbr,
                .data$away_skaters,
                .data$home_skaters
            ),
            total_skaters_on = .data$event_team_skaters + .data$opponent_team_skaters,
            event_team_advantage = .data$event_team_skaters - .data$opponent_team_skaters,
            # 5v5 model features
            rebound = ifelse(
                .data$last_event_type %in%
                    c("SHOT", "MISSED_SHOT", "GOAL") &
                    .data$time_since_last <= 2,
                1,
                0
            ),
            rush = ifelse(
                .data$last_event_zone %in% c("NZ", "DZ") & .data$time_since_last <= 4,
                1,
                0
            ),
            cross_ice_event = ifelse(
                .data$last_event_zone == "OZ" &
                    ((.data$last_y > 3 & .data$y < -3) | (.data$last_y < -3 & .data$y > 3)) &
                    .data$time_since_last <= 2,
                1,
                0
            ),
            # fix missing empty net vars
            empty_net = ifelse(
                is.na(.data$empty_net) | .data$empty_net == FALSE,
                FALSE,
                TRUE
            ),
            shot_type = .data$secondary_type,
            goal = ifelse(.data$event_type == "GOAL", 1, 0)
        ) %>%
        dplyr::select(
            "season",
            "game_id",
            "event_id",
            "strength_state",
            "shot_distance",
            "shot_angle",
            "empty_net",
            "last_event_type",
            "last_event_team",
            "time_since_last",
            "last_x",
            "last_y",
            "distance_from_last",
            "event_zone",
            "last_event_zone",
            "era_2011_2013",
            "era_2014_2018",
            "era_2019_2021",
            "era_2022_2024",
            "era_2025_on",
            "event_team_skaters",
            "opponent_team_skaters",
            "total_skaters_on",
            "event_team_advantage",
            "rebound",
            "rush",
            "cross_ice_event",
            "shot_type",
            "goal"
        ) %>%
        # one-hot encode categorical variables
        dplyr::mutate(type_value = 1L, last_value = 1L) %>%
        tidyr::pivot_wider(
            names_from = "shot_type",
            values_from = "type_value",
            values_fill = 0L,
            values_fn = max
        ) %>%
        tidyr::pivot_wider(
            names_from = "last_event_type",
            values_from = "last_value",
            values_fill = 0L,
            values_fn = max,
            names_prefix = "last_"
        ) %>%
        janitor::clean_names() %>%
        dplyr::select(
            -dplyr::all_of(c(
                "last_event_team",
                "event_zone",
                "last_event_zone",
                "event_team_skaters",
                "opponent_team_skaters"
            ))
        )

    # Drop NA column created from missing shot_type values
    if ("na" %in% names(model_df)) {
        model_df <- dplyr::select(model_df, -dplyr::all_of("na"))
    }

    # Pad any missing features to zero (ensures DMatrix dimensions match)
    missing_feats <- dplyr::tibble(
        feature = .xg_env$xg_feature_names_5v5
    ) %>%
        dplyr::filter(!(.data$feature %in% names(model_df))) %>%
        dplyr::mutate(val = 0L) %>%
        tidyr::pivot_wider(names_from = "feature", values_from = "val")

    if (length(missing_feats) > 0L) {
        model_df <- dplyr::bind_cols(model_df, missing_feats)
    }

    return(model_df)
}
