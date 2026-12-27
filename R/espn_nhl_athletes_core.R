# espn_nhl_athletes_core.R
# ESPN NHL: core-v2 athlete-detail wrappers (Tier 4)
# Endpoints: player_core, player_statistics, player_statisticslog,
#            player_eventlog, player_contracts, player_awards,
#            player_records, player_seasons (404 for NHL), player_injuries,
#            player_vs_player (404), player_notes (404), athletes_index
#
# All use the core_v2 host:
#   https://sports.core.api.espn.com/v2/sports/hockey/leagues/{league}/athletes/...
#
# Live verification notes (2026-06-08, athlete_id="4024820" Patrik Laine,
#                          athlete_id="3114" Sidney Crosby):
#   player_core          -> OK  (1-row tibble with position/team/jersey etc.)
#   player_statistics    -> OK  (wide 1-row tibble, ~70+ stat columns flattened)
#   player_statisticslog -> OK  (game-log substitute; N rows per season-entry)
#   player_eventlog      -> OK  (1 row per event; events nested JSON, need
#                                simplifyVector=FALSE + manual flatten)
#   player_contracts     -> count=0 for NHL (returns empty)
#   player_awards        -> OK for players with awards (Crosby: 16 entries);
#                           empty (count=0) for players without
#   player_records       -> count=0 for NHL (returns empty)
#   player_seasons       -> HTTP 404 for NHL (returns empty)
#   player_injuries      -> seasoned route seasons/{s}/athletes/{id}/injuries
#                           (2026-12-04: 1 record for 5291946 in 2027; the
#                           unseasoned athletes/{id}/injuries answers 404)
#   player_vs_player     -> HTTP 404 for NHL (returns empty)
#   player_notes         -> HTTP 404 for NHL (returns empty)
#   athletes_index       -> OK  (paginated; active=TRUE returns 1197 athletes)


# ===========================================================================
# 1. Player Core
# ===========================================================================

#' Internal: ESPN hockey player core (athlete detail, league-generic, core-v2)
#' @noRd
.espn_hockey_player_core <- function(league = "nhl", athlete_id, ...) {
  .args <- .capture_args()

  result <- data.frame()

  tryCatch(
    expr = .fastRhockey_with_warnings(.espn_fn(league, "player_core"), {
      .espn_check_id(athlete_id)
      path <- paste0("athletes/", athlete_id)
      raw  <- .espn_hockey_request("core_v2", path = path, league = league,
                                   simplifyVector = TRUE, ...)

      .ref_of <- function(x) {
        if (is.list(x) && !is.null(x[["$ref"]])) as.character(x[["$ref"]])
        else NA_character_
      }
      .scalar <- function(x, na = NA_character_) {
        if (is.null(x) || length(x) == 0) na else as.character(x[[1]])
      }

      # birthPlace is a list; extract city/country
      bp <- raw$birthPlace %||% list()
      bc <- raw$birthCountry %||% list()

      row <- list(
        athlete_id        = as.character(raw$id              %||% as.character(athlete_id)),
        uid               = as.character(raw$uid             %||% NA_character_),
        guid              = as.character(raw$guid            %||% NA_character_),
        type              = as.character(raw$type            %||% NA_character_),
        first_name        = as.character(raw$firstName       %||% NA_character_),
        last_name         = as.character(raw$lastName        %||% NA_character_),
        full_name         = as.character(raw$fullName        %||% NA_character_),
        display_name      = as.character(raw$displayName     %||% NA_character_),
        short_name        = as.character(raw$shortName       %||% NA_character_),
        weight            = as.numeric( raw$weight           %||% NA_real_),
        display_weight    = as.character(raw$displayWeight   %||% NA_character_),
        height            = as.numeric( raw$height           %||% NA_real_),
        display_height    = as.character(raw$displayHeight   %||% NA_character_),
        age               = as.integer( raw$age              %||% NA_integer_),
        date_of_birth     = as.character(raw$dateOfBirth     %||% NA_character_),
        debut_year        = as.integer( raw$debutYear        %||% NA_integer_),
        birth_city        = as.character(bp$city             %||% NA_character_),
        birth_country     = as.character(bc$abbreviation     %||% bc[["$ref"]] %||% NA_character_),
        slug              = as.character(raw$slug            %||% NA_character_),
        jersey            = as.character(raw$jersey          %||% NA_character_),
        hand              = as.character((raw$hand$abbreviation %||% raw$hand$type) %||% NA_character_),
        active            = as.logical( raw$active           %||% NA),
        position_ref      = .ref_of(raw$position),
        team_ref          = .ref_of(raw$team),
        statistics_ref    = .ref_of(raw$statistics),
        contracts_ref     = .ref_of(raw$contracts),
        statisticslog_ref = .ref_of(raw$statisticslog),
        athlete_ref       = as.character(raw[["$ref"]]       %||% NA_character_)
      )

      result <- as.data.frame(row, stringsAsFactors = FALSE) %>%
        janitor::clean_names() %>%
        make_fastRhockey_data(
          paste0(toupper(league), " Player Core data from ESPN core-v2"),
          Sys.time()
        )
    }),
    error = function(e) {
      .report_api_error(e,
        hint = "Invalid arguments or no ESPN {league} player core data for athlete {athlete_id} available!",
        args = .args)
    },
    finally = {}
  )
  return(result)
}

#' @name espn_nhl_player_core
NULL
#' @title **Get ESPN NHL Player Core (core-v2)**
#' @rdname espn_nhl_player_core
#' @author Saiem Gilani
#' @param athlete_id ESPN athlete identifier (character or numeric).
#' @param ... Reserved for forward compatibility.
#' @return A one-row `fastRhockey_data` tibble with athlete metadata:
#'
#'    |col_name           |types     |description                                           |
#'    |:------------------|:---------|:-----------------------------------------------------|
#'    |athlete_id         |character |ESPN athlete id (echoed from arg).                    |
#'    |uid                |character |Athlete uid string.                                   |
#'    |guid               |character |Athlete global unique identifier.                     |
#'    |type               |character |Sport type (e.g. "hockey").                           |
#'    |first_name         |character |First name.                                           |
#'    |last_name          |character |Last name.                                            |
#'    |full_name          |character |Full display name.                                    |
#'    |display_name       |character |Display name.                                         |
#'    |short_name         |character |Short name (e.g. "P. Laine").                         |
#'    |weight             |numeric   |Weight in pounds.                                     |
#'    |display_weight     |character |Formatted weight string.                              |
#'    |height             |numeric   |Height in inches.                                     |
#'    |display_height     |character |Formatted height string.                              |
#'    |age                |integer   |Current age.                                          |
#'    |date_of_birth      |character |Date of birth (ISO 8601).                             |
#'    |debut_year         |integer   |Year of NHL debut.                                    |
#'    |birth_city         |character |Birth city.                                           |
#'    |birth_country      |character |Birth country abbreviation.                           |
#'    |slug               |character |URL slug.                                             |
#'    |jersey             |character |Jersey number.                                        |
#'    |hand               |character |Handedness (e.g. "L" or "R").                         |
#'    |active             |logical   |Whether athlete is currently active.                  |
#'    |position_ref       |character |`$ref` URL for the position object.                   |
#'    |team_ref           |character |`$ref` URL for the current team object.               |
#'    |statistics_ref     |character |`$ref` URL for career statistics.                     |
#'    |contracts_ref      |character |`$ref` URL for contracts.                             |
#'    |statisticslog_ref  |character |`$ref` URL for the statistics log.                    |
#'    |athlete_ref        |character |`$ref` URL for this athlete object.                   |
#'
#' @importFrom janitor clean_names
#' @export
#' @concept ESPN NHL Functions
#' @seealso [family_espn_nhl] lists every function in this family.
#' @examples
#' \donttest{
#'   try(espn_nhl_player_core(athlete_id = "4024820"))
#' }
espn_nhl_player_core <- function(athlete_id, ...) {
  .espn_hockey_player_core(league = "nhl", athlete_id = athlete_id, ...)
}


# ===========================================================================
# 2. Player Statistics (career / aggregate)
# ===========================================================================

#' Internal: ESPN hockey player statistics (league-generic, core-v2)
#' @noRd
.espn_hockey_player_statistics <- function(league = "nhl", athlete_id, ...) {
  .args <- .capture_args()

  result <- data.frame()

  tryCatch(
    expr = .fastRhockey_with_warnings(.espn_fn(league, "player_statistics"), {
      .espn_check_id(athlete_id)
      path <- paste0("athletes/", athlete_id, "/statistics")
      raw  <- .espn_hockey_request("core_v2", path = path, league = league,
                                   simplifyVector = TRUE, ...)

      splits <- raw$splits %||% list()
      cats   <- splits$categories

      if (is.null(cats) || (is.data.frame(cats) && nrow(cats) == 0)) {
        cli::cli_alert_warning(
          "No statistics categories found for athlete {athlete_id}."
        )
        return(result)
      }

      # Flatten all categories$stats into a single wide row
      wide <- list(
        athlete_id       = as.character(athlete_id),
        split_id         = as.character(splits$id          %||% NA_character_),
        split_name       = as.character(splits$name        %||% NA_character_),
        split_type       = as.character(splits$type        %||% NA_character_),
        split_abbr       = as.character(splits$abbreviation %||% NA_character_)
      )

      for (i in seq_len(nrow(cats))) {
        stats_df <- cats$stats[[i]]
        if (!is.data.frame(stats_df) || nrow(stats_df) == 0) next
        for (j in seq_len(nrow(stats_df))) {
          col_name <- janitor::make_clean_names(stats_df$name[j] %||% paste0("stat_", j))
          wide[[col_name]] <- stats_df$value[j] %||% NA_real_
        }
      }

      result <- as.data.frame(wide, stringsAsFactors = FALSE) %>%
        janitor::clean_names() %>%
        make_fastRhockey_data(
          paste0(toupper(league), " Player Statistics data from ESPN core-v2"),
          Sys.time()
        )
    }),
    error = function(e) {
      .report_api_error(e,
        hint = "Invalid arguments or no ESPN {league} player statistics for athlete {athlete_id} available!",
        args = .args)
    },
    finally = {}
  )
  return(result)
}

#' @name espn_nhl_player_statistics
NULL
#' @title **Get ESPN NHL Player Statistics (core-v2)**
#' @rdname espn_nhl_player_statistics
#' @author Saiem Gilani
#' @param athlete_id ESPN athlete identifier (character or numeric).
#' @param ... Reserved for forward compatibility.
#' @return A one-row `fastRhockey_data` tibble with career aggregate statistics.
#'   Columns vary by player type (skater vs goalie). Core columns include:
#'
#'    |col_name        |types     |description                                           |
#'    |:---------------|:---------|:-----------------------------------------------------|
#'    |athlete_id      |character |ESPN athlete id (echoed from arg).                    |
#'    |split_id        |character |Split identifier (e.g. "0" for all splits).           |
#'    |split_name      |character |Split name (e.g. "All Splits").                       |
#'    |split_type      |character |Split type (e.g. "total").                            |
#'    |split_abbr      |character |Split abbreviation (e.g. "TOTAL").                    |
#'    |goals           |numeric   |Career goals (skaters) or goals-against (goalies).    |
#'    |assists         |numeric   |Career assists (skaters).                             |
#'    |points          |numeric   |Career points.                                        |
#'    |games_played    |numeric   |Career games played.                                  |
#'    |...             |numeric   |Additional stat columns flattened from all categories.|
#'
#' @importFrom janitor clean_names make_clean_names
#' @export
#' @concept ESPN NHL Functions
#' @seealso [family_espn_nhl] lists every function in this family.
#' @examples
#' \donttest{
#'   try(espn_nhl_player_statistics(athlete_id = "4024820"))
#' }
espn_nhl_player_statistics <- function(athlete_id, ...) {
  .espn_hockey_player_statistics(league = "nhl", athlete_id = athlete_id, ...)
}


# ===========================================================================
# 3. Player Statisticslog (NHL gamelog substitute)
# ===========================================================================

#' Internal: ESPN hockey player statisticslog (league-generic, core-v2)
#' @noRd
.espn_hockey_player_statisticslog <- function(league = "nhl", athlete_id, ...) {
  .args <- .capture_args()

  result <- data.frame()

  tryCatch(
    expr = .fastRhockey_with_warnings(.espn_fn(league, "player_statisticslog"), {
      .espn_check_id(athlete_id)
      path <- paste0("athletes/", athlete_id, "/statisticslog")
      raw  <- .espn_hockey_request("core_v2", path = path, league = league,
                                   simplifyVector = TRUE, ...)

      entries <- raw$entries

      if (is.null(entries) || (is.data.frame(entries) && nrow(entries) == 0)) {
        cli::cli_alert_warning(
          "No statisticslog entries found for athlete {athlete_id}."
        )
        return(result)
      }

      # entries is a data.frame with cols:
      #   season    -> data.frame with one col "$ref" (all season refs)
      #   statistics -> list of per-entry data.frames
      # entries$season[i, "$ref"] gives row i's season ref.
      # entries$statistics[[i]] gives a data.frame with cols: type, statistics, team
      #   where statistics and team are both data.frames with a "$ref" column.
      rows <- vector("list", nrow(entries))
      for (i in seq_len(nrow(entries))) {
        season_ref  <- as.character(entries$season[i, "$ref"] %||% NA_character_)
        season_year <- sub(".*/seasons/([0-9]+).*", "\\1", season_ref %||% "")
        season_year <- if (nzchar(season_year)) as.integer(season_year) else NA_integer_

        stats_list <- entries$statistics[[i]]
        # stats_list: data.frame with cols type, statistics(df), team(df)
        total_stats_ref <- NA_character_
        team_stats_ref  <- NA_character_
        team_ref        <- NA_character_
        if (is.data.frame(stats_list) && nrow(stats_list) > 0) {
          for (j in seq_len(nrow(stats_list))) {
            row_type <- as.character(stats_list$type[j] %||% "")
            # statistics col is a data.frame with "$ref" column
            stat_ref <- if (is.data.frame(stats_list$statistics) &&
                            "$ref" %in% names(stats_list$statistics)) {
              as.character(stats_list$statistics[j, "$ref"] %||% NA_character_)
            } else NA_character_
            if (identical(row_type, "total")) {
              total_stats_ref <- stat_ref
            } else if (identical(row_type, "team")) {
              team_stats_ref <- stat_ref
              if (is.data.frame(stats_list$team) &&
                  "$ref" %in% names(stats_list$team)) {
                team_ref <- as.character(stats_list$team[j, "$ref"] %||% NA_character_)
              }
            }
          }
        }

        rows[[i]] <- data.frame(
          athlete_id       = as.character(athlete_id),
          season           = season_year,
          season_ref       = season_ref,
          total_stats_ref  = total_stats_ref,
          team_stats_ref   = team_stats_ref,
          team_ref         = team_ref,
          stringsAsFactors = FALSE
        )
      }

      tbl <- do.call(rbind, rows)

      result <- tbl %>%
        janitor::clean_names() %>%
        make_fastRhockey_data(
          paste0(toupper(league), " Player Statisticslog data from ESPN core-v2"),
          Sys.time()
        )
    }),
    error = function(e) {
      .report_api_error(e,
        hint = "Invalid arguments or no ESPN {league} player statisticslog for athlete {athlete_id} available!",
        args = .args)
    },
    finally = {}
  )
  return(result)
}

#' @name espn_nhl_player_statisticslog
NULL
#' @title **Get ESPN NHL Player Statistics Log (core-v2)**
#' @rdname espn_nhl_player_statisticslog
#' @author Saiem Gilani
#' @param athlete_id ESPN athlete identifier (character or numeric).
#' @param ... Reserved for forward compatibility.
#' @return A `fastRhockey_data` tibble with one row per season-entry.
#'   This endpoint is the NHL game-log substitute (web-v3 gamelog 404s for NHL).
#'   Each row carries `$ref` URLs to follow for per-season totals and team splits.
#'
#'    |col_name          |types     |description                                          |
#'    |:-----------------|:---------|:----------------------------------------------------|
#'    |athlete_id        |character |ESPN athlete id (echoed from arg).                   |
#'    |season            |integer   |Season year parsed from the season `$ref`.           |
#'    |season_ref        |character |`$ref` URL for the season object.                    |
#'    |total_stats_ref   |character |`$ref` URL for season totals statistics.             |
#'    |team_stats_ref    |character |`$ref` URL for team-level statistics.                |
#'    |team_ref          |character |`$ref` URL for the team object.                      |
#'
#' @importFrom janitor clean_names
#' @export
#' @concept ESPN NHL Functions
#' @seealso [family_espn_nhl] lists every function in this family.
#' @examples
#' \donttest{
#'   try(espn_nhl_player_statisticslog(athlete_id = "4024820"))
#' }
espn_nhl_player_statisticslog <- function(athlete_id, ...) {
  .espn_hockey_player_statisticslog(league = "nhl", athlete_id = athlete_id, ...)
}


# ===========================================================================
# 4. Player Eventlog
# ===========================================================================

#' Internal: ESPN hockey player eventlog (league-generic, core-v2)
#' @noRd
.espn_hockey_player_eventlog <- function(league = "nhl", athlete_id, ...) {
  .args <- .capture_args()

  result <- data.frame()

  tryCatch(
    expr = .fastRhockey_with_warnings(.espn_fn(league, "player_eventlog"), {
      .espn_check_id(athlete_id)
      path <- paste0("athletes/", athlete_id, "/eventlog")
      # Must use simplifyVector=FALSE because events is a nested {count, items:[]}
      # structure, not a flat array.
      raw  <- .espn_hockey_request("core_v2", path = path, league = league,
                                   simplifyVector = FALSE, ...)

      events_obj <- raw$events %||% list()
      items      <- events_obj$items %||% list()

      if (length(items) == 0) {
        cli::cli_alert_warning(
          "No eventlog items found for athlete {athlete_id}."
        )
        return(result)
      }

      rows <- lapply(items, function(ev) {
        event_ref       <- ev$event[["$ref"]]       %||% NA_character_
        competition_ref <- ev$competition[["$ref"]] %||% NA_character_
        statistics_ref  <- ev$statistics[["$ref"]]  %||% NA_character_
        event_id <- .espn_ref_id(event_ref)
        data.frame(
          athlete_id      = as.character(athlete_id),
          event_id        = as.character(event_id),
          team_id         = as.character(ev$teamId   %||% NA_character_),
          played          = as.logical( ev$played    %||% NA),
          event_ref       = as.character(event_ref),
          competition_ref = as.character(competition_ref),
          statistics_ref  = as.character(statistics_ref),
          stringsAsFactors = FALSE
        )
      })

      tbl <- do.call(rbind, rows)
      tbl$count      <- as.integer(events_obj$count      %||% NA_integer_)
      tbl$page_count <- as.integer(events_obj$pageCount  %||% NA_integer_)

      result <- tbl %>%
        janitor::clean_names() %>%
        make_fastRhockey_data(
          paste0(toupper(league), " Player Eventlog data from ESPN core-v2"),
          Sys.time()
        )
    }),
    error = function(e) {
      .report_api_error(e,
        hint = "Invalid arguments or no ESPN {league} player eventlog for athlete {athlete_id} available!",
        args = .args)
    },
    finally = {}
  )
  return(result)
}

#' @name espn_nhl_player_eventlog
NULL
#' @title **Get ESPN NHL Player Event Log (core-v2)**
#' @rdname espn_nhl_player_eventlog
#' @author Saiem Gilani
#' @param athlete_id ESPN athlete identifier (character or numeric).
#' @param ... Reserved for forward compatibility.
#' @return A `fastRhockey_data` tibble with one row per event (game) in the
#'   current season. Use `statistics_ref` to retrieve per-game statistics.
#'
#'    |col_name         |types     |description                                           |
#'    |:----------------|:---------|:-----------------------------------------------------|
#'    |athlete_id       |character |ESPN athlete id (echoed from arg).                    |
#'    |event_id         |character |ESPN event (game) id.                                 |
#'    |team_id          |character |Team id the athlete played for in this event.         |
#'    |played           |logical   |Whether the athlete played in the event.              |
#'    |event_ref        |character |`$ref` URL for the event object.                      |
#'    |competition_ref  |character |`$ref` URL for the competition object.                |
#'    |statistics_ref   |character |`$ref` URL for per-game athlete statistics.           |
#'    |count            |integer   |Total event count for this athlete.                   |
#'    |page_count       |integer   |Total page count for this endpoint.                   |
#'
#' @importFrom janitor clean_names
#' @export
#' @concept ESPN NHL Functions
#' @seealso [family_espn_nhl] lists every function in this family.
#' @examples
#' \donttest{
#'   try(espn_nhl_player_eventlog(athlete_id = "4024820"))
#' }
espn_nhl_player_eventlog <- function(athlete_id, ...) {
  .espn_hockey_player_eventlog(league = "nhl", athlete_id = athlete_id, ...)
}


# ===========================================================================
# 5. Player Contracts
# ===========================================================================

#' Internal: ESPN hockey player contracts (league-generic, core-v2)
#' @noRd
.espn_hockey_player_contracts <- function(league = "nhl", athlete_id, ...) {
  .args <- .capture_args()

  result <- data.frame()

  tryCatch(
    expr = .fastRhockey_with_warnings(.espn_fn(league, "player_contracts"), {
      .espn_check_id(athlete_id)
      path <- paste0("athletes/", athlete_id, "/contracts")
      raw  <- .espn_hockey_request("core_v2", path = path, league = league,
                                   simplifyVector = TRUE, ...)

      count <- as.integer(raw$count %||% 0L)
      if (count == 0L) {
        cli::cli_alert_warning(
          paste0(
            "espn_nhl_player_contracts(): No contract data served by ESPN ",
            "core-v2 for athlete {athlete_id} in the NHL. ",
            "The endpoint responds with count=0 for all queried NHL players ",
            "(the endpoint exists, but ESPN leaves it empty)."
          )
        )
        return(result)
      }

      items <- raw$items
      tbl <- .espn_core_collection(items, id_col = "contract_id")
      tbl$athlete_id  <- as.character(athlete_id)
      tbl$count       <- count
      tbl$page_count  <- as.integer(raw$pageCount %||% NA_integer_)

      result <- tbl %>%
        janitor::clean_names() %>%
        make_fastRhockey_data(
          paste0(toupper(league), " Player Contracts data from ESPN core-v2"),
          Sys.time()
        )
    }),
    error = function(e) {
      .report_api_error(e,
        hint = "Invalid arguments or no ESPN {league} player contracts for athlete {athlete_id} available!",
        args = .args)
    },
    finally = {}
  )
  return(result)
}

#' @name espn_nhl_player_contracts
NULL
#' @title **Get ESPN NHL Player Contracts (core-v2)**
#' @rdname espn_nhl_player_contracts
#' @author Saiem Gilani
#' @param athlete_id ESPN athlete identifier (character or numeric).
#' @param ... Reserved for forward compatibility.
#' @return A `fastRhockey_data` tibble with one row per contract, or an empty
#'   data frame if no contract data is served. As of 2026-06-08, ESPN core-v2
#'   returns `count=0` for all queried NHL players
#'   (the endpoint exists, but ESPN leaves it empty).
#'
#'    |col_name     |types     |description                                           |
#'    |:------------|:---------|:-----------------------------------------------------|
#'    |ref          |character |`$ref` URL for the contract object.                   |
#'    |contract_id  |character |Contract id parsed from the `$ref` URL.               |
#'    |athlete_id   |character |ESPN athlete id (echoed from arg).                    |
#'    |count        |integer   |Total contract count (0 in practice for NHL).         |
#'    |page_count   |integer   |Total page count.                                     |
#'
#' @importFrom janitor clean_names
#' @export
#' @concept ESPN NHL Functions
#' @seealso [family_espn_nhl] lists every function in this family.
#' @examples
#' \donttest{
#'   try(espn_nhl_player_contracts(athlete_id = "4024820"))
#' }
espn_nhl_player_contracts <- function(athlete_id, ...) {
  .espn_hockey_player_contracts(league = "nhl", athlete_id = athlete_id, ...)
}


# ===========================================================================
# 6. Player Awards
# ===========================================================================

#' Internal: ESPN hockey player awards (league-generic, core-v2)
#' @noRd
.espn_hockey_player_awards <- function(league = "nhl", athlete_id, ...) {
  .args <- .capture_args()

  result <- data.frame()

  tryCatch(
    expr = .fastRhockey_with_warnings(.espn_fn(league, "player_awards"), {
      .espn_check_id(athlete_id)
      path <- paste0("athletes/", athlete_id, "/awards")
      raw  <- .espn_hockey_request("core_v2", path = path, league = league,
                                   simplifyVector = TRUE, ...)

      count <- as.integer(raw$count %||% 0L)
      if (count == 0L) {
        cli::cli_alert_warning(
          "No award data found for athlete {athlete_id}."
        )
        return(result)
      }

      items <- raw$items
      tbl   <- .espn_core_collection(items, id_col = "award_id")
      tbl$athlete_id  <- as.character(athlete_id)
      tbl$count       <- count
      tbl$page_count  <- as.integer(raw$pageCount %||% NA_integer_)

      result <- tbl %>%
        janitor::clean_names() %>%
        make_fastRhockey_data(
          paste0(toupper(league), " Player Awards data from ESPN core-v2"),
          Sys.time()
        )
    }),
    error = function(e) {
      .report_api_error(e,
        hint = "Invalid arguments or no ESPN {league} player awards for athlete {athlete_id} available!",
        args = .args)
    },
    finally = {}
  )
  return(result)
}

#' @name espn_nhl_player_awards
NULL
#' @title **Get ESPN NHL Player Awards (core-v2)**
#' @rdname espn_nhl_player_awards
#' @author Saiem Gilani
#' @param athlete_id ESPN athlete identifier (character or numeric).
#' @eval .follow_links_rd("award")
#' @param ... Reserved for forward compatibility.
#' @return A `fastRhockey_data` tibble with one row per award, or an empty
#'   data frame if the athlete has no award entries. Each `$ref` follows to
#'   a season-award object (e.g. Hart Trophy, Conn Smythe, etc.).
#'
#'    |col_name    |types     |description                                           |
#'    |:-----------|:---------|:-----------------------------------------------------|
#'    |ref         |character |`$ref` URL for the award object.                      |
#'    |award_id    |character |Award id parsed from the `$ref` URL.                  |
#'    |athlete_id  |character |ESPN athlete id (echoed from arg).                    |
#'    |count       |integer   |Total award count.                                    |
#'    |page_count  |integer   |Total page count.                                     |
#'
#' @importFrom janitor clean_names
#' @export
#' @concept ESPN NHL Functions
#' @seealso [family_espn_nhl] lists every function in this family.
#' @examples
#' \donttest{
#'   try(espn_nhl_player_awards(athlete_id = "3114"))
#' }
espn_nhl_player_awards <- function(athlete_id, follow_links = FALSE, ...) {
  tbl <- .espn_hockey_player_awards(league = "nhl", athlete_id = athlete_id, ...)
  .espn_follow_links(tbl, follow_links, "espn_nhl_player_awards", ...)
}


# ===========================================================================
# 7. Player Records
# ===========================================================================

#' Internal: ESPN hockey player records (league-generic, core-v2)
#' @noRd
.espn_hockey_player_records <- function(league = "nhl", athlete_id, ...) {
  .args <- .capture_args()

  result <- data.frame()

  tryCatch(
    expr = .fastRhockey_with_warnings(.espn_fn(league, "player_records"), {
      .espn_check_id(athlete_id)
      path <- paste0("athletes/", athlete_id, "/records")
      raw  <- .espn_hockey_request("core_v2", path = path, league = league,
                                   simplifyVector = TRUE, ...)

      count <- as.integer(raw$count %||% 0L)
      if (count == 0L) {
        cli::cli_alert_warning(
          paste0(
            "espn_nhl_player_records(): No record data served by ESPN core-v2 ",
            "for athlete {athlete_id}. The endpoint responds with count=0 for ",
            "all queried NHL players ",
            "(the endpoint exists, but ESPN leaves it empty)."
          )
        )
        return(result)
      }

      items <- raw$items
      tbl   <- .espn_core_collection(items, id_col = "record_id")
      tbl$athlete_id  <- as.character(athlete_id)
      tbl$count       <- count
      tbl$page_count  <- as.integer(raw$pageCount %||% NA_integer_)

      result <- tbl %>%
        janitor::clean_names() %>%
        make_fastRhockey_data(
          paste0(toupper(league), " Player Records data from ESPN core-v2"),
          Sys.time()
        )
    }),
    error = function(e) {
      .report_api_error(e,
        hint = "Invalid arguments or no ESPN {league} player records for athlete {athlete_id} available!",
        args = .args)
    },
    finally = {}
  )
  return(result)
}

#' @name espn_nhl_player_records
NULL
#' @title **Get ESPN NHL Player Records (core-v2)**
#' @rdname espn_nhl_player_records
#' @author Saiem Gilani
#' @param athlete_id ESPN athlete identifier (character or numeric).
#' @param ... Reserved for forward compatibility.
#' @return A `fastRhockey_data` tibble with one row per record, or an empty
#'   data frame if no records are served. As of 2026-06-08, ESPN core-v2
#'   returns `count=0` for all queried NHL players
#'   (the endpoint exists, but ESPN leaves it empty).
#'
#'    |col_name    |types     |description                                           |
#'    |:-----------|:---------|:-----------------------------------------------------|
#'    |ref         |character |`$ref` URL for the record object.                     |
#'    |record_id   |character |Record id parsed from the `$ref` URL.                 |
#'    |athlete_id  |character |ESPN athlete id (echoed from arg).                    |
#'    |count       |integer   |Total record count (0 in practice for NHL).           |
#'    |page_count  |integer   |Total page count.                                     |
#'
#' @importFrom janitor clean_names
#' @export
#' @concept ESPN NHL Functions
#' @seealso [family_espn_nhl] lists every function in this family.
#' @examples
#' \donttest{
#'   try(espn_nhl_player_records(athlete_id = "4024820"))
#' }
espn_nhl_player_records <- function(athlete_id, ...) {
  .espn_hockey_player_records(league = "nhl", athlete_id = athlete_id, ...)
}


# ===========================================================================
# 8. Player Seasons
# ===========================================================================

#' Internal: ESPN hockey player seasons (league-generic, core-v2)
#' @noRd
.espn_hockey_player_seasons <- function(league = "nhl", athlete_id, ...) {
  .args <- .capture_args()

  result <- data.frame()

  tryCatch(
    expr = .fastRhockey_with_warnings(.espn_fn(league, "player_seasons"), {
      .espn_check_id(athlete_id)
      path <- paste0("athletes/", athlete_id, "/seasons")
      raw  <- .espn_hockey_request("core_v2", path = path, league = league,
                                   simplifyVector = TRUE, ...)

      cli::cli_alert_warning(
        paste0(
          "espn_nhl_player_seasons(): ESPN core-v2 athletes/{{id}}/seasons ",
          "returns HTTP 404 for all queried NHL players ",
          "(ESPN does not serve this endpoint)."
        )
      )
      return(result)
    }),
    error = function(e) {
      cli::cli_alert_warning(
        paste0(
          .espn_fn(league, "player_seasons"), "(): ESPN core-v2 athletes/{{id}}/seasons ",
          "is not available for the requested athlete (ESPN answers 404 for most NHL athletes)."
        )
      )
      cli::cli_alert_warning("Error: {conditionMessage(e)}")
    },
    finally = {}
  )
  return(result)
}

#' @name espn_nhl_player_seasons
NULL
#' @title **Get ESPN NHL Player Seasons (core-v2)**
#' @rdname espn_nhl_player_seasons
#' @author Saiem Gilani
#' @param athlete_id ESPN athlete identifier (character or numeric).
#' @param ... Reserved for forward compatibility.
#' @return An empty `data.frame()`. As of 2026-06-08, ESPN core-v2
#'   `athletes/{{id}}/seasons` returns HTTP 404 for all queried NHL players
#'   (ESPN does not serve this endpoint).
#'   For season-level data use `espn_nhl_player_statisticslog()`.
#'
#' @importFrom janitor clean_names
#' @export
#' @concept ESPN NHL Functions
#' @seealso [family_espn_nhl] lists every function in this family.
#' @examples
#' \donttest{
#'   try(espn_nhl_player_seasons(athlete_id = "4024820"))
#' }
espn_nhl_player_seasons <- function(athlete_id, ...) {
  .espn_hockey_player_seasons(league = "nhl", athlete_id = athlete_id, ...)
}


# ===========================================================================
# 9. Player Injuries
# ===========================================================================

#' Internal: ESPN hockey player injuries (league-generic, core-v2)
#'
#' ESPN keeps an athlete's injury reports under the season:
#' `seasons/{season}/athletes/{id}/injuries`. The unseasoned
#' `athletes/{id}/injuries` answers 404 (checked 2026-12-04, NHL and both
#' college leagues). The seasoned route is a paginated core-v2 list; its
#' items are full injury objects for the NHL (an item that is only a `$ref`
#' is followed). It lists the report(s) ESPN currently carries for the
#' athlete, normally just the latest one, not every report of the season.
#' An athlete with none, or an id ESPN does not know, answers `count = 0`.
#' Only ESPN's current season lists reports: a past season answers
#' `count = 0` for athletes who were injured in it (checked 2026-12-04), and
#' so do `seasons/20262027` and `seasons/27`, hence the 4-digit check.
#' `season = NULL` resolves to ESPN's own current season (see
#' `.espn_hockey_current_season()`).
#' @noRd
.espn_hockey_player_injuries <- function(league = "nhl", athlete_id,
                                         season = NULL, ...) {
  .args <- .capture_args()

  result <- data.frame()

  tryCatch(
    expr = .fastRhockey_with_warnings(.espn_fn(league, "player_injuries"), {
      .espn_check_id(athlete_id)
      if (is.null(season)) {
        season <- .espn_hockey_current_season(league, ...)
        .args$season <- season
      }
      if (length(season) != 1L || is.na(season) ||
          !grepl("^[0-9]{4}$", as.character(season))) {
        cli::cli_abort(
          "{.arg season} is ESPN's season end year, e.g. 2027 for 2026-27, not {.val {season}}.",
          call = NULL
        )
      }
      path <- paste0("seasons/", season, "/athletes/", athlete_id, "/injuries")
      raw  <- .espn_hockey_request("core_v2", path = path,
                                   query  = list(limit = 1000L),
                                   league = league,
                                   simplifyVector = FALSE, ...)

      items <- raw[["items"]] %||% list()
      if (length(items) == 0L) {
        cli::cli_alert_warning(
          "No injury records for athlete {athlete_id} in the {season} season."
        )
        return(result)
      }

      .chr <- function(x) {
        if (is.null(x) || length(x) == 0L) NA_character_ else as.character(x[[1]])
      }
      .ref <- function(x) if (is.list(x)) .chr(x[["$ref"]]) else NA_character_
      # An item that is only {"$ref": ...} carries no fields: read the record.
      .full <- function(it) {
        ref <- it[["$ref"]]
        if (!is.null(ref) && length(setdiff(names(it), "$ref")) == 0L) {
          # One failed follow keeps the bare row instead of losing every row.
          tryCatch(
            .espn_follow_ref(ref, simplifyVector = FALSE, ...) %||% it,
            error = function(e) {
              cli::cli_alert_warning("Could not read injury {.url {ref}}: {conditionMessage(e)}")
              it
            }
          )
        } else {
          it
        }
      }

      rows <- lapply(items, function(it) {
        it  <- .full(it)
        ty  <- it[["type"]]    %||% list()
        src <- it[["source"]]  %||% list()
        det <- it[["details"]] %||% list()
        fs  <- det[["fantasyStatus"]] %||% list()
        team_ref <- .ref(it[["team"]])
        data.frame(
          injury_id                           = .chr(it[["id"]]),
          athlete_id                          = as.character(athlete_id),
          season                              = as.integer(season),
          status                              = .chr(it[["status"]]),
          date                                = .chr(it[["date"]]),
          short_comment                       = .chr(it[["shortComment"]]),
          long_comment                        = .chr(it[["longComment"]]),
          type_id                             = .chr(ty[["id"]]),
          type_name                           = .chr(ty[["name"]]),
          type_description                    = .chr(ty[["description"]]),
          type_abbreviation                   = .chr(ty[["abbreviation"]]),
          details_type                        = .chr(det[["type"]]),
          details_location                    = .chr(det[["location"]]),
          details_detail                      = .chr(det[["detail"]]),
          details_side                        = .chr(det[["side"]]),
          details_return_date                 = .chr(det[["returnDate"]]),
          details_fantasy_status_description  = .chr(fs[["description"]]),
          details_fantasy_status_abbreviation = .chr(fs[["abbreviation"]]),
          source_id                           = .chr(src[["id"]]),
          source_description                  = .chr(src[["description"]]),
          source_state                        = .chr(src[["state"]]),
          team_id                             = if (is.na(team_ref)) NA_character_ else .espn_ref_id(team_ref),
          injury_ref                          = .chr(it[["$ref"]]),
          athlete_ref                         = .ref(it[["athlete"]]),
          team_ref                            = team_ref,
          stringsAsFactors = FALSE
        )
      })

      tbl <- do.call(rbind, rows)
      tbl$count      <- as.integer(raw[["count"]]     %||% NA_integer_)
      tbl$page_count <- as.integer(raw[["pageCount"]] %||% NA_integer_)

      result <- tbl %>%
        janitor::clean_names() %>%
        make_fastRhockey_data(
          paste0(toupper(league), " Player Injuries data from ESPN core-v2"),
          Sys.time()
        )
    }),
    error = function(e) {
      .report_api_error(e,
        hint = "Invalid arguments or no ESPN {league} player injuries for athlete {athlete_id} in season {season} available!",
        args = .args)
    },
    finally = {}
  )
  return(result)
}

#' @name espn_nhl_player_injuries
NULL
#' @title **Get ESPN NHL Player Injuries (core-v2)**
#' @rdname espn_nhl_player_injuries
#' @author Saiem Gilani
#' @description The injury report(s) ESPN currently lists for one athlete
#'   under one season, from core-v2
#'   `seasons/{season}/athletes/{athlete_id}/injuries`. ESPN keeps no
#'   per-season injury history there: the list normally holds only the
#'   athlete's latest report, and an older report drops off it once a new
#'   one is filed. For a history, snapshot `espn_nhl_injuries()` (site-v2,
#'   the current league-wide list) over time.
#' @param athlete_id ESPN athlete identifier (character or numeric).
#' @param season Season end year, four digits (e.g. `2027` for 2026-27, not
#'   `20262027`). Only ESPN's current season lists reports: a past season
#'   answers with none, even for athletes injured in it. `NULL` (the default)
#'   uses ESPN's current season, read from core-v2 `leagues/nhl/season`
#'   (ESPN starts a season in September, before `most_recent_nhl_season()`
#'   rolls over in October) once a day per R session; if that request fails it
#'   says so and uses `most_recent_nhl_season()`. In a loop over athletes,
#'   pass `season` explicitly.
#' @param ... Reserved for forward compatibility.
#' @return A `fastRhockey_data` tibble with one row per injury report ESPN
#'   lists (normally one), or an empty `data.frame()` if it lists none for
#'   the athlete under that season. A past season always comes back empty.
#'   ESPN also answers an athlete id it does
#'   not know with an empty list (HTTP 200, `count` 0), so an empty result
#'   does not show that the athlete exists. A field ESPN leaves out of a
#'   report is `NA`.
#'
#'    |col_name                            |types     |description                                                   |
#'    |:-----------------------------------|:---------|:-------------------------------------------------------------|
#'    |injury_id                           |character |ESPN id of the injury report.                                 |
#'    |athlete_id                          |character |ESPN athlete id (echoed from arg).                            |
#'    |season                              |integer   |Season end year requested (resolved when `season = NULL`).   |
#'    |status                              |character |Injury status (e.g. "Day-To-Day").                            |
#'    |date                                |character |Date and time of the report, ISO 8601 UTC.                    |
#'    |short_comment                       |character |Short note on the injury.                                     |
#'    |long_comment                        |character |Longer note on the injury.                                    |
#'    |type_id                             |character |Injury status type id.                                        |
#'    |type_name                           |character |Status type name (e.g. "INJURY_STATUS_DAYTODAY").             |
#'    |type_description                    |character |Status type description (e.g. "day-to-day").                  |
#'    |type_abbreviation                   |character |Status type abbreviation (e.g. "DD").                         |
#'    |details_type                        |character |Body part or kind of injury (e.g. "Illness").                 |
#'    |details_location                    |character |Body region of the injury.                                    |
#'    |details_detail                      |character |Further detail on the injury.                                 |
#'    |details_side                        |character |Side of the body injured.                                     |
#'    |details_return_date                 |character |Expected return date (YYYY-MM-DD).                            |
#'    |details_fantasy_status_description  |character |Fantasy-game status (e.g. "Day-To-Day").                      |
#'    |details_fantasy_status_abbreviation |character |Fantasy-game status abbreviation.                             |
#'    |source_id                           |character |ESPN id of the report's source.                               |
#'    |source_description                  |character |Source description (e.g. "basic/manual").                     |
#'    |source_state                        |character |Source state (e.g. "basic").                                  |
#'    |team_id                             |character |ESPN team id parsed from `team_ref`.                          |
#'    |injury_ref                          |character |`$ref` URL of the injury report.                              |
#'    |athlete_ref                         |character |`$ref` URL of the athlete in that season.                     |
#'    |team_ref                            |character |`$ref` URL of the athlete's team in that season.              |
#'    |count                               |integer   |Total reports in the collection.                              |
#'    |page_count                          |integer   |Total pages in the collection.                                |
#'
#' @importFrom janitor clean_names
#' @export
#' @concept ESPN NHL Functions
#' @seealso [family_espn_nhl] lists every function in this family.
#' @examples
#' \donttest{
#'   try(espn_nhl_player_injuries(athlete_id = "5291946"))
#' }
espn_nhl_player_injuries <- function(athlete_id, season = NULL, ...) {
  .espn_hockey_player_injuries(league = "nhl", athlete_id = athlete_id,
                               season = season, ...)
}


# ===========================================================================
# 10. Player vs Player
# ===========================================================================

#' Internal: ESPN hockey player vs player (league-generic, core-v2)
#' @noRd
.espn_hockey_player_vs_player <- function(league = "nhl", athlete_id,
                                          opponent_id, ..., .id_arg = "opponent_id") {
  .args <- .capture_args()

  result <- data.frame()

  tryCatch(
    expr = .fastRhockey_with_warnings(.espn_fn(league, "player_vs_player"), {
      .espn_check_id(athlete_id)
      .espn_check_id(opponent_id, arg = .id_arg)
      path <- paste0("athletes/", athlete_id, "/vsathlete/", opponent_id)
      raw  <- .espn_hockey_request("core_v2", path = path, league = league,
                                   simplifyVector = TRUE, ...)

      cli::cli_alert_warning(
        paste0(
          "espn_nhl_player_vs_player(): ESPN core-v2 athletes/{{id}}/vsathlete/{{opp}} ",
          "returns HTTP 404 for all queried NHL player pairs ",
          "(ESPN does not serve this endpoint)."
        )
      )
      return(result)
    }),
    error = function(e) {
      cli::cli_alert_warning(
        paste0(
          .espn_fn(league, "player_vs_player"), "(): ESPN core-v2 athletes/{{id}}/vsathlete/{{opp}} ",
          "is not available for the requested athlete pair (ESPN answers 404 for most NHL pairs)."
        )
      )
      cli::cli_alert_warning("Error: {conditionMessage(e)}")
    },
    finally = {}
  )
  return(result)
}

#' @name espn_nhl_player_vs_player
NULL
#' @title **Get ESPN NHL Player vs Player (core-v2)**
#' @rdname espn_nhl_player_vs_player
#' @author Saiem Gilani
#' @param athlete_id ESPN athlete identifier (character or numeric).
#' @param opponent_id ESPN opponent athlete identifier (character or numeric).
#' @param ... Reserved for forward compatibility.
#' @return An empty `data.frame()`. As of 2026-06-08, ESPN core-v2
#'   `athletes/{id}/vsathlete/{opp_id}` returns HTTP 404 for all queried NHL
#'   player pairs (ESPN does not serve this endpoint).
#'
#' @importFrom janitor clean_names
#' @export
#' @concept ESPN NHL Functions
#' @seealso [family_espn_nhl] lists every function in this family.
#' @examples
#' \donttest{
#'   try(espn_nhl_player_vs_player(athlete_id = "4024820", opponent_id = "3114"))
#' }
espn_nhl_player_vs_player <- function(athlete_id, opponent_id, ...) {
  .espn_hockey_player_vs_player(league = "nhl", athlete_id = athlete_id,
                                 opponent_id = opponent_id, ...)
}


# ===========================================================================
# 11. Player Notes
# ===========================================================================

#' Internal: ESPN hockey player notes (league-generic, core-v2)
#' @noRd
.espn_hockey_player_notes <- function(league = "nhl", athlete_id, ...) {
  .args <- .capture_args()

  result <- data.frame()

  tryCatch(
    expr = .fastRhockey_with_warnings(.espn_fn(league, "player_notes"), {
      .espn_check_id(athlete_id)
      path <- paste0("athletes/", athlete_id, "/notes")
      raw  <- .espn_hockey_request("core_v2", path = path, league = league,
                                   simplifyVector = TRUE, ...)

      cli::cli_alert_warning(
        paste0(
          "espn_nhl_player_notes(): ESPN core-v2 athletes/{{id}}/notes ",
          "returns HTTP 404 for all queried NHL players ",
          "(ESPN does not serve this endpoint)."
        )
      )
      return(result)
    }),
    error = function(e) {
      cli::cli_alert_warning(
        paste0(
          .espn_fn(league, "player_notes"), "(): ESPN core-v2 athletes/{{id}}/notes ",
          "is not available for the requested athlete (ESPN answers 404 for most NHL athletes)."
        )
      )
      cli::cli_alert_warning("Error: {conditionMessage(e)}")
    },
    finally = {}
  )
  return(result)
}

#' @name espn_nhl_player_notes
NULL
#' @title **Get ESPN NHL Player Notes (core-v2)**
#' @rdname espn_nhl_player_notes
#' @author Saiem Gilani
#' @param athlete_id ESPN athlete identifier (character or numeric).
#' @param ... Reserved for forward compatibility.
#' @return An empty `data.frame()`. As of 2026-06-08, ESPN core-v2
#'   `athletes/{{id}}/notes` returns HTTP 404 for all queried NHL players
#'   (ESPN does not serve this endpoint).
#'
#' @importFrom janitor clean_names
#' @export
#' @concept ESPN NHL Functions
#' @seealso [family_espn_nhl] lists every function in this family.
#' @examples
#' \donttest{
#'   try(espn_nhl_player_notes(athlete_id = "4024820"))
#' }
espn_nhl_player_notes <- function(athlete_id, ...) {
  .espn_hockey_player_notes(league = "nhl", athlete_id = athlete_id, ...)
}


# ===========================================================================
# 12. Athletes Index (paginated)
# ===========================================================================

#' Internal: ESPN hockey athletes index (league-generic, core-v2)
#' @noRd
.espn_hockey_athletes_index <- function(league = "nhl",
                                        active = TRUE,
                                        limit  = 100,
                                        page   = 1,
                                        ...) {
  .args <- .capture_args()

  result <- data.frame()

  tryCatch(
    expr = .fastRhockey_with_warnings(.espn_fn(league, "athletes_index"), {
      path  <- "athletes"
      query <- list(
        active = if (isTRUE(active)) "true" else if (isFALSE(active)) "false" else NULL,
        limit  = limit,
        page   = page
      )
      raw <- .espn_hockey_request("core_v2", path = path,
                                  query  = query,
                                  league = league,
                                  simplifyVector = TRUE, ...)

      items <- raw$items

      if (is.null(items) || (is.data.frame(items) && nrow(items) == 0) ||
          (is.list(items) && length(items) == 0)) {
        cli::cli_alert_warning(
          "No athletes found for the requested parameters."
        )
        return(result)
      }

      tbl <- .espn_core_collection(items, id_col = "athlete_id")
      tbl$athlete_id  <- as.character(tbl$athlete_id)
      tbl$active      <- active
      tbl$page        <- as.integer(page)
      tbl$count       <- as.integer(raw$count      %||% NA_integer_)
      tbl$page_count  <- as.integer(raw$pageCount  %||% NA_integer_)

      result <- tbl %>%
        janitor::clean_names() %>%
        make_fastRhockey_data(
          paste0(toupper(league), " Athletes Index data from ESPN core-v2"),
          Sys.time()
        )
    }),
    error = function(e) {
      .report_api_error(e,
        hint = "Invalid arguments or no ESPN {league} athletes index data available!",
        args = .args)
    },
    finally = {}
  )
  return(result)
}

#' @name espn_nhl_athletes_index
NULL
#' @title **Get ESPN NHL Athletes Index (core-v2)**
#' @rdname espn_nhl_athletes_index
#' @author Saiem Gilani
#' @param active Filter by active status. `TRUE` (default) = active players only;
#'   `FALSE` = inactive only; `NULL` = no filter.
#' @param limit Number of athletes per page (default `100`; max ~200).
#' @param page Page number (default `1`). Use `page_count` from the result
#'   to determine the total number of pages.
#' @eval .follow_links_rd("athlete")
#' @param ... Reserved for forward compatibility.
#' @return A `fastRhockey_data` tibble with one row per athlete in the requested
#'   page. Surface `count` and `page_count` to manage pagination.
#'
#'    |col_name    |types     |description                                           |
#'    |:-----------|:---------|:-----------------------------------------------------|
#'    |ref         |character |`$ref` URL for the athlete object.                    |
#'    |athlete_id  |character |ESPN athlete id parsed from the `$ref` URL.           |
#'    |active      |logical   |The `active` filter value echoed from arg.            |
#'    |page        |integer   |The `page` value echoed from arg.                     |
#'    |count       |integer   |Total athlete count matching the filter.              |
#'    |page_count  |integer   |Total number of pages.                                |
#'
#' @importFrom janitor clean_names
#' @export
#' @concept ESPN NHL Functions
#' @seealso [family_espn_nhl] lists every function in this family.
#' @examples
#' \donttest{
#'   try(espn_nhl_athletes_index(active = TRUE, limit = 10, page = 1))
#' }
espn_nhl_athletes_index <- function(active = TRUE,
                                     limit  = 100,
                                     page   = 1,
                                     follow_links = FALSE,
                                     ...) {
  tbl <- .espn_hockey_athletes_index(league = "nhl",
                                      active = active,
                                      limit  = limit,
                                      page   = page,
                                      ...)
  .espn_follow_links(tbl, follow_links, "espn_nhl_athletes_index", ...)
}
