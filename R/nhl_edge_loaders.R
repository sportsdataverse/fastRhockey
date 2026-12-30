# NHL EDGE tracking by season, and the pregame snapshots of goalies and injuries.
# One release tag each, read through `.nhl_release_loader()`.

#' **Load NHL EDGE skater tracking by season from the SportsDataverse data repo**
#'
#' @description Loads the `nhl_edge_skater_season` release: each skater's NHL EDGE
#'   tracking for a season, with top skating speed, speed bursts, distance skated, shot
#'   speed, shots by location and zone time, and the league's percentiles for them.
#'   Percentiles are among forwards or among defensemen. Regular season (`game_type` 2)
#'   and playoffs (3) are separate rows, so filter on `game_type` before adding or
#'   ranking. `current_team_abbrev` is the skater's club today, not the club of that
#'   season.
#' @param seasons A vector of 4-digit season-ending years (2022 onward: EDGE data starts
#'   in 2021-22), or `TRUE` for every published season.
#' @param ... Not used; kept so the signature matches the other `load_*`
#'   functions. The database write always appends.
#' @param dbConnection A `DBIConnection` object, as returned by [DBI::dbConnect()]
#' @param tablename The name of the data table within the database
#' @return A `fastRhockey_data` tibble, one row per skater, season and game type:
#'
#'    |col_name                         |types     |description |
#'    |:--------------------------------|:---------|:-----------|
#'    |season                           |integer   |Season's end year (2024 for 2023-24). |
#'    |game_type                        |integer   |2 for the regular season, 3 for the playoffs. |
#'    |player_id                        |integer   |NHL player id of the skater. |
#'    |player_name                      |character |Player's first and last name. |
#'    |current_team_abbrev              |character |The player's current or last club as EDGE lists it today, not the season's club. |
#'    |position                         |character |Skater's position: C, L, R or D. |
#'    |shoots                           |character |Hand the skater shoots with, L or R. |
#'    |games_played                     |integer   |Games played, over every club the player was with that season. |
#'    |assists                          |integer   |Assists by the skater. |
#'    |points                           |integer   |Points: goals plus assists. |
#'    |top_speed                        |double    |Top skating speed in km/h. |
#'    |top_speed_percentile             |double    |EDGE percentile of top_speed among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |speed_bursts_18                  |integer   |Skating bursts from 18 to 20 mph. |
#'    |speed_bursts_18_percentile       |double    |EDGE percentile of speed_bursts_18 among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |speed_bursts_20                  |integer   |Skating bursts from 20 to 22 mph. |
#'    |speed_bursts_20_percentile       |double    |EDGE percentile of speed_bursts_20 among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |speed_bursts_22                  |integer   |Skating bursts over 22 mph. |
#'    |speed_bursts_22_percentile       |double    |EDGE percentile of speed_bursts_22 among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |distance_km                      |double    |Kilometers skated. |
#'    |distance_km_percentile           |double    |EDGE percentile of distance_km among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |distance_km_per_60               |double    |Kilometers skated per 60 minutes. |
#'    |distance_km_per_60_percentile    |double    |EDGE percentile of distance_km_per_60 among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |distance_km_es                   |double    |Kilometers skated at even strength. |
#'    |distance_km_per_60_es            |double    |Kilometers skated per 60 minutes at even strength. |
#'    |distance_km_pp                   |double    |Kilometers skated on the power play. |
#'    |distance_km_per_60_pp            |double    |Kilometers skated per 60 minutes on the power play. |
#'    |distance_km_pk                   |double    |Kilometers skated on the penalty kill. |
#'    |distance_km_per_60_pk            |double    |Kilometers skated per 60 minutes on the penalty kill. |
#'    |distance_km_max_game             |double    |Most kilometers skated in one game. |
#'    |distance_km_max_game_percentile  |double    |EDGE percentile of distance_km_max_game among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |distance_km_max_period           |double    |Most kilometers skated in one period. |
#'    |distance_km_max_period_percentile|double    |EDGE percentile of distance_km_max_period among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |top_shot_speed                   |double    |Hardest shot in km/h. |
#'    |top_shot_speed_percentile        |double    |EDGE percentile of top_shot_speed among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |avg_shot_speed                   |double    |Average shot speed in km/h. |
#'    |avg_shot_speed_percentile        |double    |EDGE percentile of avg_shot_speed among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |shots_70_to_80_mph               |integer   |Shot attempts at 70 to 80 mph. |
#'    |shots_70_to_80_mph_percentile    |double    |EDGE percentile of shots_70_to_80_mph among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |shots_80_to_90_mph               |integer   |Shot attempts at 80 to 90 mph. |
#'    |shots_80_to_90_mph_percentile    |double    |EDGE percentile of shots_80_to_90_mph among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |shots_90_to_100_mph              |integer   |Shot attempts at 90 to 100 mph. |
#'    |shots_90_to_100_mph_percentile   |double    |EDGE percentile of shots_90_to_100_mph among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |shots_over_100_mph               |integer   |Shot attempts over 100 mph. |
#'    |shots_over_100_mph_percentile    |double    |EDGE percentile of shots_over_100_mph among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |oz_time_pct                      |double    |Share of time with the puck in the offensive zone, 0 to 1. |
#'    |oz_time_pct_percentile           |double    |EDGE percentile of oz_time_pct among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |nz_time_pct                      |double    |Share of time with the puck in the neutral zone, 0 to 1. |
#'    |nz_time_pct_percentile           |double    |EDGE percentile of nz_time_pct among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |dz_time_pct                      |double    |Share of time with the puck in the defensive zone, 0 to 1. |
#'    |dz_time_pct_percentile           |double    |EDGE percentile of dz_time_pct among the season's forwards or defensemen, whichever the skater is, 0 to 1; a lower value gets a higher percentile. |
#'    |oz_time_pct_es                   |double    |Share of time with the puck in the offensive zone at even strength, 0 to 1. |
#'    |nz_time_pct_es                   |double    |Share of time with the puck in the neutral zone at even strength, 0 to 1. |
#'    |dz_time_pct_es                   |double    |Share of time with the puck in the defensive zone at even strength, 0 to 1. |
#'    |oz_time_pct_pp                   |double    |Share of time with the puck in the offensive zone on the power play, 0 to 1. |
#'    |nz_time_pct_pp                   |double    |Share of time with the puck in the neutral zone on the power play, 0 to 1. |
#'    |dz_time_pct_pp                   |double    |Share of time with the puck in the defensive zone on the power play, 0 to 1. |
#'    |oz_time_pct_pk                   |double    |Share of time with the puck in the offensive zone on the penalty kill, 0 to 1. |
#'    |nz_time_pct_pk                   |double    |Share of time with the puck in the neutral zone on the penalty kill, 0 to 1. |
#'    |dz_time_pct_pk                   |double    |Share of time with the puck in the defensive zone on the penalty kill, 0 to 1. |
#'    |oz_start_pct                     |double    |Share of the skater's zone starts that were in the offensive zone, 0 to 1. |
#'    |oz_start_pct_percentile          |double    |EDGE percentile of oz_start_pct among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |nz_start_pct                     |double    |Share of the skater's zone starts that were in the neutral zone, 0 to 1. |
#'    |nz_start_pct_percentile          |double    |EDGE percentile of nz_start_pct among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |dz_start_pct                     |double    |Share of the skater's zone starts that were in the defensive zone, 0 to 1. |
#'    |dz_start_pct_percentile          |double    |EDGE percentile of dz_start_pct among the season's forwards or defensemen, whichever the skater is, 0 to 1; a lower value gets a higher percentile. |
#'    |sog                              |integer   |Shots on goal in the season's games of that type. |
#'    |sog_percentile                   |double    |EDGE percentile of sog among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |goals                            |integer   |Goals scored in the season's games of that type. |
#'    |goals_percentile                 |double    |EDGE percentile of goals among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |shooting_pct                     |double    |Goals per shot on goal, 0 to 1. |
#'    |shooting_pct_percentile          |double    |EDGE percentile of shooting_pct among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |sog_high                         |integer   |Shots on goal from the high-danger area. |
#'    |sog_high_percentile              |double    |EDGE percentile of sog_high among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |goals_high                       |integer   |Goals scored from the high-danger area. |
#'    |goals_high_percentile            |double    |EDGE percentile of goals_high among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |shooting_pct_high                |double    |Goals per shot on goal from the high-danger area, 0 to 1. |
#'    |shooting_pct_high_percentile     |double    |EDGE percentile of shooting_pct_high among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |sog_mid                          |integer   |Shots on goal from mid-range. |
#'    |sog_mid_percentile               |double    |EDGE percentile of sog_mid among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |goals_mid                        |integer   |Goals scored from mid-range. |
#'    |goals_mid_percentile             |double    |EDGE percentile of goals_mid among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |shooting_pct_mid                 |double    |Goals per shot on goal from mid-range, 0 to 1. |
#'    |shooting_pct_mid_percentile      |double    |EDGE percentile of shooting_pct_mid among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |sog_long                         |integer   |Shots on goal from long range. |
#'    |sog_long_percentile              |double    |EDGE percentile of sog_long among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |goals_long                       |integer   |Goals scored from long range. |
#'    |goals_long_percentile            |double    |EDGE percentile of goals_long among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#'    |shooting_pct_long                |double    |Goals per shot on goal from long range, 0 to 1. |
#'    |shooting_pct_long_percentile     |double    |EDGE percentile of shooting_pct_long among the season's forwards or defensemen, whichever the skater is, 0 to 1. |
#' @family NHL EDGE and Pregame Loaders
#' @export
#' @examplesIf interactive()
#' try(load_nhl_edge_skater_season(2026))
load_nhl_edge_skater_season <- function(seasons = most_recent_nhl_season(), ...,
                                        dbConnection = NULL, tablename = NULL) {
  .nhl_release_loader(
    seasons, "nhl_edge_skater_season", "nhl_edge_skater_season", min_season = 2022,
    dbConnection = dbConnection, tablename = tablename,
    default = missing(seasons)
  )
}

#' **Load NHL EDGE goalie tracking by season from the SportsDataverse data repo**
#'
#' @description Loads the `nhl_edge_goalie_season` release: each goalie's NHL EDGE
#'   numbers for a season, with shots, saves and save percentage by shot location, and
#'   the league's percentiles for them. Regular season (`game_type` 2) and playoffs (3)
#'   are separate rows, so filter on `game_type` before adding or ranking.
#'   `goals_against` can be one off the official total.
#' @param seasons A vector of 4-digit season-ending years (2022 onward: EDGE data starts
#'   in 2021-22), or `TRUE` for every published season.
#' @param ... Not used; kept so the signature matches the other `load_*`
#'   functions. The database write always appends.
#' @param dbConnection A `DBIConnection` object, as returned by [DBI::dbConnect()]
#' @param tablename The name of the data table within the database
#' @return A `fastRhockey_data` tibble, one row per goalie, season and game type:
#'
#'    |col_name                           |types     |description |
#'    |:----------------------------------|:---------|:-----------|
#'    |season                             |integer   |Season's end year (2024 for 2023-24). |
#'    |game_type                          |integer   |2 for the regular season, 3 for the playoffs. |
#'    |player_id                          |integer   |NHL player id of the goalie. |
#'    |player_name                        |character |Player's first and last name. |
#'    |current_team_abbrev                |character |The player's current or last club as EDGE lists it today, not the season's club. |
#'    |catches                            |character |Hand the goalie catches with, L or R. |
#'    |games_played                       |integer   |Games played, over every club the player was with that season. |
#'    |wins                               |integer   |Games won by the goalie. |
#'    |losses                             |integer   |Regulation losses by the goalie. |
#'    |ot_losses                          |integer   |Overtime and shootout losses by the goalie. |
#'    |goals_against_avg                  |double    |Goals the goalie allowed per 60 minutes. |
#'    |goals_against_avg_percentile       |double    |EDGE percentile of goals_against_avg among the season's goalies, 0 to 1; a lower value gets a higher percentile. |
#'    |goal_differential_per_60           |double    |Goals for minus goals against with the goalie in net, per 60 minutes. |
#'    |goal_differential_per_60_percentile|double    |EDGE percentile of goal_differential_per_60 among the season's goalies, 0 to 1. |
#'    |goal_support_avg                   |double    |Goals the goalie's team scored with the goalie in net, per 60 minutes. |
#'    |goal_support_avg_percentile        |double    |EDGE percentile of goal_support_avg among the season's goalies, 0 to 1. |
#'    |point_pct                          |double    |Share of possible standings points won in the goalie's games, 0 to 1. |
#'    |point_pct_percentile               |double    |EDGE percentile of point_pct among the season's goalies, 0 to 1. |
#'    |games_above_900                    |integer   |Starts in which the goalie's save percentage was above .900. |
#'    |games_above_900_percentile         |double    |EDGE percentile of games_above_900 among the season's goalies, 0 to 1. |
#'    |games_above_900_pct                |double    |Share of the goalie's starts with a save percentage above .900, 0 to 1. |
#'    |games_above_900_pct_percentile     |double    |EDGE percentile of games_above_900_pct among the season's goalies, 0 to 1. |
#'    |save_pct_5v5                       |double    |Goalie's save percentage at five on five, 0 to 1. |
#'    |save_pct_5v5_percentile            |double    |EDGE percentile of save_pct_5v5 among the season's goalies, 0 to 1. |
#'    |save_pct_5v5_close                 |double    |Goalie's save percentage at five on five with the score close, 0 to 1. |
#'    |save_pct_5v5_close_percentile      |double    |EDGE percentile of save_pct_5v5_close among the season's goalies, 0 to 1. |
#'    |shots_against_5v5                  |integer   |Shots on goal the goalie faced at five on five. |
#'    |shots_against_5v5_percentile       |double    |EDGE percentile of shots_against_5v5 among the season's goalies, 0 to 1. |
#'    |shots_against_5v5_per_60           |double    |Shots on goal the goalie faced per 60 minutes at five on five. |
#'    |shots_against_5v5_per_60_percentile|double    |EDGE percentile of shots_against_5v5_per_60 among the season's goalies, 0 to 1. |
#'    |shots_against                      |integer   |Shots on goal the goalie faced. |
#'    |shots_against_percentile           |double    |EDGE percentile of shots_against among the season's goalies, 0 to 1. |
#'    |saves                              |integer   |Saves by the goalie. |
#'    |saves_percentile                   |double    |EDGE percentile of saves among the season's goalies, 0 to 1. |
#'    |goals_against                      |integer   |Goals the goalie allowed. |
#'    |goals_against_percentile           |double    |EDGE percentile of goals_against among the season's goalies, 0 to 1; a lower value gets a higher percentile. |
#'    |save_pct                           |double    |Goalie's saves per shot faced, 0 to 1. |
#'    |save_pct_percentile                |double    |EDGE percentile of save_pct among the season's goalies, 0 to 1. |
#'    |shots_against_high                 |integer   |Shots on goal the goalie faced from the high-danger area. |
#'    |shots_against_high_percentile      |double    |EDGE percentile of shots_against_high among the season's goalies, 0 to 1. |
#'    |saves_high                         |integer   |Saves by the goalie on shots from the high-danger area. |
#'    |saves_high_percentile              |double    |EDGE percentile of saves_high among the season's goalies, 0 to 1. |
#'    |goals_against_high                 |integer   |Goals the goalie allowed from the high-danger area. |
#'    |goals_against_high_percentile      |double    |EDGE percentile of goals_against_high among the season's goalies, 0 to 1; a lower value gets a higher percentile. |
#'    |save_pct_high                      |double    |Goalie's saves per shot faced from the high-danger area, 0 to 1. |
#'    |save_pct_high_percentile           |double    |EDGE percentile of save_pct_high among the season's goalies, 0 to 1. |
#'    |shots_against_mid                  |integer   |Shots on goal the goalie faced from mid-range. |
#'    |shots_against_mid_percentile       |double    |EDGE percentile of shots_against_mid among the season's goalies, 0 to 1. |
#'    |saves_mid                          |integer   |Saves by the goalie on shots from mid-range. |
#'    |saves_mid_percentile               |double    |EDGE percentile of saves_mid among the season's goalies, 0 to 1. |
#'    |goals_against_mid                  |integer   |Goals the goalie allowed from mid-range. |
#'    |goals_against_mid_percentile       |double    |EDGE percentile of goals_against_mid among the season's goalies, 0 to 1; a lower value gets a higher percentile. |
#'    |save_pct_mid                       |double    |Goalie's saves per shot faced from mid-range, 0 to 1. |
#'    |save_pct_mid_percentile            |double    |EDGE percentile of save_pct_mid among the season's goalies, 0 to 1. |
#'    |shots_against_long                 |integer   |Shots on goal the goalie faced from long range. |
#'    |shots_against_long_percentile      |double    |EDGE percentile of shots_against_long among the season's goalies, 0 to 1. |
#'    |saves_long                         |integer   |Saves by the goalie on shots from long range. |
#'    |saves_long_percentile              |double    |EDGE percentile of saves_long among the season's goalies, 0 to 1. |
#'    |goals_against_long                 |integer   |Goals the goalie allowed from long range. |
#'    |goals_against_long_percentile      |double    |EDGE percentile of goals_against_long among the season's goalies, 0 to 1; a lower value gets a higher percentile. |
#'    |save_pct_long                      |double    |Goalie's saves per shot faced from long range, 0 to 1. |
#'    |save_pct_long_percentile           |double    |EDGE percentile of save_pct_long among the season's goalies, 0 to 1. |
#' @family NHL EDGE and Pregame Loaders
#' @export
#' @examplesIf interactive()
#' try(load_nhl_edge_goalie_season(2026))
load_nhl_edge_goalie_season <- function(seasons = most_recent_nhl_season(), ...,
                                        dbConnection = NULL, tablename = NULL) {
  .nhl_release_loader(
    seasons, "nhl_edge_goalie_season", "nhl_edge_goalie_season", min_season = 2022,
    dbConnection = dbConnection, tablename = tablename,
    default = missing(seasons)
  )
}

#' **Load NHL EDGE team tracking by season from the SportsDataverse data repo**
#'
#' @description Loads the `nhl_edge_team_season` release: each team's NHL EDGE tracking
#'   for a season, with skating speed, speed bursts, distance skated, shot speed, shots
#'   by location and zone time, and the team's rank in the league for them. Regular
#'   season (`game_type` 2) and playoffs (3) are separate rows, so filter on `game_type`
#'   before adding or ranking.
#' @param seasons A vector of 4-digit season-ending years (2022 onward: EDGE data starts
#'   in 2021-22), or `TRUE` for every published season.
#' @param ... Not used; kept so the signature matches the other `load_*`
#'   functions. The database write always appends.
#' @param dbConnection A `DBIConnection` object, as returned by [DBI::dbConnect()]
#' @param tablename The name of the data table within the database
#' @return A `fastRhockey_data` tibble, one row per team, season and game type:
#'
#'    |col_name                      |types     |description |
#'    |:-----------------------------|:---------|:-----------|
#'    |season                        |integer   |Season's end year (2024 for 2023-24). |
#'    |game_type                     |integer   |2 for the regular season, 3 for the playoffs. |
#'    |team_id                       |integer   |NHL id of the team. |
#'    |team_abbrev                   |character |Team abbreviation, e.g. "TOR". |
#'    |team_name                     |character |Team nickname, e.g. "Maple Leafs". |
#'    |conference                    |character |Name of the team's conference, e.g. "Eastern". |
#'    |division                      |character |Name of the team's division, e.g. "Atlantic". |
#'    |games_played                  |integer   |Games the team played, of that game type. |
#'    |wins                          |integer   |Games the team won, of that game type. |
#'    |losses                        |integer   |Games the team lost in regulation. |
#'    |ot_losses                     |integer   |Games the team lost in overtime or a shootout. |
#'    |points                        |integer   |Standings points the team earned. |
#'    |top_speed                     |double    |Top skating speed in km/h of the team's fastest skater. |
#'    |top_speed_rank                |integer   |Team's EDGE rank in top_speed, 1 is best. |
#'    |speed_bursts_18               |integer   |Skating bursts from 18 to 20 mph. |
#'    |speed_bursts_18_rank          |integer   |Team's EDGE rank in speed_bursts_18, 1 is best. |
#'    |speed_bursts_20               |integer   |Skating bursts from 20 to 22 mph. |
#'    |speed_bursts_20_rank          |integer   |Team's EDGE rank in speed_bursts_20, 1 is best. |
#'    |speed_bursts_22               |integer   |Skating bursts over 22 mph. |
#'    |speed_bursts_22_rank          |integer   |Team's EDGE rank in speed_bursts_22, 1 is best. |
#'    |distance_km                   |double    |Kilometers skated. |
#'    |distance_km_rank              |integer   |Team's EDGE rank in distance_km, 1 is best. |
#'    |distance_km_per_60            |double    |Kilometers skated per 60 minutes. |
#'    |distance_km_per_60_rank       |integer   |Team's EDGE rank in distance_km_per_60, 1 is best. |
#'    |distance_km_es                |double    |Kilometers skated at even strength. |
#'    |distance_km_per_60_es         |double    |Kilometers skated per 60 minutes at even strength. |
#'    |distance_km_pp                |double    |Kilometers skated on the power play. |
#'    |distance_km_per_60_pp         |double    |Kilometers skated per 60 minutes on the power play. |
#'    |distance_km_pk                |double    |Kilometers skated on the penalty kill. |
#'    |distance_km_per_60_pk         |double    |Kilometers skated per 60 minutes on the penalty kill. |
#'    |distance_km_max_game          |double    |Most kilometers skated in one game. |
#'    |distance_km_max_game_rank     |integer   |Team's EDGE rank in distance_km_max_game, 1 is best. |
#'    |distance_km_max_period        |double    |Most kilometers skated in one period. |
#'    |distance_km_max_period_rank   |integer   |Team's EDGE rank in distance_km_max_period, 1 is best. |
#'    |top_shot_speed                |double    |Hardest shot in km/h. |
#'    |top_shot_speed_rank           |integer   |Team's EDGE rank in top_shot_speed, 1 is best. |
#'    |avg_shot_speed                |double    |Average shot speed in km/h. |
#'    |avg_shot_speed_rank           |integer   |Team's EDGE rank in avg_shot_speed, 1 is best. |
#'    |shots_70_to_80_mph            |integer   |Shot attempts at 70 to 80 mph. |
#'    |shots_80_to_90_mph            |integer   |Shot attempts at 80 to 90 mph. |
#'    |shots_90_to_100_mph           |integer   |Shot attempts at 90 to 100 mph. |
#'    |shots_90_to_100_mph_rank      |integer   |Team's EDGE rank in shots_90_to_100_mph, 1 is best. |
#'    |shots_over_100_mph            |integer   |Shot attempts over 100 mph. |
#'    |shots_over_100_mph_rank       |integer   |Team's EDGE rank in shots_over_100_mph, 1 is best. |
#'    |oz_time_pct                   |double    |Share of time with the puck in the offensive zone, 0 to 1. |
#'    |oz_time_pct_rank              |integer   |Team's EDGE rank in oz_time_pct, 1 is best. |
#'    |nz_time_pct                   |double    |Share of time with the puck in the neutral zone, 0 to 1. |
#'    |nz_time_pct_rank              |integer   |Team's EDGE rank in nz_time_pct, 1 is best. |
#'    |dz_time_pct                   |double    |Share of time with the puck in the defensive zone, 0 to 1. |
#'    |dz_time_pct_rank              |integer   |Team's EDGE rank in dz_time_pct, 1 is best (lowest first). |
#'    |oz_time_pct_es                |double    |Share of time with the puck in the offensive zone at even strength, 0 to 1. |
#'    |nz_time_pct_es                |double    |Share of time with the puck in the neutral zone at even strength, 0 to 1. |
#'    |dz_time_pct_es                |double    |Share of time with the puck in the defensive zone at even strength, 0 to 1. |
#'    |oz_time_pct_pp                |double    |Share of time with the puck in the offensive zone on the power play, 0 to 1. |
#'    |nz_time_pct_pp                |double    |Share of time with the puck in the neutral zone on the power play, 0 to 1. |
#'    |dz_time_pct_pp                |double    |Share of time with the puck in the defensive zone on the power play, 0 to 1. |
#'    |oz_time_pct_pk                |double    |Share of time with the puck in the offensive zone on the penalty kill, 0 to 1. |
#'    |nz_time_pct_pk                |double    |Share of time with the puck in the neutral zone on the penalty kill, 0 to 1. |
#'    |dz_time_pct_pk                |double    |Share of time with the puck in the defensive zone on the penalty kill, 0 to 1. |
#'    |shot_attempt_differential     |double    |Team shot attempts for minus against, per game. |
#'    |shot_attempt_differential_rank|integer   |Team's EDGE rank in shot_attempt_differential, 1 is best. |
#'    |sog_differential              |double    |Team shots on goal for minus against, per game. |
#'    |sog_differential_rank         |integer   |Team's EDGE rank in sog_differential, 1 is best. |
#'    |sog                           |integer   |Shots on goal in the season's games of that type. |
#'    |sog_rank                      |integer   |Team's EDGE rank in sog, 1 is best. |
#'    |goals                         |integer   |Goals scored in the season's games of that type. |
#'    |goals_rank                    |integer   |Team's EDGE rank in goals, 1 is best. |
#'    |shooting_pct                  |double    |Goals per shot on goal, 0 to 1. |
#'    |shooting_pct_rank             |integer   |Team's EDGE rank in shooting_pct, 1 is best. |
#'    |sog_high                      |integer   |Shots on goal from the high-danger area. |
#'    |sog_high_rank                 |integer   |Team's EDGE rank in sog_high, 1 is best. |
#'    |goals_high                    |integer   |Goals scored from the high-danger area. |
#'    |goals_high_rank               |integer   |Team's EDGE rank in goals_high, 1 is best. |
#'    |shooting_pct_high             |double    |Goals per shot on goal from the high-danger area, 0 to 1. |
#'    |shooting_pct_high_rank        |integer   |Team's EDGE rank in shooting_pct_high, 1 is best. |
#'    |sog_mid                       |integer   |Shots on goal from mid-range. |
#'    |sog_mid_rank                  |integer   |Team's EDGE rank in sog_mid, 1 is best. |
#'    |goals_mid                     |integer   |Goals scored from mid-range. |
#'    |goals_mid_rank                |integer   |Team's EDGE rank in goals_mid, 1 is best. |
#'    |shooting_pct_mid              |double    |Goals per shot on goal from mid-range, 0 to 1. |
#'    |shooting_pct_mid_rank         |integer   |Team's EDGE rank in shooting_pct_mid, 1 is best. |
#'    |sog_long                      |integer   |Shots on goal from long range. |
#'    |sog_long_rank                 |integer   |Team's EDGE rank in sog_long, 1 is best. |
#'    |goals_long                    |integer   |Goals scored from long range. |
#'    |goals_long_rank               |integer   |Team's EDGE rank in goals_long, 1 is best. |
#'    |shooting_pct_long             |double    |Goals per shot on goal from long range, 0 to 1. |
#'    |shooting_pct_long_rank        |integer   |Team's EDGE rank in shooting_pct_long, 1 is best. |
#' @family NHL EDGE and Pregame Loaders
#' @export
#' @examplesIf interactive()
#' try(load_nhl_edge_team_season(2026))
load_nhl_edge_team_season <- function(seasons = most_recent_nhl_season(), ...,
                                      dbConnection = NULL, tablename = NULL) {
  .nhl_release_loader(
    seasons, "nhl_edge_team_season", "nhl_edge_team_season", min_season = 2022,
    dbConnection = dbConnection, tablename = tablename,
    default = missing(seasons)
  )
}

#' **Load NHL EDGE skating value from the SportsDataverse data repo**
#'
#' @description Loads the `nhl_edge_skating_value` release: one skating score per skater
#'   from the regular season's EDGE tracking, the plain average of four z-scores: top
#'   speed, distance skated, speed bursts of 20 to 22 mph and offensive-zone time. It
#'   has no games-played column: join `games_played` from
#'   [load_nhl_edge_skater_season()] to set a floor before ranking.
#' @param seasons A vector of 4-digit season-ending years (2022 onward: EDGE data starts
#'   in 2021-22), or `TRUE` for every published season.
#' @param ... Not used; kept so the signature matches the other `load_*`
#'   functions. The database write always appends.
#' @param dbConnection A `DBIConnection` object, as returned by [DBI::dbConnect()]
#' @param tablename The name of the data table within the database
#' @return A `fastRhockey_data` tibble, one row per skater and season:
#'
#'    |col_name          |types     |description |
#'    |:-----------------|:---------|:-----------|
#'    |player_id         |integer   |NHL player id of the skater. |
#'    |season            |integer   |Season's end year (2024 for 2023-24). |
#'    |top_speed         |double    |Skater's top skating speed from the EDGE data, used as a component of `skating_value`. |
#'    |distance_km       |double    |Distance the skater covered on the ice, in kilometers, used as a component of `skating_value`. |
#'    |speed_bursts_20   |double    |Skating bursts from 20 to 22 mph, used as a component of `skating_value`. |
#'    |oz_time_pct       |double    |Share of time spent in the offensive zone, as a fraction from 0 to 1, used as a component of `skating_value`. |
#'    |skating_value     |double    |Weighted mean z-score of top_speed, distance_km, speed_bursts_20 and oz_time_pct across the season's skaters. |
#'    |skating_value_rank|integer   |Rank of skating_value in the season, 1 = highest. |
#' @family NHL EDGE and Pregame Loaders
#' @export
#' @examplesIf interactive()
#' try(load_nhl_edge_skating_value(2026))
load_nhl_edge_skating_value <- function(seasons = most_recent_nhl_season(), ...,
                                        dbConnection = NULL, tablename = NULL) {
  .nhl_release_loader(
    seasons, "nhl_edge_skating_value", "nhl_edge_skating_value", min_season = 2022,
    dbConnection = dbConnection, tablename = tablename,
    default = missing(seasons)
  )
}

#' **Load NHL pregame goalie and injury snapshots from the SportsDataverse data repo**
#'
#' @description Loads the `nhl_pregame_snapshots` release: what was known before each
#'   game about the starting goalies (ESPN's probables, expected or confirmed) and the
#'   injured players, read every 30 minutes on game days. Each row is one state and the
#'   time it held: from `valid_from` up to, but not including, `valid_to`, and `NA` in
#'   `valid_to` means it still holds. To see what was known at a time `t`, keep
#'   `valid_from <= t & (is.na(valid_to) | t < valid_to)`. The first rows are from the
#'   night of 2026-11-25, and earlier games cannot be filled in. Needs the 'arrow'
#'   package.
#' @param seasons A vector of 4-digit season-ending years (2027 onward), or `TRUE` for
#'   every published season.
#' @param ... Not used; kept so the signature matches the other `load_*`
#'   functions. The database write always appends.
#' @param dbConnection A `DBIConnection` object, as returned by [DBI::dbConnect()]
#' @param tablename The name of the data table within the database
#' @return A `fastRhockey_data` tibble, one row per state interval of a goalie or an
#'   injured player:
#'
#'    |col_name       |types     |description |
#'    |:--------------|:---------|:-----------|
#'    |season         |integer   |NHL season, the ENDING year (2027 = 2026-27). |
#'    |game_date      |character |ET game date (YYYY-MM-DD) of the game the state belongs to. |
#'    |game_id        |integer   |NHL game id, bridged from the ESPN event by ET date and both team abbreviations; NA when the bridge fails. |
#'    |espn_event_id  |integer   |ESPN event id of the game. |
#'    |start_time_utc |POSIXct   |Scheduled puck drop (UTC) as ESPN lists it; subtract a lead (e.g. 3 hours) to get a decision time. |
#'    |team_id        |integer   |NHL team id of the team the state belongs to. |
#'    |team_abbr      |character |NHL team abbreviation (NJD, TBL, SJS, LAK where ESPN writes NJ, TB, SJ, LA). |
#'    |kind           |character |'probable_goalie' (the listed starting goalie) or 'injury' (a player on the ESPN injury list). |
#'    |player_id      |integer   |NHL player id, matched by folded name against the season roster, then any season's when the name is unique league-wide; NA when ambiguous or unknown. |
#'    |espn_athlete_id|integer   |ESPN athlete id; always present, also where player_id is NA. |
#'    |player_name    |character |Player name as ESPN lists it. |
#'    |status         |character |For a goalie, ESPN's 'Expected' or 'Confirmed'; for an injury, ESPN's status ('Out', 'Day-To-Day', 'Injured Reserve', 'Suspension', ...). |
#'    |valid_from     |POSIXct   |First capture (UTC) that showed this state; the state was not known before it. |
#'    |valid_to       |POSIXct   |First capture (UTC) that no longer showed this state; NA while it is still current. The interval is half-open: valid_from <= t < valid_to. |
#'    |source         |character |'espn_scoreboard' (probable goalies) or 'espn_injuries' (the league injury list). |
#' @family NHL EDGE and Pregame Loaders
#' @export
#' @examplesIf interactive()
#' try(load_nhl_pregame_snapshots(2027))
load_nhl_pregame_snapshots <- function(seasons = most_recent_nhl_season(), ...,
                                       dbConnection = NULL, tablename = NULL) {
  .nhl_release_loader(
    seasons, "nhl_pregame_snapshots", "nhl_pregame_snapshots", min_season = 2027,
    dbConnection = dbConnection, tablename = tablename,
    default = missing(seasons), ext = "parquet"
  )
}
