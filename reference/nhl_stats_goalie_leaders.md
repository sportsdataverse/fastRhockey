# **NHL Stats API - Goalie Leaders**

Returns a goalie leaderboard for a given statistic attribute from the
NHL Stats REST API
(`https://api.nhle.com/stats/rest/{lang}/leaders/goalies/{attribute}`).

## Usage

``` r
nhl_stats_goalie_leaders(attribute, lang = "en", cayenne_exp = NULL)
```

## Arguments

- attribute:

  Character (required). The stat attribute to rank by. Known valid
  values: `"savePctg"`, `"gaa"`, `"shutouts"`. Note that `"wins"`,
  `"saves"`, `"shotsAgainst"`, and `"goalsAgainst"` return 500 errors.
  The endpoint also does **not** accept `start` / `limit` query
  parameters - passing them produces a 500.

- lang:

  Character language code. Default `"en"`.

- cayenne_exp:

  Optional Cayenne filter expression string passed via the `cayenneExp`
  query parameter (e.g., `"seasonId=20242025"`).

## Value

A data frame (`fastRhockey_data`) with the following columns:

|                        |           |                                   |
|------------------------|-----------|-----------------------------------|
| col_name               | types     | description                       |
| save_pctg              | numeric   | Save percentage.                  |
| player_id              | integer   | Unique player identifier.         |
| player_current_team_id | integer   | Player's current team identifier. |
| player_first_name      | character | Player first name.                |
| player_full_name       | character | Player full name.                 |
| player_last_name       | character | Player last name.                 |
| player_position_code   | character | Player position code.             |
| player_sweater_number  | integer   | Player jersey number.             |
| team_id                | integer   | Unique team identifier.           |
| team_franchise_id      | integer   | Team franchise identifier.        |
| team_full_name         | character | Full team name.                   |
| team_league_id         | integer   | League identifier.                |
| team_logos             | list      | Team logo assets.                 |
| team_raw_tricode       | character | Raw team tri-code.                |
| team_tri_code          | character | Team tri-code abbreviation.       |

## Examples

``` r
# \donttest{
  try(nhl_stats_goalie_leaders(attribute = "savePctg"))
#> 2026-12-24 01:05:57.287815: Error fetching goalie leaders: HTTP 400 Bad Request from https://api.nhle.com/stats/rest/en/leaders/goalies/savePctg: Leaders need a single season, e.g. season=<id>
#> NULL
# }
```
