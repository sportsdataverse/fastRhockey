# **NHL Stats API - Game Listing**

Returns the game listing from the NHL Stats REST API
(`https://api.nhle.com/stats/rest/{lang}/game`). Supports server-side
filtering via a Cayenne expression.

## Usage

``` r
nhl_stats_game_listing(lang = "en", limit = 100, start = 0, cayenne_exp = NULL)
```

## Arguments

- lang:

  Character language code. Default `"en"`.

- limit:

  Integer maximum number of results. Default 100.

- start:

  Integer pagination start index. Default 0.

- cayenne_exp:

  Optional Cayenne filter expression string passed via the `cayenneExp`
  query parameter (e.g., `"season=20242025"`).

## Value

A data frame (`fastRhockey_data`) with the following columns:

|                        |           |                                  |
|------------------------|-----------|----------------------------------|
| col_name               | types     | description                      |
| id                     | integer   | Unique game identifier.          |
| eastern_start_time     | character | Game start time in Eastern time. |
| game_date              | character | Game date.                       |
| game_number            | integer   | Game number within the schedule. |
| game_schedule_state_id | integer   | Schedule state identifier.       |
| game_state_id          | integer   | Game state identifier.           |
| game_type              | integer   | Game type identifier.            |
| home_score             | integer   | Home team score.                 |
| home_team_id           | integer   | Home team identifier.            |
| period                 | integer   | Period reached in the game.      |
| season                 | integer   | Season (concluding year, YYYY).  |
| visiting_score         | integer   | Visiting team score.             |
| visiting_team_id       | integer   | Visiting team identifier.        |

## Examples

``` r
# \donttest{
  try(nhl_stats_game_listing())
#> 2026-12-11 13:51:07.947654: Error fetching game listing: HTTP 400 Bad Request from https://api.nhle.com/stats/rest/en/game: Invalid filter
#> NULL
# }
```
