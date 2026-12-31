# **Load NHL pregame goalie and injury snapshots from the SportsDataverse data repo**

Loads the `nhl_pregame_snapshots` release: what was known before each
game about the starting goalies (ESPN's probables, expected or
confirmed) and the injured players, read every 30 minutes on game days.
Each row is one state and the time it held: from `valid_from` up to, but
not including, `valid_to`, and `NA` in `valid_to` means it still holds.
To see what was known at a time `t`, keep
`valid_from <= t & (is.na(valid_to) | t < valid_to)`. The first rows are
from the night of 2026-11-25, and earlier games cannot be filled in.
Needs the 'arrow' package.

## Usage

``` r
load_nhl_pregame_snapshots(
  seasons = most_recent_nhl_season(),
  ...,
  dbConnection = NULL,
  tablename = NULL
)
```

## Arguments

- seasons:

  A vector of 4-digit season-ending years (2027 onward), or `TRUE` for
  every published season.

- ...:

  Not used; kept so the signature matches the other `load_*` functions.
  The database write always appends.

- dbConnection:

  A `DBIConnection` object, as returned by
  [`DBI::dbConnect()`](https://dbi.r-dbi.org/reference/dbConnect.html)

- tablename:

  The name of the data table within the database

## Value

A `fastRhockey_data` tibble, one row per state interval of a goalie or
an injured player:

|  |  |  |
|----|----|----|
| col_name | types | description |
| season | integer | NHL season, the ENDING year (2027 = 2026-27). |
| game_date | character | ET game date (YYYY-MM-DD) of the game the state belongs to. |
| game_id | integer | NHL game id, bridged from the ESPN event by ET date and both team abbreviations; NA when the bridge fails. |
| espn_event_id | integer | ESPN event id of the game. |
| start_time_utc | POSIXct | Scheduled puck drop (UTC) as ESPN lists it; subtract a lead (e.g. 3 hours) to get a decision time. |
| team_id | integer | NHL team id of the team the state belongs to. |
| team_abbr | character | NHL team abbreviation (NJD, TBL, SJS, LAK where ESPN writes NJ, TB, SJ, LA). |
| kind | character | 'probable_goalie' (the listed starting goalie) or 'injury' (a player on the ESPN injury list). |
| player_id | integer | NHL player id, matched by folded name against the season roster, then any season's when the name is unique league-wide; NA when ambiguous or unknown. |
| espn_athlete_id | integer | ESPN athlete id; always present, also where player_id is NA. |
| player_name | character | Player name as ESPN lists it. |
| status | character | For a goalie, ESPN's 'Expected' or 'Confirmed'; for an injury, ESPN's status ('Out', 'Day-To-Day', 'Injured Reserve', 'Suspension', ...). |
| valid_from | POSIXct | First capture (UTC) that showed this state; the state was not known before it. |
| valid_to | POSIXct | First capture (UTC) that no longer showed this state; NA while it is still current. The interval is half-open: valid_from \<= t \< valid_to. |
| source | character | 'espn_scoreboard' (probable goalies) or 'espn_injuries' (the league injury list). |

## See also

Other NHL EDGE and Pregame Loaders:
[`load_nhl_edge_goalie_season()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_goalie_season.md),
[`load_nhl_edge_skater_season()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_skater_season.md),
[`load_nhl_edge_skating_value()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_skating_value.md),
[`load_nhl_edge_team_season()`](https://fastRhockey.sportsdataverse.org/reference/load_nhl_edge_team_season.md)

## Examples

``` r
try(load_nhl_pregame_snapshots(2027))
#> ─────────────────────────────────────────────────────────── fastRhockey 1.1.0 ──
#> # A tibble: 1,484 × 15
#>    season game_date  game_id espn_event_id start_time_utc      team_id team_abbr
#>     <int> <chr>        <int>         <int> <dttm>                <int> <chr>    
#>  1   2027 2026-11-25  2.03e9     401892781 2026-11-26 00:00:00       6 BOS      
#>  2   2027 2026-11-25  2.03e9     401892781 2026-11-26 00:00:00       6 BOS      
#>  3   2027 2026-11-25  2.03e9     401892781 2026-11-26 00:00:00      52 WPG      
#>  4   2027 2026-11-25  2.03e9     401892781 2026-11-26 00:00:00      52 WPG      
#>  5   2027 2026-11-25  2.03e9     401892781 2026-11-26 00:00:00      52 WPG      
#>  6   2027 2026-11-25  2.03e9     401892781 2026-11-26 00:00:00      52 WPG      
#>  7   2027 2026-11-25  2.03e9     401892781 2026-11-26 00:00:00      52 WPG      
#>  8   2027 2026-11-25  2.03e9     401892782 2026-11-26 00:00:00       3 NYR      
#>  9   2027 2026-11-25  2.03e9     401892782 2026-11-26 00:00:00       3 NYR      
#> 10   2027 2026-11-25  2.03e9     401892782 2026-11-26 00:00:00       3 NYR      
#> # ℹ 1,474 more rows
#> # ℹ 8 more variables: kind <chr>, player_id <int>, espn_athlete_id <int>,
#> #   player_name <chr>, status <chr>, valid_from <dttm>, valid_to <dttm>,
#> #   source <chr>
```
