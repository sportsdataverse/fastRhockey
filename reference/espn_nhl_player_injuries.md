# **Get ESPN NHL Player Injuries (core-v2)**

The injury report(s) ESPN currently lists for one athlete under one
season, from core-v2 `seasons/{season}/athletes/{athlete_id}/injuries`.
ESPN keeps no per-season injury history there: the list normally holds
only the athlete's latest report, and an older report drops off it once
a new one is filed. For a history, snapshot
[`espn_nhl_injuries()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_injuries.md)
(site-v2, the current league-wide list) over time.

## Usage

``` r
espn_nhl_player_injuries(athlete_id, season = NULL, ...)
```

## Arguments

- athlete_id:

  ESPN athlete identifier (character or numeric).

- season:

  Season end year, four digits (e.g. `2027` for 2026-27, not
  `20262027`). Only ESPN's current season lists reports: a past season
  answers with none, even for athletes injured in it. `NULL` (the
  default) uses ESPN's current season, read from core-v2
  `leagues/nhl/season` (ESPN starts a season in September, before
  [`most_recent_nhl_season()`](https://fastRhockey.sportsdataverse.org/reference/most_recent_nhl_season.md)
  rolls over in October) once a day per R session; if that request fails
  it says so and uses
  [`most_recent_nhl_season()`](https://fastRhockey.sportsdataverse.org/reference/most_recent_nhl_season.md).
  In a loop over athletes, pass `season` explicitly.

- ...:

  Reserved for forward compatibility.

## Value

A `fastRhockey_data` tibble with one row per injury report ESPN lists
(normally one), or an empty
[`data.frame()`](https://rdrr.io/r/base/data.frame.html) if it lists
none for the athlete under that season. A past season always comes back
empty. ESPN also answers an athlete id it does not know with an empty
list (HTTP 200, `count` 0), so an empty result does not show that the
athlete exists. A field ESPN leaves out of a report is `NA`.

|  |  |  |
|----|----|----|
| col_name | types | description |
| injury_id | character | ESPN id of the injury report. |
| athlete_id | character | ESPN athlete id (echoed from arg). |
| season | integer | Season end year requested (resolved when `season = NULL`). |
| status | character | Injury status (e.g. "Day-To-Day"). |
| date | character | Date and time of the report, ISO 8601 UTC. |
| short_comment | character | Short note on the injury. |
| long_comment | character | Longer note on the injury. |
| type_id | character | Injury status type id. |
| type_name | character | Status type name (e.g. "INJURY_STATUS_DAYTODAY"). |
| type_description | character | Status type description (e.g. "day-to-day"). |
| type_abbreviation | character | Status type abbreviation (e.g. "DD"). |
| details_type | character | Body part or kind of injury (e.g. "Illness"). |
| details_location | character | Body region of the injury. |
| details_detail | character | Further detail on the injury. |
| details_side | character | Side of the body injured. |
| details_return_date | character | Expected return date (YYYY-MM-DD). |
| details_fantasy_status_description | character | Fantasy-game status (e.g. "Day-To-Day"). |
| details_fantasy_status_abbreviation | character | Fantasy-game status abbreviation. |
| source_id | character | ESPN id of the report's source. |
| source_description | character | Source description (e.g. "basic/manual"). |
| source_state | character | Source state (e.g. "basic"). |
| team_id | character | ESPN team id parsed from `team_ref`. |
| injury_ref | character | `$ref` URL of the injury report. |
| athlete_ref | character | `$ref` URL of the athlete in that season. |
| team_ref | character | `$ref` URL of the athlete's team in that season. |
| count | integer | Total reports in the collection. |
| page_count | integer | Total pages in the collection. |

## See also

[family_espn_nhl](https://fastRhockey.sportsdataverse.org/reference/family_espn_nhl.md)
lists every function in this family.

## Author

Saiem Gilani

## Examples

``` r
# \donttest{
  try(espn_nhl_player_injuries(athlete_id = "5291946"))
#> ── NHL Player Injuries data from ESPN core-v2 ───────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-05 04:46:15 UTC
#> # A tibble: 1 × 27
#>   injury_id athlete_id season status date     short_comment long_comment type_id
#>   <chr>     <chr>       <int> <chr>  <chr>    <chr>         <chr>        <chr>  
#> 1 602302    5291946      2027 Out    2026-12… out           out          4      
#> # ℹ 19 more variables: type_name <chr>, type_description <chr>,
#> #   type_abbreviation <chr>, details_type <chr>, details_location <chr>,
#> #   details_detail <chr>, details_side <chr>, details_return_date <chr>,
#> #   details_fantasy_status_description <chr>,
#> #   details_fantasy_status_abbreviation <chr>, source_id <chr>,
#> #   source_description <chr>, source_state <chr>, team_id <chr>,
#> #   injury_ref <chr>, athlete_ref <chr>, team_ref <chr>, count <int>, …
# }
```
