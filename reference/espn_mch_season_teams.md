# **Get ESPN MCH / WCH Season Teams (core-v2)**

**Get ESPN MCH / WCH Season Teams (core-v2)**

## Usage

``` r
espn_mch_season_teams(
  season = most_recent_nhl_season(),
  limit = 100,
  follow_links = FALSE,
  ...
)

espn_wch_season_teams(
  season = most_recent_nhl_season(),
  limit = 100,
  follow_links = FALSE,
  ...
)
```

## Arguments

- season:

  Season end-year (e.g. `2026`). Defaults to
  [`most_recent_nhl_season()`](https://fastRhockey.sportsdataverse.org/reference/most_recent_nhl_season.md).

- limit:

  Maximum number of teams to return per page (default `100`). The MCH
  has 32 active teams; `100` returns all in one request.

- follow_links:

  ESPN lists only links here. `TRUE` also reads the record behind each
  link (one more request for each distinct link, ten at a time) and adds
  the columns below. `FALSE` (the default) returns the links alone.

- ...:

  Reserved for forward compatibility.

## Value

A `fastRhockey_data` tibble with one row per team in the season:

|            |           |                                           |
|------------|-----------|-------------------------------------------|
| col_name   | types     | description                               |
| ref        | character | `$ref` URL for the team-in-season object. |
| team_id    | character | ESPN team id parsed from the `$ref` URL.  |
| season     | integer   | Season year (echoed from arg).            |
| count      | integer   | Total teams in the collection.            |
| page_count | integer   | Total pages in the collection.            |

## Details

League slug `mens-college-hockey`; `season` is the END year (`2026` =
2025-26). Same ESPN helper as
[`espn_nhl_season_teams()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_season_teams.md)
(columns inherited); a collection may be empty.

`espn_wch_season_teams()` is the same wrapper for women's college hockey
(league slug `womens-college-hockey`): same arguments, same columns.

## With `follow_links = TRUE`

These columns are added after the others. A column ESPN sends for no row
of the result is left out.

|                        |           |                                           |
|------------------------|-----------|-------------------------------------------|
| col_name               | types     | description                               |
| display_name           | character | Display name.                             |
| name                   | character | Name.                                     |
| nickname               | character | Nickname.                                 |
| short_display_name     | character | Short display name.                       |
| abbreviation           | character | Abbreviation.                             |
| alternate_color        | character | Second color, hex without the `#`.        |
| alternate_ids_sdr      | character | Id in the league's own data feed.         |
| color                  | character | Primary color, hex without the `#`.       |
| guid                   | character | ESPN's global id.                         |
| is_active              | logical   | Whether it is active now.                 |
| is_all_star            | logical   | Whether it is an all-star team.           |
| location               | character | Location.                                 |
| slug                   | character | Name as used in URLs.                     |
| uid                    | character | ESPN's unique id.                         |
| venue_address_city     | character | Home venue: city.                         |
| venue_address_country  | character | Home venue: country.                      |
| venue_address_state    | character | Home venue: state or province.            |
| venue_address_zip_code | character | Home venue: postal code.                  |
| venue_full_name        | character | Home venue: full name.                    |
| venue_grass            | logical   | Home venue: whether the surface is grass. |
| venue_guid             | character | Home venue: eSPN's global id.             |
| venue_id               | character | ESPN id of the home venue.                |
| venue_indoor           | logical   | Home venue: whether it is indoors.        |
| athletes_ref           | character | `$ref` URL for the athletes.              |
| awards_ref             | character | `$ref` URL for the awards.                |
| coaches_ref            | character | `$ref` URL for the coaches.               |
| depth_charts_ref       | character | `$ref` URL for the depth charts.          |
| events_ref             | character | `$ref` URL for the events.                |
| franchise_ref          | character | `$ref` URL for the franchise.             |
| groups_ref             | character | `$ref` URL for the groups.                |
| injuries_ref           | character | `$ref` URL for the injuries.              |
| leaders_ref            | character | `$ref` URL for the leaders.               |
| record_ref             | character | `$ref` URL for the record.                |
| statistics_ref         | character | `$ref` URL for the statistics.            |
| transactions_ref       | character | `$ref` URL for the transactions.          |
| venue_ref              | character | `$ref` URL for the venue.                 |

## See also

[family_espn_mch](https://fastRhockey.sportsdataverse.org/reference/family_espn_mch.md)
lists every function in this family.

## Author

Saiem Gilani

## Examples

``` r
# \donttest{
  try(espn_mch_season_teams(season = 2026))
#> ── MENS-COLLEGE-HOCKEY Season Teams data from ESPN core-v2 ─────────────────────
#> ℹ Data updated: 2027-01-01 01:54:34 UTC
#> # A tibble: 100 × 5
#>    ref                                           team_id season count page_count
#>    <chr>                                         <chr>    <int> <int>      <int>
#>  1 http://sports.core.api.espn.com/v2/sports/ho… 1         2026   116          2
#>  2 http://sports.core.api.espn.com/v2/sports/ho… 9         2026   116          2
#>  3 http://sports.core.api.espn.com/v2/sports/ho… 12        2026   116          2
#>  4 http://sports.core.api.espn.com/v2/sports/ho… 41        2026   116          2
#>  5 http://sports.core.api.espn.com/v2/sports/ho… 43        2026   116          2
#>  6 http://sports.core.api.espn.com/v2/sports/ho… 87        2026   116          2
#>  7 http://sports.core.api.espn.com/v2/sports/ho… 103       2026   116          2
#>  8 http://sports.core.api.espn.com/v2/sports/ho… 104       2026   116          2
#>  9 http://sports.core.api.espn.com/v2/sports/ho… 107       2026   116          2
#> 10 http://sports.core.api.espn.com/v2/sports/ho… 108       2026   116          2
#> # ℹ 90 more rows
# }
# \donttest{
  try(espn_wch_season_teams(season = 2026))
#> ── WOMENS-COLLEGE-HOCKEY Season Teams data from ESPN core-v2 ───────────────────
#> ℹ Data updated: 2027-01-01 01:54:34 UTC
#> # A tibble: 47 × 5
#>    ref                                           team_id season count page_count
#>    <chr>                                         <chr>    <int> <int>      <int>
#>  1 http://sports.core.api.espn.com/v2/sports/ho… 41        2026    47          1
#>  2 http://sports.core.api.espn.com/v2/sports/ho… 43        2026    47          1
#>  3 http://sports.core.api.espn.com/v2/sports/ho… 103       2026    47          1
#>  4 http://sports.core.api.espn.com/v2/sports/ho… 104       2026    47          1
#>  5 http://sports.core.api.espn.com/v2/sports/ho… 107       2026    47          1
#>  6 http://sports.core.api.espn.com/v2/sports/ho… 108       2026    47          1
#>  7 http://sports.core.api.espn.com/v2/sports/ho… 111       2026    47          1
#>  8 http://sports.core.api.espn.com/v2/sports/ho… 132       2026    47          1
#>  9 http://sports.core.api.espn.com/v2/sports/ho… 134       2026    47          1
#> 10 http://sports.core.api.espn.com/v2/sports/ho… 135       2026    47          1
#> # ℹ 37 more rows
# }
```
