# **Get ESPN NHL Teams Core (core-v2 Collection)**

**Get ESPN NHL Teams Core (core-v2 Collection)**

## Usage

``` r
espn_nhl_teams_core(limit = 100, follow_links = FALSE, ...)
```

## Arguments

- limit:

  Maximum number of teams to return (default `100`; the NHL has 32
  active teams so the default returns all).

- follow_links:

  ESPN lists only links here. `TRUE` also reads the record behind each
  link (one more request for each distinct link, ten at a time) and adds
  the columns below. `FALSE` (the default) returns the links alone.

- ...:

  Reserved for forward compatibility.

## Value

A `fastRhockey_data` tibble with one row per team:

|            |           |                                                     |
|------------|-----------|-----------------------------------------------------|
| col_name   | types     | description                                         |
| ref        | character | Core-v2 `$ref` URL for the team resource.           |
| team_id    | character | Team identifier (trailing path segment of ref URL). |
| count      | integer   | Total number of teams in the collection.            |
| page_count | integer   | Number of pages in the paginated response.          |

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

[family_espn_nhl](https://fastRhockey.sportsdataverse.org/reference/family_espn_nhl.md)
lists every function in this family.

## Author

Saiem Gilani

## Examples

``` r
# \donttest{
  try(espn_nhl_teams_core(limit = 100))
#> ── NHL Teams Core data from ESPN core-v2 ────────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2026-12-27 19:21:16 UTC
#> # A tibble: 32 × 4
#>    ref                                                  team_id count page_count
#>    <chr>                                                <chr>   <int>      <int>
#>  1 http://sports.core.api.espn.com/v2/sports/hockey/le… 1          32          1
#>  2 http://sports.core.api.espn.com/v2/sports/hockey/le… 2          32          1
#>  3 http://sports.core.api.espn.com/v2/sports/hockey/le… 3          32          1
#>  4 http://sports.core.api.espn.com/v2/sports/hockey/le… 4          32          1
#>  5 http://sports.core.api.espn.com/v2/sports/hockey/le… 5          32          1
#>  6 http://sports.core.api.espn.com/v2/sports/hockey/le… 6          32          1
#>  7 http://sports.core.api.espn.com/v2/sports/hockey/le… 7          32          1
#>  8 http://sports.core.api.espn.com/v2/sports/hockey/le… 8          32          1
#>  9 http://sports.core.api.espn.com/v2/sports/hockey/le… 9          32          1
#> 10 http://sports.core.api.espn.com/v2/sports/hockey/le… 10         32          1
#> # ℹ 22 more rows
# }
```
