# **Get ESPN MCH / WCH Season Group Teams (core-v2)**

**Get ESPN MCH / WCH Season Group Teams (core-v2)**

## Usage

``` r
espn_mch_season_group_teams(
  season = most_recent_nhl_season(),
  season_type = 2,
  group_id,
  limit = 500,
  follow_links = FALSE,
  ...
)

espn_wch_season_group_teams(
  season = most_recent_nhl_season(),
  season_type = 2,
  group_id,
  limit = 500,
  follow_links = FALSE,
  ...
)
```

## Arguments

- season:

  Season end-year (e.g. `2026`). Defaults to
  [`most_recent_nhl_season()`](https://fastRhockey.sportsdataverse.org/reference/most_recent_nhl_season.md).

- season_type:

  Season type code: `1`=pre-season, `2`=regular season, `3`=post-season,
  `4`=off-season. Defaults to `2`.

- group_id:

  ESPN group identifier (integer or character). Use
  [`espn_mch_season_groups()`](https://fastRhockey.sportsdataverse.org/reference/espn_mch_season_groups.md)
  to discover valid ids for a season/type.

- limit:

  Maximum number of teams to return (default `500`).

- follow_links:

  ESPN lists only links here. `TRUE` also reads the record behind each
  link (one more request for each distinct link, ten at a time) and adds
  the columns below. `FALSE` (the default) returns the links alone.

- ...:

  Reserved for forward compatibility.

## Value

A `fastRhockey_data` tibble with one row per team:

|             |           |                                          |
|-------------|-----------|------------------------------------------|
| col_name    | types     | description                              |
| ref         | character | `$ref` URL for the team-season object.   |
| team_id     | character | ESPN team id parsed from the `$ref` URL. |
| season      | integer   | Season year (echoed from arg).           |
| season_type | integer   | Season type code (echoed from arg).      |
| group_id    | integer   | Group id (echoed from arg).              |

## Details

League slug `mens-college-hockey`; `season` is the END year (`2026` =
2025-26). Same ESPN helper as
[`espn_nhl_season_group_teams()`](https://fastRhockey.sportsdataverse.org/reference/espn_nhl_season_group_teams.md)
(columns inherited); a collection may be empty.

`espn_wch_season_group_teams()` is the same wrapper for women's college
hockey (league slug `womens-college-hockey`): same arguments, same
columns.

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
  try({
    grps <- espn_mch_season_groups(season = 2026, season_type = 2)
    espn_mch_season_group_teams(season = 2026, season_type = 2,
                                 group_id = grps$group_id[1])
  })
#> ── MENS-COLLEGE-HOCKEY Season Group Teams data from ESPN core-v2 ───────────────
#> ℹ Data updated: 2026-12-27 15:36:10 UTC
#> # A tibble: 11 × 5
#>    ref                                       team_id season season_type group_id
#>    <chr>                                     <chr>    <int>       <int>    <int>
#>  1 http://sports.core.api.espn.com/v2/sport… 107       2026           2       61
#>  2 http://sports.core.api.espn.com/v2/sport… 178       2026           2       61
#>  3 http://sports.core.api.espn.com/v2/sport… 315       2026           2       61
#>  4 http://sports.core.api.espn.com/v2/sport… 349       2026           2       61
#>  5 http://sports.core.api.espn.com/v2/sport… 2005      2026           2       61
#>  6 http://sports.core.api.espn.com/v2/sport… 2022      2026           2       61
#>  7 http://sports.core.api.espn.com/v2/sport… 2060      2026           2       61
#>  8 http://sports.core.api.espn.com/v2/sport… 2099      2026           2       61
#>  9 http://sports.core.api.espn.com/v2/sport… 2385      2026           2       61
#> 10 http://sports.core.api.espn.com/v2/sport… 2523      2026           2       61
#> 11 http://sports.core.api.espn.com/v2/sport… 2529      2026           2       61
# }
# \donttest{
  try({
    grps <- espn_wch_season_groups(season = 2026, season_type = 2)
    espn_wch_season_group_teams(season = 2026, season_type = 2,
                                 group_id = grps$group_id[1])
  })
#> ✖ 2026-12-27 15:36:10.412118: Invalid arguments or no ESPN womens-college-hockey season groups for 2026 type 2 available!
#> ✖ Args: league = "womens-college-hockey", season = 2026, season_type = 2
#> ✖ Error: replacement has 1 row, data has 0
#> ✖ 2026-12-27 15:36:10.431162: Invalid arguments or no ESPN womens-college-hockey season group teams for 2026 type 2 group NULL available!
#> ✖ Args: league = "womens-college-hockey", season = 2026, season_type = 2, group_id = NULL, limit = 500
#> ✖ Error: `group_id` must be a single, non-missing ESPN id.
#> data frame with 0 columns and 0 rows
# }
```
