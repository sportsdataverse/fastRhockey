# **Get ESPN NHL Season Groups (core-v2)**

**Get ESPN NHL Season Groups (core-v2)**

## Usage

``` r
espn_nhl_season_groups(
  season = most_recent_nhl_season(),
  season_type = 2,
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

- follow_links:

  ESPN lists only links here. `TRUE` also reads the record behind each
  link (one more request for each distinct link, ten at a time) and adds
  the columns below. `FALSE` (the default) returns the links alone.

- ...:

  Reserved for forward compatibility.

## Value

A `fastRhockey_data` tibble with one row per group (conference or
division):

|             |           |                                      |
|-------------|-----------|--------------------------------------|
| col_name    | types     | description                          |
| ref         | character | `$ref` URL for the group object.     |
| group_id    | integer   | Group id parsed from the `$ref` URL. |
| season      | integer   | Season year (echoed from arg).       |
| season_type | integer   | Season type code (echoed from arg).  |

## With `follow_links = TRUE`

These columns are added after the others. A column ESPN sends for no row
of the result is left out.

|               |           |                                    |
|---------------|-----------|------------------------------------|
| col_name      | types     | description                        |
| name          | character | Name.                              |
| abbreviation  | character | Abbreviation.                      |
| is_conference | logical   | Whether the group is a conference. |
| slug          | character | Name as used in URLs.              |
| uid           | character | ESPN's unique id.                  |
| children_ref  | character | `$ref` URL for the children.       |
| parent_ref    | character | `$ref` URL for the parent.         |
| season_ref    | character | `$ref` URL for the season.         |
| standings_ref | character | `$ref` URL for the standings.      |
| teams_ref     | character | `$ref` URL for the teams.          |

## See also

[family_espn_nhl](https://fastRhockey.sportsdataverse.org/reference/family_espn_nhl.md)
lists every function in this family.

## Author

Saiem Gilani

## Examples

``` r
# \donttest{
  try(espn_nhl_season_groups(season = 2026, season_type = 2))
#> ── NHL Season Groups data from ESPN core-v2 ─────────────── fastRhockey 1.1.0 ──
#> ℹ Data updated: 2027-01-01 01:55:30 UTC
#> # A tibble: 2 × 4
#>   ref                                                group_id season season_type
#>   <chr>                                                 <int>  <int>       <int>
#> 1 http://sports.core.api.espn.com/v2/sports/hockey/…        7   2026           2
#> 2 http://sports.core.api.espn.com/v2/sports/hockey/…        8   2026           2
# }
```
